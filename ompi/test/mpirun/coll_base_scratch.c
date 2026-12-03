/* -*- Mode: C; c-basic-offset:4 ; indent-tabs-mode:nil -*- */
/*
 * Copyright (c) 2026      Amazon.com, Inc. or its affiliates.  All Rights reserved.
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 *
 * The coll/base algorithms that take their temporaries from the
 * communicator's scratch buffers: binomial gather, and the
 * reduce_scatter and reduce_scatter_block algorithms.
 *
 * Binomial gather sizes the buffer of an inner node to its subtree and
 * receives each child's exact share.  Where a subtree is cut at the end
 * of the communicator only differs on sizes that are not powers of two,
 * so the test runs on sub-communicators of 3, 5, 6 and 7 processes,
 * with several roots, and on all of them reduce_scatter_block and a
 * reduce_scatter in which some processes receive nothing.  Sizes grow
 * and shrink, so a kept buffer is both replaced and reused.  Every
 * result is checked.
 *
 * Gather also runs on a datatype whose data starts at a nonzero offset
 * and whose extent is larger than its size, as the subtree sizing has
 * to account for both.
 *
 * Run it with 7 processes, once per algorithm through the coll/tuned
 * forced-algorithm parameters, and with coll_base_scratch_max small or
 * 0 to take the paths that do not keep a buffer.  With the argument
 * "threads" it runs the same calls from four threads at once, each on
 * its own communicator, so they compete for the kept buffers.
 */

#include <mpi.h>

#include <pthread.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

static int wrank, errors = 0;
static pthread_mutex_t errors_lock = PTHREAD_MUTEX_INITIALIZER;

static void fail(const char *what, int size, int root, int n, size_t i, int got, int want)
{
    pthread_mutex_lock(&errors_lock);
    if (errors < 10) {
        fprintf(stderr, "[%d] %s, %d processes, root %d, %d ints: element %zu is %d, "
                "expected %d\n", wrank, what, size, root, n, i, got, want);
    }
    ++errors;
    pthread_mutex_unlock(&errors_lock);
}

/* process r contributes r * 100003 + i at index i of its block */
static void gather(MPI_Comm comm, int root, int n)
{
    int rank, size;
    int *s = malloc((size_t) n * sizeof(int)), *r = NULL;

    MPI_Comm_rank(comm, &rank);
    MPI_Comm_size(comm, &size);
    for (int i = 0; i < n; ++i) {
        s[i] = rank * 100003 + i;
    }
    if (rank == root) {
        r = malloc((size_t) n * size * sizeof(int));
        memset(r, 0xff, (size_t) n * size * sizeof(int));
    }
    MPI_Gather(s, n, MPI_INT, r, n, MPI_INT, root, comm);
    if (rank == root) {
        for (int p = 0; p < size; ++p) {
            for (int i = 0; i < n; ++i) {
                size_t k = (size_t) p * n + i;
                if (r[k] != p * 100003 + i) {
                    fail("gather", size, root, n, k, r[k], p * 100003 + i);
                    p = size;
                    break;
                }
            }
        }
        free(r);
    }
    free(s);
}

/* The same gather on a datatype holding one int 4 bytes into a 16-byte
 * extent, so its true lower bound is 4 and its extent is not its size. */
static void gather_resized(MPI_Comm comm, int root, int n)
{
    const int stride = 4;
    int rank, size, blocklen = 1;
    MPI_Aint disp = sizeof(int);
    MPI_Datatype one = MPI_INT, sparse, type;
    int *s = calloc((size_t) n * stride, sizeof(int)), *r = NULL;

    MPI_Type_create_struct(1, &blocklen, &disp, &one, &sparse);
    MPI_Type_create_resized(sparse, 0, stride * sizeof(int), &type);
    MPI_Type_commit(&type);
    MPI_Type_free(&sparse);

    MPI_Comm_rank(comm, &rank);
    MPI_Comm_size(comm, &size);
    for (int i = 0; i < n; ++i) {
        s[(size_t) i * stride + 1] = rank * 100003 + i;
    }
    if (rank == root) {
        r = malloc((size_t) n * size * stride * sizeof(int));
        memset(r, 0xff, (size_t) n * size * stride * sizeof(int));
    }
    MPI_Gather(s, n, type, r, n, type, root, comm);
    if (rank == root) {
        for (int p = 0; p < size; ++p) {
            for (int i = 0; i < n; ++i) {
                size_t k = ((size_t) p * n + i) * stride + 1;
                if (r[k] != p * 100003 + i) {
                    fail("gather (resized type)", size, root, n, k, r[k], p * 100003 + i);
                    p = size;
                    break;
                }
            }
        }
        free(r);
    }
    MPI_Type_free(&type);
    free(s);
}

/* process r contributes (r + 1) * (j % 97 + 1) at index j */
static int rs_sum(int size, size_t j)
{
    return size * (size + 1) / 2 * (int) (j % 97 + 1);
}

static void reduce_scatter_block(MPI_Comm comm, int n)
{
    int rank, size;
    int *s, *r = malloc((size_t) n * sizeof(int));

    MPI_Comm_rank(comm, &rank);
    MPI_Comm_size(comm, &size);
    s = malloc((size_t) n * size * sizeof(int));
    for (size_t j = 0; j < (size_t) n * size; ++j) {
        s[j] = (rank + 1) * (int) (j % 97 + 1);
    }
    MPI_Reduce_scatter_block(s, r, n, MPI_INT, MPI_SUM, comm);
    for (int i = 0; i < n; ++i) {
        size_t j = (size_t) rank * n + i;
        if (r[i] != rs_sum(size, j)) {
            fail("reduce_scatter_block", size, -1, n, i, r[i], rs_sum(size, j));
            break;
        }
    }
    free(s);
    free(r);
}

/* every third process receives nothing, the others different counts */
static void reduce_scatter(MPI_Comm comm, int n)
{
    int rank, size;
    int *counts, *s, *r;
    size_t total = 0, off = 0;

    MPI_Comm_rank(comm, &rank);
    MPI_Comm_size(comm, &size);
    counts = malloc(size * sizeof(int));
    for (int p = 0; p < size; ++p) {
        counts[p] = (0 == p % 3) ? 0 : n + p;
        if (p < rank) {
            off += counts[p];
        }
        total += counts[p];
    }
    s = malloc(total * sizeof(int));
    r = malloc((0 < counts[rank] ? counts[rank] : 1) * sizeof(int));
    for (size_t j = 0; j < total; ++j) {
        s[j] = (rank + 1) * (int) (j % 97 + 1);
    }
    MPI_Reduce_scatter(s, r, counts, MPI_INT, MPI_SUM, comm);
    for (int i = 0; i < counts[rank]; ++i) {
        if (r[i] != rs_sum(size, off + i)) {
            fail("reduce_scatter", size, -1, n, i, r[i], rs_sum(size, off + i));
            break;
        }
    }
    free(s);
    free(r);
    free(counts);
}

static const int sizes[] = {3, 5, 6, 7};
static const int counts[] = {1, 1000, 100000, 1000, 1, 100000};

static void run_all(MPI_Comm parent, int wsize)
{
    for (size_t c = 0; c < sizeof(sizes) / sizeof(sizes[0]); ++c) {
        int k = sizes[c], prank;
        MPI_Comm comm;

        if (k > wsize) {
            continue;
        }
        MPI_Comm_rank(parent, &prank);
        MPI_Comm_split(parent, prank < k ? 0 : MPI_UNDEFINED, prank, &comm);
        if (MPI_COMM_NULL == comm) {
            continue;
        }
        for (size_t m = 0; m < sizeof(counts) / sizeof(counts[0]); ++m) {
            int roots[] = {0, 1, k / 2, k - 1};
            for (size_t q = 0; q < sizeof(roots) / sizeof(roots[0]); ++q) {
                gather(comm, roots[q], counts[m]);
                gather_resized(comm, roots[q], counts[m]);
            }
            reduce_scatter_block(comm, counts[m]);
            reduce_scatter(comm, counts[m]);
        }
        MPI_Comm_free(&comm);
    }
}

#define NTHREADS 4

static int nprocs;
static MPI_Comm thread_comm[NTHREADS];

static void *thread_main(void *arg)
{
    run_all(thread_comm[(int) (intptr_t) arg], nprocs);
    return NULL;
}

int main(int argc, char **argv)
{
    int total, provided, threads = (1 < argc && 0 == strcmp(argv[1], "threads"));

    MPI_Init_thread(&argc, &argv, threads ? MPI_THREAD_MULTIPLE : MPI_THREAD_SINGLE, &provided);
    MPI_Comm_rank(MPI_COMM_WORLD, &wrank);
    MPI_Comm_size(MPI_COMM_WORLD, &nprocs);

    if (threads && MPI_THREAD_MULTIPLE != provided) {
        if (0 == wrank) {
            printf("SKIP: MPI_THREAD_MULTIPLE is not available\n");
        }
        MPI_Finalize();
        return 0;
    }
    if (threads) {
        pthread_t tid[NTHREADS];

        /* each thread has its own communicator, created before any thread starts */
        for (int t = 0; t < NTHREADS; ++t) {
            MPI_Comm_dup(MPI_COMM_WORLD, &thread_comm[t]);
        }
        for (int t = 0; t < NTHREADS; ++t) {
            pthread_create(&tid[t], NULL, thread_main, (void *) (intptr_t) t);
        }
        for (int t = 0; t < NTHREADS; ++t) {
            pthread_join(tid[t], NULL);
            MPI_Comm_free(&thread_comm[t]);
        }
    } else {
        run_all(MPI_COMM_WORLD, nprocs);
    }

    MPI_Allreduce(&errors, &total, 1, MPI_INT, MPI_SUM, MPI_COMM_WORLD);
    if (0 == wrank) {
        printf("%s: %d error(s)%s\n", 0 == total ? "PASS" : "FAIL", total,
               7 > nprocs ? " (fewer than 7 processes: larger sizes skipped)" : "");
    }
    MPI_Finalize();
    return 0 == total ? 0 : 1;
}
