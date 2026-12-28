/* -*- Mode: C; c-basic-offset:4 ; indent-tabs-mode:nil -*- */
/*
 * Copyright (c) 2026      Amazon.com, Inc. or its affiliates.  All Rights reserved.
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 *
 * The chain MPI_Ireduce of coll/libnbc cuts the message into segments of
 * coll_libnbc_ireduce_chain_segsize bytes.  This sets that parameter
 * through MPI_T to sizes that are easy to get wrong: 0, less than an
 * element, not a multiple of one, just below, at and above the message,
 * more than an int holds, and so small for a large message that the
 * schedule would not fit in an int.  Every element of every result is
 * checked, in place at the root and not.
 *
 * Run it with coll/libnbc's chain ireduce forced.
 */

#include <mpi.h>

#include <limits.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

static int rank, size, errors = 0;
static MPI_T_cvar_handle segsize_handle;

static void set_segsize(size_t segsize)
{
    size_t now = segsize + 1;

    MPI_T_cvar_write(segsize_handle, &segsize);
    MPI_T_cvar_read(segsize_handle, &now);
    if (now != segsize) {
        fprintf(stderr, "[%d] could not set the segment size to %zu\n", rank, segsize);
        MPI_Abort(MPI_COMM_WORLD, 1);
    }
}

static void fail(const char *type, size_t count, size_t segsize, int root, int in_place, size_t i)
{
    if (errors < 10) {
        fprintf(stderr, "[%d] %zu x %s, segments of %zu bytes, root %d%s: element %zu is wrong\n",
                rank, count, type, segsize, root, in_place ? ", in place" : "", i);
    }
    ++errors;
}

static void reduce_double(size_t count, size_t segsize, int root, int in_place)
{
    double *s = malloc((count + 1) * sizeof(double)), *r = malloc((count + 1) * sizeof(double));
    MPI_Request req;

    for (size_t i = 0; i <= count; ++i) {
        s[i] = (double) (rank + 1) * (double) (i + 1);
        r[i] = in_place ? s[i] : -1.0;
    }
    set_segsize(segsize);
    MPI_Ireduce((in_place && rank == root) ? MPI_IN_PLACE : s, r, (int) count, MPI_DOUBLE, MPI_SUM,
                root, MPI_COMM_WORLD, &req);
    MPI_Wait(&req, MPI_STATUS_IGNORE);
    if (rank == root) {
        for (size_t i = 0; i < count; ++i) {
            if (r[i] != (double) (size * (size + 1) / 2) * (double) (i + 1)) {
                fail("MPI_DOUBLE", count, segsize, root, in_place, i);
                break;
            }
        }
    }
    free(s);
    free(r);
}

/* enough one-byte segments that their schedule would be larger than INT_MAX bytes */
static void reduce_many_segments(void)
{
    const size_t count = (size_t) 32 << 20;
    unsigned char *s = malloc(count), *r = malloc(count);
    MPI_Request req;

    for (size_t i = 0; i < count; ++i) {
        s[i] = (unsigned char) (i % 251 + rank);
    }
    set_segsize(1);
    MPI_Ireduce(s, r, (int) count, MPI_UNSIGNED_CHAR, MPI_MAX, 0, MPI_COMM_WORLD, &req);
    MPI_Wait(&req, MPI_STATUS_IGNORE);
    if (0 == rank) {
        for (size_t i = 0; i < count; ++i) {
            unsigned char want = 0;
            for (int p = 0; p < size; ++p) {
                unsigned char v = (unsigned char) (i % 251 + p);
                want = v > want ? v : want;
            }
            if (r[i] != want) {
                fail("MPI_UNSIGNED_CHAR", count, 1, 0, 0, i);
                break;
            }
        }
    }
    free(s);
    free(r);
}

int main(int argc, char **argv)
{
    static const size_t counts[] = {0, 1, 2, 1000, 8192};
    int provided, index, count, total;

    MPI_T_init_thread(MPI_THREAD_SINGLE, &provided);
    MPI_Init(&argc, &argv);
    MPI_Comm_rank(MPI_COMM_WORLD, &rank);
    MPI_Comm_size(MPI_COMM_WORLD, &size);

    if (MPI_SUCCESS != MPI_T_cvar_get_index("coll_libnbc_ireduce_chain_segsize", &index)
        || MPI_SUCCESS != MPI_T_cvar_handle_alloc(index, NULL, &segsize_handle, &count)) {
        fprintf(stderr, "[%d] no coll_libnbc_ireduce_chain_segsize\n", rank);
        MPI_Abort(MPI_COMM_WORLD, 1);
    }

    for (size_t c = 0; c < sizeof(counts) / sizeof(counts[0]); ++c) {
        const size_t bytes = counts[c] * sizeof(double);
        const size_t segsizes[] = {0, 1, 7, 8, 12, 4096, bytes - 1, bytes, bytes + 1,
                                   (size_t) INT_MAX + 1, SIZE_MAX - 1};
        for (size_t g = 0; g < sizeof(segsizes) / sizeof(segsizes[0]); ++g) {
            for (int in_place = 0; in_place < 2; ++in_place) {
                reduce_double(counts[c], segsizes[g], 0, in_place);
                reduce_double(counts[c], segsizes[g], size - 1, in_place);
            }
        }
    }
    reduce_many_segments();

    MPI_Allreduce(&errors, &total, 1, MPI_INT, MPI_SUM, MPI_COMM_WORLD);
    if (0 == rank) {
        printf("%s: %d error(s)\n", 0 == total ? "PASS" : "FAIL", total);
    }
    MPI_T_cvar_handle_free(&segsize_handle);
    MPI_Finalize();
    MPI_T_finalize();
    return 0 == total ? 0 : 1;
}
