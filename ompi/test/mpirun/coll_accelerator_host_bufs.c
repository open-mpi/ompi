/* -*- Mode: C; c-basic-offset:4 ; indent-tabs-mode:nil -*- */
/*
 * Copyright (c) 2026      Amazon.com, Inc. or its affiliates.  All Rights reserved.
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 *
 * Collectives on device buffers through coll/accelerator, which stages
 * them through host buffers that a communicator keeps between calls.
 *
 * The cases are the ways a kept buffer can be handed out wrongly:
 *
 * - growing: a larger call after a smaller one must get a larger buffer;
 * - reuse: a smaller call after a larger one reuses the larger buffer;
 * - oversized: a call above coll_accelerator_staging_max gets a buffer
 *   of its own (run this test with a small staging_max to reach it
 *   cheaply, and with 0 to keep no buffers at all);
 * - zero count: a rank that contributes nothing to a v-collective;
 * - MPI_Reduce_local from several threads at once, on MPI_COMM_SELF's
 *   module, which must not share a kept buffer between the threads.
 *
 * Every result is checked.  The device memory comes from the CUDA
 * driver library, opened at run time, so the test builds with the plain
 * wrapper compiler and reports SKIP on a host without a CUDA device.
 */

#include <mpi.h>

#include <dlfcn.h>
#include <pthread.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define NTHREADS     4
#define THREAD_ITERS 50

typedef int (*cu_init_fn)(unsigned int);
typedef int (*cu_device_get_count_fn)(int *);
typedef int (*cu_device_get_fn)(int *, int);
typedef int (*cu_primary_ctx_retain_fn)(void **, int);
typedef int (*cu_ctx_set_current_fn)(void *);
typedef int (*cu_mem_alloc_fn)(uintptr_t *, size_t);
typedef int (*cu_mem_free_fn)(uintptr_t);
typedef int (*cu_memcpy_htod_fn)(uintptr_t, const void *, size_t);
typedef int (*cu_memcpy_dtoh_fn)(void *, uintptr_t, size_t);

static struct {
    cu_init_fn init;
    cu_device_get_count_fn device_get_count;
    cu_device_get_fn device_get;
    cu_primary_ctx_retain_fn primary_ctx_retain;
    cu_ctx_set_current_fn ctx_set_current;
    cu_mem_alloc_fn mem_alloc;
    cu_mem_free_fn mem_free;
    cu_memcpy_htod_fn memcpy_htod;
    cu_memcpy_dtoh_fn memcpy_dtoh;
    void *ctx;
} cu;

static int rank, nprocs;
static int errors = 0;

/* 0 when a CUDA device is usable */
static int cuda_open(int local_rank)
{
    void *lib = dlopen("libcuda.so.1", RTLD_NOW | RTLD_GLOBAL);
    int count = 0, dev;

    if (NULL == lib) {
        return -1;
    }
    cu.init = (cu_init_fn) dlsym(lib, "cuInit");
    cu.device_get_count = (cu_device_get_count_fn) dlsym(lib, "cuDeviceGetCount");
    cu.device_get = (cu_device_get_fn) dlsym(lib, "cuDeviceGet");
    cu.primary_ctx_retain = (cu_primary_ctx_retain_fn) dlsym(lib, "cuDevicePrimaryCtxRetain");
    cu.ctx_set_current = (cu_ctx_set_current_fn) dlsym(lib, "cuCtxSetCurrent");
    cu.mem_alloc = (cu_mem_alloc_fn) dlsym(lib, "cuMemAlloc_v2");
    cu.mem_free = (cu_mem_free_fn) dlsym(lib, "cuMemFree_v2");
    cu.memcpy_htod = (cu_memcpy_htod_fn) dlsym(lib, "cuMemcpyHtoD_v2");
    cu.memcpy_dtoh = (cu_memcpy_dtoh_fn) dlsym(lib, "cuMemcpyDtoH_v2");
    if (NULL == cu.init || NULL == cu.device_get_count || NULL == cu.device_get
        || NULL == cu.primary_ctx_retain || NULL == cu.ctx_set_current || NULL == cu.mem_alloc
        || NULL == cu.mem_free || NULL == cu.memcpy_htod || NULL == cu.memcpy_dtoh) {
        return -1;
    }
    if (0 != cu.init(0) || 0 != cu.device_get_count(&count) || 0 == count) {
        return -1;
    }
    if (0 != cu.device_get(&dev, local_rank % count)
        || 0 != cu.primary_ctx_retain(&cu.ctx, dev) || 0 != cu.ctx_set_current(cu.ctx)) {
        return -1;
    }
    return 0;
}

static int *dev_alloc(size_t n)
{
    uintptr_t p = 0;

    if (0 != cu.mem_alloc(&p, (0 < n ? n : 1) * sizeof(int))) {
        fprintf(stderr, "[%d] cuMemAlloc of %zu ints failed\n", rank, n);
        MPI_Abort(MPI_COMM_WORLD, 1);
    }
    return (int *) p;
}

static void to_dev(int *d, const int *h, size_t n)
{
    if (0 < n && 0 != cu.memcpy_htod((uintptr_t) d, h, n * sizeof(int))) {
        fprintf(stderr, "[%d] cuMemcpyHtoD failed\n", rank);
        MPI_Abort(MPI_COMM_WORLD, 1);
    }
}

static void from_dev(int *h, const int *d, size_t n)
{
    if (0 < n && 0 != cu.memcpy_dtoh(h, (uintptr_t) d, n * sizeof(int))) {
        fprintf(stderr, "[%d] cuMemcpyDtoH failed\n", rank);
        MPI_Abort(MPI_COMM_WORLD, 1);
    }
}

static void check(const char *what, size_t n, const int *got, int (*want)(size_t))
{
    for (size_t i = 0; i < n; ++i) {
        if (got[i] != want(i)) {
            fprintf(stderr, "[%d] %s, %zu ints: element %zu is %d, expected %d\n", rank, what, n,
                    i, got[i], want(i));
            ++errors;
            return;
        }
    }
}

/* rank r contributes r + 1 + i at index i */
static int contrib(size_t i)
{
    return rank + 1 + (int) (i % 1000);
}

static int allreduce_sum(size_t i)
{
    return nprocs * (nprocs + 1) / 2 + nprocs * (int) (i % 1000);
}

/* Growing, then shrinking, sizes: every call checks its own result */
static void allreduce_sizes(void)
{
    static const size_t sizes[] = {1, 1000, 100000, 300000, 1000, 1, 300000};
    size_t max = 300000;
    int *h = malloc(max * sizeof(int));
    int *sd = dev_alloc(max), *rd = dev_alloc(max);

    for (size_t k = 0; k < sizeof(sizes) / sizeof(sizes[0]); ++k) {
        size_t n = sizes[k];

        for (size_t i = 0; i < n; ++i) {
            h[i] = contrib(i);
        }
        to_dev(sd, h, n);
        MPI_Allreduce(sd, rd, (int) n, MPI_INT, MPI_SUM, MPI_COMM_WORLD);
        memset(h, 0, n * sizeof(int));
        from_dev(h, rd, n);
        check("allreduce", n, h, allreduce_sum);

        /* the same in place: only the receive side is staged */
        for (size_t i = 0; i < n; ++i) {
            h[i] = contrib(i);
        }
        to_dev(rd, h, n);
        MPI_Allreduce(MPI_IN_PLACE, rd, (int) n, MPI_INT, MPI_SUM, MPI_COMM_WORLD);
        memset(h, 0, n * sizeof(int));
        from_dev(h, rd, n);
        check("allreduce in place", n, h, allreduce_sum);
    }
    cu.mem_free((uintptr_t) sd);
    cu.mem_free((uintptr_t) rd);
    free(h);
}

/* Above the default staging_max of 32 MB */
static void allreduce_oversized(void)
{
    size_t n = 9 * 1024 * 1024;
    int *h = malloc(n * sizeof(int));
    int *sd = dev_alloc(n), *rd = dev_alloc(n);

    for (size_t i = 0; i < n; ++i) {
        h[i] = contrib(i);
    }
    to_dev(sd, h, n);
    MPI_Allreduce(sd, rd, (int) n, MPI_INT, MPI_SUM, MPI_COMM_WORLD);
    memset(h, 0, n * sizeof(int));
    from_dev(h, rd, n);
    check("oversized allreduce", n, h, allreduce_sum);
    cu.mem_free((uintptr_t) sd);
    cu.mem_free((uintptr_t) rd);
    free(h);
}

/* Rank 0 receives nothing */
static void reduce_scatter_zero_count(void)
{
    size_t n = 4096, total = n * (nprocs - 1);
    int *counts = malloc(nprocs * sizeof(int));
    int *h = malloc(total * sizeof(int));
    int *sd = dev_alloc(total), *rd = dev_alloc(n);

    for (int p = 0; p < nprocs; ++p) {
        counts[p] = (0 == p) ? 0 : (int) n;
    }
    for (size_t i = 0; i < total; ++i) {
        h[i] = contrib(i);
    }
    to_dev(sd, h, total);
    MPI_Reduce_scatter(sd, rd, counts, MPI_INT, MPI_SUM, MPI_COMM_WORLD);
    if (0 != rank) {
        int *want = malloc(n * sizeof(int));
        size_t off = n * (rank - 1);

        from_dev(h, rd, n);
        for (size_t i = 0; i < n; ++i) {
            want[i] = allreduce_sum(off + i);
        }
        for (size_t i = 0; i < n; ++i) {
            if (h[i] != want[i]) {
                fprintf(stderr, "[%d] reduce_scatter: element %zu is %d, expected %d\n", rank,
                        i, h[i], want[i]);
                ++errors;
                break;
            }
        }
        free(want);
    }
    cu.mem_free((uintptr_t) sd);
    cu.mem_free((uintptr_t) rd);
    free(h);
    free(counts);
}

static int thread_errors[NTHREADS];

/* MPI_Reduce_local on device buffers, a different size in every thread */
static void *reduce_local_thread(void *arg)
{
    int t = (int) (intptr_t) arg;
    size_t n = 1000 + 37000 * (size_t) t;
    int *in = malloc(n * sizeof(int)), *out = malloc(n * sizeof(int));
    int *ind, *outd;

    cu.ctx_set_current(cu.ctx);
    ind = dev_alloc(n);
    outd = dev_alloc(n);
    for (size_t i = 0; i < n; ++i) {
        in[i] = t + 1;
    }
    to_dev(ind, in, n);
    for (int it = 0; it < THREAD_ITERS && 0 == thread_errors[t]; ++it) {
        for (size_t i = 0; i < n; ++i) {
            out[i] = it;
        }
        to_dev(outd, out, n);
        MPI_Reduce_local(ind, outd, (int) n, MPI_INT, MPI_SUM);
        from_dev(out, outd, n);
        for (size_t i = 0; i < n; ++i) {
            if (out[i] != it + t + 1) {
                fprintf(stderr, "[%d] reduce_local in thread %d, %zu ints: element %zu is %d, "
                        "expected %d\n", rank, t, n, i, out[i], it + t + 1);
                thread_errors[t] = 1;
                break;
            }
        }
    }
    cu.mem_free((uintptr_t) ind);
    cu.mem_free((uintptr_t) outd);
    free(in);
    free(out);
    return NULL;
}

static void reduce_local_threads(void)
{
    pthread_t threads[NTHREADS];

    for (int t = 0; t < NTHREADS; ++t) {
        pthread_create(&threads[t], NULL, reduce_local_thread, (void *) (intptr_t) t);
    }
    for (int t = 0; t < NTHREADS; ++t) {
        pthread_join(threads[t], NULL);
        errors += thread_errors[t];
    }
}

int main(int argc, char **argv)
{
    const char *lr = getenv("OMPI_COMM_WORLD_LOCAL_RANK");
    int have = (0 == cuda_open(NULL == lr ? 0 : atoi(lr)));
    int all, provided, total;

    MPI_Init_thread(&argc, &argv, MPI_THREAD_MULTIPLE, &provided);
    MPI_Comm_rank(MPI_COMM_WORLD, &rank);
    MPI_Comm_size(MPI_COMM_WORLD, &nprocs);

    MPI_Allreduce(&have, &all, 1, MPI_INT, MPI_MIN, MPI_COMM_WORLD);
    if (!all) {
        if (0 == rank) {
            printf("SKIP: no CUDA device\n");
        }
        MPI_Finalize();
        return 0;
    }

    allreduce_sizes();
    allreduce_oversized();
    if (1 < nprocs) {
        reduce_scatter_zero_count();
    }
    if (MPI_THREAD_MULTIPLE == provided) {
        reduce_local_threads();
    } else if (0 == rank) {
        printf("reduce_local threads skipped: MPI_THREAD_MULTIPLE not provided\n");
    }
    /* sizes again, after the oversized call */
    allreduce_sizes();

    MPI_Allreduce(&errors, &total, 1, MPI_INT, MPI_SUM, MPI_COMM_WORLD);
    if (0 == rank) {
        printf("%s: %d error(s)\n", 0 == total ? "PASS" : "FAIL", total);
    }
    MPI_Finalize();
    return 0 == total ? 0 : 1;
}
