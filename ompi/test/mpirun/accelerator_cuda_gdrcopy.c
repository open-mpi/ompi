/* -*- Mode: C; c-basic-offset:4 ; indent-tabs-mode:nil -*- */
/*
 * Copyright (c) 2026      Amazon.com, Inc. or its affiliates.  All Rights reserved.
 * Copyright (c) 2026      NVIDIA Corporation.  All rights reserved.
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 * SPDX-License-Identifier: BSD-3-Clause-Open-MPI
 *
 * Small copies between host and device memory that accelerator/cuda
 * can do with GDRCopy, between two processes whose PML stages device
 * buffers through host memory (ob1 over tcp): sizes on both sides of
 * the copy limits, many small allocations that do not start on a GPU
 * page, managed memory, and allocations freed after use.  Every result
 * is checked.
 *
 * It also checks the ordering the stream path gives: a buffer written
 * on the legacy default stream right before it is sent, without a
 * synchronization, must be sent with the new contents, and a receive
 * buffer that the legacy default stream is still writing must end up
 * with the received data.  Work queued ahead on the same stream makes
 * those writes late enough to be caught.
 *
 * Run with 2 processes, with GDRCopy on and off, and with a GDRCopy
 * library whose gdr_open fails, as on a node without its driver.  It
 * prints SKIP without a CUDA device.
 */

#include <mpi.h>

#include <dlfcn.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

typedef int (*cu_init_fn)(unsigned int);
typedef int (*cu_device_get_count_fn)(int *);
typedef int (*cu_device_get_fn)(int *, int);
typedef int (*cu_primary_ctx_retain_fn)(void **, int);
typedef int (*cu_ctx_set_current_fn)(void *);
typedef int (*cu_ctx_synchronize_fn)(void);
typedef int (*cu_mem_alloc_fn)(uintptr_t *, size_t);
typedef int (*cu_mem_alloc_managed_fn)(uintptr_t *, size_t, unsigned int);
typedef int (*cu_mem_free_fn)(uintptr_t);
typedef int (*cu_memcpy_htod_fn)(uintptr_t, const void *, size_t);
typedef int (*cu_memcpy_dtoh_fn)(void *, uintptr_t, size_t);
typedef int (*cu_memset_d32_async_fn)(uintptr_t, unsigned int, size_t, void *);

static struct {
    cu_init_fn init;
    cu_device_get_count_fn device_get_count;
    cu_device_get_fn device_get;
    cu_primary_ctx_retain_fn primary_ctx_retain;
    cu_ctx_set_current_fn ctx_set_current;
    cu_ctx_synchronize_fn ctx_synchronize;
    cu_mem_alloc_fn mem_alloc;
    cu_mem_alloc_managed_fn mem_alloc_managed;
    cu_mem_free_fn mem_free;
    cu_memcpy_htod_fn memcpy_htod;
    cu_memcpy_dtoh_fn memcpy_dtoh;
    cu_memset_d32_async_fn memset_d32_async;
    void *ctx;
} cu;

/* CU_STREAM_LEGACY */
#define LEGACY_STREAM ((void *) 0x1)
#define CU_MEM_ATTACH_GLOBAL 0x1

static int rank, errors = 0;

static int cuda_open(void)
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
    cu.ctx_synchronize = (cu_ctx_synchronize_fn) dlsym(lib, "cuCtxSynchronize");
    cu.mem_alloc = (cu_mem_alloc_fn) dlsym(lib, "cuMemAlloc_v2");
    cu.mem_alloc_managed = (cu_mem_alloc_managed_fn) dlsym(lib, "cuMemAllocManaged");
    cu.mem_free = (cu_mem_free_fn) dlsym(lib, "cuMemFree_v2");
    cu.memcpy_htod = (cu_memcpy_htod_fn) dlsym(lib, "cuMemcpyHtoD_v2");
    cu.memcpy_dtoh = (cu_memcpy_dtoh_fn) dlsym(lib, "cuMemcpyDtoH_v2");
    cu.memset_d32_async = (cu_memset_d32_async_fn) dlsym(lib, "cuMemsetD32Async");
    if (NULL == cu.init || NULL == cu.device_get_count || NULL == cu.device_get
        || NULL == cu.primary_ctx_retain || NULL == cu.ctx_set_current || NULL == cu.ctx_synchronize
        || NULL == cu.mem_alloc || NULL == cu.mem_alloc_managed || NULL == cu.mem_free
        || NULL == cu.memcpy_htod || NULL == cu.memcpy_dtoh || NULL == cu.memset_d32_async) {
        return -1;
    }
    if (0 != cu.init(0) || 0 != cu.device_get_count(&count) || 0 == count) {
        return -1;
    }
    if (0 != cu.device_get(&dev, 0) || 0 != cu.primary_ctx_retain(&cu.ctx, dev)
        || 0 != cu.ctx_set_current(cu.ctx)) {
        return -1;
    }
    return 0;
}

static uintptr_t dev_alloc(size_t n)
{
    uintptr_t p = 0;

    if (0 != cu.mem_alloc(&p, 0 < n ? n : 1)) {
        fprintf(stderr, "[%d] cuMemAlloc of %zu bytes failed\n", rank, n);
        MPI_Abort(MPI_COMM_WORLD, 1);
    }
    return p;
}

static void fail(const char *what, size_t n, size_t i, int got, int want)
{
    if (errors < 10) {
        fprintf(stderr, "[%d] %s, %zu bytes: byte %zu is %d, expected %d\n", rank, what, n, i,
                got, want);
    }
    ++errors;
}

/* Send n bytes of device memory from rank 0 to a device buffer on rank 1. */
static void send_recv(const char *what, uintptr_t sbuf, uintptr_t rbuf, size_t n, int seed)
{
    unsigned char *h = malloc(0 < n ? n : 1);

    if (0 == rank) {
        for (size_t i = 0; i < n; ++i) {
            h[i] = (unsigned char) (seed + i * 7);
        }
        cu.memcpy_htod(sbuf, h, n);
        MPI_Send((void *) sbuf, (int) n, MPI_BYTE, 1, 0, MPI_COMM_WORLD);
    } else {
        cu.memcpy_htod(rbuf, memset(h, 0xa5, n), n);
        MPI_Recv((void *) rbuf, (int) n, MPI_BYTE, 0, 0, MPI_COMM_WORLD, MPI_STATUS_IGNORE);
        cu.memcpy_dtoh(h, rbuf, n);
        for (size_t i = 0; i < n; ++i) {
            if (h[i] != (unsigned char) (seed + i * 7)) {
                fail(what, n, i, h[i], (unsigned char) (seed + i * 7));
                break;
            }
        }
    }
    free(h);
}

/* Queue enough work on the legacy default stream that what follows on it
 * runs well after the host moves on. */
static void keep_stream_busy(uintptr_t big, size_t big_words)
{
    for (int r = 0; r < 8; ++r) {
        cu.memset_d32_async(big, (unsigned int) r, big_words, LEGACY_STREAM);
    }
}

static void ordering(void)
{
    const size_t words = 64, big_words = (size_t) 64 << 20;
    uintptr_t small = dev_alloc(words * 4), big = dev_alloc(big_words * 4);
    unsigned int h[64];

    for (unsigned int k = 1; k <= 20; ++k) {
        if (0 == rank) {
            /* the buffer is written on the legacy stream and sent right away */
            keep_stream_busy(big, big_words);
            cu.memset_d32_async(small, k, words, LEGACY_STREAM);
            MPI_Send((void *) small, (int) words, MPI_UNSIGNED, 1, 1, MPI_COMM_WORLD);
        } else {
            /* the receive buffer is still being cleared on the legacy stream */
            keep_stream_busy(big, big_words);
            cu.memset_d32_async(small, 0, words, LEGACY_STREAM);
            MPI_Recv((void *) small, (int) words, MPI_UNSIGNED, 0, 1, MPI_COMM_WORLD,
                     MPI_STATUS_IGNORE);
            cu.ctx_synchronize();
            cu.memcpy_dtoh(h, small, words * 4);
            for (size_t i = 0; i < words; ++i) {
                if (h[i] != k) {
                    fail("ordering with the legacy default stream", words * 4, i * 4, (int) h[i],
                         (int) k);
                    break;
                }
            }
        }
        cu.ctx_synchronize();
    }
    cu.mem_free(small);
    cu.mem_free(big);
}

static void managed(void)
{
    const size_t n = 3000;
    uintptr_t p = 0;
    unsigned char *m;

    if (0 != cu.mem_alloc_managed(&p, n, CU_MEM_ATTACH_GLOBAL)) {
        return;
    }
    m = (unsigned char *) p;
    if (0 == rank) {
        for (size_t i = 0; i < n; ++i) {
            m[i] = (unsigned char) (i * 13);
        }
        MPI_Send(m, (int) n, MPI_BYTE, 1, 2, MPI_COMM_WORLD);
    } else {
        memset(m, 0, n);
        MPI_Recv(m, (int) n, MPI_BYTE, 0, 2, MPI_COMM_WORLD, MPI_STATUS_IGNORE);
        for (size_t i = 0; i < n; ++i) {
            if (m[i] != (unsigned char) (i * 13)) {
                fail("managed memory", n, i, m[i], (unsigned char) (i * 13));
                break;
            }
        }
    }
    cu.mem_free(p);
}

int main(int argc, char **argv)
{
    static const size_t sizes[] = {1, 8, 4095, 4096, 4097, 32767, 32768, 32769, 65536};
    int nprocs, ok, all_ok, total;

    MPI_Init(&argc, &argv);
    MPI_Comm_rank(MPI_COMM_WORLD, &rank);
    MPI_Comm_size(MPI_COMM_WORLD, &nprocs);
    ok = (2 == nprocs && 0 == cuda_open());
    MPI_Allreduce(&ok, &all_ok, 1, MPI_INT, MPI_MIN, MPI_COMM_WORLD);
    if (!all_ok) {
        if (0 == rank) {
            printf("SKIP: needs 2 processes and a CUDA device\n");
        }
        MPI_Finalize();
        return 0;
    }

    /* sizes on both sides of the copy limits */
    for (size_t s = 0; s < sizeof(sizes) / sizeof(sizes[0]); ++s) {
        uintptr_t b = dev_alloc(sizes[s]);
        for (int r = 0; r < 3; ++r) {
            send_recv("size", b, b, sizes[s], (int) s * 3 + r);
        }
        cu.mem_free(b);
    }
    /* many small allocations, most of them not on a 64 KB GPU page */
    {
        uintptr_t b[64];
        for (int i = 0; i < 64; ++i) {
            b[i] = dev_alloc(8 + (size_t) i * 61);
        }
        for (int r = 0; r < 2; ++r) {
            for (int i = 0; i < 64; ++i) {
                send_recv("small allocation", b[i], b[i], 8 + (size_t) i * 61, i + r);
            }
        }
        for (int i = 0; i < 64; ++i) {
            cu.mem_free(b[i]);
        }
    }
    /* allocations freed after use, more than the cache holds */
    for (int i = 0; i < 100; ++i) {
        uintptr_t b = dev_alloc((size_t) 1 << 20);
        send_recv("freed allocation", b, b, 256, i);
        cu.mem_free(b);
    }
    managed();
    ordering();

    MPI_Allreduce(&errors, &total, 1, MPI_INT, MPI_SUM, MPI_COMM_WORLD);
    if (0 == rank) {
        printf("%s: %d error(s)\n", 0 == total ? "PASS" : "FAIL", total);
    }
    MPI_Finalize();
    return 0 == total ? 0 : 1;
}
