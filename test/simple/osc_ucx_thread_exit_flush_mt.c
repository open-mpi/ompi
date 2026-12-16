/* SPDX-License-Identifier: BSD-3-Clause-Open-MPI */
/*
 * Copyright (c) 2026      Dezhen Lu.  All rights reserved.
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 */

/*
 * Let short-lived threads use a set of windows and exit, while another thread
 * keeps flushing the same windows.
 *
 * With MPI_THREAD_MULTIPLE, osc/ucx gives every thread its own worker and
 * endpoints for a window and releases them when the thread exits.  A flush in
 * another thread used to reach endpoints that were being closed, and failed or
 * crashed.
 *
 * usage: osc_ucx_thread_exit_flush_mt [rounds]
 *
 * Only osc/ucx has the problem, so select it with --mca osc ucx; the test
 * passes with the other components.  Run it with one process and with two.
 * The failure is a race, so run it several times.
 */

#include <pthread.h>
#include <stdatomic.h>
#include <stdio.h>
#include <stdlib.h>

#include "mpi.h"

#define NTHREADS 4
#define NWIN     4

static MPI_Win win[NWIN];
static int *base[NWIN];
static int target;
static int rounds = 200;
static atomic_int done;

struct writer {
    pthread_t thread;
    int slot;
    int value;
};

static void *writer_main(void *arg)
{
    struct writer *w = (struct writer *) arg;

    for (int i = 0; i < NWIN; i++) {
        MPI_Put(&w->value, 1, MPI_INT, target, w->slot, 1, MPI_INT, win[i]);
        MPI_Win_flush(target, win[i]);
    }

    return NULL;
}

static void *flusher_main(void *arg)
{
    (void) arg;

    while (!atomic_load(&done)) {
        for (int i = 0; i < NWIN; i++) {
            MPI_Win_flush_all(win[i]);
        }
    }

    return NULL;
}

int main(int argc, char *argv[])
{
    struct writer writers[NTHREADS];
    pthread_t flusher;
    int provided, rank, size, errors = 0;

    MPI_Init_thread(&argc, &argv, MPI_THREAD_MULTIPLE, &provided);
    if (provided < MPI_THREAD_MULTIPLE) {
        fprintf(stderr, "MPI_THREAD_MULTIPLE is not available\n");
        MPI_Abort(MPI_COMM_WORLD, 77);
    }
    MPI_Comm_rank(MPI_COMM_WORLD, &rank);
    MPI_Comm_size(MPI_COMM_WORLD, &size);
    target = (rank + 1) % size;
    if (argc > 1) {
        rounds = atoi(argv[1]);
    }
    if (rounds <= 0) {
        MPI_Abort(MPI_COMM_WORLD, 1);
    }

    for (int i = 0; i < NWIN; i++) {
        MPI_Win_allocate(NTHREADS * sizeof(int), sizeof(int), MPI_INFO_NULL, MPI_COMM_WORLD,
                         &base[i], &win[i]);
        MPI_Win_lock_all(0, win[i]);
    }

    if (pthread_create(&flusher, NULL, flusher_main, NULL)) {
        MPI_Abort(MPI_COMM_WORLD, 1);
    }
    for (int r = 1; r <= rounds; r++) {
        for (int t = 0; t < NTHREADS; t++) {
            writers[t].slot = t;
            writers[t].value = r;
            if (pthread_create(&writers[t].thread, NULL, writer_main, &writers[t])) {
                MPI_Abort(MPI_COMM_WORLD, 1);
            }
        }
        for (int t = 0; t < NTHREADS; t++) {
            pthread_join(writers[t].thread, NULL);
        }
    }
    atomic_store(&done, 1);
    pthread_join(flusher, NULL);

    MPI_Barrier(MPI_COMM_WORLD);
    for (int i = 0; i < NWIN; i++) {
        MPI_Win_sync(win[i]);
        for (int t = 0; t < NTHREADS; t++) {
            errors += (base[i][t] != rounds);
        }
        MPI_Win_unlock_all(win[i]);
        MPI_Win_free(&win[i]);
    }

    MPI_Allreduce(MPI_IN_PLACE, &errors, 1, MPI_INT, MPI_SUM, MPI_COMM_WORLD);
    if (0 == rank) {
        printf("%d rounds of %d threads, %d wrong values: %s\n", rounds, NTHREADS, errors,
               (0 == errors) ? "PASSED" : "FAILED");
    }

    MPI_Finalize();
    return (0 == errors) ? 0 : 1;
}
