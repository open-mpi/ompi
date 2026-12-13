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
 * Free a window while the threads that used it are exiting.
 *
 * With MPI_THREAD_MULTIPLE, osc/ucx gives every thread its own worker and
 * endpoints for a window and releases them when the thread exits.
 * MPI_Win_free in another thread released them as well, so it could close the
 * same endpoints twice or destroy the context under the exiting thread, which
 * ended in a crash or in threads blocked for ever.
 *
 * usage: osc_ucx_thread_exit_win_free_mt [rounds]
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

#define NTHREADS 8

static MPI_Win win;
static int *base;
static int target;
static atomic_int done;

struct writer {
    pthread_t thread;
    int slot;
    int value;
};

static void *writer_main(void *arg)
{
    struct writer *w = (struct writer *) arg;

    MPI_Put(&w->value, 1, MPI_INT, target, w->slot, 1, MPI_INT, win);
    MPI_Win_flush(target, win);
    atomic_fetch_add(&done, 1);

    /* the thread may still be exiting when the window is freed */
    return NULL;
}

int main(int argc, char *argv[])
{
    struct writer writers[NTHREADS];
    int provided, rank, size, rounds = 200, errors = 0;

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

    for (int r = 1; r <= rounds; r++) {
        MPI_Win_allocate(NTHREADS * sizeof(int), sizeof(int), MPI_INFO_NULL, MPI_COMM_WORLD, &base,
                         &win);
        MPI_Win_lock_all(0, win);

        atomic_store(&done, 0);
        for (int t = 0; t < NTHREADS; t++) {
            writers[t].slot = t;
            writers[t].value = r;
            if (pthread_create(&writers[t].thread, NULL, writer_main, &writers[t])) {
                MPI_Abort(MPI_COMM_WORLD, 1);
            }
        }
        /* the flushes of the other processes may need this one to progress */
        while (NTHREADS != atomic_load(&done)) {
            int flag;
            MPI_Iprobe(MPI_ANY_SOURCE, MPI_ANY_TAG, MPI_COMM_WORLD, &flag, MPI_STATUS_IGNORE);
        }

        /* all operations are complete, free the window without joining */
        MPI_Barrier(MPI_COMM_WORLD);
        MPI_Win_sync(win);
        for (int t = 0; t < NTHREADS; t++) {
            errors += (base[t] != r);
        }
        MPI_Win_unlock_all(win);
        MPI_Win_free(&win);

        for (int t = 0; t < NTHREADS; t++) {
            pthread_join(writers[t].thread, NULL);
        }
    }

    MPI_Allreduce(MPI_IN_PLACE, &errors, 1, MPI_INT, MPI_SUM, MPI_COMM_WORLD);
    if (0 == rank) {
        printf("%d rounds of %d threads, %d wrong values: %s\n", rounds, NTHREADS, errors,
               (0 == errors) ? "PASSED" : "FAILED");
    }

    MPI_Finalize();
    return (0 == errors) ? 0 : 1;
}
