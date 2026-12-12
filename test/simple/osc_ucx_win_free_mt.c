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
 * Put into every window of a set and then free them all, in a program
 * initialized with MPI_THREAD_MULTIPLE.
 *
 * In that mode osc/ucx gives every window its own worker and endpoints and
 * closes them in MPI_Win_free.  Closing an endpoint can need progress on the
 * receive worker of the target.  MPI_Win_free used to wait for the close
 * without progressing it, and hung once there were enough windows.
 *
 * usage: osc_ucx_win_free_mt [number of windows]
 *
 * Only osc/ucx has the problem, so select it with --mca osc ucx; the test
 * passes with the other components.  Run it with one process and with two.
 */

#include <stdio.h>
#include <stdlib.h>

#include "mpi.h"

int main(int argc, char *argv[])
{
    int provided, rank, size, nwin, i, errors = 0;
    MPI_Win *win;
    int **base;

    MPI_Init_thread(&argc, &argv, MPI_THREAD_MULTIPLE, &provided);
    if (provided < MPI_THREAD_MULTIPLE) {
        fprintf(stderr, "MPI_THREAD_MULTIPLE is not available\n");
        MPI_Abort(MPI_COMM_WORLD, 77);
    }
    MPI_Comm_rank(MPI_COMM_WORLD, &rank);
    MPI_Comm_size(MPI_COMM_WORLD, &size);

    nwin = (argc > 1) ? atoi(argv[1]) : 200;
    win = malloc(nwin * sizeof(*win));
    base = malloc(nwin * sizeof(*base));
    if (nwin <= 0 || NULL == win || NULL == base) {
        MPI_Abort(MPI_COMM_WORLD, 1);
    }

    for (i = 0; i < nwin; i++) {
        int value = i + rank;
        int target = (rank + 1) % size;

        MPI_Win_allocate(sizeof(int), sizeof(int), MPI_INFO_NULL, MPI_COMM_WORLD, &base[i],
                         &win[i]);
        MPI_Win_lock_all(0, win[i]);
        MPI_Put(&value, 1, MPI_INT, target, 0, 1, MPI_INT, win[i]);
        MPI_Win_flush(target, win[i]);
    }
    MPI_Barrier(MPI_COMM_WORLD);

    for (i = 0; i < nwin; i++) {
        MPI_Win_sync(win[i]);
        if (*base[i] != i + (rank + size - 1) % size) {
            errors++;
        }
        MPI_Win_unlock_all(win[i]);
    }

    for (i = 0; i < nwin; i++) {
        MPI_Win_free(&win[i]);
    }
    free(win);
    free(base);

    MPI_Allreduce(MPI_IN_PLACE, &errors, 1, MPI_INT, MPI_SUM, MPI_COMM_WORLD);
    if (0 == rank) {
        printf("%d windows freed, %d wrong values: %s\n", nwin, errors,
               (0 == errors) ? "PASSED" : "FAILED");
    }

    MPI_Finalize();
    return (0 == errors) ? 0 : 1;
}
