/*
 * Copyright (c) 2026      Dezhen Lu.  All rights reserved.
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 *
 * Read from memory that is attached to a dynamic window while its owner
 * attaches and detaches other memory.  The reader must find the region it
 * uses at any time.  Then check that the window is still usable after
 * MPI_Win_attach failed because too many regions are attached.
 */

#include <mpi.h>
#include <stdio.h>
#include <stdlib.h>

#define PAGE   65536
#define PAGES  17
#define ROUNDS 500
#define LIMIT  4096

int main(int argc, char *argv[])
{
    int rank, size;

    MPI_Init(&argc, &argv);
    MPI_Comm_rank(MPI_COMM_WORLD, &rank);
    MPI_Comm_size(MPI_COMM_WORLD, &size);
    if (2 != size) {
        fprintf(stderr, "ERROR: this test requires exactly 2 ranks\n");
        MPI_Abort(MPI_COMM_WORLD, 1);
    }

    char *area = NULL;
    MPI_Aint target = 0;
    MPI_Win win;
    int done = 0, wrong = 0;

    MPI_Win_create_dynamic(MPI_INFO_NULL, MPI_COMM_WORLD, &win);

    if (0 == rank) {
        /* the region that is read has the highest address, so each of the
         * others is inserted in front of it */
        if (0 != posix_memalign((void **) &area, PAGE, (size_t) PAGE * LIMIT)) {
            MPI_Abort(MPI_COMM_WORLD, 1);
        }
        int *value = (int *) (area + (size_t) PAGE * (PAGES - 1));
        *value = 42;
        MPI_Win_attach(win, value, sizeof(int));
        MPI_Get_address(value, &target);
    }
    MPI_Bcast(&target, 1, MPI_AINT, 0, MPI_COMM_WORLD);

    if (0 == rank) {
        for (int round = 0; round < ROUNDS; ++round) {
            for (int i = PAGES - 2; i >= 0; --i) {
                MPI_Win_attach(win, area + (size_t) PAGE * i, sizeof(int));
            }
            for (int i = 0; i < PAGES - 1; ++i) {
                MPI_Win_detach(win, area + (size_t) PAGE * i);
            }
        }
        MPI_Send(&done, 1, MPI_INT, 1, 0, MPI_COMM_WORLD);
    } else {
        MPI_Request req;
        MPI_Irecv(&done, 1, MPI_INT, 0, 0, MPI_COMM_WORLD, &req);
        MPI_Win_lock(MPI_LOCK_SHARED, 0, 0, win);
        for (int complete = 0; !complete; ) {
            int value = 0;
            MPI_Get(&value, 1, MPI_INT, 0, target, 1, MPI_INT, win);
            MPI_Win_flush(0, win);
            wrong += (42 != value);
            MPI_Test(&req, &complete, MPI_STATUS_IGNORE);
        }
        MPI_Win_unlock(0, win);
        if (wrong) {
            fprintf(stderr, "ERROR: %d reads returned a wrong value\n", wrong);
            MPI_Abort(MPI_COMM_WORLD, 1);
        }
    }

    if (0 == rank) {
        int n = 0;

        MPI_Win_set_errhandler(win, MPI_ERRORS_RETURN);
        while (n < LIMIT - PAGES
               && MPI_SUCCESS == MPI_Win_attach(win, area + (size_t) PAGE * (PAGES + n), sizeof(int))) {
            ++n;
        }
        if (0 == n || MPI_SUCCESS != MPI_Win_detach(win, area + (size_t) PAGE * PAGES)
            || MPI_SUCCESS != MPI_Win_attach(win, area + (size_t) PAGE * PAGES, sizeof(int))) {
            fprintf(stderr, "ERROR: cannot attach memory after an earlier attach failed\n");
            MPI_Abort(MPI_COMM_WORLD, 1);
        }
        for (int i = 0; i < n; ++i) {
            MPI_Win_detach(win, area + (size_t) PAGE * (PAGES + i));
        }
        MPI_Win_detach(win, area + (size_t) PAGE * (PAGES - 1));
    }
    MPI_Barrier(MPI_COMM_WORLD);
    MPI_Win_free(&win);
    free(area);

    if (0 == rank) {
        printf("concurrent attach to a dynamic window: PASSED\n");
    }
    MPI_Finalize();
    return 0;
}
