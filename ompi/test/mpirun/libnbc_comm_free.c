/*
 * Copyright (c) 2027      Open MPI Contributors.  All rights reserved.
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 * SPDX-License-Identifier: BSD-3-Clause-Open-MPI
 */

/*
 * Regression test for freeing a communicator while nonblocking or
 * persistent collectives implemented by coll/libnbc are still active or
 * initialized on it.  MPI requires pending operations (and persistent
 * requests until MPI_Request_free) to keep the communicator alive.
 *
 * Covers:
 *  1. MPI_Iallreduce / MPI_Ibcast / MPI_Ibarrier followed by MPI_Comm_free
 *     before MPI_Wait across repeated iterations.
 *  2. Persistent MPI_Allreduce_init followed by MPI_Comm_free before multiple
 *     MPI_Start / MPI_Wait rounds and MPI_Request_free.
 *  3. Intercommunicator MPI_Iallreduce followed by MPI_Comm_free + churn
 *     before MPI_Wait.
 *  4. Intercommunicator MPI_Ireduce_scatter_block (with local_size >= 2 when
 *     size >= 3, exercising schedule rounds over c_local_comm) followed by
 *     MPI_Comm_free + churn before MPI_Wait.
 */

#include <mpi.h>
#include <stdio.h>
#include <stdlib.h>

static void fail(int rank, const char *msg)
{
    fprintf(stderr, "FAIL (rank %d): %s\n", rank, msg);
    MPI_Abort(MPI_COMM_WORLD, 1);
}

static void churn_comms(void)
{
    MPI_Comm junk[8];
    for (int i = 0; i < 8; i++) {
        MPI_Comm_dup(MPI_COMM_WORLD, &junk[i]);
    }
    for (int i = 0; i < 8; i++) {
        MPI_Comm_free(&junk[i]);
    }
}

int main(int argc, char **argv)
{
    int rank, size;

    MPI_Init(&argc, &argv);
    MPI_Comm_rank(MPI_COMM_WORLD, &rank);
    MPI_Comm_size(MPI_COMM_WORLD, &size);

    if (size < 2) {
        if (0 == rank) {
            fprintf(stderr, "Need at least 2 ranks\n");
        }
        MPI_Abort(MPI_COMM_WORLD, 1);
        return 1;
    }

    int expected_sum = size * (size - 1) / 2;

    /* 1. Nonblocking collectives with immediate MPI_Comm_free before MPI_Wait. */
    for (int iter = 0; iter < 32; iter++) {
        MPI_Comm dup;
        MPI_Request reqs[3];
        int sendval = rank + iter;
        int sum = -1;
        int bcast_val = (0 == rank) ? (1000 + iter) : -1;

        MPI_Comm_dup(MPI_COMM_WORLD, &dup);
        MPI_Iallreduce(&sendval, &sum, 1, MPI_INT, MPI_SUM, dup, &reqs[0]);
        MPI_Ibcast(&bcast_val, 1, MPI_INT, 0, dup, &reqs[1]);
        MPI_Ibarrier(dup, &reqs[2]);
        MPI_Comm_free(&dup);

        if (0 == iter) {
            churn_comms();
        }

        MPI_Waitall(3, reqs, MPI_STATUSES_IGNORE);

        if (sum != expected_sum + size * iter) {
            fail(rank, "MPI_Iallreduce returned wrong sum after MPI_Comm_free");
        }
        if (bcast_val != 1000 + iter) {
            fail(rank, "MPI_Ibcast returned wrong value after MPI_Comm_free");
        }
    }

    /* 2. Persistent collective: free comm before MPI_Start/MPI_Wait rounds. */
    {
        MPI_Comm dup;
        MPI_Request preq;
        int sendval = 0;
        int sum = -1;

        MPI_Comm_dup(MPI_COMM_WORLD, &dup);
        MPI_Allreduce_init(&sendval, &sum, 1, MPI_INT, MPI_SUM, dup, MPI_INFO_NULL, &preq);
        MPI_Comm_free(&dup);
        churn_comms();

        for (int round = 1; round <= 4; round++) {
            sendval = rank + round * 10;
            sum = -1;
            MPI_Start(&preq);
            MPI_Wait(&preq, MPI_STATUS_IGNORE);
            if (sum != expected_sum + size * round * 10) {
                fail(rank, "MPI_Allreduce_init returned wrong sum after MPI_Comm_free");
            }
        }
        MPI_Request_free(&preq);
    }

    /* 3. Intercommunicator MPI_Iallreduce with MPI_Comm_free + churn before MPI_Wait. */
    {
        MPI_Comm local, inter;
        MPI_Request req;
        int color = (0 == rank) ? 0 : 1;
        int sendval = (0 == color) ? 7 : 3;
        int sum = -1;

        MPI_Comm_split(MPI_COMM_WORLD, color, rank, &local);
        MPI_Intercomm_create(local, 0, MPI_COMM_WORLD, (0 == color) ? 1 : 0, 77, &inter);
        MPI_Iallreduce(&sendval, &sum, 1, MPI_INT, MPI_SUM, inter, &req);
        MPI_Comm_free(&inter);
        MPI_Comm_free(&local);
        churn_comms();
        MPI_Wait(&req, MPI_STATUS_IGNORE);

        int expected = (0 == color) ? (3 * (size - 1)) : 7;
        if (sum != expected) {
            fail(rank, "Intercomm MPI_Iallreduce returned wrong sum after MPI_Comm_free");
        }
    }

    /*
     * 4. Intercommunicator MPI_Ireduce_scatter_block (and persistent
     * MPI_Reduce_scatter_block_init) with MPI_Comm_free before MPI_Wait/MPI_Start.
     * For even size >= 4, both groups have local_size == size/2 >= 2, exercising
     * libnbc's intra-group schedule rounds over c_local_comm, which
     * ompi_comm_free() clears eagerly on the intercommunicator unless libnbc
     * retains c_local_comm separately.
     */
    if (size >= 4 && 0 == (size % 2)) {
        MPI_Comm local, inter;
        MPI_Request req;
        int half = size / 2;
        int color = (rank < half) ? 0 : 1;
        int remote_leader = (0 == color) ? half : 0;
        int lrank;

        MPI_Comm_split(MPI_COMM_WORLD, color, rank, &local);
        MPI_Intercomm_create(local, 0, MPI_COMM_WORLD, remote_leader, 78, &inter);
        MPI_Comm_rank(inter, &lrank);

        int *sbuf = malloc((size_t)half * sizeof(int));
        if (NULL == sbuf) {
            fail(rank, "malloc failed");
        }
        for (int i = 0; i < half; i++) {
            sbuf[i] = (0 == color) ? (10 * (i + 1)) : (3 * (i + 1));
        }

        int rval = -1;
        MPI_Ireduce_scatter_block(sbuf, &rval, 1, MPI_INT, MPI_SUM, inter, &req);
        MPI_Comm_free(&inter);
        MPI_Comm_free(&local);
        churn_comms();
        MPI_Wait(&req, MPI_STATUS_IGNORE);

        int expected = (0 == color) ? (half * 3 * (lrank + 1))
                                    : (half * 10 * (lrank + 1));
        if (rval != expected) {
            fail(rank, "Intercomm MPI_Ireduce_scatter_block returned wrong value after MPI_Comm_free");
        }

        /* Persistent intercomm Reduce_scatter_block_init + MPI_Comm_free before MPI_Start. */
        MPI_Comm_split(MPI_COMM_WORLD, color, rank, &local);
        MPI_Intercomm_create(local, 0, MPI_COMM_WORLD, remote_leader, 79, &inter);
        MPI_Request preq;
        rval = -1;
        MPI_Reduce_scatter_block_init(sbuf, &rval, 1, MPI_INT, MPI_SUM,
                                      inter, MPI_INFO_NULL, &preq);
        MPI_Comm_free(&inter);
        MPI_Comm_free(&local);
        churn_comms();
        for (int round = 0; round < 2; round++) {
            rval = -1;
            MPI_Start(&preq);
            MPI_Wait(&preq, MPI_STATUS_IGNORE);
            if (rval != expected) {
                fail(rank, "Intercomm MPI_Reduce_scatter_block_init returned wrong value after MPI_Comm_free");
            }
        }
        MPI_Request_free(&preq);
        free(sbuf);
    }

    MPI_Barrier(MPI_COMM_WORLD);
    if (0 == rank) {
        printf("PASS: libnbc_comm_free (%d ranks)\n", size);
    }
    MPI_Finalize();
    return 0;
}
