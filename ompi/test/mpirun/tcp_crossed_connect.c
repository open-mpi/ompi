/*
 * Copyright (c) 2026      Mansur Akhmadi.  All rights reserved.
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 *
 * Two ranks make first contact with each other at the same time, and the
 * TCP connection they end up with has to be as fast as any other.
 *
 * Rank 1 stays out of MPI while rank 0 connects to it, and then sends a
 * message of its own.  It therefore has a connect() pending when it finds
 * rank 0's connection waiting, drops its own in favor of that one, and
 * carries on.  Dropping it used to tell the progress engine that TCP had
 * one user fewer than it did, so the engine went back to polling the
 * sockets only once per event tick, 10 ms by default.  Nothing fails: the
 * data is right, and every later message waits for the next tick.
 *
 * So this test looks at the time.  A round trip takes some microseconds
 * when the sockets are polled and about one tick when they are not.  The
 * median of many round trips keeps a busy machine from failing the test.
 *
 * Run this with the TCP BTL forced and nothing to fall back to:
 *
 *   mpirun -n 2 --mca pml ob1 --mca btl self,tcp ./tcp_crossed_connect
 *
 * The connect() is only still pending if the network takes some time to
 * answer.  Over a plain loopback it is not, so there the test passes with
 * or without the bug.  Run it on two nodes, or slow the loopback down:
 *
 *   tc qdisc add dev lo root netem delay 200us
 */

#include <mpi.h>

#include <stdio.h>
#include <stdlib.h>
#include <unistd.h>

#define TAG_CROSSED  501
#define TAG_PINGPONG 502

/* Long enough for rank 0's connect() to reach rank 1's listener. */
#define BUSY_USEC 500000

#define LAPS 201

/* Half of the default event tick. */
#define MAX_MEDIAN_SEC 0.005

static int compare_doubles(const void *a, const void *b)
{
    double x = *(const double *) a, y = *(const double *) b;

    return (x > y) - (x < y);
}

int main(int argc, char *argv[])
{
    int rank, size, peer, incoming = -1;
    double laps[LAPS], median;
    MPI_Request reqs[2];

    MPI_Init(&argc, &argv);
    MPI_Comm_rank(MPI_COMM_WORLD, &rank);
    MPI_Comm_size(MPI_COMM_WORLD, &size);

    if (2 != size) {
        if (0 == rank) {
            fprintf(stderr, "ERROR: this test requires exactly 2 ranks\n");
        }
        MPI_Abort(MPI_COMM_WORLD, 1);
        return 1;
    }
    peer = 1 - rank;

    if (1 == rank) {
        usleep(BUSY_USEC);
    }
    MPI_Isend(&rank, 1, MPI_INT, peer, TAG_CROSSED, MPI_COMM_WORLD, &reqs[0]);
    MPI_Irecv(&incoming, 1, MPI_INT, peer, TAG_CROSSED, MPI_COMM_WORLD, &reqs[1]);
    MPI_Waitall(2, reqs, MPI_STATUSES_IGNORE);
    if (peer != incoming) {
        fprintf(stderr, "ERROR: rank %d: received %d instead of %d\n", rank, incoming, peer);
        MPI_Abort(MPI_COMM_WORLD, 1);
    }

    for (int lap = 0; lap < LAPS; ++lap) {
        double start = MPI_Wtime();

        if (0 == rank) {
            MPI_Send(&lap, 1, MPI_INT, peer, TAG_PINGPONG, MPI_COMM_WORLD);
        }
        MPI_Recv(&incoming, 1, MPI_INT, peer, TAG_PINGPONG, MPI_COMM_WORLD, MPI_STATUS_IGNORE);
        if (1 == rank) {
            MPI_Send(&lap, 1, MPI_INT, peer, TAG_PINGPONG, MPI_COMM_WORLD);
        }
        laps[lap] = MPI_Wtime() - start;
        if (lap != incoming) {
            fprintf(stderr, "ERROR: rank %d: received %d instead of %d\n", rank, incoming, lap);
            MPI_Abort(MPI_COMM_WORLD, 1);
        }
    }

    qsort(laps, LAPS, sizeof(laps[0]), compare_doubles);
    median = laps[LAPS / 2];
    if (0 == rank) {
        if (median > MAX_MEDIAN_SEC) {
            fprintf(stderr, "ERROR: median round trip is %.0f us: TCP is not being polled\n",
                    median * 1e6);
            MPI_Abort(MPI_COMM_WORLD, 1);
        }
        printf("tcp crossed connect: PASSED (median round trip %.0f us)\n", median * 1e6);
        fflush(stdout);
    }

    MPI_Finalize();
    return 0;
}
