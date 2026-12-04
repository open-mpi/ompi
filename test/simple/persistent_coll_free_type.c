/* SPDX-License-Identifier: BSD-3-Clause-Open-MPI */
/*
 * Copyright (c) 2026      Jeffrey M. Squyres.  All rights reserved.
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 */

/*
 * Free the derived datatypes of persistent collectives right after their
 * initialization -- which MPI allows -- and then start them several
 * times.  The datatypes must stay alive until the requests are freed:
 * otherwise the operations use freed datatypes and produce wrong data or
 * crash.  Covers both the single-datatype (MPI_Allgather_init) and the
 * per-peer datatype array (MPI_Alltoallw_init) paths.
 *
 * Run with any number of processes, e.g. mpirun -np 2.
 */

#include <stdio.h>
#include <stdlib.h>

#include "mpi.h"

#define N 4
#define STARTS 3

static int rank, size, nfail = 0;

/* Allocate and free other datatypes so that freed memory gets reused. */
static void churn(void)
{
    MPI_Datatype junk[64];
    for (int i = 0; i < 64; ++i) {
        MPI_Type_vector(i + 1, 1, 3, MPI_DOUBLE, &junk[i]);
        MPI_Type_commit(&junk[i]);
    }
    for (int i = 0; i < 64; ++i) {
        MPI_Type_free(&junk[i]);
    }
}

static void report(const char *name, int nf)
{
    if (0 == rank) {
        printf("%s: %s\n", (0 == nf) ? "PASS" : "FAIL", name);
    }
    nfail += nf;
}

/* Every other element of sendbuf (a strided vector) to all peers. */
static void test_allgather(void)
{
    int sendbuf[2 * N], *recvbuf = malloc(N * size * sizeof(int));
    MPI_Datatype vec;
    MPI_Request req;
    int nf = 0;

    for (int i = 0; i < 2 * N; ++i) {
        sendbuf[i] = 100 * rank + i;
    }
    MPI_Type_vector(N, 1, 2, MPI_INT, &vec);
    MPI_Type_commit(&vec);
    MPI_Allgather_init(sendbuf, 1, vec, recvbuf, N, MPI_INT, MPI_COMM_WORLD,
                       MPI_INFO_NULL, &req);
    MPI_Type_free(&vec);
    churn();

    for (int s = 0; s < STARTS; ++s) {
        for (int i = 0; i < N * size; ++i) {
            recvbuf[i] = -1;
        }
        MPI_Start(&req);
        MPI_Wait(&req, MPI_STATUS_IGNORE);
        for (int p = 0; p < size; ++p) {
            for (int i = 0; i < N; ++i) {
                if (recvbuf[p * N + i] != 100 * p + 2 * i) {
                    ++nf;
                }
            }
        }
        churn();
    }
    MPI_Request_free(&req);
    free(recvbuf);
    report("persistent allgather, datatype freed after init", nf);
}

/* The same strided vector to each peer, with per-peer datatype arrays. */
static void test_alltoallw(void)
{
    int sendbuf[2 * N], *recvbuf = malloc(N * size * sizeof(int));
    int *scounts = malloc(size * sizeof(int)), *rcounts = malloc(size * sizeof(int));
    int *sdispls = malloc(size * sizeof(int)), *rdispls = malloc(size * sizeof(int));
    MPI_Datatype *stypes = malloc(size * sizeof(MPI_Datatype));
    MPI_Datatype *rtypes = malloc(size * sizeof(MPI_Datatype));
    MPI_Datatype vec;
    MPI_Request req;
    int nf = 0;

    for (int i = 0; i < 2 * N; ++i) {
        sendbuf[i] = 100 * rank + i;
    }
    MPI_Type_vector(N, 1, 2, MPI_INT, &vec);
    MPI_Type_commit(&vec);
    for (int p = 0; p < size; ++p) {
        scounts[p] = 1;
        sdispls[p] = 0;
        stypes[p] = vec;
        rcounts[p] = N;
        rdispls[p] = p * N * (int) sizeof(int);
        rtypes[p] = MPI_INT;
    }
    MPI_Alltoallw_init(sendbuf, scounts, sdispls, stypes,
                       recvbuf, rcounts, rdispls, rtypes,
                       MPI_COMM_WORLD, MPI_INFO_NULL, &req);
    MPI_Type_free(&vec);
    churn();

    for (int s = 0; s < STARTS; ++s) {
        for (int i = 0; i < N * size; ++i) {
            recvbuf[i] = -1;
        }
        MPI_Start(&req);
        MPI_Wait(&req, MPI_STATUS_IGNORE);
        for (int p = 0; p < size; ++p) {
            for (int i = 0; i < N; ++i) {
                if (recvbuf[p * N + i] != 100 * p + 2 * i) {
                    ++nf;
                }
            }
        }
        churn();
    }
    /* The datatype arrays must stay unchanged until the request is freed. */
    MPI_Request_free(&req);
    free(recvbuf);
    free(scounts);
    free(rcounts);
    free(sdispls);
    free(rdispls);
    free(stypes);
    free(rtypes);
    report("persistent alltoallw, datatype freed after init", nf);
}

int main(int argc, char *argv[])
{
    MPI_Init(&argc, &argv);
    MPI_Comm_rank(MPI_COMM_WORLD, &rank);
    MPI_Comm_size(MPI_COMM_WORLD, &size);

    test_allgather();
    test_alltoallw();

    MPI_Finalize();
    return (0 == nfail) ? 0 : 1;
}
