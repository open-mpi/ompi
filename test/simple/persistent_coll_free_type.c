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
 * per-peer datatype array (MPI_Alltoallw_init) paths, and a persistent
 * neighbor all-to-all-w where each process has peers on only one side
 * (its datatype arrays for the other side must be left alone).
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

/*
 * Rank 0 sends a strided vector to rank 1 over a distributed graph, so
 * rank 0 has no in-neighbors and rank 1 has no out-neighbors.  All the
 * arrays are malloc'ed and freed here after MPI_Request_free, so a
 * library that freed the zero-length side's array would double free.
 */
static void test_neighbor_alltoallw_one_sided(void)
{
    int indeg = (1 == rank) ? 1 : 0, outdeg = (0 == rank) ? 1 : 0;
    int sources[1] = {0}, dests[1] = {1}, weights[1] = {1};
    int sendbuf[2 * N], recvbuf[N];
    int *scounts = malloc(sizeof(int)), *rcounts = malloc(sizeof(int));
    MPI_Aint *sdispls = malloc(sizeof(MPI_Aint)), *rdispls = malloc(sizeof(MPI_Aint));
    MPI_Datatype *stypes = malloc(sizeof(MPI_Datatype));
    MPI_Datatype *rtypes = malloc(sizeof(MPI_Datatype));
    MPI_Datatype vec, contig;
    MPI_Comm graph;
    MPI_Request req;
    int nf = 0;

    if (size < 2) {
        if (0 == rank) {
            printf("SKIP: persistent neighbor_alltoallw, one-sided (needs 2 processes)\n");
        }
        return;
    }
    MPI_Dist_graph_create_adjacent(MPI_COMM_WORLD, indeg, sources, weights,
                                   outdeg, dests, weights, MPI_INFO_NULL,
                                   0, &graph);
    for (int i = 0; i < 2 * N; ++i) {
        sendbuf[i] = 100 * rank + i;
    }
    MPI_Type_vector(N, 1, 2, MPI_INT, &vec);
    MPI_Type_commit(&vec);
    MPI_Type_contiguous(N, MPI_INT, &contig);
    MPI_Type_commit(&contig);
    scounts[0] = 1;
    sdispls[0] = 0;
    stypes[0] = vec;
    rcounts[0] = 1;
    rdispls[0] = 0;
    rtypes[0] = contig;
    MPI_Neighbor_alltoallw_init(sendbuf, scounts, sdispls, stypes,
                                recvbuf, rcounts, rdispls, rtypes,
                                graph, MPI_INFO_NULL, &req);
    MPI_Type_free(&vec);
    MPI_Type_free(&contig);
    churn();

    for (int s = 0; s < STARTS; ++s) {
        for (int i = 0; i < N; ++i) {
            recvbuf[i] = -1;
        }
        MPI_Start(&req);
        MPI_Wait(&req, MPI_STATUS_IGNORE);
        if (1 == rank) {
            for (int i = 0; i < N; ++i) {
                if (recvbuf[i] != 2 * i) {
                    ++nf;
                }
            }
        }
        churn();
    }
    MPI_Request_free(&req);
    free(scounts);
    free(rcounts);
    free(sdispls);
    free(rdispls);
    free(stypes);
    free(rtypes);
    MPI_Comm_free(&graph);
    MPI_Allreduce(MPI_IN_PLACE, &nf, 1, MPI_INT, MPI_SUM, MPI_COMM_WORLD);
    report("persistent neighbor_alltoallw, one-sided", nf);
}

int main(int argc, char *argv[])
{
    MPI_Init(&argc, &argv);
    MPI_Comm_rank(MPI_COMM_WORLD, &rank);
    MPI_Comm_size(MPI_COMM_WORLD, &size);

    test_allgather();
    test_alltoallw();
    test_neighbor_alltoallw_one_sided();

    MPI_Finalize();
    return (0 == nfail) ? 0 : 1;
}
