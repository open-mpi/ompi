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
 * Regression test for MPI_Scatterv on an intercommunicator (coll/inter)
 * when the root's send datatype differs from the receivers' receive
 * datatype(s).
 *
 * Covers:
 *  1. Root sends 50 pairs (2*MPI_INT) per receiver; all receivers receive
 *     100 MPI_INT (exact #15103 scenario), plus MPI_PROC_NULL when size >= 4.
 *  2. Non-uniform counts, non-contiguous strided root sdtype (MPI_Type_vector),
 *     and heterogeneous receiver datatypes: pair (lrank 0), resized hindexed
 *     with positive true lower bound (lrank 1), and zero-count receive (lrank 2,
 *     exercised on a 1-vs-3 intercomm when size >= 4).
 *  3. Reverse-direction scatterv into a single-rank receiving group
 *     (size_local == 1 fast path) and zero-size datatype (rcount > 0, size 0).
 *  4. All-zero counts across all receivers.
 */

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include <mpi.h>

static void fail(int rank, const char *msg)
{
    fprintf(stderr, "FAIL (rank %d): %s\n", rank, msg);
    MPI_Abort(MPI_COMM_WORLD, 1);
}

static void *xmalloc(int rank, size_t n)
{
    void *p = malloc(n);
    if (NULL == p) {
        fail(rank, "malloc failed");
    }
    return p;
}

static void *xcalloc(int rank, size_t cnt, size_t sz)
{
    void *p = calloc(cnt, sz);
    if (NULL == p) {
        fail(rank, "calloc failed");
    }
    return p;
}

static void run_scatterv_cases(int rank, MPI_Comm inter, int color, MPI_Datatype pair)
{
    int lrank, rsize;
    MPI_Comm_rank(inter, &lrank);
    MPI_Comm_remote_size(inter, &rsize);

    /* Case 1: Root sends 50 pairs per receiver; receivers receive 100 MPI_INT. */
    {
        if (0 == color && 0 == lrank) {
            int *in = xmalloc(rank, (size_t)rsize * 100 * sizeof(int));
            int *counts = xmalloc(rank, (size_t)rsize * sizeof(int));
            int *displs = xmalloc(rank, (size_t)rsize * sizeof(int));
            for (int i = 0; i < rsize * 100; i++) {
                in[i] = i + 1;
            }
            for (int r = 0; r < rsize; r++) {
                counts[r] = 50;
                displs[r] = 50 * r;
            }
            int rc = MPI_Scatterv(in, counts, displs, pair, NULL, 0, MPI_INT, MPI_ROOT, inter);
            if (MPI_SUCCESS != rc) {
                fail(rank, "Case 1 root MPI_Scatterv failed");
            }
            free(in);
            free(counts);
            free(displs);
        } else if (0 == color) {
            int rc = MPI_Scatterv(NULL, NULL, NULL, MPI_DATATYPE_NULL,
                                  NULL, 0, MPI_DATATYPE_NULL, MPI_PROC_NULL, inter);
            if (MPI_SUCCESS != rc) {
                fail(rank, "Case 1 MPI_PROC_NULL MPI_Scatterv failed");
            }
        } else {
            int out[100];
            memset(out, 0, sizeof(out));
            int rc = MPI_Scatterv(NULL, NULL, NULL, MPI_DATATYPE_NULL,
                                  out, 100, MPI_INT, 0, inter);
            if (MPI_SUCCESS != rc) {
                fail(rank, "Case 1 receiver MPI_Scatterv failed");
            }
            for (int i = 0; i < 100; i++) {
                int expected = lrank * 100 + i + 1;
                if (out[i] != expected) {
                    fail(rank, "Case 1 received data mismatch");
                }
            }
        }
    }

    /*
     * Case 2: Non-uniform counts, non-contiguous root sdtype, and heterogeneous
     * receiver datatypes:
     *  - lrank 0 receives 6 ints as 3 pairs
     *  - lrank 1 receives 12 ints via resized hindexed with positive true lb (+3 ints)
     *  - lrank >= 2 receives 0 items (exercised on 1-vs-(size-1) intercomm for size >= 4)
     */
    {
        MPI_Datatype send_vec, recv_vec_base, recv_vec_lb;
        /* 2 blocks of 1 int with stride 2 ints (extent is 3*sizeof(int)). */
        MPI_Type_vector(2, 1, 2, MPI_INT, &send_vec);
        MPI_Type_commit(&send_vec);

        /* Receive 12 ints into slots [3, 5, 7, ..., 25] (positive true lb = 3*sizeof(int)). */
        int blens[12];
        MPI_Aint disp_bytes[12];
        for (int i = 0; i < 12; i++) {
            blens[i] = 1;
            disp_bytes[i] = (MPI_Aint)(3 + 2 * i) * (MPI_Aint)sizeof(int);
        }
        MPI_Type_create_hindexed(12, blens, disp_bytes, MPI_INT, &recv_vec_base);
        MPI_Type_create_resized(recv_vec_base, 0, 30 * (MPI_Aint)sizeof(int), &recv_vec_lb);
        MPI_Type_commit(&recv_vec_lb);
        MPI_Type_free(&recv_vec_base);

        if (0 == color && 0 == lrank) {
            int in[64];
            for (int i = 0; i < 64; i++) {
                in[i] = -999;
            }
            MPI_Aint lb, ext;
            MPI_Type_get_extent(send_vec, &lb, &ext);
            int ext_ints = (int)(ext / (MPI_Aint)sizeof(int));
            /* lrank 0 gets 3 send_vec at disp 1 (6 ints: 100..105). */
            for (int k = 0; k < 3; k++) {
                int base = (1 + k) * ext_ints;
                in[base] = 100 + 2 * k;
                in[base + 2] = 100 + 2 * k + 1;
            }
            /* lrank 1 gets 6 send_vec at disp 6 (12 ints: 200..211). */
            for (int k = 0; k < 6; k++) {
                int base = (6 + k) * ext_ints;
                in[base] = 200 + 2 * k;
                in[base + 2] = 200 + 2 * k + 1;
            }
            int *counts = xcalloc(rank, (size_t)rsize, sizeof(int));
            int *displs = xcalloc(rank, (size_t)rsize, sizeof(int));
            counts[0] = 3;
            displs[0] = 1;
            counts[1] = 6;
            displs[1] = 6;
            int rc = MPI_Scatterv(in, counts, displs, send_vec, NULL, 0, MPI_INT, MPI_ROOT, inter);
            if (MPI_SUCCESS != rc) {
                fail(rank, "Case 2 root MPI_Scatterv failed");
            }
            free(counts);
            free(displs);
        } else if (0 == color) {
            int rc = MPI_Scatterv(NULL, NULL, NULL, MPI_DATATYPE_NULL,
                                  NULL, 0, MPI_DATATYPE_NULL, MPI_PROC_NULL, inter);
            if (MPI_SUCCESS != rc) {
                fail(rank, "Case 2 MPI_PROC_NULL failed");
            }
        } else if (0 == lrank) {
            int out[6] = {0};
            int rc = MPI_Scatterv(NULL, NULL, NULL, MPI_DATATYPE_NULL,
                                  out, 3, pair, 0, inter);
            if (MPI_SUCCESS != rc) {
                fail(rank, "Case 2 receiver 0 failed");
            }
            for (int i = 0; i < 6; i++) {
                if (out[i] != 100 + i) {
                    fail(rank, "Case 2 receiver 0 data mismatch");
                }
            }
        } else if (1 == lrank) {
            int out[30];
            for (int i = 0; i < 30; i++) {
                out[i] = -1;
            }
            int rc = MPI_Scatterv(NULL, NULL, NULL, MPI_DATATYPE_NULL,
                                  out, 1, recv_vec_lb, 0, inter);
            if (MPI_SUCCESS != rc) {
                fail(rank, "Case 2 receiver 1 failed");
            }
            for (int i = 0; i < 30; i++) {
                if (i >= 3 && i <= 25 && (i - 3) % 2 == 0) {
                    int expected = 200 + (i - 3) / 2;
                    if (out[i] != expected) {
                        fail(rank, "Case 2 receiver 1 data mismatch");
                    }
                } else if (out[i] != -1) {
                    fail(rank, "Case 2 receiver 1 overwrote guard slot");
                }
            }
        } else {
            int rc = MPI_Scatterv(NULL, NULL, NULL, MPI_DATATYPE_NULL,
                                  NULL, 0, MPI_BYTE, 0, inter);
            if (MPI_SUCCESS != rc) {
                fail(rank, "Case 2 zero-count receiver failed");
            }
        }

        MPI_Type_free(&send_vec);
        MPI_Type_free(&recv_vec_lb);
    }

    /* Case 3: All-zero counts and zero-size datatype (rcount > 0, type size == 0). */
    {
        MPI_Datatype empty_type;
        MPI_Type_contiguous(0, MPI_INT, &empty_type);
        MPI_Type_commit(&empty_type);

        if (0 == color && 0 == lrank) {
            int *counts = xcalloc(rank, (size_t)rsize, sizeof(int));
            int *displs = xcalloc(rank, (size_t)rsize, sizeof(int));
            int dummy = 0;
            int rc = MPI_Scatterv(&dummy, counts, displs, pair, NULL, 0, MPI_INT, MPI_ROOT, inter);
            if (MPI_SUCCESS != rc) {
                fail(rank, "Case 3a root all-zero MPI_Scatterv failed");
            }
            for (int r = 0; r < rsize; r++) {
                counts[r] = 4;
            }
            rc = MPI_Scatterv(&dummy, counts, displs, empty_type, NULL, 0, MPI_INT, MPI_ROOT, inter);
            if (MPI_SUCCESS != rc) {
                fail(rank, "Case 3b root zero-size datatype MPI_Scatterv failed");
            }
            free(counts);
            free(displs);
        } else if (0 == color) {
            int rc = MPI_Scatterv(NULL, NULL, NULL, MPI_DATATYPE_NULL,
                                  NULL, 0, MPI_DATATYPE_NULL, MPI_PROC_NULL, inter);
            if (MPI_SUCCESS != rc) {
                fail(rank, "Case 3a MPI_PROC_NULL failed");
            }
            rc = MPI_Scatterv(NULL, NULL, NULL, MPI_DATATYPE_NULL,
                              NULL, 0, MPI_DATATYPE_NULL, MPI_PROC_NULL, inter);
            if (MPI_SUCCESS != rc) {
                fail(rank, "Case 3b MPI_PROC_NULL failed");
            }
        } else {
            int rc = MPI_Scatterv(NULL, NULL, NULL, MPI_DATATYPE_NULL,
                                  NULL, 0, MPI_INT, 0, inter);
            if (MPI_SUCCESS != rc) {
                fail(rank, "Case 3a receiver all-zero failed");
            }
            int dummy = 0;
            rc = MPI_Scatterv(NULL, NULL, NULL, MPI_DATATYPE_NULL,
                              &dummy, 5, empty_type, 0, inter);
            if (MPI_SUCCESS != rc) {
                fail(rank, "Case 3b receiver zero-size datatype failed");
            }
        }

        MPI_Type_free(&empty_type);
    }
}

int main(int argc, char **argv)
{
    int rank, size;

    MPI_Init(&argc, &argv);
    MPI_Comm_rank(MPI_COMM_WORLD, &rank);
    MPI_Comm_size(MPI_COMM_WORLD, &size);

    if (size < 3) {
        if (0 == rank) {
            fprintf(stderr, "Need at least 3 ranks\n");
        }
        MPI_Abort(MPI_COMM_WORLD, 1);
    }

    MPI_Datatype pair;
    MPI_Type_contiguous(2, MPI_INT, &pair);
    MPI_Type_commit(&pair);

    /*
     * Intercomm A: Group 0 = {rank 0}, Group 1 = {ranks 1..size-1}.
     * On 3 ranks: 1 vs 2; on 4 ranks: 1 vs 3 (exercises lrank 2 zero-count receiver
     * in Case 2).  Also runs a reverse-direction scatterv into Group 0 to exercise
     * the size_local == 1 receiver path.
     */
    {
        MPI_Comm local, inter;
        int color = (0 == rank) ? 0 : 1;
        int remote_leader = (0 == color) ? 1 : 0;

        MPI_Comm_split(MPI_COMM_WORLD, color, rank, &local);
        MPI_Intercomm_create(local, 0, MPI_COMM_WORLD, remote_leader, 42, &inter);

        run_scatterv_cases(rank, inter, color, pair);

        /* Reverse direction: Group 1 lrank 0 scatters 10 pairs to Group 0 (size_local == 1). */
        int lrank;
        MPI_Comm_rank(inter, &lrank);
        if (1 == color && 0 == lrank) {
            int in[20];
            for (int i = 0; i < 20; i++) {
                in[i] = 500 + i;
            }
            int counts[1] = {10};
            int displs[1] = {0};
            int rc = MPI_Scatterv(in, counts, displs, pair, NULL, 0, MPI_INT, MPI_ROOT, inter);
            if (MPI_SUCCESS != rc) {
                fail(rank, "Reverse single-receiver root failed");
            }
        } else if (1 == color) {
            int rc = MPI_Scatterv(NULL, NULL, NULL, MPI_DATATYPE_NULL,
                                  NULL, 0, MPI_DATATYPE_NULL, MPI_PROC_NULL, inter);
            if (MPI_SUCCESS != rc) {
                fail(rank, "Reverse MPI_PROC_NULL failed");
            }
        } else {
            int out[20];
            memset(out, 0, sizeof(out));
            int rc = MPI_Scatterv(NULL, NULL, NULL, MPI_DATATYPE_NULL,
                                  out, 20, MPI_INT, 0, inter);
            if (MPI_SUCCESS != rc) {
                fail(rank, "Reverse single-receiver recv failed");
            }
            for (int i = 0; i < 20; i++) {
                if (out[i] != 500 + i) {
                    fail(rank, "Reverse single-receiver data mismatch");
                }
            }
        }

        MPI_Comm_free(&inter);
        MPI_Comm_free(&local);
    }

    /*
     * Intercomm B (size >= 4): Group 0 = {rank 0, rank size-1}, Group 1 = {ranks 1..size-2}.
     * Exercises MPI_PROC_NULL on the root side while Group 1 has at least 2 receivers.
     */
    if (size >= 4) {
        MPI_Comm local, inter;
        int color = (0 == rank || rank == size - 1) ? 0 : 1;
        int remote_leader = (0 == color) ? 1 : 0;

        MPI_Comm_split(MPI_COMM_WORLD, color, rank, &local);
        MPI_Intercomm_create(local, 0, MPI_COMM_WORLD, remote_leader, 43, &inter);

        run_scatterv_cases(rank, inter, color, pair);

        MPI_Comm_free(&inter);
        MPI_Comm_free(&local);
    }

    MPI_Type_free(&pair);
    MPI_Barrier(MPI_COMM_WORLD);
    if (0 == rank) {
        printf("PASS: inter_scatterv_datatypes (%d ranks)\n", size);
    }
    MPI_Finalize();
    return 0;
}
