/* -*- Mode: C; c-basic-offset:4 ; indent-tabs-mode:nil -*- */
/*
 * Copyright (c) 2026      Amazon.com, Inc. or its affiliates.  All Rights reserved.
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 *
 * MPI_Scatterv through coll/basic, which posts every send before
 * waiting.  It runs with several roots, with blocks small enough to be
 * sent eagerly and large enough to need a rendezvous, with displacements
 * in reverse rank order, with every third process receiving nothing
 * (including, for root 0, the root itself), and with MPI_IN_PLACE at the
 * root.  Every received block is checked, and with MPI_IN_PLACE the
 * root's own block must be left as it was.
 *
 * Run it with coll/basic selected, over shared memory and over tcp.
 */

#include <mpi.h>

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

static int rank, size, errors = 0;

static int value(int p, size_t i)
{
    return p * 1000003 + (int) i;
}

static void scatterv(int root, int base, int in_place)
{
    int *counts = malloc(size * sizeof(int)), *disps = malloc(size * sizeof(int));
    int *sbuf = NULL, *rbuf, total = 0;

    for (int p = 0; p < size; ++p) {
        counts[p] = (0 == p % 3) ? 0 : base + p;
        total += counts[p];
    }
    /* blocks laid out in reverse rank order, with a gap between them */
    for (int p = size - 1, off = 0; p >= 0; --p) {
        disps[p] = off;
        off += counts[p] + 3;
    }
    total += 3 * size;
    rbuf = malloc((counts[rank] + 1) * sizeof(int));
    for (int i = 0; i <= counts[rank]; ++i) {
        rbuf[i] = -1;
    }
    if (rank == root) {
        sbuf = malloc(total * sizeof(int));
        memset(sbuf, 0, total * sizeof(int));
        for (int p = 0; p < size; ++p) {
            for (int i = 0; i < counts[p]; ++i) {
                sbuf[disps[p] + i] = value(p, i);
            }
        }
    }
    MPI_Scatterv(sbuf, counts, disps, MPI_INT,
                 (rank == root && in_place) ? MPI_IN_PLACE : rbuf, counts[rank], MPI_INT, root,
                 MPI_COMM_WORLD);

    int *got = (rank == root && in_place) ? sbuf + disps[rank] : rbuf;
    for (int i = 0; i < counts[rank]; ++i) {
        if (got[i] != value(rank, i)) {
            if (errors < 10) {
                fprintf(stderr, "[%d] root %d, %d ints%s: element %d is %d, expected %d\n", rank,
                        root, base, in_place ? ", in place" : "", i, got[i], value(rank, i));
            }
            ++errors;
            break;
        }
    }
    if (rank == root && in_place && -1 != rbuf[0]) {
        fprintf(stderr, "[%d] root %d, %d ints, in place: the receive buffer was written\n", rank,
                root, base);
        ++errors;
    }
    free(sbuf);
    free(rbuf);
    free(counts);
    free(disps);
}

int main(int argc, char **argv)
{
    /* ints per block: eager, and well above any eager limit */
    static const int bases[] = {1, 1000, 300000};
    int total;

    MPI_Init(&argc, &argv);
    MPI_Comm_rank(MPI_COMM_WORLD, &rank);
    MPI_Comm_size(MPI_COMM_WORLD, &size);

    int roots[] = {0, 1 % size, size - 1};
    for (size_t r = 0; r < sizeof(roots) / sizeof(roots[0]); ++r) {
        for (size_t b = 0; b < sizeof(bases) / sizeof(bases[0]); ++b) {
            for (int in_place = 0; in_place < 2; ++in_place) {
                scatterv(roots[r], bases[b], in_place);
            }
        }
    }

    MPI_Allreduce(&errors, &total, 1, MPI_INT, MPI_SUM, MPI_COMM_WORLD);
    if (0 == rank) {
        printf("%s: %d error(s)\n", 0 == total ? "PASS" : "FAIL", total);
    }
    MPI_Finalize();
    return 0 == total ? 0 : 1;
}
