/*
 * Copyright (c) 2026      Triad National Security, LLC. All rights
 *                         reserved.
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 * SPDX-License-Identifier: BSD-3-Clause-Open-MPI
 */

/*
 * Collectives on MPI_COMM_SELF (served by coll/self for the blocking
 * operations).  Currently checks that MPI_Alltoallw honors its send and
 * receive displacements, which -- unlike those of MPI_Alltoallv -- are byte
 * offsets rather than multiples of the datatype extent.  The blocking,
 * nonblocking, and persistent variants are all exercised.  This test uses
 * singleton MPI_Init and does not require an MPI launcher.
 */

#include "ompi_config.h"

#include "support.h"

#include "mpi.h"

#include <stdio.h>
#include <string.h>

#define NELEM 32
#define SDISP_INTS 3
#define RDISP_INTS 5
#define COUNT_INTS 8

enum { BLOCKING, NONBLOCKING, PERSISTENT };

static const char *variant_name[] = {"MPI_Alltoallw", "MPI_Ialltoallw", "MPI_Alltoallw_init"};

/*
 * Send COUNT_INTS ints starting SDISP_INTS ints into the send buffer and
 * receive them starting RDISP_INTS ints into the receive buffer.  The receive
 * side uses either MPI_INT or a 2-int contiguous type, so the send and
 * receive types (and extents) may differ.
 */
static void check_alltoallw(int variant, MPI_Datatype rtype, int rcount, const char *rlabel)
{
    int sbuf[NELEM], rbuf[NELEM];
    int scounts[1] = {COUNT_INTS}, rcounts[1] = {rcount};
    int sdispls[1] = {SDISP_INTS * (int) sizeof(int)};
    int rdispls[1] = {RDISP_INTS * (int) sizeof(int)};
    MPI_Datatype stypes[1] = {MPI_INT}, rtypes[1] = {rtype};
    MPI_Request req = MPI_REQUEST_NULL;
    char msg[256];
    int rc, ok = 1;

    for (int i = 0; i < NELEM; i++) {
        sbuf[i] = i + 1;
        rbuf[i] = -1;
    }

    switch (variant) {
    case BLOCKING:
        rc = MPI_Alltoallw(sbuf, scounts, sdispls, stypes, rbuf, rcounts, rdispls, rtypes,
                           MPI_COMM_SELF);
        break;
    case NONBLOCKING:
        rc = MPI_Ialltoallw(sbuf, scounts, sdispls, stypes, rbuf, rcounts, rdispls, rtypes,
                            MPI_COMM_SELF, &req);
        if (MPI_SUCCESS == rc) {
            rc = MPI_Wait(&req, MPI_STATUS_IGNORE);
        }
        break;
    default:
        rc = MPI_Alltoallw_init(sbuf, scounts, sdispls, stypes, rbuf, rcounts, rdispls, rtypes,
                                MPI_COMM_SELF, MPI_INFO_NULL, &req);
        if (MPI_SUCCESS == rc) {
            rc = MPI_Start(&req);
        }
        if (MPI_SUCCESS == rc) {
            rc = MPI_Wait(&req, MPI_STATUS_IGNORE);
        }
        if (MPI_REQUEST_NULL != req) {
            MPI_Request_free(&req);
        }
        break;
    }

    snprintf(msg, sizeof(msg), "%s (recv %s) succeeds", variant_name[variant], rlabel);
    test_verify(msg, MPI_SUCCESS == rc);

    for (int i = 0; i < NELEM; i++) {
        int expected = -1;

        if ((RDISP_INTS <= i) && (i < RDISP_INTS + COUNT_INTS)) {
            expected = sbuf[SDISP_INTS + i - RDISP_INTS];
        }
        if (expected != rbuf[i]) {
            ok = 0;
        }
    }
    snprintf(msg, sizeof(msg), "%s (recv %s) honors byte displacements", variant_name[variant],
             rlabel);
    test_verify(msg, ok);
}

int main(int argc, char *argv[])
{
    MPI_Datatype int2;

    test_init("coll self");

    int rc = MPI_Init(&argc, &argv);
    test_verify("MPI_Init succeeds", MPI_SUCCESS == rc);
    if (MPI_SUCCESS != rc) {
        return test_finalize();
    }

    MPI_Type_contiguous(2, MPI_INT, &int2);
    MPI_Type_commit(&int2);

    for (int variant = BLOCKING; variant <= PERSISTENT; variant++) {
        check_alltoallw(variant, MPI_INT, COUNT_INTS, "MPI_INT");
        check_alltoallw(variant, int2, COUNT_INTS / 2, "2 x MPI_INT");
    }

    MPI_Type_free(&int2);
    MPI_Finalize();
    return test_finalize();
}
