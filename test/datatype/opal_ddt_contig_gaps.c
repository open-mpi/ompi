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
 * Regression test for opal_pack_homogeneous_contig_with_gaps(), the pack
 * mover used for count > 1 of a datatype that is one contiguous block
 * followed by a gap (e.g. a subarray that keeps the full trailing
 * dimensions).
 *
 * The test copies data between two such datatypes through a bounce buffer
 * exactly like ompi_datatype_sndrcv(): the iovec and iov_count returned by
 * opal_convertor_pack() are handed straight to opal_convertor_unpack().  For
 * this to work, pack must report every iovec it filled in *out_size and set
 * iov_len to the number of bytes it packed.  Previously, a fragment that only
 * finished the last, partially packed datatype instance returned
 * *out_size == 0, so the unpack dropped the tail of the message (see
 * https://github.com/open-mpi/ompi/issues/14954).
 *
 * Every chunk size from 1 byte to the full message is exercised, for a block
 * small enough to use the typed inline mover and one large enough to use the
 * byte memcpy path.
 */

#include "opal_config.h"

#include "support.h"

#include "opal/constants.h"
#include "opal/datatype/opal_convertor.h"
#include "opal/datatype/opal_datatype.h"
#include "opal/datatype/opal_datatype_internal.h"
#include "opal/runtime/opal.h"
#include "opal/util/arch.h"

#include <stddef.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/uio.h>

#define COUNT 5

/* blocklen doubles, followed by a gap so that the extent is extent_blocks
 * times the size. */
static opal_datatype_t *make_contig_with_gap(int blocklen, int extent_blocks)
{
    opal_datatype_t *pdt = opal_datatype_create(4);
    ptrdiff_t elem = (ptrdiff_t) sizeof(double);

    if (NULL == pdt) {
        return NULL;
    }
    opal_datatype_add(pdt, &opal_datatype_float8, (size_t) blocklen, 0, elem);
    opal_datatype_resize(pdt, 0, (ptrdiff_t) blocklen * extent_blocks * elem);
    opal_datatype_commit(pdt);
    return pdt;
}

/* Returns the number of chunk sizes that produced a wrong result. */
static int copy_all_chunks(const opal_datatype_t *stype, const opal_datatype_t *rtype)
{
    size_t total = COUNT * stype->size;
    size_t sext = (size_t) (stype->ub - stype->lb), rext = (size_t) (rtype->ub - rtype->lb);
    unsigned char *sbuf = malloc(COUNT * sext);
    unsigned char *rbuf = malloc(COUNT * rext);
    unsigned char *bounce = malloc(total);
    int failed_chunks = 0;

    for (size_t i = 0; i < COUNT * sext; i++) {
        sbuf[i] = (unsigned char) (i % 251 + 1);
    }

    for (size_t chunk = 1; chunk <= total; chunk++) {
        opal_convertor_t *sconv = opal_convertor_create(opal_local_arch, 0);
        opal_convertor_t *rconv = opal_convertor_create(opal_local_arch, 0);
        size_t packed_total = 0;
        int completed = 0, contract_ok = 1, data_ok = 1;

        memset(rbuf, 0, COUNT * rext);
        opal_convertor_prepare_for_send(sconv, stype, COUNT, sbuf);
        opal_convertor_prepare_for_recv(rconv, rtype, COUNT, rbuf);

        while (!completed) {
            struct iovec iov = {.iov_base = bounce, .iov_len = chunk};
            uint32_t iov_count = 1;
            size_t max_data = chunk;

            completed |= opal_convertor_pack(sconv, &iov, &iov_count, &max_data);
            if ((1 != iov_count) || (iov.iov_len != max_data) || (0 == max_data)) {
                contract_ok = 0;
            }
            packed_total += max_data;
            completed |= opal_convertor_unpack(rconv, &iov, &iov_count, &max_data);
            if (packed_total > total) {
                contract_ok = 0;
                break;
            }
        }

        for (size_t c = 0; c < COUNT; c++) {
            if (0 != memcmp(rbuf + c * rext, sbuf + c * sext, stype->size)) {
                data_ok = 0;
            }
        }
        if (!contract_ok || !data_ok || (packed_total != total)) {
            if (0 == failed_chunks) {
                char msg[256];
                snprintf(msg, sizeof(msg),
                         "block %zu bytes, chunk %zu: pack contract %s, data %s, packed %zu of %zu",
                         stype->size, chunk, contract_ok ? "ok" : "violated",
                         data_ok ? "ok" : "corrupted", packed_total, total);
                test_comment(msg);
            }
            failed_chunks++;
        }

        OBJ_RELEASE(sconv);
        OBJ_RELEASE(rconv);
    }

    free(bounce);
    free(rbuf);
    free(sbuf);
    return failed_chunks;
}

static void test_contig_with_gaps(int blocklen, const char *label)
{
    opal_datatype_t *stype = make_contig_with_gap(blocklen, 2);
    opal_datatype_t *rtype = make_contig_with_gap(blocklen, 3);
    char msg[256];

    test_verify("create datatypes", (NULL != stype) && (NULL != rtype));
    if ((NULL == stype) || (NULL == rtype)) {
        return;
    }

    /* Make sure the send side really takes the contiguous-with-gaps pack path. */
    snprintf(msg, sizeof(msg), "%s: send type is contiguous with a gap", label);
    test_verify(msg, (stype->flags & OPAL_DATATYPE_FLAG_CONTIGUOUS)
                         && ((ptrdiff_t) stype->size != (stype->ub - stype->lb))
                         && (1 == stype->opt_desc.used));

    snprintf(msg, sizeof(msg), "%s: pack/unpack through bounce buffer for every chunk size",
             label);
    test_verify(msg, 0 == copy_all_chunks(stype, rtype));

    OBJ_RELEASE(stype);
    OBJ_RELEASE(rtype);
}

int main(int argc, char *argv[])
{
    int r;

    test_init("opal_ddt_contig_gaps");
    opal_init(&argc, &argv);

    /* 64-byte block: eligible for the typed inline mover. */
    test_contig_with_gaps(8, "typed mover");
    /* Block longer than the inline mover handles: byte memcpy path. */
    test_contig_with_gaps(100, "memcpy path");

    r = test_finalize();
    opal_finalize();
    return r;
}
