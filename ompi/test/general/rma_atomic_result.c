/*
 * Copyright (c) 2026      Jeffrey M. Squyres.  All rights reserved.
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 * SPDX-License-Identifier: BSD-3-Clause-Open-MPI
 */

/*
 * Test how osc/rdma stores the result of BTL atomics.
 *
 * A BTL can complete an atomic operation immediately, or later through a
 * callback.  In both cases, osc/rdma must store a result of the size of
 * the datatype: anything more overwrites the user's data after it.  Few
 * BTLs complete operations immediately, so use a fake one that can do both.
 */

#include "ompi_config.h"

#include <stdbool.h>
#include <stdint.h>
#include <string.h>

/* Compile the functions of osc/rdma into this test instead of linking to
 * them, because the component may be a DSO.  Rename its global symbols so
 * that they do not replace those in the Open MPI library. */
#define mca_osc_rdma_component       test_osc_rdma_component
#define ompi_osc_rdma_atomic_complete test_osc_rdma_atomic_complete
#define ompi_osc_rdma_frag_t_class   test_osc_rdma_frag_t_class
#define ompi_osc_rdma_pending_op_t_class test_osc_rdma_pending_op_t_class
#include "ompi/mca/osc/rdma/osc_rdma_btl_comm.c"
#include "ompi/mca/osc/rdma/osc_rdma_frag.c"

#include "support.h"

#include "mpi.h"

ompi_osc_rdma_component_t mca_osc_rdma_component;

/* The same as in osc_rdma_active_target.c, except for module->pending_ops:
 * that is only used by operations that do not wait for completion */
static void pending_op_construct(ompi_osc_rdma_pending_op_t *pending_op)
{
    pending_op->op_frag = NULL;
    pending_op->op_buffer = NULL;
    pending_op->op_result = NULL;
    pending_op->op_complete = false;
    pending_op->cbfunc = NULL;
    pending_op->module = NULL;
}

static void pending_op_destruct(ompi_osc_rdma_pending_op_t *pending_op)
{
    if (NULL != pending_op->op_frag) {
        ompi_osc_rdma_frag_complete(pending_op->op_frag);
    }
    pending_op_construct(pending_op);
}

OBJ_CLASS_INSTANCE(ompi_osc_rdma_pending_op_t, opal_list_item_t, pending_op_construct,
                   pending_op_destruct);

/* ------------------------------------------------------------------ */

#define GUARD   0x5a5a5a5a
#define GARBAGE 0x77777777
#define FETCHED 0x01234567

static bool complete_immediately;

/* Store a result in the buffer from osc/rdma.  If it is 4 bytes, the rest
 * of the buffer is not defined. */
static int fake_atomic(mca_btl_base_module_t *btl, struct mca_btl_base_endpoint_t *endpoint,
                       void *local_address, mca_btl_base_registration_handle_t *local_handle,
                       int flags, mca_btl_base_rdma_completion_fn_t cbfunc, void *cbcontext,
                       void *cbdata)
{
    const bool is_32bit = MCA_BTL_ATOMIC_FLAG_32BIT & flags;
    const uint32_t result[2] = {FETCHED, is_32bit ? GARBAGE : FETCHED};

    memcpy(local_address, result, sizeof(result));
    if (complete_immediately) {
        return 1;
    }
    cbfunc(btl, endpoint, local_address, local_handle, cbcontext, cbdata, OPAL_SUCCESS);
    return OPAL_SUCCESS;
}

static int fake_fop(mca_btl_base_module_t *btl, struct mca_btl_base_endpoint_t *endpoint,
                    void *local_address, uint64_t remote_address,
                    mca_btl_base_registration_handle_t *local_handle,
                    mca_btl_base_registration_handle_t *remote_handle, mca_btl_base_atomic_op_t op,
                    uint64_t operand, int flags, int order,
                    mca_btl_base_rdma_completion_fn_t cbfunc, void *cbcontext, void *cbdata)
{
    return fake_atomic(btl, endpoint, local_address, local_handle, flags, cbfunc, cbcontext,
                       cbdata);
}

static int fake_cswap(mca_btl_base_module_t *btl, struct mca_btl_base_endpoint_t *endpoint,
                      void *local_address, uint64_t remote_address,
                      mca_btl_base_registration_handle_t *local_handle,
                      mca_btl_base_registration_handle_t *remote_handle, uint64_t compare,
                      uint64_t value, int flags, int order,
                      mca_btl_base_rdma_completion_fn_t cbfunc, void *cbcontext, void *cbdata)
{
    return fake_atomic(btl, endpoint, local_address, local_handle, flags, cbfunc, cbcontext,
                       cbdata);
}

static mca_btl_base_module_t fake_btl = {
    .btl_atomic_fop = fake_fop,
    .btl_atomic_cswap = fake_cswap,
};

/* ------------------------------------------------------------------ */

static void test_result(ompi_osc_rdma_module_t *module, bool cswap, bool immediately, bool is_32bit)
{
    const int flags = is_32bit ? MCA_BTL_ATOMIC_FLAG_32BIT : 0;
    /* aligned like a 64 bit result, with a guard after it */
    union {
        int64_t result;
        uint32_t words[4];
    } user = {.words = {0, GUARD, GUARD, GUARD}};
    int rc;

    complete_immediately = immediately;
    if (cswap) {
        rc = ompi_osc_rdma_btl_cswap(module, 0, NULL, 0, NULL, 1, 2, flags, &user.result);
    } else {
        rc = ompi_osc_rdma_btl_fop(module, 0, NULL, 0, NULL, MCA_BTL_ATOMIC_ADD, 1, flags,
                                   &user.result, true, NULL, NULL, NULL);
    }

    char what[128];
    snprintf(what, sizeof(what), "%d byte %s that completes %s", is_32bit ? 4 : 8,
             cswap ? "compare-and-swap" : "fetch-and-op", immediately ? "immediately" : "later");
    char msg[256];
    snprintf(msg, sizeof(msg), "%s: succeeds", what);
    test_verify(msg, OMPI_SUCCESS == rc);
    snprintf(msg, sizeof(msg), "%s: stores the result", what);
    test_verify(msg, FETCHED == user.words[0] && (is_32bit || FETCHED == user.words[1]));
    snprintf(msg, sizeof(msg), "%s: does not change the data after the result", what);
    test_verify(msg, (!is_32bit || GUARD == user.words[1]) && GUARD == user.words[2]
                         && GUARD == user.words[3]);
    /* 1 is the reference of the module itself */
    snprintf(msg, sizeof(msg), "%s: releases the buffer", what);
    test_verify(msg, NULL != module->rdma_frag && 1 == module->rdma_frag->pending);
}

int main(int argc, char *argv[])
{
    test_init("results of one-sided atomics");

    int rc = MPI_Init(&argc, &argv);
    test_verify("MPI_Init succeeds", MPI_SUCCESS == rc);

    mca_osc_rdma_component.buffer_size = 4096;
    OBJ_CONSTRUCT(&mca_osc_rdma_component.frags, opal_free_list_t);
    rc = opal_free_list_init(&mca_osc_rdma_component.frags, sizeof(ompi_osc_rdma_frag_t), 8,
                             OBJ_CLASS(ompi_osc_rdma_frag_t), mca_osc_rdma_component.buffer_size,
                             8, 1, -1, 1, NULL, 0, NULL, NULL, NULL);
    test_verify("opal_free_list_init succeeds", OPAL_SUCCESS == rc);

    static ompi_osc_rdma_module_t module;
    OBJ_CONSTRUCT(&module.lock, opal_mutex_t);
    module.use_accelerated_btl = true;
    module.accelerated_btl = &fake_btl;

    for (int i = 0; i < 8; ++i) {
        test_result(&module, i & 1, i & 2, i & 4);
    }

    if (NULL != module.rdma_frag) {
        opal_free_list_return(&mca_osc_rdma_component.frags, &module.rdma_frag->super);
    }
    OBJ_DESTRUCT(&module.lock);
    OBJ_DESTRUCT(&mca_osc_rdma_component.frags);

    int r = test_finalize();
    MPI_Finalize();
    return r;
}
