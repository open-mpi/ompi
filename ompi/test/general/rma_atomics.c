/* -*- Mode: C; c-basic-offset:4 ; indent-tabs-mode:nil -*- */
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
 * Unit test for how one-sided components hand predefined operations to a
 * network.
 *
 * The one-sided components do not use the network if a process targets
 * itself, so MPI calls in a single process can not test this.  Instead:
 *
 * - osc/rdma: ask it which BTL atomic operation it uses for an MPI
 *   operation and datatype.  Execute that with the active message atomics
 *   from btl/base (which e.g. btl/sm and btl/tcp use), on top of a minimal
 *   BTL that delivers every message to this process.  Compare the result
 *   to what the same operation gives in C.
 *
 * - btl/ofi: check the choice of the libfabric datatype.  This does not need
 *   libfabric.
 *
 * - osc/ubcl: check the translation of MPI_MAX and MPI_MIN.  This does not
 *   need the UBCL library.
 *
 * See also ompi/test/mpirun/rma_op_types.c, which does the same as the
 * first part through MPI calls between two processes.
 */

#include "ompi_config.h"

#include <stdint.h>
#include <stdlib.h>
#include <string.h>

#include "support.h"

#include "ompi/datatype/ompi_datatype.h"
#include "ompi/mca/osc/rdma/osc_rdma_atomic.h"
#include "ompi/op/op.h"
#include "opal/mca/btl/base/base.h"
#include "opal/mca/btl/base/btl_base_am_rdma.h"
#include "opal/mca/btl/btl.h"

/* Stand-ins for the UBCL header, which must come before osc_ubcl_op.h */
typedef enum { UBCL_NOT_SET, UBCL_MAX, UBCL_MIN } ubcl_win_atomic_operator_t;
#include "ompi/mca/osc/ubcl/osc_ubcl_op.h"

/* Stand-ins for the libfabric header, likewise */
enum { FI_INT32, FI_UINT32, FI_INT64, FI_UINT64 };
#include "opal/mca/btl/ofi/btl_ofi_atomic_datatype.h"

#include "mpi.h"

/* ------------------------------------------------------------------ */
/* A BTL that delivers every message to this process, immediately */

struct mca_btl_base_endpoint_t {
    int unused;
};

typedef struct {
    mca_btl_base_descriptor_t base;
    mca_btl_base_segment_t segment;
    /* the message, aligned for any header */
    uint64_t data[];
} loopback_descriptor_t;

static mca_btl_base_component_t loopback_component;
static struct mca_btl_base_endpoint_t loopback_endpoint;

static mca_btl_base_descriptor_t *loopback_alloc(struct mca_btl_base_module_t *btl,
                                                 struct mca_btl_base_endpoint_t *endpoint,
                                                 uint8_t order, size_t size, uint32_t flags)
{
    loopback_descriptor_t *descriptor = calloc(1, sizeof(*descriptor) + size);
    if (NULL == descriptor) {
        return NULL;
    }

    descriptor->segment.seg_addr.pval = descriptor->data;
    descriptor->segment.seg_len = size;
    descriptor->base.des_segments = &descriptor->segment;
    descriptor->base.des_segment_count = 1;
    descriptor->base.des_flags = flags;
    descriptor->base.order = order;

    return &descriptor->base;
}

static int loopback_free(struct mca_btl_base_module_t *btl, mca_btl_base_descriptor_t *descriptor)
{
    free(descriptor);
    return OPAL_SUCCESS;
}

static int loopback_send(struct mca_btl_base_module_t *btl,
                         struct mca_btl_base_endpoint_t *endpoint,
                         mca_btl_base_descriptor_t *descriptor, mca_btl_base_tag_t tag)
{
    const mca_btl_active_message_callback_t *callback = &mca_btl_base_active_message_trigger[tag];
    const uint32_t flags = descriptor->des_flags;
    const mca_btl_base_receive_descriptor_t received = {
        .endpoint = endpoint,
        .des_segments = descriptor->des_segments,
        .des_segment_count = descriptor->des_segment_count,
        .tag = tag,
        .cbdata = callback->cbdata,
    };

    callback->cbfunc(btl, &received);

    if (flags & MCA_BTL_DES_SEND_ALWAYS_CALLBACK) {
        descriptor->des_cbfunc(btl, endpoint, descriptor, OPAL_SUCCESS);
    }
    if (flags & MCA_BTL_DES_FLAGS_BTL_OWNERSHIP) {
        loopback_free(btl, descriptor);
    }

    return 1;
}

static mca_btl_base_module_t loopback = {
    .btl_component = &loopback_component,
    .btl_eager_limit = 4096,
    .btl_max_send_size = 4096,
    .btl_flags = MCA_BTL_FLAGS_SEND,
    .btl_alloc = loopback_alloc,
    .btl_free = loopback_free,
    .btl_send = loopback_send,
};

/* ------------------------------------------------------------------ */
/* osc/rdma and the active message atomics */

static int num_completed = 0;

static void completed(struct mca_btl_base_module_t *btl, struct mca_btl_base_endpoint_t *endpoint,
                      void *local_address, struct mca_btl_base_registration_handle_t *local_handle,
                      void *context, void *cbdata, int status)
{
    if (OPAL_SUCCESS == status) {
        ++num_completed;
    }
}

/* Execute op on one element if osc/rdma would use a BTL atomic for that.
 * Returns whether it would. */
static bool fetch_and_op(const void *origin, void *target, void *fetched, size_t size,
                         MPI_Datatype type, MPI_Op op)
{
    mca_btl_base_atomic_op_t btl_op;
    int flags;

    if (!ompi_osc_rdma_get_btl_atomic(loopback.btl_atomic_flags, op, type, size, &btl_op,
                                      &flags)) {
        return false;
    }

    const int64_t operand = ompi_osc_rdma_get_btl_operand(origin, size);
    const int before = num_completed;
    int rc = loopback.btl_atomic_fop(&loopback, &loopback_endpoint, fetched,
                                     (uint64_t) (uintptr_t) target, NULL, NULL, btl_op, operand,
                                     flags, MCA_BTL_NO_ORDER, completed, NULL, NULL);
    test_verify("BTL atomic starts", OPAL_SUCCESS == rc);
    test_verify("BTL atomic completes", before + 1 == num_completed);

    return true;
}

/* The same for a compare-and-swap */
static bool compare_and_swap(const void *origin, const void *compare, void *target, void *fetched,
                             size_t size, MPI_Datatype type)
{
    if (!ompi_osc_rdma_btl_supports_size(loopback.btl_atomic_flags, size)) {
        return false;
    }

    const int before = num_completed;
    int rc = loopback.btl_atomic_cswap(&loopback, &loopback_endpoint, fetched,
                                       (uint64_t) (uintptr_t) target, NULL, NULL,
                                       ompi_osc_rdma_get_btl_operand(compare, size),
                                       ompi_osc_rdma_get_btl_operand(origin, size),
                                       ompi_osc_rdma_get_btl_atomic_flags(type, size),
                                       MCA_BTL_NO_ORDER, completed, NULL, NULL);
    test_verify("BTL compare-and-swap starts", OPAL_SUCCESS == rc);
    test_verify("BTL compare-and-swap completes", before + 1 == num_completed);

    return true;
}

static void check(bool ok, const char *type, const char *op, const char *what)
{
    if (ok) {
        test_success();
    } else {
        char msg[256];
        snprintf(msg, sizeof(msg), "%s of %s with a BTL atomic: %s", op, type, what);
        test_failure(msg);
    }
}

/* "used" is whether osc/rdma is expected to use a BTL atomic */
#define TEST_OP(ctype, mpitype, op, used, expr)                                               \
    do {                                                                                      \
        for (int i = 0; i < NUM_VALUES; ++i) {                                                \
            for (int j = 0; j < NUM_VALUES; ++j) {                                            \
                const ctype a = values[i], b = values[j];                                     \
                ctype target = b, fetched = (ctype) ~b;                                       \
                const bool did = fetch_and_op(&a, &target, &fetched, sizeof(ctype), mpitype,  \
                                              op);                                            \
                check((used) == did, type_name, #op, "unexpected choice of whether to use it");\
                if (did) {                                                                    \
                    check((ctype) (expr) == target, type_name, #op, "wrong result");          \
                    check(b == fetched, type_name, #op, "wrong fetched value");               \
                }                                                                             \
            }                                                                                 \
        }                                                                                     \
    } while (0)

/* Swap a into the target, which is b, if it equals c */
#define TEST_CAS(ctype, mpitype, used)                                                        \
    do {                                                                                      \
        for (int i = 0; i < NUM_VALUES; ++i) {                                                \
            for (int j = 0; j < NUM_VALUES; ++j) {                                            \
                for (int k = 0; k < NUM_VALUES; ++k) {                                        \
                    const ctype a = values[i], b = values[j], c = values[k];                  \
                    ctype target = b, fetched = (ctype) ~b;                                   \
                    const bool did = compare_and_swap(&a, &c, &target, &fetched,              \
                                                      sizeof(ctype), mpitype);                \
                    check((used) == did, type_name, "compare-and-swap",                       \
                          "unexpected choice of whether to use it");                          \
                    if (did) {                                                                \
                        check((b == c ? a : b) == target, type_name, "compare-and-swap",      \
                              "wrong result");                                                \
                        check(b == fetched, type_name, "compare-and-swap",                    \
                              "wrong fetched value");                                         \
                    }                                                                         \
                }                                                                             \
            }                                                                                 \
        }                                                                                     \
    } while (0)

#define NUM_VALUES 5

/* The active message atomics are for 4 and 8 byte types, and do not
 * support products or logical operations: osc/rdma must not use them for
 * those, but fall back to another method. */
#define TEST_TYPE(ctype, mpitype)                                                             \
    do {                                                                                      \
        const char *type_name = #mpitype;                                                     \
        /* -1 has all bits set: it is the largest value of an unsigned type */                \
        const ctype values[NUM_VALUES] = {(ctype) -1, 5, 0, (ctype) -7, 12};                  \
        const bool sized = 4 == sizeof(ctype) || 8 == sizeof(ctype);                          \
        TEST_OP(ctype, mpitype, MPI_MAX, sized, a > b ? a : b);                               \
        TEST_OP(ctype, mpitype, MPI_MIN, sized, a < b ? a : b);                               \
        TEST_OP(ctype, mpitype, MPI_SUM, sized, (uintmax_t) a + (uintmax_t) b);               \
        TEST_OP(ctype, mpitype, MPI_BAND, sized, a & b);                                      \
        TEST_OP(ctype, mpitype, MPI_BOR, sized, a | b);                                       \
        TEST_OP(ctype, mpitype, MPI_BXOR, sized, a ^ b);                                      \
        TEST_OP(ctype, mpitype, MPI_REPLACE, sized, a);                                       \
        TEST_OP(ctype, mpitype, MPI_PROD, false, b);                                          \
        TEST_OP(ctype, mpitype, MPI_LAND, false, b);                                          \
        TEST_OP(ctype, mpitype, MPI_LOR, false, b);                                           \
        TEST_OP(ctype, mpitype, MPI_LXOR, false, b);                                          \
        TEST_CAS(ctype, mpitype, sized);                                                      \
    } while (0)

static void test_osc_rdma_atomics(void)
{
    int rc = mca_btl_base_am_rdma_init(&loopback);
    test_verify("mca_btl_base_am_rdma_init succeeds", OPAL_SUCCESS == rc);
    test_verify("active message atomics are enabled",
                NULL != loopback.btl_atomic_fop && NULL != loopback.btl_atomic_cswap);
    if (OPAL_SUCCESS != rc || NULL == loopback.btl_atomic_fop
        || NULL == loopback.btl_atomic_cswap) {
        return;
    }

    TEST_TYPE(signed char, MPI_SIGNED_CHAR);
    TEST_TYPE(unsigned char, MPI_UNSIGNED_CHAR);
    TEST_TYPE(short, MPI_SHORT);
    TEST_TYPE(unsigned short, MPI_UNSIGNED_SHORT);
    TEST_TYPE(int, MPI_INT);
    TEST_TYPE(unsigned int, MPI_UNSIGNED);
    TEST_TYPE(long, MPI_LONG);
    TEST_TYPE(unsigned long, MPI_UNSIGNED_LONG);
    TEST_TYPE(long long, MPI_LONG_LONG);
    TEST_TYPE(unsigned long long, MPI_UNSIGNED_LONG_LONG);
    TEST_TYPE(int8_t, MPI_INT8_T);
    TEST_TYPE(uint8_t, MPI_UINT8_T);
    TEST_TYPE(int16_t, MPI_INT16_T);
    TEST_TYPE(uint16_t, MPI_UINT16_T);
    TEST_TYPE(int32_t, MPI_INT32_T);
    TEST_TYPE(uint32_t, MPI_UINT32_T);
    TEST_TYPE(int64_t, MPI_INT64_T);
    TEST_TYPE(uint64_t, MPI_UINT64_T);
    TEST_TYPE(MPI_Aint, MPI_AINT);
    TEST_TYPE(MPI_Offset, MPI_OFFSET);
    TEST_TYPE(MPI_Count, MPI_COUNT);
}

/* A BTL can support any subset of the operations.  Check that osc/rdma
 * uses each operation if, and only if, the BTL has the flag for it. */
static void test_osc_rdma_support_flags(void)
{
    const struct {
        const char *name;
        MPI_Op op;
        uint32_t support_flag;
        mca_btl_base_atomic_op_t btl_op;
    } ops[] = {
        {"MPI_MAX", MPI_MAX, MCA_BTL_ATOMIC_SUPPORTS_MAX, MCA_BTL_ATOMIC_MAX},
        {"MPI_MIN", MPI_MIN, MCA_BTL_ATOMIC_SUPPORTS_MIN, MCA_BTL_ATOMIC_MIN},
        {"MPI_SUM", MPI_SUM, MCA_BTL_ATOMIC_SUPPORTS_ADD, MCA_BTL_ATOMIC_ADD},
        {"MPI_BAND", MPI_BAND, MCA_BTL_ATOMIC_SUPPORTS_AND, MCA_BTL_ATOMIC_AND},
        {"MPI_BOR", MPI_BOR, MCA_BTL_ATOMIC_SUPPORTS_OR, MCA_BTL_ATOMIC_OR},
        {"MPI_BXOR", MPI_BXOR, MCA_BTL_ATOMIC_SUPPORTS_XOR, MCA_BTL_ATOMIC_XOR},
        {"MPI_LAND", MPI_LAND, MCA_BTL_ATOMIC_SUPPORTS_LAND, MCA_BTL_ATOMIC_LAND},
        {"MPI_LOR", MPI_LOR, MCA_BTL_ATOMIC_SUPPORTS_LOR, MCA_BTL_ATOMIC_LOR},
        {"MPI_LXOR", MPI_LXOR, MCA_BTL_ATOMIC_SUPPORTS_LXOR, MCA_BTL_ATOMIC_LXOR},
        {"MPI_REPLACE", MPI_REPLACE, MCA_BTL_ATOMIC_SUPPORTS_SWAP, MCA_BTL_ATOMIC_SWAP},
    };

    for (size_t i = 0; i < sizeof(ops) / sizeof(ops[0]); ++i) {
        mca_btl_base_atomic_op_t btl_op;
        int flags;

        bool used = ompi_osc_rdma_get_btl_atomic(ops[i].support_flag, ops[i].op, MPI_INT64_T, 8,
                                                 &btl_op, &flags);
        check(used, "MPI_INT64_T", ops[i].name, "not used, but supported");
        check(used && ops[i].btl_op == btl_op, "MPI_INT64_T", ops[i].name, "wrong BTL operation");

        used = ompi_osc_rdma_get_btl_atomic(~ops[i].support_flag, ops[i].op, MPI_INT64_T, 8,
                                            &btl_op, &flags);
        check(!used, "MPI_INT64_T", ops[i].name, "used, but not supported");
    }
}

/* ------------------------------------------------------------------ */

/* Go from the MPI datatype to the libfabric datatype */
static void check_ofi_datatype(const char *name, MPI_Datatype type, size_t size, int expected)
{
    const MPI_Op ops[] = {MPI_MAX, MPI_MIN};

    for (int i = 0; i < 2; ++i) {
        mca_btl_base_atomic_op_t btl_op;
        int flags;
        const bool used = ompi_osc_rdma_get_btl_atomic(UINT32_MAX, ops[i], type, size, &btl_op,
                                                       &flags);
        check(used && expected == mca_btl_ofi_atomic_datatype(btl_op, flags), name,
              0 == i ? "MPI_MAX" : "MPI_MIN", "wrong libfabric datatype");
    }
}

static void test_btl_ofi_datatypes(void)
{
    check_ofi_datatype("MPI_INT32_T", MPI_INT32_T, 4, FI_INT32);
    check_ofi_datatype("MPI_UINT32_T", MPI_UINT32_T, 4, FI_UINT32);
    check_ofi_datatype("MPI_INT64_T", MPI_INT64_T, 8, FI_INT64);
    check_ofi_datatype("MPI_UINT64_T", MPI_UINT64_T, 8, FI_UINT64);
    check_ofi_datatype("MPI_AINT", MPI_AINT, sizeof(MPI_Aint),
                       8 == sizeof(MPI_Aint) ? FI_INT64 : FI_INT32);
    check_ofi_datatype("MPI_OFFSET", MPI_OFFSET, 8, FI_INT64);
    check_ofi_datatype("MPI_COUNT", MPI_COUNT, 8, FI_INT64);
}

/* ------------------------------------------------------------------ */

static void test_osc_ubcl_minmax(void)
{
    ubcl_win_atomic_operator_t ubcl_operator = UBCL_NOT_SET;

    int rc = ompi_osc_ubcl_get_minmax_operator(MPI_MAX, &ubcl_operator);
    test_verify("osc/ubcl: MPI_MAX is UBCL_MAX", OMPI_SUCCESS == rc && UBCL_MAX == ubcl_operator);

    rc = ompi_osc_ubcl_get_minmax_operator(MPI_MIN, &ubcl_operator);
    test_verify("osc/ubcl: MPI_MIN is UBCL_MIN", OMPI_SUCCESS == rc && UBCL_MIN == ubcl_operator);

    rc = ompi_osc_ubcl_get_minmax_operator(MPI_SUM, &ubcl_operator);
    test_verify("osc/ubcl: MPI_SUM is neither", OMPI_SUCCESS != rc);
}

/* ------------------------------------------------------------------ */

int main(int argc, char *argv[])
{
    test_init("one-sided atomics");

    int rc = MPI_Init(&argc, &argv);
    test_verify("MPI_Init succeeds", MPI_SUCCESS == rc);

    test_osc_rdma_support_flags();
    test_osc_rdma_atomics();
    test_btl_ofi_datatypes();
    test_osc_ubcl_minmax();

    int r = test_finalize();
    MPI_Finalize();
    return r;
}
