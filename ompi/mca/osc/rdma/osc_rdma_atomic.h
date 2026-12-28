/* -*- Mode: C; c-basic-offset:4 ; indent-tabs-mode:nil -*- */
/*
 * Copyright (c) 2014-2018 Los Alamos National Security, LLC.  All rights
 *                         reserved.
 * Copyright (c) 2019-2021 Google, LLC. All rights reserved.
 * Copyright (c) 2026      Jeffrey M. Squyres.  All rights reserved.
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 * SPDX-License-Identifier: BSD-3-Clause-Open-MPI
 */

/**
 * @file
 *
 * Choose the BTL atomic operation that executes an MPI operation.  This
 * is separate from the code that uses it so that it can be unit tested
 * in a single process (see ompi/test/general/rma_atomics.c).
 */

#ifndef OMPI_OSC_RDMA_ATOMIC_H
#define OMPI_OSC_RDMA_ATOMIC_H

#include "ompi_config.h"

#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>
#include <string.h>

#include "ompi/datatype/ompi_datatype.h"
#include "ompi/op/op.h"
#include "opal/datatype/opal_datatype_internal.h"
#include "opal/mca/btl/btl.h"

/**
 * Get the operand of a BTL atomic operation
 *
 * The BTLs take the value of the operand as a 64 bit integer, even if the
 * operation is on 4 bytes.
 *
 * @param[in] value   value in host memory
 * @param[in] extent  extent of the value, which must be 4 or 8
 */
static inline int64_t ompi_osc_rdma_get_btl_operand (const void *value, ptrdiff_t extent)
{
    if (4 == extent) {
        int32_t operand;
        memcpy (&operand, value, sizeof (operand));
        return operand;
    }

    int64_t operand;
    memcpy (&operand, value, sizeof (operand));
    return operand;
}

/**
 * Check whether the BTL has atomic operations for elements of this size
 *
 * This is all that is needed for compare-and-swap.
 */
static inline bool ompi_osc_rdma_btl_supports_size (uint32_t atomic_flags, ptrdiff_t size)
{
    return 8 == size || (4 == size && (MCA_BTL_ATOMIC_SUPPORTS_32BIT & atomic_flags));
}

/**
 * Get the MCA_BTL_ATOMIC_FLAG_* flags that describe a datatype
 *
 * @param[in] dt      predefined datatype
 * @param[in] extent  extent of the datatype, which must be 4 or 8
 */
static inline int ompi_osc_rdma_get_btl_atomic_flags (const ompi_datatype_t *dt, ptrdiff_t extent)
{
    int flags = 0;

    if (4 == extent) {
        flags |= MCA_BTL_ATOMIC_FLAG_32BIT;
    }

    if (OMPI_DATATYPE_FLAG_DATA_FLOAT & dt->super.flags) {
        flags |= MCA_BTL_ATOMIC_FLAG_FLOAT;
    }

    if (OPAL_DATATYPE_UINT4 == dt->super.id || OPAL_DATATYPE_UINT8 == dt->super.id ||
        OPAL_DATATYPE_UNSIGNED_LONG == dt->super.id) {
        flags |= MCA_BTL_ATOMIC_FLAG_UNSIGNED;
    }

    return flags;
}

/**
 * Get the BTL atomic operation for an MPI operation on one element
 *
 * @param[in]  atomic_flags  btl_atomic_flags of the BTL
 * @param[in]  op            MPI operation
 * @param[in]  dt            predefined datatype
 * @param[in]  extent        extent of the datatype
 * @param[out] btl_op        BTL operation
 * @param[out] flags         MCA_BTL_ATOMIC_FLAG_* flags for the BTL operation
 *
 * @returns false if the BTL can not execute this operation on this datatype
 */
static inline bool ompi_osc_rdma_get_btl_atomic (uint32_t atomic_flags, ompi_op_t *op, const ompi_datatype_t *dt,
                                                 ptrdiff_t extent, mca_btl_base_atomic_op_t *btl_op, int *flags)
{
    /* the btl atomic operation for each MPI operation, and the flag that a btl
     * sets in btl_atomic_flags if it supports that operation */
    static const struct {
        mca_btl_base_atomic_op_t btl_op;
        uint32_t support_flag;
    } mapping[OMPI_OP_NUM_OF_TYPES + 1] = {
        [OMPI_OP_MAX] = {MCA_BTL_ATOMIC_MAX, MCA_BTL_ATOMIC_SUPPORTS_MAX},
        [OMPI_OP_MIN] = {MCA_BTL_ATOMIC_MIN, MCA_BTL_ATOMIC_SUPPORTS_MIN},
        [OMPI_OP_SUM] = {MCA_BTL_ATOMIC_ADD, MCA_BTL_ATOMIC_SUPPORTS_ADD},
        [OMPI_OP_BAND] = {MCA_BTL_ATOMIC_AND, MCA_BTL_ATOMIC_SUPPORTS_AND},
        [OMPI_OP_BOR] = {MCA_BTL_ATOMIC_OR, MCA_BTL_ATOMIC_SUPPORTS_OR},
        [OMPI_OP_BXOR] = {MCA_BTL_ATOMIC_XOR, MCA_BTL_ATOMIC_SUPPORTS_XOR},
        [OMPI_OP_LAND] = {MCA_BTL_ATOMIC_LAND, MCA_BTL_ATOMIC_SUPPORTS_LAND},
        [OMPI_OP_LOR] = {MCA_BTL_ATOMIC_LOR, MCA_BTL_ATOMIC_SUPPORTS_LOR},
        [OMPI_OP_LXOR] = {MCA_BTL_ATOMIC_LXOR, MCA_BTL_ATOMIC_SUPPORTS_LXOR},
        [OMPI_OP_REPLACE] = {MCA_BTL_ATOMIC_SWAP, MCA_BTL_ATOMIC_SUPPORTS_SWAP},
    };

    if (!ompi_osc_rdma_btl_supports_size (atomic_flags, extent)) {
        return false;
    }

    if (!(OMPI_DATATYPE_FLAG_DATA_INT & dt->super.flags) && !(MCA_BTL_ATOMIC_SUPPORTS_FLOAT & atomic_flags)) {
        return false;
    }

    if ((OMPI_DATATYPE_FLAG_DATA_COMPLEX & dt->super.flags) == OMPI_DATATYPE_FLAG_DATA_COMPLEX) {
        return false;
    }

    if (!ompi_op_is_intrinsic (op) || !(mapping[op->op_type].support_flag & atomic_flags)) {
        return false;
    }

    *btl_op = mapping[op->op_type].btl_op;
    *flags = ompi_osc_rdma_get_btl_atomic_flags (dt, extent);

    return true;
}

#endif /* OMPI_OSC_RDMA_ATOMIC_H */
