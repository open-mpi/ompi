/*
 * Copyright (c) 2026      Jeffrey M. Squyres.  All rights reserved.
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 * SPDX-License-Identifier: BSD-3-Clause-Open-MPI
 */

#ifndef MCA_BTL_OFI_ATOMIC_DATATYPE_H
#define MCA_BTL_OFI_ATOMIC_DATATYPE_H

#include "opal_config.h"

#include <stdbool.h>

#include "opal/mca/btl/btl.h"

/**
 * Get the libfabric datatype for an atomic operation
 *
 * rdma/fi_atomic.h must be included before this header.  It is not included
 * here so that this can be tested without libfabric.
 *
 * @param[in] op     BTL atomic operation
 * @param[in] flags  MCA_BTL_ATOMIC_FLAG_* flags
 */
static inline int mca_btl_ofi_atomic_datatype(mca_btl_base_atomic_op_t op, int flags)
{
    /* Signedness only matters for min and max */
    const bool is_signed = (MCA_BTL_ATOMIC_MIN == op || MCA_BTL_ATOMIC_MAX == op)
                           && !(flags & MCA_BTL_ATOMIC_FLAG_UNSIGNED);

    if (flags & MCA_BTL_ATOMIC_FLAG_32BIT) {
        return is_signed ? FI_INT32 : FI_UINT32;
    }

    return is_signed ? FI_INT64 : FI_UINT64;
}

#endif /* MCA_BTL_OFI_ATOMIC_DATATYPE_H */
