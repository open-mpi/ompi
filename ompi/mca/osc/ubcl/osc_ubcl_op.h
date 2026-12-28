/* -*- Mode: C; c-basic-offset:4 ; indent-tabs-mode:nil -*- */
/*
 * Copyright (c) 2025-2026 Bull SAS.  All rights reserved.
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
 * Translate MPI_MAX and MPI_MIN to UBCL.  Include the UBCL header before
 * this file.  This file does not do that itself so that a unit test can
 * use it on systems that do not have UBCL (see
 * ompi/test/general/rma_atomics.c).
 */

#ifndef OMPI_OSC_UBCL_OP_H
#define OMPI_OSC_UBCL_OP_H

#include "ompi_config.h"

#include "ompi/constants.h"
#include "ompi/op/op.h"

static inline int ompi_osc_ubcl_get_minmax_operator(const struct ompi_op_t *op,
                                                    ubcl_win_atomic_operator_t *ubcl_operator)
{
    if (&ompi_mpi_op_max.op == op) {
        *ubcl_operator = UBCL_MAX;
    } else if (&ompi_mpi_op_min.op == op) {
        *ubcl_operator = UBCL_MIN;
    } else {
        return OMPI_ERR_BAD_PARAM;
    }

    return OMPI_SUCCESS;
}

#endif /* OMPI_OSC_UBCL_OP_H */
