/* -*- Mode: C; c-basic-offset:4 ; indent-tabs-mode:nil -*- */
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
 * Support for MPI_Op_create{_c} in the mpi_f08 bindings.
 *
 * C cannot call the mpi_f08 user function directly (see the comment on
 * ompi_op_f08_invoke_fn_t in ompi/op/op.h).  The generated wrapper sets
 * one of these routines, from mpi-f08-callback-invoke.F90, in the op's
 * o_f08_invoke, and Open MPI calls the user function through it.
 */

#ifndef OMPI_FORTRAN_USE_MPI_F08_BASE_OP_F08_H
#define OMPI_FORTRAN_USE_MPI_F08_BASE_OP_F08_H

#include "ompi_config.h"

#include "ompi/op/op.h"

BEGIN_C_DECLS

ompi_op_f08_invoke_fn_t ompi_f08_op_invoke;
ompi_op_f08_invoke_c_fn_t ompi_f08_op_invoke_c;

END_C_DECLS

#endif /* OMPI_FORTRAN_USE_MPI_F08_BASE_OP_F08_H */
