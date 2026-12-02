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

#include "ompi_config.h"

#include "mpi.h"

/*
 * Used by the mpi_f08 MPI_Cart_sub to size its copy of remain_dims, an
 * array without a length argument (see LOGICAL_ARRAY_CARTDIM in
 * ompi/mpi/bindings/ompi_bindings/fortran_type.py).  Set *ndims to the
 * number of dimensions of the Cartesian topology of comm, or to 0 if comm
 * has none or is not a valid handle.  Unlike PMPI_Topo_test() and
 * PMPI_Cartdim_get(), this does not invoke an error handler for an
 * invalid comm: MPI_Cart_sub reports that error itself.
 *
 * Called only from Fortran, so the prototype is here rather than in a
 * header.
 */
void ompi_f08_cart_sub_ndims(MPI_Fint *comm, MPI_Fint *ndims);
void ompi_f08_cart_sub_ndims(MPI_Fint *comm, MPI_Fint *ndims)
{
    /* PMPI_Comm_f2c() invokes no error handler, and returns NULL for an
       index that is not a communicator */
    MPI_Comm c_comm = PMPI_Comm_f2c(*comm);
    int topo_type, c_ndims;

    *ndims = 0;
    if (NULL == c_comm || MPI_COMM_NULL == c_comm) {
        return;
    }
    if (MPI_SUCCESS == PMPI_Topo_test(c_comm, &topo_type) &&
        MPI_CART == topo_type &&
        MPI_SUCCESS == PMPI_Cartdim_get(c_comm, &c_ndims)) {
        *ndims = (MPI_Fint) c_ndims;
    }
}
