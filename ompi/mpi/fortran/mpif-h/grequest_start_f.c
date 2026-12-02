/*
 * Copyright (c) 2004-2005 The Trustees of Indiana University and Indiana
 *                         University Research and Technology
 *                         Corporation.  All rights reserved.
 * Copyright (c) 2004-2005 The University of Tennessee and The University
 *                         of Tennessee Research Foundation.  All rights
 *                         reserved.
 * Copyright (c) 2004-2005 High Performance Computing Center Stuttgart,
 *                         University of Stuttgart.  All rights reserved.
 * Copyright (c) 2004-2005 The Regents of the University of California.
 *                         All rights reserved.
 * Copyright (c) 2006-2012 Cisco Systems, Inc.  All rights reserved.
 * Copyright (c) 2015      Research Organization for Information Science
 *                         and Technology (RIST). All rights reserved.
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

#include "ompi/mpi/fortran/mpif-h/bindings.h"

#if OMPI_BUILD_MPI_PROFILING
#if OPAL_HAVE_WEAK_ALIASES
#pragma weak PMPI_GREQUEST_START = ompi_grequest_start_f
#pragma weak pmpi_grequest_start = ompi_grequest_start_f
#pragma weak pmpi_grequest_start_ = ompi_grequest_start_f
#pragma weak pmpi_grequest_start__ = ompi_grequest_start_f

#pragma weak PMPI_Grequest_start_f = ompi_grequest_start_f
#pragma weak PMPI_Grequest_start_f08 = ompi_grequest_start_f
#else
OMPI_GENERATE_F77_BINDINGS (PMPI_GREQUEST_START,
                           pmpi_grequest_start,
                           pmpi_grequest_start_,
                           pmpi_grequest_start__,
                           ompi_grequest_start_f,
                           (MPI_F_Grequest_query_function* query_fn, MPI_F_Grequest_free_function* free_fn, MPI_F_Grequest_cancel_function* cancel_fn, MPI_Aint *extra_state, MPI_Fint *request, MPI_Fint *ierr),
                           (query_fn, free_fn, cancel_fn, extra_state, request, ierr) )
#endif
#endif

#if OPAL_HAVE_WEAK_ALIASES
#pragma weak MPI_GREQUEST_START = ompi_grequest_start_f
#pragma weak mpi_grequest_start = ompi_grequest_start_f
#pragma weak mpi_grequest_start_ = ompi_grequest_start_f
#pragma weak mpi_grequest_start__ = ompi_grequest_start_f

#pragma weak MPI_Grequest_start_f = ompi_grequest_start_f
#pragma weak MPI_Grequest_start_f08 = ompi_grequest_start_f
#else
OMPI_GENERATE_WEAK_F77_BINDINGS (MPI_GREQUEST_START,
                           mpi_grequest_start,
                           mpi_grequest_start_,
                           mpi_grequest_start__,
                           ompi_grequest_start_f,
                           (MPI_F_Grequest_query_function* query_fn, MPI_F_Grequest_free_function* free_fn, MPI_F_Grequest_cancel_function* cancel_fn, MPI_Aint *extra_state, MPI_Fint *request, MPI_Fint *ierr),
                           (query_fn, free_fn, cancel_fn, extra_state, request, ierr) )
#endif


void ompi_grequest_start_f(MPI_F_Grequest_query_function* query_fn,
                          MPI_F_Grequest_free_function* free_fn,
			  MPI_F_Grequest_cancel_function* cancel_fn,
                          MPI_Aint *extra_state,
			  MPI_Fint *request, MPI_Fint *ierr)
{
    int c_ierr;
    MPI_Request c_req;
    c_ierr = PMPI_Grequest_start(
                                (MPI_Grequest_query_function *) query_fn,
                                (MPI_Grequest_free_function *) free_fn,
                                (MPI_Grequest_cancel_function *) cancel_fn,
                                extra_state, &c_req);
    if (NULL != ierr) *ierr = OMPI_INT_2_FINT(c_ierr);

    if (MPI_SUCCESS == c_ierr) {
        /* Manually override the function pointer type flag on the
           grequest to indicate that these are Fortran functions */
        ompi_grequest_t *g = (ompi_grequest_t*) c_req;
        g->greq_funcs_are_c = false;

        /* The Fortran callbacks take extra_state by reference.  Give them
           the address of a copy kept in the request: the caller's variable
           (or the temporary holding an expression) need not outlive this
           call. */
        g->greq_fortran_state = *extra_state;
        g->greq_state = &g->greq_fortran_state;

        *request = PMPI_Request_c2f(c_req);
    }
}
