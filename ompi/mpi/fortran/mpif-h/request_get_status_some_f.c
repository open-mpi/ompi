/*
 * Copyright (c) 2004-2005 The Trustees of Indiana University and Indiana
 *                         University Research and Technology
 *                         Corporation.  All rights reserved.
 * Copyright (c) 2004-2020 The University of Tennessee and The University
 *                         of Tennessee Research Foundation.  All rights
 *                         reserved.
 * Copyright (c) 2004-2005 High Performance Computing Center Stuttgart,
 *                         University of Stuttgart.  All rights reserved.
 * Copyright (c) 2004-2005 The Regents of the University of California.
 *                         All rights reserved.
 * Copyright (c) 2006-2012 Cisco Systems, Inc.  All rights reserved.
 * Copyright (c) 2015      Research Organization for Information Science
 *                         and Technology (RIST). All rights reserved.
 * Copyright (c) 2025-2026 Triad National Security, LLC.  All rights reserved.
 * Copyright (c) 2026      NVIDIA Corporation.  All rights reserved.
 *
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 * SPDX-License-Identifier: BSD-3-Clause-Open-MPI
 */

#include "ompi_config.h"

#include "ompi/mpi/fortran/mpif-h/bindings.h"
#include "ompi/mpi/fortran/base/constants.h"
#include "ompi/errhandler/errhandler.h"
#include "ompi/communicator/communicator.h"

#if OMPI_BUILD_MPI_PROFILING
#if OPAL_HAVE_WEAK_ALIASES
#pragma weak PMPI_REQUEST_GET_STATUS_SOME = ompi_request_get_status_some_f
#pragma weak pmpi_request_get_status_some = ompi_request_get_status_some_f
#pragma weak pmpi_request_get_status_some_ = ompi_request_get_status_some_f
#pragma weak pmpi_request_get_status_some__ = ompi_request_get_status_some_f

#pragma weak PMPI_Request_get_status_some_f = ompi_request_get_status_some_f
#pragma weak PMPI_Request_get_status_some_f08 = ompi_request_get_status_some_f
#else
OMPI_GENERATE_F77_BINDINGS (PMPI_REQUEST_GET_STATUS_SOME,
                           pmpi_request_get_status_some,
                           pmpi_request_get_status_some_,
                           pmpi_request_get_status_some__,
                           ompi_request_get_status_some_f,
                           (MPI_Fint *incount, MPI_Fint *array_of_requests, MPI_Fint *outcount, MPI_Fint *array_of_indices, MPI_Fint *array_of_statuses, MPI_Fint *ierr),
                           (incount, array_of_requests, outcount, array_of_indices, array_of_statuses, ierr) )
#endif
#endif

#if OPAL_HAVE_WEAK_ALIASES
#pragma weak MPI_REQUEST_GET_STATUS_SOME = ompi_request_get_status_some_f
#pragma weak mpi_request_get_status_some = ompi_request_get_status_some_f
#pragma weak mpi_request_get_status_some_ = ompi_request_get_status_some_f
#pragma weak mpi_request_get_status_some__ = ompi_request_get_status_some_f

#pragma weak MPI_Request_get_status_some_f = ompi_request_get_status_some_f
#pragma weak MPI_Request_get_status_some_f08 = ompi_request_get_status_some_f
#else
OMPI_GENERATE_WEAK_F77_BINDINGS (MPI_REQUEST_GET_STATUS_SOME,
                           mpi_request_get_status_some,
                           mpi_request_get_status_some_,
                           mpi_request_get_status_some__,
                           ompi_request_get_status_some_f,
                           (MPI_Fint *incount, MPI_Fint *array_of_requests, MPI_Fint *outcount, MPI_Fint *array_of_indices, MPI_Fint *array_of_statuses, MPI_Fint *ierr),
                           (incount, array_of_requests, outcount, array_of_indices, array_of_statuses, ierr) )
#endif


static const char FUNC_NAME[] = "MPI_REQUEST_GET_STATUS_SOME";


void ompi_request_get_status_some_f(MPI_Fint *incount, MPI_Fint *array_of_requests,
                    MPI_Fint *outcount, MPI_Fint *array_of_indices,
                    MPI_Fint *array_of_statuses, MPI_Fint *ierr)
{
    int c_ierr;
    MPI_Request *c_req;
    MPI_Status  *c_status;
    int i;
    OMPI_SINGLE_NAME_DECL(outcount);
    OMPI_ARRAY_NAME_DECL(array_of_indices);

    /* Shortcut to avoid malloc(0) if *count==0.  We're intentionally
       skipping other parameter error checks. */
    if (OPAL_UNLIKELY(0 == OMPI_FINT_2_INT(*incount))) {
        *outcount = OMPI_INT_2_FINT(MPI_UNDEFINED);
        *ierr = OMPI_INT_2_FINT(MPI_SUCCESS);
        return;
    }

    c_req = (MPI_Request *) malloc(OMPI_FINT_2_INT(*incount) *
                   (sizeof(MPI_Request) + sizeof(MPI_Status)));
    if (NULL == c_req) {
        c_ierr = OMPI_ERRHANDLER_NOHANDLE_INVOKE(
                                        MPI_ERR_NO_MEM,
                                        FUNC_NAME);
        if (NULL != ierr) *ierr = OMPI_INT_2_FINT(c_ierr);
        return;
    }
    c_status = (MPI_Status*) (c_req + OMPI_FINT_2_INT(*incount));

    for (i = 0; i < OMPI_FINT_2_INT(*incount); ++i) {
        c_req[i] = PMPI_Request_f2c(array_of_requests[i]);
    }

    OMPI_ARRAY_FINT_2_INT_ALLOC(array_of_indices, *incount);
    c_ierr = PMPI_Request_get_status_some(OMPI_FINT_2_INT(*incount), c_req,
                                          OMPI_SINGLE_NAME_CONVERT(outcount),
                                          OMPI_ARRAY_NAME_CONVERT(array_of_indices),
                                          c_status);
    if (NULL != ierr) *ierr = OMPI_INT_2_FINT(c_ierr);

    /* On MPI_ERR_IN_STATUS the statuses tell which operations failed. */
    if (OMPI_FORTRAN_COMPLETION_OUTPUTS_VALID(c_ierr)) {
        OMPI_SINGLE_INT_2_FINT(outcount);

        if (MPI_UNDEFINED != OMPI_FINT_2_INT(*outcount)) {
            OMPI_ARRAY_INT_2_FINT(array_of_indices, *outcount);
            for (i = 0; i < OMPI_FINT_2_INT(*outcount); ++i) {
                ++array_of_indices[i]; /* Increment indexes by one for fortran conventions */
            }
            if (!OMPI_IS_FORTRAN_STATUSES_IGNORE(array_of_statuses)) {
                for (i = 0; i < OMPI_FINT_2_INT(*outcount); ++i) {
                    if (!OMPI_IS_FORTRAN_STATUS_IGNORE(&array_of_statuses[i])) {
                        PMPI_Status_c2f(&c_status[i], 
                                       &array_of_statuses[i * (sizeof(MPI_Status) / sizeof(int))]);
                    }
                }
            }
        } else {
            OMPI_ARRAY_FINT_2_INT_CLEANUP(array_of_indices);
        }
    } else {
        OMPI_ARRAY_FINT_2_INT_CLEANUP(array_of_indices);
    }
    free(c_req);
}
