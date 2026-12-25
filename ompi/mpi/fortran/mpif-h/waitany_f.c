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
 * Copyright (c) 2011-2012 Cisco Systems, Inc.  All rights reserved.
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
#include "ompi/mpi/fortran/base/constants.h"
#include "ompi/errhandler/errhandler.h"
#include "ompi/communicator/communicator.h"

#if OMPI_BUILD_MPI_PROFILING
#if OPAL_HAVE_WEAK_ALIASES
#pragma weak PMPI_WAITANY = ompi_waitany_f
#pragma weak pmpi_waitany = ompi_waitany_f
#pragma weak pmpi_waitany_ = ompi_waitany_f
#pragma weak pmpi_waitany__ = ompi_waitany_f

#pragma weak PMPI_Waitany_f = ompi_waitany_f
#pragma weak PMPI_Waitany_f08 = ompi_waitany_f
#else
OMPI_GENERATE_F77_BINDINGS (PMPI_WAITANY,
                           pmpi_waitany,
                           pmpi_waitany_,
                           pmpi_waitany__,
                           ompi_waitany_f,
                           (MPI_Fint *count, MPI_Fint *array_of_requests, MPI_Fint *indx, MPI_Fint *status, MPI_Fint *ierr),
                           (count, array_of_requests, indx, status, ierr) )
#endif
#endif

#if OPAL_HAVE_WEAK_ALIASES
#pragma weak MPI_WAITANY = ompi_waitany_f
#pragma weak mpi_waitany = ompi_waitany_f
#pragma weak mpi_waitany_ = ompi_waitany_f
#pragma weak mpi_waitany__ = ompi_waitany_f

#pragma weak MPI_Waitany_f = ompi_waitany_f
#pragma weak MPI_Waitany_f08 = ompi_waitany_f
#else
OMPI_GENERATE_WEAK_F77_BINDINGS (MPI_WAITANY,
                           mpi_waitany,
                           mpi_waitany_,
                           mpi_waitany__,
                           ompi_waitany_f,
                           (MPI_Fint *count, MPI_Fint *array_of_requests, MPI_Fint *indx, MPI_Fint *status, MPI_Fint *ierr),
                           (count, array_of_requests, indx, status, ierr) )
#endif


static const char FUNC_NAME[] = "MPI_WAITANY";


void ompi_waitany_f(MPI_Fint *count, MPI_Fint *array_of_requests,
		   MPI_Fint *indx, MPI_Fint *status, MPI_Fint *ierr)
{
    MPI_Request *c_req;
    MPI_Status c_status;
    int i, c_ierr;
    OMPI_SINGLE_NAME_DECL(indx);

    /* Shortcut to avoid malloc(0) if *count==0.  We're intentionally
       skipping other parameter error checks. */
    if (OPAL_UNLIKELY(0 == OMPI_FINT_2_INT(*count))) {
        *indx = OMPI_INT_2_FINT(MPI_UNDEFINED);
        PMPI_Status_c2f(&ompi_status_empty, status);
        *ierr = OMPI_INT_2_FINT(MPI_SUCCESS);
        return;
    }

    c_req = (MPI_Request *) malloc(OMPI_FINT_2_INT(*count) * sizeof(MPI_Request));
    if (NULL == c_req) {
        c_ierr = OMPI_ERRHANDLER_NOHANDLE_INVOKE(MPI_ERR_NO_MEM,
                                        FUNC_NAME);
        if (NULL != ierr) *ierr = OMPI_INT_2_FINT(c_ierr);
        return;
    }

    for (i = 0; i < OMPI_FINT_2_INT(*count); ++i) {
        c_req[i] = PMPI_Request_f2c(array_of_requests[i]);
    }

    *(OMPI_SINGLE_NAME_CONVERT(indx)) = MPI_UNDEFINED;
    c_ierr = PMPI_Waitany(OMPI_FINT_2_INT(*count), c_req,
                         OMPI_SINGLE_NAME_CONVERT(indx),
                         &c_status);
    if (NULL != ierr) *ierr = OMPI_INT_2_FINT(c_ierr);

    /* Return the index, the requests and the status also if the request
       that completed failed: the C call then sets the index and the
       status, and frees each failed request that is not persistent,
       setting its handle to MPI_REQUEST_NULL.  Any other error leaves
       the index MPI_UNDEFINED.  MPI_ERR_PROC_FAILED_PENDING names a
       request that has not completed, and sets no status. */
    OMPI_SINGLE_INT_2_FINT(indx);
    if (MPI_SUCCESS == c_ierr || MPI_UNDEFINED != OMPI_FINT_2_INT(*indx)) {
        if (MPI_UNDEFINED != OMPI_FINT_2_INT(*indx)) {
            if (MPI_SUCCESS == c_ierr) {
                array_of_requests[OMPI_FINT_2_INT(*indx)] =
                    c_req[OMPI_FINT_2_INT(*indx)]->req_f_to_c_index;
            } else {
                for (i = 0; i < OMPI_FINT_2_INT(*count); ++i) {
                    array_of_requests[i] = c_req[i]->req_f_to_c_index;
                }
            }
            /* Increment index by one for fortran conventions */
            ++(*indx);
        }
        if (MPI_ERR_PROC_FAILED_PENDING != c_ierr &&
            !OMPI_IS_FORTRAN_STATUS_IGNORE(status)) {
            PMPI_Status_c2f(&c_status, status);
        }
    }
    free(c_req);
}
