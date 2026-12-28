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
#pragma weak PMPI_TESTANY = ompi_testany_f
#pragma weak pmpi_testany = ompi_testany_f
#pragma weak pmpi_testany_ = ompi_testany_f
#pragma weak pmpi_testany__ = ompi_testany_f

#pragma weak PMPI_Testany_f = ompi_testany_f
#pragma weak PMPI_Testany_f08 = ompi_testany_f
#else
OMPI_GENERATE_F77_BINDINGS (PMPI_TESTANY,
                           pmpi_testany,
                           pmpi_testany_,
                           pmpi_testany__,
                           ompi_testany_f,
                           (MPI_Fint *count, MPI_Fint *array_of_requests, MPI_Fint *indx, ompi_fortran_logical_t *flag, MPI_Fint *status, MPI_Fint *ierr),
                           (count, array_of_requests, indx, flag, status, ierr) )
#endif
#endif

#if OPAL_HAVE_WEAK_ALIASES
#pragma weak MPI_TESTANY = ompi_testany_f
#pragma weak mpi_testany = ompi_testany_f
#pragma weak mpi_testany_ = ompi_testany_f
#pragma weak mpi_testany__ = ompi_testany_f

#pragma weak MPI_Testany_f = ompi_testany_f
#pragma weak MPI_Testany_f08 = ompi_testany_f
#else
OMPI_GENERATE_WEAK_F77_BINDINGS (MPI_TESTANY,
                           mpi_testany,
                           mpi_testany_,
                           mpi_testany__,
                           ompi_testany_f,
                           (MPI_Fint *count, MPI_Fint *array_of_requests, MPI_Fint *indx, ompi_fortran_logical_t *flag, MPI_Fint *status, MPI_Fint *ierr),
                           (count, array_of_requests, indx, flag, status, ierr) )
#endif


static const char FUNC_NAME[] = "MPI_TESTANY";


void ompi_testany_f(MPI_Fint *count, MPI_Fint *array_of_requests, MPI_Fint *indx, ompi_fortran_logical_t *flag, MPI_Fint *status, MPI_Fint *ierr)
{
    MPI_Request *c_req;
    MPI_Status c_status;
    int i, c_ierr;
    OMPI_LOGICAL_NAME_DECL(flag);
    OMPI_SINGLE_NAME_DECL(indx);

    /* Shortcut to avoid malloc(0) if *count==0.  We're intentionally
       skipping other parameter error checks. */
    if (OPAL_UNLIKELY(0 == OMPI_FINT_2_INT(*count))) {
        *flag = OMPI_FORTRAN_VALUE_TRUE;
        *indx = OMPI_INT_2_FINT(MPI_UNDEFINED);
        PMPI_Status_c2f(&ompi_status_empty, status);
        *ierr = OMPI_INT_2_FINT(MPI_SUCCESS);
        return;
    }

    c_req = (MPI_Request *) malloc(OMPI_FINT_2_INT(*count) * sizeof(MPI_Request));
    if (c_req == NULL) {
        c_ierr = OMPI_ERRHANDLER_NOHANDLE_INVOKE(
                                        MPI_ERR_NO_MEM,
                                        FUNC_NAME);
        if (NULL != ierr) *ierr = OMPI_INT_2_FINT(c_ierr);
        return;
    }

    for (i = 0; i < OMPI_FINT_2_INT(*count); ++i) {
        c_req[i] = PMPI_Request_f2c(array_of_requests[i]);
    }

    *(OMPI_SINGLE_NAME_CONVERT(indx)) = MPI_UNDEFINED;
    c_ierr = PMPI_Testany(OMPI_FINT_2_INT(*count), c_req,
                         OMPI_SINGLE_NAME_CONVERT(indx),
                         OMPI_LOGICAL_SINGLE_NAME_CONVERT(flag),
                         &c_status);
    if (NULL != ierr) *ierr = OMPI_INT_2_FINT(c_ierr);

    /* Return the flag, the index, the requests and the status also if
       the request that completed failed: the C call then sets the flag,
       the index and the status, and frees each failed request that is
       not persistent, setting its handle to MPI_REQUEST_NULL.  Any other
       error leaves the index MPI_UNDEFINED.  MPI_ERR_PROC_FAILED_PENDING
       names a request that has not completed: flag is then false, and
       there is no status.  Note that all Fortran compilers have
       FALSE==0; we just need to check for any nonzero value (because
       TRUE is not always 1) */
    OMPI_SINGLE_INT_2_LOGICAL(flag);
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
        if (*flag && !OMPI_IS_FORTRAN_STATUS_IGNORE(status)) {
            PMPI_Status_c2f(&c_status, status);
        }
    }
    free(c_req);
}
