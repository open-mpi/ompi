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
 * Copyright (c) 2011-2012 Cisco Systems, Inc.  All rights reserved.
 * Copyright (c) 2015      Research Organization for Information Science
 *                         and Technology (RIST). All rights reserved.
 * Copyright (c) 2020      Sandia National Laboratories. All rights reserved.
 * Copyright (c) 2026      Jeffrey M. Squyres.  All rights reserved.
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

#if OMPI_BUILD_MPI_PROFILING
#if OPAL_HAVE_WEAK_ALIASES
#pragma weak PMPI_PREADY_LIST = ompi_pready_list_f
#pragma weak pmpi_pready_list = ompi_pready_list_f
#pragma weak pmpi_pready_list_ = ompi_pready_list_f
#pragma weak pmpi_pready_list__ = ompi_pready_list_f

#pragma weak PMPI_Pready_list_f = ompi_pready_list_f
#pragma weak PMPI_Pready_list_f08 = ompi_pready_list_f
#else
OMPI_GENERATE_F77_BINDINGS (PMPI_PREADY_LIST,
                           pmpi_pready_list,
                           pmpi_pready_list_,
                           pmpi_pready_list__,
                           ompi_pready_list_f,
                           (MPI_Fint *length, MPI_Fint *partitions, MPI_Fint *request, MPI_Fint *ierr),
                           (length, partitions, request, ierr) )
#endif
#endif

#if OPAL_HAVE_WEAK_ALIASES
#pragma weak MPI_PREADY_LIST = ompi_pready_list_f
#pragma weak mpi_pready_list = ompi_pready_list_f
#pragma weak mpi_pready_list_ = ompi_pready_list_f
#pragma weak mpi_pready_list__ = ompi_pready_list_f

#pragma weak MPI_Pready_list_f = ompi_pready_list_f
#pragma weak MPI_Pready_list_f08 = ompi_pready_list_f
#else
OMPI_GENERATE_WEAK_F77_BINDINGS (MPI_PREADY_LIST,
                           mpi_pready_list,
                           mpi_pready_list_,
                           mpi_pready_list__,
                           ompi_pready_list_f,
                           (MPI_Fint *length, MPI_Fint *partitions, MPI_Fint *request, MPI_Fint *ierr),
                           (length, partitions, request, ierr) )
#endif


static const char FUNC_NAME[] = "MPI_Pready_list_f";

void ompi_pready_list_f(MPI_Fint *length, MPI_Fint *partitions, MPI_Fint *request, MPI_Fint *ierr)
{
    int c_ierr;
    int c_length = OMPI_FINT_2_INT(*length);
    int *c_partitions = NULL;
    MPI_Request c_req = PMPI_Request_f2c(*request);

    if (c_length > 0) {
        c_partitions = (int *) malloc(sizeof(int) * c_length);
        if (NULL == c_partitions) {
            c_ierr = OMPI_ERRHANDLER_NOHANDLE_INVOKE(MPI_ERR_NO_MEM, FUNC_NAME);
            if (NULL != ierr) *ierr = OMPI_INT_2_FINT(c_ierr);
            return;
        }
        for (int i = 0; i < c_length; ++i) {
            c_partitions[i] = OMPI_FINT_2_INT(partitions[i]);
        }
    }

    c_ierr = PMPI_Pready_list(c_length, c_partitions, c_req);
    free(c_partitions);
    if (NULL != ierr) *ierr = OMPI_INT_2_FINT(c_ierr);
}
