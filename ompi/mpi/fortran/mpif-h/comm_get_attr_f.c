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
 * Copyright (c) 2015-2017 Research Organization for Information Science
 *                         and Technology (RIST). All rights reserved.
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
#include "ompi/attribute/attribute.h"
#include "ompi/communicator/communicator.h"

#if OMPI_BUILD_MPI_PROFILING
#if OPAL_HAVE_WEAK_ALIASES
#pragma weak PMPI_COMM_GET_ATTR = ompi_comm_get_attr_f
#pragma weak pmpi_comm_get_attr = ompi_comm_get_attr_f
#pragma weak pmpi_comm_get_attr_ = ompi_comm_get_attr_f
#pragma weak pmpi_comm_get_attr__ = ompi_comm_get_attr_f

#pragma weak PMPI_Comm_get_attr_f = ompi_comm_get_attr_f
#pragma weak PMPI_Comm_get_attr_f08 = ompi_comm_get_attr_f
#else
OMPI_GENERATE_F77_BINDINGS (PMPI_COMM_GET_ATTR,
                           pmpi_comm_get_attr,
                           pmpi_comm_get_attr_,
                           pmpi_comm_get_attr__,
                           ompi_comm_get_attr_f,
                           (MPI_Fint *comm, MPI_Fint *comm_keyval, MPI_Aint *attribute_val, ompi_fortran_logical_t *flag, MPI_Fint *ierr),
                           (comm, comm_keyval, attribute_val, flag, ierr) )
#endif
#endif

#if OPAL_HAVE_WEAK_ALIASES
#pragma weak MPI_COMM_GET_ATTR = ompi_comm_get_attr_f
#pragma weak mpi_comm_get_attr = ompi_comm_get_attr_f
#pragma weak mpi_comm_get_attr_ = ompi_comm_get_attr_f
#pragma weak mpi_comm_get_attr__ = ompi_comm_get_attr_f

#pragma weak MPI_Comm_get_attr_f = ompi_comm_get_attr_f
#pragma weak MPI_Comm_get_attr_f08 = ompi_comm_get_attr_f
#else
OMPI_GENERATE_WEAK_F77_BINDINGS (MPI_COMM_GET_ATTR,
                           mpi_comm_get_attr,
                           mpi_comm_get_attr_,
                           mpi_comm_get_attr__,
                           ompi_comm_get_attr_f,
                           (MPI_Fint *comm, MPI_Fint *comm_keyval, MPI_Aint *attribute_val, ompi_fortran_logical_t *flag, MPI_Fint *ierr),
                           (comm, comm_keyval, attribute_val, flag, ierr) )
#endif

static const char FUNC_NAME[] = "MPI_Comm_get_attr_f";

void ompi_comm_get_attr_f(MPI_Fint *comm, MPI_Fint *comm_keyval,
                          MPI_Aint *attribute_val, ompi_fortran_logical_t *flag,
                          MPI_Fint *ierr)
{
    int c_ierr;
    MPI_Comm c_comm = PMPI_Comm_f2c(*comm);
    int c_keyval = OMPI_FINT_2_INT(*comm_keyval);
    OMPI_LOGICAL_NAME_DECL(flag);

    if (MPI_PARAM_CHECK) {
        OMPI_ERR_INIT_FINALIZE(FUNC_NAME);
        if (ompi_comm_invalid(c_comm)) {
            c_ierr = OMPI_ERRHANDLER_NOHANDLE_INVOKE(MPI_ERR_COMM, FUNC_NAME);
            if (NULL != ierr) *ierr = OMPI_INT_2_FINT(c_ierr);
            return;
        }
        if (MPI_KEYVAL_INVALID == c_keyval) {
            c_ierr = OMPI_ERRHANDLER_INVOKE(c_comm, MPI_ERR_KEYVAL, FUNC_NAME);
            if (NULL != ierr) *ierr = OMPI_INT_2_FINT(c_ierr);
            return;
        }
    }

    /* This stuff is very confusing.  Be sure to see the comment at
       the top of src/attributes/attributes.c. */

    c_ierr = ompi_attr_get_aint(c_comm->c_keyhash, c_keyval,
                                attribute_val,
                                OMPI_LOGICAL_SINGLE_NAME_CONVERT(flag));
    if (OMPI_SUCCESS != c_ierr) {
        c_ierr = OMPI_ERRHANDLER_INVOKE(c_comm, MPI_ERR_OTHER, FUNC_NAME);
    }
    if (NULL != ierr) *ierr = OMPI_INT_2_FINT(c_ierr);

    OMPI_SINGLE_INT_2_LOGICAL(flag);
}
