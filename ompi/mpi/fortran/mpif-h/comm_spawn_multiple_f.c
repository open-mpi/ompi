/*
 * Copyright (c) 2004-2007 The Trustees of Indiana University and Indiana
 *                         University Research and Technology
 *                         Corporation.  All rights reserved.
 * Copyright (c) 2004-2005 The University of Tennessee and The University
 *                         of Tennessee Research Foundation.  All rights
 *                         reserved.
 * Copyright (c) 2004-2005 High Performance Computing Center Stuttgart,
 *                         University of Stuttgart.  All rights reserved.
 * Copyright (c) 2004-2005 The Regents of the University of California.
 *                         All rights reserved.
 * Copyright (c) 2010-2018 Cisco Systems, Inc.  All rights reserved
 * Copyright (c) 2015-2019 Research Organization for Information Science
 *                         and Technology (RIST).  All rights reserved.
 * Copyright (c) 2016      Los Alamos National Security, LLC. All rights
 *                         reserved.
 * Copyright (c) 2023-2026 Jeffrey M. Squyres.  All rights reserved.
 * Copyright (c) 2026      NVIDIA Corporation.  All rights reserved.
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
#include "ompi/mpi/fortran/base/fortran_base_strings.h"
#include "ompi/communicator/communicator.h"
#include "opal/util/argv.h"


#if OMPI_BUILD_MPI_PROFILING
#if OPAL_HAVE_WEAK_ALIASES
#pragma weak PMPI_COMM_SPAWN_MULTIPLE = ompi_comm_spawn_multiple_f
#pragma weak pmpi_comm_spawn_multiple = ompi_comm_spawn_multiple_f
#pragma weak pmpi_comm_spawn_multiple_ = ompi_comm_spawn_multiple_f
#pragma weak pmpi_comm_spawn_multiple__ = ompi_comm_spawn_multiple_f

#pragma weak PMPI_Comm_spawn_multiple_f = ompi_comm_spawn_multiple_f
#pragma weak PMPI_Comm_spawn_multiple_f08 = ompi_comm_spawn_multiple_f
#else
OMPI_GENERATE_F77_BINDINGS (PMPI_COMM_SPAWN_MULTIPLE,
                           pmpi_comm_spawn_multiple,
                           pmpi_comm_spawn_multiple_,
                           pmpi_comm_spawn_multiple__,
                           ompi_comm_spawn_multiple_f,
                           (MPI_Fint *count, char *array_of_commands, char *array_of_argv, MPI_Fint *array_of_maxprocs, MPI_Fint *array_of_info, MPI_Fint *root, MPI_Fint *comm, MPI_Fint *intercomm, MPI_Fint *array_of_errcodes, MPI_Fint *ierr, int cmd_string_len, int argv_string_len),
                           (count, array_of_commands, array_of_argv, array_of_maxprocs, array_of_info, root, comm, intercomm, array_of_errcodes, ierr, cmd_string_len, argv_string_len) )
#endif
#endif

#if OPAL_HAVE_WEAK_ALIASES
#pragma weak MPI_COMM_SPAWN_MULTIPLE = ompi_comm_spawn_multiple_f
#pragma weak mpi_comm_spawn_multiple = ompi_comm_spawn_multiple_f
#pragma weak mpi_comm_spawn_multiple_ = ompi_comm_spawn_multiple_f
#pragma weak mpi_comm_spawn_multiple__ = ompi_comm_spawn_multiple_f

#pragma weak MPI_Comm_spawn_multiple_f = ompi_comm_spawn_multiple_f
#pragma weak MPI_Comm_spawn_multiple_f08 = ompi_comm_spawn_multiple_f
#else
OMPI_GENERATE_WEAK_F77_BINDINGS (MPI_COMM_SPAWN_MULTIPLE,
                           mpi_comm_spawn_multiple,
                           mpi_comm_spawn_multiple_,
                           mpi_comm_spawn_multiple__,
                           ompi_comm_spawn_multiple_f,
                           (MPI_Fint *count, char *array_of_commands, char *array_of_argv, MPI_Fint *array_of_maxprocs, MPI_Fint *array_of_info, MPI_Fint *root, MPI_Fint *comm, MPI_Fint *intercomm, MPI_Fint *array_of_errcodes, MPI_Fint *ierr, int cmd_string_len, int argv_string_len),
                           (count, array_of_commands, array_of_argv, array_of_maxprocs, array_of_info, root, comm, intercomm, array_of_errcodes, ierr, cmd_string_len, argv_string_len) )
#endif


static const char FUNC_NAME[] = "MPI_Comm_spawn_multiple_f";

/* Report an error found before the C binding has validated comm: see
   OMPI_ERRHANDLER_INVOKE_OR_NOHANDLE. */
static void spawn_error(MPI_Comm c_comm, int rc, MPI_Fint *ierr)
{
    if (ompi_comm_invalid(c_comm)) {
        c_comm = NULL;
    }
    rc = OMPI_ERRHANDLER_INVOKE_OR_NOHANDLE(c_comm, rc, FUNC_NAME);
    if (NULL != ierr) *ierr = OMPI_INT_2_FINT(rc);
}

void ompi_comm_spawn_multiple_f(MPI_Fint *count, char *array_commands,
                                char *array_argv,
                                MPI_Fint *array_maxprocs,
                                MPI_Fint *array_info, MPI_Fint *root,
                                MPI_Fint *comm, MPI_Fint *intercomm,
                                MPI_Fint *array_errcds, MPI_Fint *ierr,
                                int cmd_string_len, int argv_string_len)
{
    MPI_Comm c_comm, c_new_comm;
    MPI_Info *c_info;
    int array_size, i, c_ierr;
    bool is_root;
    int *c_errs;
    char **c_array_commands;
    char ***c_array_argv;
    int __opal_attribute_unused__ maxprocs = 0;
    OMPI_ARRAY_NAME_DECL(array_maxprocs);
    OMPI_ARRAY_NAME_DECL(array_errcds);

    c_comm = PMPI_Comm_f2c(*comm);

    array_size = OMPI_FINT_2_INT(*count);

    /* array_of_commands, array_of_argv and array_of_info are significant
       only at the root, so other ranks need not supply real arrays:
       don't read them there.  (count and array_of_maxprocs are still
       converted on every rank, because the C binding uses them on every
       rank to size array_of_errcodes.)  If comm is invalid, convert
       everything and let the C binding report the bad communicator. */
    is_root = ompi_comm_invalid(c_comm) ||
        ompi_comm_rank(c_comm) == OMPI_FINT_2_INT(*root);

    /* It's allowed to have no argv. */

    if (OMPI_IS_FORTRAN_ARGVS_NULL(array_argv) || !is_root) {
        c_array_argv = MPI_ARGVS_NULL;
    } else {
        c_ierr = ompi_fortran_multiple_argvs_f2c(array_size, array_argv,
                                                 argv_string_len,
                                                 &c_array_argv);
        if (OMPI_SUCCESS != c_ierr) {
            spawn_error(c_comm, c_ierr, ierr);
            return;
        }
    }

    c_ierr = OMPI_SUCCESS;
    c_array_commands = NULL;
    c_info = NULL;
    if (is_root) {
        c_ierr = ompi_fortran_argv_count_f2c(array_commands, array_size,
                                             cmd_string_len, cmd_string_len,
                                             &c_array_commands);
        if (OMPI_SUCCESS == c_ierr && array_size > 0) {
            c_info = (MPI_Info *) malloc(array_size * sizeof(MPI_Info));
            if (NULL == c_info) {
                opal_argv_free(c_array_commands);
                c_ierr = OMPI_ERR_OUT_OF_RESOURCE;
            }
        }
    }
    if (OMPI_SUCCESS != c_ierr) {
        if (MPI_ARGVS_NULL != c_array_argv && NULL != c_array_argv) {
            for (i = 0; i < array_size; ++i) {
                opal_argv_free(c_array_argv[i]);
            }
            free(c_array_argv);
        }
        spawn_error(c_comm, c_ierr, ierr);
        return;
    }
    for (i = 0; NULL != c_info && i < array_size; ++i) {
        c_info[i] = PMPI_Info_f2c(array_info[i]);
    }

    OMPI_ARRAY_FINT_2_INT(array_maxprocs, array_size);

    /* It's allowed to ignore the errcodes */

    if (OMPI_IS_FORTRAN_ERRCODES_IGNORE(array_errcds)) {
        c_errs = MPI_ERRCODES_IGNORE;
    } else {
        for (i=0; i<array_size; i++) {
            maxprocs += OMPI_ARRAY_NAME_CONVERT(array_maxprocs)[i];
        }
        /* Seed the temporary from the caller's array rather than just
           allocating it: MPI_Comm_spawn_multiple leaves the error codes
           untouched when it fails a parameter check, and the copy back
           below cannot tell that case apart from a failure of the spawn
           itself, which does fill them in.  Starting from the caller's own
           values makes the copy back a no-op in the former case, so the
           caller's array survives unchanged the way it does when a Fortran
           INTEGER is the same size as a C int and no temporary is used at
           all. */
        OMPI_ARRAY_FINT_2_INT(array_errcds, maxprocs);
        c_errs = OMPI_ARRAY_NAME_CONVERT(array_errcds);
    }

    c_ierr = PMPI_Comm_spawn_multiple(OMPI_FINT_2_INT(*count),
                                     c_array_commands,
                                     c_array_argv,
                                     OMPI_ARRAY_NAME_CONVERT(array_maxprocs),
                                     c_info,
                                     OMPI_FINT_2_INT(*root),
                                     c_comm, &c_new_comm,
                                     c_errs);
    if (NULL != ierr) *ierr = OMPI_INT_2_FINT(c_ierr);

    if (MPI_SUCCESS == c_ierr) {
        *intercomm = PMPI_Comm_c2f(c_new_comm);
    }

    if (!OMPI_IS_FORTRAN_ERRCODES_IGNORE(array_errcds)) {
        OMPI_ARRAY_INT_2_FINT(array_errcds, maxprocs);
    }
    OMPI_ARRAY_FINT_2_INT_CLEANUP(array_maxprocs);

    opal_argv_free(c_array_commands);

    if (MPI_ARGVS_NULL != c_array_argv && NULL != c_array_argv) {
        for (i = 0; i < array_size; ++i) {
            opal_argv_free(c_array_argv[i]);
        }
        free(c_array_argv);
    }
    free(c_info);
}
