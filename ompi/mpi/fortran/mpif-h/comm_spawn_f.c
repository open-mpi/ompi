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
 * Copyright (c) 2026      NVIDIA Corporation.  All rights reserved.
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
#include "ompi/mpi/fortran/base/fortran_base_strings.h"
#include "ompi/communicator/communicator.h"
#include "opal/util/argv.h"

#if OMPI_BUILD_MPI_PROFILING
#if OPAL_HAVE_WEAK_ALIASES
#pragma weak PMPI_COMM_SPAWN = ompi_comm_spawn_f
#pragma weak pmpi_comm_spawn = ompi_comm_spawn_f
#pragma weak pmpi_comm_spawn_ = ompi_comm_spawn_f
#pragma weak pmpi_comm_spawn__ = ompi_comm_spawn_f

#pragma weak PMPI_Comm_spawn_f = ompi_comm_spawn_f
#pragma weak PMPI_Comm_spawn_f08 = ompi_comm_spawn_f
#else
OMPI_GENERATE_F77_BINDINGS (PMPI_COMM_SPAWN,
                            pmpi_comm_spawn,
                            pmpi_comm_spawn_,
                            pmpi_comm_spawn__,
                            ompi_comm_spawn_f,
                            (char *command, char *argv, MPI_Fint *maxprocs, MPI_Fint *info, MPI_Fint *root, MPI_Fint *comm, MPI_Fint *intercomm, MPI_Fint *array_of_errcodes, MPI_Fint *ierr, int cmd_len, int string_len),
                            (command, argv, maxprocs, info, root, comm, intercomm, array_of_errcodes, ierr, cmd_len, string_len) )
#endif
#endif

#if OPAL_HAVE_WEAK_ALIASES
#pragma weak MPI_COMM_SPAWN = ompi_comm_spawn_f
#pragma weak mpi_comm_spawn = ompi_comm_spawn_f
#pragma weak mpi_comm_spawn_ = ompi_comm_spawn_f
#pragma weak mpi_comm_spawn__ = ompi_comm_spawn_f

#pragma weak MPI_Comm_spawn_f = ompi_comm_spawn_f
#pragma weak MPI_Comm_spawn_f08 = ompi_comm_spawn_f
#else
OMPI_GENERATE_WEAK_F77_BINDINGS (MPI_COMM_SPAWN,
                            mpi_comm_spawn,
                            mpi_comm_spawn_,
                            mpi_comm_spawn__,
                            ompi_comm_spawn_f,
                            (char *command, char *argv, MPI_Fint *maxprocs, MPI_Fint *info, MPI_Fint *root, MPI_Fint *comm, MPI_Fint *intercomm, MPI_Fint *array_of_errcodes, MPI_Fint *ierr, int cmd_len, int string_len),
                            (command, argv, maxprocs, info, root, comm, intercomm, array_of_errcodes, ierr, cmd_len, string_len) )
#endif


static const char FUNC_NAME[] = "MPI_Comm_spawn_f";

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

void ompi_comm_spawn_f(char *command, char *argv, MPI_Fint *maxprocs,
                       MPI_Fint *info, MPI_Fint *root, MPI_Fint *comm,
                       MPI_Fint *intercomm, MPI_Fint *array_of_errcodes,
                       MPI_Fint *ierr, int cmd_len, int string_len)
{
    MPI_Comm c_comm, c_new_comm;
    MPI_Info c_info;
    int c_ierr;
    int *c_errs;
    char **c_argv;
    char *c_command;
    OMPI_ARRAY_NAME_DECL(array_of_errcodes);

    c_comm = PMPI_Comm_f2c(*comm);
    c_info = PMPI_Info_f2c(*info);
    c_ierr = ompi_fortran_string_f2c(command, cmd_len, &c_command);
    if (OMPI_SUCCESS != c_ierr) {
        spawn_error(c_comm, c_ierr, ierr);
        return;
    }

    /* It's allowed to have no argv.  argv is significant only at the
       root, so other ranks need not terminate it with a blank string:
       don't scan it there. */

    if (OMPI_IS_FORTRAN_ARGV_NULL(argv) ||
        (!ompi_comm_invalid(c_comm) &&
         ompi_comm_rank(c_comm) != OMPI_FINT_2_INT(*root))) {
        c_argv = MPI_ARGV_NULL;
    } else {
        c_ierr = ompi_fortran_argv_blank_f2c(argv, string_len, string_len,
                                             &c_argv);
        if (OMPI_SUCCESS != c_ierr) {
            free(c_command);
            spawn_error(c_comm, c_ierr, ierr);
            return;
        }
    }

    /* It's allowed to ignore the errcodes */

    if (OMPI_IS_FORTRAN_ERRCODES_IGNORE(array_of_errcodes)) {
        c_errs = MPI_ERRCODES_IGNORE;
    } else {
        /* Seed the temporary from the caller's array rather than just
           allocating it: MPI_Comm_spawn leaves the error codes untouched
           when it fails a parameter check, and the copy back below cannot
           tell that case apart from a failure of the spawn itself, which
           does fill them in.  Starting from the caller's own values makes
           the copy back a no-op in the former case, so the caller's array
           survives unchanged the way it does when a Fortran INTEGER is
           the same size as a C int and no temporary is used at all. */
        OMPI_ARRAY_FINT_2_INT(array_of_errcodes, OMPI_FINT_2_INT(*maxprocs));
        c_errs = OMPI_ARRAY_NAME_CONVERT(array_of_errcodes);
    }

    c_ierr = PMPI_Comm_spawn(c_command, c_argv,
                            OMPI_FINT_2_INT(*maxprocs),
                            c_info,
                            OMPI_FINT_2_INT(*root),
                            c_comm, &c_new_comm, c_errs);
    if (NULL != ierr) *ierr = OMPI_INT_2_FINT(c_ierr);

    if (MPI_SUCCESS == c_ierr) {
        *intercomm = PMPI_Comm_c2f(c_new_comm);
    }
    free(c_command);
    if (MPI_ARGV_NULL != c_argv && NULL != c_argv) {
        opal_argv_free(c_argv);
    }
    if (!OMPI_IS_FORTRAN_ERRCODES_IGNORE(array_of_errcodes)) {
        OMPI_ARRAY_INT_2_FINT(array_of_errcodes, OMPI_FINT_2_INT(*maxprocs));
    }
}

