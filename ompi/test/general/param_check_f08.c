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
 * Lets the Fortran tests ask whether MPI parameter checking is on.  Many
 * invalid arguments (e.g. MPI_COMM_NULL, or an out-of-range handle) are
 * detected only by the parameter checks; with checking off, at configure
 * time (--with-mpi-param-check=never) or at run time (mpi_param_check=0),
 * such calls may crash.  The tests skip those checks when this returns 0.
 *
 * MPI_T has no Fortran bindings, so the tests cannot read the
 * mpi_param_check control variable themselves.  This uses only the
 * public MPI interface, so that the tests in ompi/test/mpirun, which are
 * built with the installed wrapper compilers, can use it too.  If the
 * variable cannot be read, it returns 1, so that the checks run.
 *
 * Call it after MPI_Init.
 */

#include <stdbool.h>

#include <mpi.h>

int ompitest_param_check(void);

int ompitest_param_check(void)
{
    int on = 1;
    int provided, index, count, name_len = 0, desc_len = 0, verbosity, bind,
        scope;
    MPI_Datatype datatype;
    MPI_T_enum enumtype;
    MPI_T_cvar_handle handle;

    if (MPI_SUCCESS != MPI_T_init_thread(MPI_THREAD_SINGLE, &provided)) {
        return on;
    }
    if (MPI_SUCCESS == MPI_T_cvar_get_index("mpi_param_check", &index)
        && MPI_SUCCESS == MPI_T_cvar_get_info(index, NULL, &name_len,
                                              &verbosity, &datatype,
                                              &enumtype, NULL, &desc_len,
                                              &bind, &scope)
        && MPI_SUCCESS == MPI_T_cvar_handle_alloc(index, NULL, &handle,
                                                  &count)) {
        if (MPI_C_BOOL == datatype) {
            bool value = true;
            if (MPI_SUCCESS == MPI_T_cvar_read(handle, &value)) {
                on = value ? 1 : 0;
            }
        } else if (MPI_INT == datatype) {
            int value = 1;
            if (MPI_SUCCESS == MPI_T_cvar_read(handle, &value)) {
                on = (0 != value) ? 1 : 0;
            }
        }
        MPI_T_cvar_handle_free(&handle);
    }
    MPI_T_finalize();
    return on;
}
