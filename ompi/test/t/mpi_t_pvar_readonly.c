/* -*- Mode: C; c-basic-offset:4 ; indent-tabs-mode:nil -*- */
/*
 * Copyright (c) 2026      Jeffrey M. Squyres.  All rights reserved.
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 * SPDX-License-Identifier: BSD-3-Clause-Open-MPI
 *
 * Singleton regression test for read-only performance variables.
 *
 * MPI-5.0 sec. 15.3.7: a read-only variable "can only be read", and
 * MPI_T_pvar_write and MPI_T_pvar_reset return MPI_T_ERR_PVAR_NO_WRITE
 * when the variable cannot be changed.  MPI_T_pvar_write returned
 * MPI_T_ERR_INVALID instead, and MPI_T_pvar_reset reset a read-only
 * counter, aggregate, timer, or running watermark, although
 * MPI_T_pvar_readreset already refused it.  MPI_T_pvar_reset with
 * MPI_T_PVAR_ALL_HANDLES must still succeed, ignoring read-only
 * variables.
 *
 * Open MPI's read-only counters that can be started and stopped come
 * from the monitoring component, so enable it.  It needs no launcher,
 * so this runs as a 'make check' singleton.
 */

#include <mpi.h>
#include <stdio.h>
#include <stdlib.h>

#define NAME_LEN 256

static int failures = 0;

static void expect(const char *what, int cond)
{
    if (cond) {
        printf("PASS: %s\n", what);
    } else {
        ++failures;
        printf("FAIL: %s\n", what);
    }
}

static int is_sum_class(int var_class)
{
    return MPI_T_PVAR_CLASS_COUNTER == var_class
        || MPI_T_PVAR_CLASS_AGGREGATE == var_class
        || MPI_T_PVAR_CLASS_TIMER == var_class;
}

int main(int argc, char **argv)
{
    int provided = 0, num_pvar = 0, index = -1;
    char name[NAME_LEN];
    MPI_Comm world = MPI_COMM_WORLD;
    void *obj = NULL;

    setenv("OMPI_MCA_pml_monitoring_enable", "1", 1);
    MPI_Init(&argc, &argv);
    MPI_T_init_thread(MPI_THREAD_SINGLE, &provided);

    /* Find a read-only counter, aggregate, or timer that can be started,
       bound to no object or to a communicator. */
    MPI_T_pvar_get_num(&num_pvar);
    for (int i = 0; i < num_pvar && index < 0; ++i) {
        int name_len = NAME_LEN, desc_len = 0, verbosity, var_class, bind;
        int readonly, continuous, atomic;
        MPI_Datatype datatype;
        MPI_T_enum enumtype;
        if (MPI_SUCCESS != MPI_T_pvar_get_info(i, name, &name_len, &verbosity,
                                               &var_class, &datatype, &enumtype,
                                               NULL, &desc_len, &bind, &readonly,
                                               &continuous, &atomic)) {
            continue;
        }
        if (!readonly || continuous || !is_sum_class(var_class)) {
            continue;
        }
        if (MPI_T_BIND_NO_OBJECT == bind) {
            obj = NULL;
        } else if (MPI_T_BIND_MPI_COMM == bind) {
            obj = &world;
        } else {
            continue;
        }
        index = i;
    }

    if (index < 0) {
        /* Monitoring is a common component and may not be part of this
           build at all. */
        printf("RESULT: SKIP (no read-only counter that can be started)\n");
        MPI_T_finalize();
        MPI_Finalize();
        return 77;
    }
    printf("using read-only performance variable %s\n", name);

    MPI_T_pvar_session session = MPI_T_PVAR_SESSION_NULL;
    MPI_T_pvar_handle handle = MPI_T_PVAR_HANDLE_NULL;
    int count = 0;
    unsigned long long *value = NULL;

    expect("session_create",
           MPI_SUCCESS == MPI_T_pvar_session_create(&session));
    expect("handle_alloc",
           MPI_SUCCESS == MPI_T_pvar_handle_alloc(session, index, obj, &handle,
                                                  &count));
    value = calloc((size_t) count + 1, sizeof(*value));
    expect("start", MPI_SUCCESS == MPI_T_pvar_start(session, handle));
    expect("read", MPI_SUCCESS == MPI_T_pvar_read(session, handle, value));
    expect("write returns MPI_T_ERR_PVAR_NO_WRITE",
           MPI_T_ERR_PVAR_NO_WRITE == MPI_T_pvar_write(session, handle, value));
    expect("reset returns MPI_T_ERR_PVAR_NO_WRITE",
           MPI_T_ERR_PVAR_NO_WRITE == MPI_T_pvar_reset(session, handle));
    expect("reset of MPI_T_PVAR_ALL_HANDLES ignores it",
           MPI_SUCCESS == MPI_T_pvar_reset(session, MPI_T_PVAR_ALL_HANDLES));
    expect("stop", MPI_SUCCESS == MPI_T_pvar_stop(session, handle));
    expect("handle_free",
           MPI_SUCCESS == MPI_T_pvar_handle_free(session, &handle));
    expect("session_free", MPI_SUCCESS == MPI_T_pvar_session_free(&session));
    free(value);

    MPI_T_finalize();
    MPI_Finalize();

    printf("RESULT: %s\n", 0 == failures ? "PASS" : "FAIL");
    return 0 == failures ? 0 : 1;
}
