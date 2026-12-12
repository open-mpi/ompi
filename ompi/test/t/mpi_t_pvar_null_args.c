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
 * Singleton regression test for null and foreign performance variable
 * sessions and handles.
 *
 * MPI_T_pvar_start, MPI_T_pvar_stop, and MPI_T_pvar_reset dereferenced
 * the session (for MPI_T_PVAR_ALL_HANDLES) or the handle without
 * checking it, and MPI_T_pvar_handle_alloc dereferenced the session, so
 * MPI_T_PVAR_SESSION_NULL or MPI_T_PVAR_HANDLE_NULL crashed the
 * process.  They must return MPI_T_ERR_INVALID_SESSION for a null
 * session, and MPI_T_ERR_INVALID_HANDLE for a null handle or one that
 * belongs to another session (MPI-5.0 sec. 15.3.7).
 *
 * MPI_T_pvar_read, MPI_T_pvar_write, MPI_T_pvar_readreset, and
 * MPI_T_pvar_handle_free must do the same.  The first three returned
 * MPI_T_ERR_INVALID_HANDLE for a null session, and the last ignored the
 * session, so it freed a handle of another session.
 *
 * Needs only MPI_T_init_thread, so it runs as a 'make check' singleton.
 */

#include <mpi.h>
#include <stdio.h>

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

/* Wrappers that give the functions that take a buffer, or a pointer to
   the handle, the same signature as the others.  The calls must fail
   before they use the buffer. */
static int pvar_read(MPI_T_pvar_session session, MPI_T_pvar_handle handle)
{
    return MPI_T_pvar_read(session, handle, NULL);
}

static int pvar_write(MPI_T_pvar_session session, MPI_T_pvar_handle handle)
{
    return MPI_T_pvar_write(session, handle, NULL);
}

static int pvar_readreset(MPI_T_pvar_session session, MPI_T_pvar_handle handle)
{
    return MPI_T_pvar_readreset(session, handle, NULL);
}

static int pvar_handle_free(MPI_T_pvar_session session, MPI_T_pvar_handle handle)
{
    return MPI_T_pvar_handle_free(session, &handle);
}

typedef int (*pvar_op_fn)(MPI_T_pvar_session, MPI_T_pvar_handle);

static const struct {
    const char *name;
    pvar_op_fn fn;
} ops[] = {
    { "MPI_T_pvar_start", MPI_T_pvar_start },
    { "MPI_T_pvar_stop", MPI_T_pvar_stop },
    { "MPI_T_pvar_reset", MPI_T_pvar_reset },
    { "MPI_T_pvar_read", pvar_read },
    { "MPI_T_pvar_write", pvar_write },
    { "MPI_T_pvar_readreset", pvar_readreset },
    { "MPI_T_pvar_handle_free", pvar_handle_free },
};

int main(void)
{
    int provided = 0, num_pvar = 0, index = -1, count = 0;
    char what[NAME_LEN + 64];
    MPI_T_pvar_session session = MPI_T_PVAR_SESSION_NULL;
    MPI_T_pvar_session other = MPI_T_PVAR_SESSION_NULL;
    MPI_T_pvar_handle handle = MPI_T_PVAR_HANDLE_NULL;

    if (MPI_SUCCESS != MPI_T_init_thread(MPI_THREAD_SINGLE, &provided)) {
        printf("RESULT: FAIL (MPI_T_init_thread)\n");
        return 1;
    }
    MPI_T_pvar_get_num(&num_pvar);

    /* Any variable bound to no object will do for a real handle. */
    for (int i = 0; i < num_pvar && index < 0; ++i) {
        char name[NAME_LEN];
        int name_len = NAME_LEN, desc_len = 0, verbosity, var_class, bind;
        int readonly, continuous, atomic;
        MPI_Datatype datatype;
        MPI_T_enum enumtype;
        if (MPI_SUCCESS == MPI_T_pvar_get_info(i, name, &name_len, &verbosity,
                                               &var_class, &datatype, &enumtype,
                                               NULL, &desc_len, &bind, &readonly,
                                               &continuous, &atomic)
            && MPI_T_BIND_NO_OBJECT == bind) {
            index = i;
        }
    }

    expect("MPI_T_pvar_handle_alloc on MPI_T_PVAR_SESSION_NULL",
           MPI_T_ERR_INVALID_SESSION
               == MPI_T_pvar_handle_alloc(MPI_T_PVAR_SESSION_NULL,
                                          index < 0 ? 0 : index, NULL,
                                          &handle, &count));

    expect("session_create", MPI_SUCCESS == MPI_T_pvar_session_create(&session));
    expect("session_create (second)",
           MPI_SUCCESS == MPI_T_pvar_session_create(&other));
    if (index >= 0) {
        expect("handle_alloc",
               MPI_SUCCESS == MPI_T_pvar_handle_alloc(session, index, NULL,
                                                      &handle, &count));
    } else {
        printf("no performance variable bound to no object; not checking "
               "a handle of another session\n");
    }

    for (size_t i = 0; i < sizeof(ops) / sizeof(ops[0]); ++i) {
        snprintf(what, sizeof(what), "%s on MPI_T_PVAR_SESSION_NULL",
                 ops[i].name);
        expect(what, MPI_T_ERR_INVALID_SESSION
                         == ops[i].fn(MPI_T_PVAR_SESSION_NULL,
                                      MPI_T_PVAR_ALL_HANDLES));
        snprintf(what, sizeof(what), "%s on MPI_T_PVAR_HANDLE_NULL",
                 ops[i].name);
        expect(what, MPI_T_ERR_INVALID_HANDLE
                         == ops[i].fn(session, MPI_T_PVAR_HANDLE_NULL));
        if (MPI_T_PVAR_HANDLE_NULL != handle) {
            snprintf(what, sizeof(what), "%s on a handle of another session",
                     ops[i].name);
            expect(what, MPI_T_ERR_INVALID_HANDLE == ops[i].fn(other, handle));
        }
    }

    if (MPI_T_PVAR_HANDLE_NULL != handle) {
        expect("handle_free",
               MPI_SUCCESS == MPI_T_pvar_handle_free(session, &handle));
    }
    expect("session_free", MPI_SUCCESS == MPI_T_pvar_session_free(&session));
    expect("session_free (second)",
           MPI_SUCCESS == MPI_T_pvar_session_free(&other));
    MPI_T_finalize();

    printf("RESULT: %s\n", 0 == failures ? "PASS" : "FAIL");
    return 0 == failures ? 0 : 1;
}
