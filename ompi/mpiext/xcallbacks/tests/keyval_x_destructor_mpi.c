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
 * Test program for keyval destructors that call back into MPI.
 *
 * The destructor passed to MPIX_{Comm,Type,Win}_create_keyval_x may
 * call MPI routines (e.g., to free other MPI objects tied to its
 * extra_state).  This must work under MPI_THREAD_MULTIPLE, so the
 * destructor must not be run while Open MPI holds its internal
 * attribute lock.
 *
 * Verifies, under MPI_THREAD_MULTIPLE, that a destructor that calls
 * MPI attribute routines completes when the keyval is destroyed:
 * 1. By MPI_{Comm,Type,Win}_free_keyval (no attributes use the keyval)
 * 2. By MPI_Comm_free, after the keyval was freed
 * 3. By MPI_Type_free, after the keyval was freed
 * 4. By MPI_Win_free, after the keyval was freed
 */

#include <stdio.h>
#include <stdlib.h>
#include "mpi.h"
#include "mpi-ext.h"

/* Extra state structure to track destructor invocations */
typedef struct {
    int magic;               /* Signature to verify correct state pointer */
    int destructor_called;   /* Number of times destructor ran */
    int mpi_ok;              /* Set if the MPI calls in the destructor worked */
} extra_state_t;

#define STATE_MAGIC 0xABCDEF02

/* Destructor callback - calls back into MPI */
static void my_destructor(void *extra_state)
{
    extra_state_t *state = (extra_state_t *)extra_state;
    int *tag_ub = NULL;
    int flag = 0;
    int inner_keyval = MPI_KEYVAL_INVALID;

    if (NULL == state || STATE_MAGIC != state->magic) {
        fprintf(stderr, "Destructor got a bad extra_state pointer\n");
        MPI_Abort(MPI_COMM_WORLD, 1);
    }

    state->destructor_called++;

    /* Each of these calls takes the attribute lock */
    if (MPI_SUCCESS == MPI_Comm_get_attr(MPI_COMM_WORLD, MPI_TAG_UB,
                                         &tag_ub, &flag) &&
        flag && NULL != tag_ub &&
        MPI_SUCCESS == MPI_Comm_create_keyval(MPI_COMM_NULL_COPY_FN,
                                              MPI_COMM_NULL_DELETE_FN,
                                              &inner_keyval, NULL) &&
        MPI_SUCCESS == MPI_Comm_free_keyval(&inner_keyval)) {
        state->mpi_ok = 1;
    }
}

static void init_state(extra_state_t *state)
{
    state->magic = STATE_MAGIC;
    state->destructor_called = 0;
    state->mpi_ok = 0;
}

static int check_state(int rank, const char *test, extra_state_t *state,
                       int expected)
{
    if (expected != state->destructor_called ||
        (expected && !state->mpi_ok)) {
        fprintf(stderr, "Rank %d: %s: destructor_called = %d (expected %d), "
                "mpi_ok = %d\n",
                rank, test, state->destructor_called, expected,
                state->mpi_ok);
        return 1;
    }
    return 0;
}

int main(int argc, char **argv)
{
    int rank, provided, errors = 0;
    int keyval = MPI_KEYVAL_INVALID;
    extra_state_t state;
    MPI_Comm dup_comm = MPI_COMM_NULL;
    MPI_Datatype dup_type = MPI_DATATYPE_NULL;
    MPI_Win win = MPI_WIN_NULL;

    MPI_Init_thread(&argc, &argv, MPI_THREAD_MULTIPLE, &provided);
    MPI_Comm_rank(MPI_COMM_WORLD, &rank);
    if (MPI_THREAD_MULTIPLE != provided && 0 == rank) {
        printf("Warning: MPI_THREAD_MULTIPLE not provided; the threaded "
               "code path is not being tested\n");
    }

    /* Test 1: Destructor runs from MPI_{Comm,Type,Win}_free_keyval */
    init_state(&state);
    MPIX_Comm_create_keyval_x(MPI_COMM_NULL_COPY_FN, MPI_COMM_NULL_DELETE_FN,
                              my_destructor, &keyval, &state);
    MPI_Comm_free_keyval(&keyval);
    errors += check_state(rank, "MPI_Comm_free_keyval", &state, 1);

    init_state(&state);
    MPIX_Type_create_keyval_x(MPI_TYPE_NULL_COPY_FN, MPI_TYPE_NULL_DELETE_FN,
                              my_destructor, &keyval, &state);
    MPI_Type_free_keyval(&keyval);
    errors += check_state(rank, "MPI_Type_free_keyval", &state, 1);

    init_state(&state);
    MPIX_Win_create_keyval_x(MPI_WIN_NULL_COPY_FN, MPI_WIN_NULL_DELETE_FN,
                             my_destructor, &keyval, &state);
    MPI_Win_free_keyval(&keyval);
    errors += check_state(rank, "MPI_Win_free_keyval", &state, 1);

    /* Test 2: Destructor runs from MPI_Comm_free, which deletes the
       last attribute using the (already freed) keyval */
    init_state(&state);
    MPIX_Comm_create_keyval_x(MPI_COMM_NULL_COPY_FN, MPI_COMM_NULL_DELETE_FN,
                              my_destructor, &keyval, &state);
    MPI_Comm_dup(MPI_COMM_WORLD, &dup_comm);
    MPI_Comm_set_attr(dup_comm, keyval, NULL);
    MPI_Comm_free_keyval(&keyval);
    errors += check_state(rank, "MPI_Comm_free_keyval (in use)", &state, 0);
    MPI_Comm_free(&dup_comm);
    errors += check_state(rank, "MPI_Comm_free", &state, 1);

    /* Test 3: Same, via MPI_Type_free */
    init_state(&state);
    MPIX_Type_create_keyval_x(MPI_TYPE_NULL_COPY_FN, MPI_TYPE_NULL_DELETE_FN,
                              my_destructor, &keyval, &state);
    MPI_Type_dup(MPI_INT, &dup_type);
    MPI_Type_set_attr(dup_type, keyval, NULL);
    MPI_Type_free_keyval(&keyval);
    errors += check_state(rank, "MPI_Type_free_keyval (in use)", &state, 0);
    MPI_Type_free(&dup_type);
    errors += check_state(rank, "MPI_Type_free", &state, 1);

    /* Test 4: Same, via MPI_Win_free */
    init_state(&state);
    MPIX_Win_create_keyval_x(MPI_WIN_NULL_COPY_FN, MPI_WIN_NULL_DELETE_FN,
                             my_destructor, &keyval, &state);
    MPI_Win_create(NULL, 0, 1, MPI_INFO_NULL, MPI_COMM_SELF, &win);
    MPI_Win_set_attr(win, keyval, NULL);
    MPI_Win_free_keyval(&keyval);
    errors += check_state(rank, "MPI_Win_free_keyval (in use)", &state, 0);
    MPI_Win_free(&win);
    errors += check_state(rank, "MPI_Win_free", &state, 1);

    MPI_Finalize();

    if (0 == errors && 0 == rank) {
        printf("keyval_x_destructor_mpi test: PASSED\n");
    }

    return (0 == errors) ? 0 : 1;
}
