/*
 * Copyright (c) 2026      Hewlett Packard Enterprise Development LP.
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 * SPDX-License-Identifier: BSD-3-Clause-Open-MPI
 */

/*
 * Exercise repeated frees of a communicator keyval while attributes
 * attached to MPI_COMM_SELF still retain it.  This test uses singleton
 * MPI_Init and does not require an MPI launcher.
 */

#include "ompi_config.h"

#include "support.h"

#include "mpi.h"

static int delete_calls = 0;
static int callback_free_rc = MPI_SUCCESS;
static int callback_keyval_invalid = 0;

static int delete_fn(MPI_Comm comm, int keyval, void *attr, void *extra)
{
    (void) comm;
    (void) attr;
    (void) extra;

    callback_free_rc = MPI_Comm_free_keyval(&keyval);
    callback_keyval_invalid = (MPI_KEYVAL_INVALID == keyval);
    ++delete_calls;
    return MPI_SUCCESS;
}

int main(int argc, char *argv[])
{
    test_init("keyval free reference");

    int rc = MPI_Init(&argc, &argv);
    test_verify("MPI_Init succeeds", MPI_SUCCESS == rc);
    if (MPI_SUCCESS != rc) {
        return test_finalize();
    }

    int keyval = MPI_KEYVAL_INVALID;
    rc = MPI_Comm_create_keyval(MPI_COMM_NULL_COPY_FN, delete_fn,
                                &keyval, NULL);
    test_verify("Comm_create_keyval succeeds", MPI_SUCCESS == rc);
    if (MPI_SUCCESS != rc) {
        MPI_Finalize();
        return test_finalize();
    }

    int saved_keyval = keyval;
    int key = keyval;
    int value = 42;
    MPI_Comm dup = MPI_COMM_NULL;

    rc = MPI_Comm_dup(MPI_COMM_SELF, &dup);
    test_verify("Comm_dup succeeds", MPI_SUCCESS == rc);
    if (MPI_SUCCESS != rc) {
        MPI_Comm_free_keyval(&keyval);
        MPI_Finalize();
        return test_finalize();
    }

    rc = MPI_Comm_set_attr(MPI_COMM_SELF, key, &value);
    test_verify("setting attribute on MPI_COMM_SELF succeeds", MPI_SUCCESS == rc);
    rc = MPI_Comm_set_attr(dup, key, &value);
    test_verify("setting attribute on duplicate succeeds", MPI_SUCCESS == rc);

    /* The delete callback releases the keyval's creation reference. */
    rc = MPI_Comm_free(&dup);
    test_verify("freeing duplicate succeeds", MPI_SUCCESS == rc);
    test_verify("first delete callback ran", 1 == delete_calls);
    test_verify("callback free succeeds", MPI_SUCCESS == callback_free_rc);
    test_verify("callback keyval is invalidated", callback_keyval_invalid);

    /* These copies must not release the references owned by the remaining
     * attribute on MPI_COMM_SELF. */
    rc = MPI_Comm_free_keyval(&keyval);
    test_verify("freeing keyval copy succeeds", MPI_SUCCESS == rc);
    test_verify("keyval argument is invalidated", MPI_KEYVAL_INVALID == keyval);

    rc = MPI_Comm_free_keyval(&saved_keyval);
    test_verify("freeing saved keyval copy succeeds", MPI_SUCCESS == rc);
    test_verify("saved keyval argument is invalidated",
                MPI_KEYVAL_INVALID == saved_keyval);

    void *attr = NULL;
    int flag = 0;
    rc = MPI_Comm_get_attr(MPI_COMM_SELF, key, &attr, &flag);
    test_verify("remaining attribute is still accessible",
                MPI_SUCCESS == rc && flag && &value == attr);

    /* The remaining attribute owns the last reference; removing it must
     * invoke the callback and destroy the keyval. */
    callback_free_rc = MPI_ERR_OTHER;
    callback_keyval_invalid = 0;
    rc = MPI_Comm_delete_attr(MPI_COMM_SELF, key);
    test_verify("deleting remaining attribute succeeds", MPI_SUCCESS == rc);
    test_verify("both delete callbacks ran", 2 == delete_calls);
    test_verify("repeated free from second callback succeeds",
                MPI_SUCCESS == callback_free_rc);
    test_verify("second callback keyval is invalidated", callback_keyval_invalid);

    rc = MPI_Finalize();
    test_verify("MPI_Finalize succeeds", MPI_SUCCESS == rc);

    return test_finalize();
}
