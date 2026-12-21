/* -*- Mode: C; c-basic-offset:4 ; indent-tabs-mode:nil -*- */
/*
 * Copyright (c) 2026      Technical University of Munich. All rights reserved.
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 */

/*
 * The mpif.h / "use mpi" bindings of Dynamic Processes with Process Sets
 * (DPP), see ompi/mpi/c/dpp.c. MPI_SESSION_IPSETOP writes the comma
 * separated output process sets into the character variable output_psets
 * once the request completes, padded with blanks.
 */

#include "ompi_config.h"

#include "ompi/mpi/fortran/mpif-h/bindings.h"
#include "ompi/mpi/fortran/base/fortran_base_strings.h"
#include "ompi/constants.h"
#include "ompi/errhandler/errhandler.h"
#include "ompi/instance/instance_dpp.h"

static void dpp_set_ierr (MPI_Fint *ierr, int rc)
{
    if (NULL != ierr) {
        *ierr = OMPI_INT_2_FINT(rc);
    }
}

/* MPI_Session_Ipsetop */

OMPI_GENERATE_F77_BINDINGS(MPI_SESSION_IPSETOP,
                           mpi_session_ipsetop,
                           mpi_session_ipsetop_,
                           mpi_session_ipsetop__,
                           ompi_session_ipsetop_f,
                           (MPI_Fint *session, MPI_Fint *pset_op, char *input_psets,
                            MPI_Fint *col_info, char *output_psets, MPI_Fint *output_size,
                            MPI_Fint *request, MPI_Fint *ierr, int input_len, int output_len),
                           (session, pset_op, input_psets, col_info, output_psets, output_size,
                            request, ierr, input_len, output_len))

void ompi_session_ipsetop_f (MPI_Fint *session, MPI_Fint *pset_op, char *input_psets,
                             MPI_Fint *col_info, char *output_psets, MPI_Fint *output_size,
                             MPI_Fint *request, MPI_Fint *ierr, int input_len, int output_len)
{
    MPI_Session c_session = PMPI_Session_f2c(*session);
    int size = OMPI_FINT_2_INT(*output_size), rc;
    char *c_input = NULL;
    MPI_Request c_request;

#if OMPI_SIZEOF_FORTRAN_INTEGER != SIZEOF_INT
    /* the type is written when the request completes */
    rc = OMPI_ERRHANDLER_INVOKE(c_session, MPI_ERR_UNSUPPORTED_OPERATION, "MPI_SESSION_IPSETOP");
    dpp_set_ierr (ierr, rc);
    return;
#endif
    if (0 > size || size > output_len) {
        size = output_len;
    }
    rc = ompi_fortran_string_f2c (input_psets, input_len, &c_input);
    if (OMPI_SUCCESS == rc) {
        rc = ompi_instance_ipsetop (c_session, (int *) pset_op, c_input,
                                    PMPI_Info_f2c(*col_info), output_psets, size, true,
                                    &c_request);
    }
    free (c_input);
    if (OMPI_SUCCESS != rc) {
        rc = OMPI_ERRHANDLER_INVOKE(c_session, rc, "MPI_SESSION_IPSETOP");
        dpp_set_ierr (ierr, rc);
        return;
    }
    *request = PMPI_Request_c2f(c_request);
    dpp_set_ierr (ierr, MPI_SUCCESS);
}

/* MPI_Dict_create */

OMPI_GENERATE_F77_BINDINGS(MPI_DICT_CREATE,
                           mpi_dict_create,
                           mpi_dict_create_,
                           mpi_dict_create__,
                           ompi_dict_create_f,
                           (char *dictname, MPI_Fint *info, MPI_Fint *ierr, int name_len),
                           (dictname, info, ierr, name_len))

void ompi_dict_create_f (char *dictname, MPI_Fint *info, MPI_Fint *ierr, int name_len)
{
    char *c_name = NULL;
    int rc;

    if (OMPI_SUCCESS == (rc = ompi_fortran_string_f2c (dictname, name_len, &c_name))) {
        rc = MPI_Dict_create (c_name, PMPI_Info_f2c(*info));
    }
    free (c_name);
    dpp_set_ierr (ierr, rc);
}

/* MPI_Dict_remove */

OMPI_GENERATE_F77_BINDINGS(MPI_DICT_REMOVE,
                           mpi_dict_remove,
                           mpi_dict_remove_,
                           mpi_dict_remove__,
                           ompi_dict_remove_f,
                           (char *dictname, MPI_Fint *ierr, int name_len),
                           (dictname, ierr, name_len))

void ompi_dict_remove_f (char *dictname, MPI_Fint *ierr, int name_len)
{
    char *c_name = NULL;
    int rc;

    if (OMPI_SUCCESS == (rc = ompi_fortran_string_f2c (dictname, name_len, &c_name))) {
        rc = MPI_Dict_remove (c_name);
    }
    free (c_name);
    dpp_set_ierr (ierr, rc);
}

/* MPI_Dict_data_publish */

OMPI_GENERATE_F77_BINDINGS(MPI_DICT_DATA_PUBLISH,
                           mpi_dict_data_publish,
                           mpi_dict_data_publish_,
                           mpi_dict_data_publish__,
                           ompi_dict_data_publish_f,
                           (char *dictname, MPI_Fint *keys_values, MPI_Fint *info, MPI_Fint *ierr,
                            int name_len),
                           (dictname, keys_values, info, ierr, name_len))

void ompi_dict_data_publish_f (char *dictname, MPI_Fint *keys_values, MPI_Fint *info,
                               MPI_Fint *ierr, int name_len)
{
    char *c_name = NULL;
    int rc;

    if (OMPI_SUCCESS == (rc = ompi_fortran_string_f2c (dictname, name_len, &c_name))) {
        rc = MPI_Dict_data_publish (c_name, PMPI_Info_f2c(*keys_values), PMPI_Info_f2c(*info));
    }
    free (c_name);
    dpp_set_ierr (ierr, rc);
}

/* MPI_Dict_data_lookup */

OMPI_GENERATE_F77_BINDINGS(MPI_DICT_DATA_LOOKUP,
                           mpi_dict_data_lookup,
                           mpi_dict_data_lookup_,
                           mpi_dict_data_lookup__,
                           ompi_dict_data_lookup_f,
                           (char *dictname, MPI_Fint *keys_values, MPI_Fint *info, MPI_Fint *ierr,
                            int name_len),
                           (dictname, keys_values, info, ierr, name_len))

void ompi_dict_data_lookup_f (char *dictname, MPI_Fint *keys_values, MPI_Fint *info,
                              MPI_Fint *ierr, int name_len)
{
    MPI_Info c_keys_values = PMPI_Info_f2c(*keys_values);
    char *c_name = NULL;
    int rc;

    if (OMPI_SUCCESS == (rc = ompi_fortran_string_f2c (dictname, name_len, &c_name))) {
        rc = MPI_Dict_data_lookup (c_name, &c_keys_values, PMPI_Info_f2c(*info));
    }
    free (c_name);
    dpp_set_ierr (ierr, rc);
}

/* MPI_Idict_data_lookup */

OMPI_GENERATE_F77_BINDINGS(MPI_IDICT_DATA_LOOKUP,
                           mpi_idict_data_lookup,
                           mpi_idict_data_lookup_,
                           mpi_idict_data_lookup__,
                           ompi_idict_data_lookup_f,
                           (char *dictname, MPI_Fint *keys_values, MPI_Fint *request,
                            MPI_Fint *ierr, int name_len),
                           (dictname, keys_values, request, ierr, name_len))

void ompi_idict_data_lookup_f (char *dictname, MPI_Fint *keys_values, MPI_Fint *request,
                               MPI_Fint *ierr, int name_len)
{
    MPI_Info c_keys_values = PMPI_Info_f2c(*keys_values);
    MPI_Request c_request;
    char *c_name = NULL;
    int rc;

    if (OMPI_SUCCESS == (rc = ompi_fortran_string_f2c (dictname, name_len, &c_name))) {
        rc = MPI_Idict_data_lookup (c_name, &c_keys_values, &c_request);
        if (MPI_SUCCESS == rc) {
            *request = PMPI_Request_c2f(c_request);
        }
    }
    free (c_name);
    dpp_set_ierr (ierr, rc);
}

/* MPI_Dict_data_unpublish */

OMPI_GENERATE_F77_BINDINGS(MPI_DICT_DATA_UNPUBLISH,
                           mpi_dict_data_unpublish,
                           mpi_dict_data_unpublish_,
                           mpi_dict_data_unpublish__,
                           ompi_dict_data_unpublish_f,
                           (char *dictname, MPI_Fint *keys, MPI_Fint *ierr, int name_len),
                           (dictname, keys, ierr, name_len))

void ompi_dict_data_unpublish_f (char *dictname, MPI_Fint *keys, MPI_Fint *ierr, int name_len)
{
    char *c_name = NULL;
    int rc;

    if (OMPI_SUCCESS == (rc = ompi_fortran_string_f2c (dictname, name_len, &c_name))) {
        rc = MPI_Dict_data_unpublish (c_name, PMPI_Info_f2c(*keys));
    }
    free (c_name);
    dpp_set_ierr (ierr, rc);
}
