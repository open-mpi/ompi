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
 * The C bindings of Dynamic Processes with Process Sets (DPP), see
 * ompi/instance/instance_dpp.h. They are proposed extensions of the MPI
 * Sessions interface, not (yet) part of the MPI Standard, and are provided
 * for the Open MPI ABI only.
 */

#include "ompi_config.h"

#include "ompi/mpi/c/bindings.h"
#include "ompi/runtime/params.h"
#include "ompi/errhandler/errhandler.h"
#include "ompi/info/info.h"
#include "ompi/instance/instance.h"
#include "ompi/instance/instance_dpp.h"

int MPI_Session_Ipsetop (MPI_Session session, MPI_PSetOp *pset_op, const char *input_psets,
                         MPI_Info col_info, char *output_psets, int output_size,
                         MPI_Request *request)
{
    static const char FUNC_NAME[] = "MPI_Session_Ipsetop";
    int rc;

    if (MPI_PARAM_CHECK) {
        OMPI_ERR_INIT_FINALIZE(FUNC_NAME);
        if (ompi_instance_invalid (session)) {
            if (NULL != session) {
                return OMPI_ERRHANDLER_INVOKE(session, MPI_ERR_SESSION, FUNC_NAME);
            }
            return OMPI_ERRHANDLER_NOHANDLE_INVOKE(MPI_ERR_SESSION, FUNC_NAME);
        }
        if (NULL == pset_op || NULL == output_psets || NULL == request) {
            return OMPI_ERRHANDLER_INVOKE(session, MPI_ERR_ARG, FUNC_NAME);
        }
    }
    rc = ompi_instance_ipsetop (session, pset_op, input_psets, col_info, output_psets,
                                output_size, false, request);
    OMPI_ERRHANDLER_RETURN(rc, session, rc, FUNC_NAME);
}

int MPI_Dict_create (const char *dictname, MPI_Info info)
{
    static const char FUNC_NAME[] = "MPI_Dict_create";
    int rc;

    if (MPI_PARAM_CHECK) {
        OMPI_ERR_INIT_FINALIZE(FUNC_NAME);
        if (NULL == dictname) {
            return OMPI_ERRHANDLER_NOHANDLE_INVOKE(MPI_ERR_ARG, FUNC_NAME);
        }
    }
    rc = ompi_dict_create (dictname, info);
    OMPI_ERRHANDLER_NOHANDLE_RETURN(rc, rc, FUNC_NAME);
}

int MPI_Dict_remove (const char *dictname)
{
    static const char FUNC_NAME[] = "MPI_Dict_remove";
    int rc;

    if (MPI_PARAM_CHECK) {
        OMPI_ERR_INIT_FINALIZE(FUNC_NAME);
        if (NULL == dictname) {
            return OMPI_ERRHANDLER_NOHANDLE_INVOKE(MPI_ERR_ARG, FUNC_NAME);
        }
    }
    rc = ompi_dict_remove (dictname);
    OMPI_ERRHANDLER_NOHANDLE_RETURN(rc, rc, FUNC_NAME);
}

int MPI_Dict_data_publish (const char *dictname, MPI_Info keys_values, MPI_Info info)
{
    static const char FUNC_NAME[] = "MPI_Dict_data_publish";
    int rc;

    if (MPI_PARAM_CHECK) {
        OMPI_ERR_INIT_FINALIZE(FUNC_NAME);
        if (NULL == dictname || NULL == keys_values || MPI_INFO_NULL == keys_values) {
            return OMPI_ERRHANDLER_NOHANDLE_INVOKE(MPI_ERR_ARG, FUNC_NAME);
        }
    }
    rc = ompi_dict_data_publish (dictname, keys_values, info);
    OMPI_ERRHANDLER_NOHANDLE_RETURN(rc, rc, FUNC_NAME);
}

int MPI_Dict_data_lookup (const char *dictname, MPI_Info *keys_values, MPI_Info info)
{
    static const char FUNC_NAME[] = "MPI_Dict_data_lookup";
    int rc;

    if (MPI_PARAM_CHECK) {
        OMPI_ERR_INIT_FINALIZE(FUNC_NAME);
        if (NULL == dictname || NULL == keys_values) {
            return OMPI_ERRHANDLER_NOHANDLE_INVOKE(MPI_ERR_ARG, FUNC_NAME);
        }
    }
    rc = ompi_dict_data_lookup (dictname, *keys_values, info, NULL);
    OMPI_ERRHANDLER_NOHANDLE_RETURN(rc, rc, FUNC_NAME);
}

int MPI_Idict_data_lookup (const char *dictname, MPI_Info *keys_values, MPI_Request *request)
{
    static const char FUNC_NAME[] = "MPI_Idict_data_lookup";
    int rc;

    if (MPI_PARAM_CHECK) {
        OMPI_ERR_INIT_FINALIZE(FUNC_NAME);
        if (NULL == dictname || NULL == keys_values || NULL == request) {
            return OMPI_ERRHANDLER_NOHANDLE_INVOKE(MPI_ERR_ARG, FUNC_NAME);
        }
    }
    rc = ompi_dict_data_lookup (dictname, *keys_values, NULL, request);
    OMPI_ERRHANDLER_NOHANDLE_RETURN(rc, rc, FUNC_NAME);
}

int MPI_Dict_data_unpublish (const char *dictname, MPI_Info keys)
{
    static const char FUNC_NAME[] = "MPI_Dict_data_unpublish";
    int rc;

    if (MPI_PARAM_CHECK) {
        OMPI_ERR_INIT_FINALIZE(FUNC_NAME);
        if (NULL == dictname || NULL == keys || MPI_INFO_NULL == keys) {
            return OMPI_ERRHANDLER_NOHANDLE_INVOKE(MPI_ERR_ARG, FUNC_NAME);
        }
    }
    rc = ompi_dict_data_unpublish (dictname, keys);
    OMPI_ERRHANDLER_NOHANDLE_RETURN(rc, rc, FUNC_NAME);
}
