/* -*- Mode: C; c-basic-offset:4 ; indent-tabs-mode:nil -*- */
/*
 * Copyright (c) 2004-2005 The Trustees of Indiana University and Indiana
 *                         University Research and Technology
 *                         Corporation.  All rights reserved.
 * Copyright (c) 2004-2023 The University of Tennessee and The University
 *                         of Tennessee Research Foundation.  All rights
 *                         reserved.
 * Copyright (c) 2004-2005 High Performance Computing Center Stuttgart,
 *                         University of Stuttgart.  All rights reserved.
 * Copyright (c) 2004-2005 The Regents of the University of California.
 *                         All rights reserved.
 * Copyright (c) 2006-2012 Cisco Systems, Inc.  All rights reserved.
 * Copyright (c) 2012      Oak Ridge National Labs.  All rights reserved.
 * Copyright (c) 2016      Los Alamos National Security, LLC. All rights
 *                         reserved.
 * Copyright (c) 2016      Research Organization for Information Science
 *                         and Technology (RIST). All rights reserved.
 * Copyright (c) 2023-2026 Triad National Security, LLC. All rights
 *                         reserved.
 * Copyright (c) 2025      NVIDIA Corporation.  All rights reserved.
 * Copyright (c) 2026      Jeffrey M. Squyres.  All rights reserved.
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 * SPDX-License-Identifier: BSD-3-Clause-Open-MPI
 */

#include "ompi_config.h"

#include "ompi/communicator/communicator.h"
#include "ompi/win/win.h"
#include "ompi/file/file.h"
#include "ompi/request/request.h"
#include "ompi/errhandler/errhandler.h"
#include "ompi/mpi/fortran/base/fint_2_int.h"
#include "ompi/runtime/ompi_mpit_events.h"


int ompi_errhandler_invoke(ompi_errhandler_t *errhandler, void *mpi_object,
                           int object_type, int err_code, const char *message)
{
    MPI_Fint fortran_handle, fortran_err_code = OMPI_INT_2_FINT(err_code);
    ompi_communicator_t *comm;
    ompi_win_t *win;
    ompi_file_t *file;
    ompi_instance_t *instance;

    /* Raise the MPI_T errhandler-invoked event (no-op when no tool is
       listening or the producer is disabled).  The payload carries the
       MPI_Errhandler handle and the handle of the MPI object the handler is
       invoked on (both as opaque handle values; either is 0 when not available,
       e.g. routing to a predefined handler before MPI_INIT). */
    if (NULL != ompi_event_errhandler_invoked) {
        struct {
            int32_t  err_code;
            int32_t  object_type;
            uint64_t errhandler_handle;
            uint64_t object_handle;
        } payload;
        /* Report object_type as the MPI_T_BIND_* binding kind of the object the
           handler is invoked on, rather than the internal errhandler-type enum. */
        int32_t object_bind;
        switch (object_type) {
        case OMPI_ERRHANDLER_TYPE_COMM:     object_bind = MPI_T_BIND_MPI_COMM;    break;
        case OMPI_ERRHANDLER_TYPE_WIN:      object_bind = MPI_T_BIND_MPI_WIN;     break;
        case OMPI_ERRHANDLER_TYPE_FILE:     object_bind = MPI_T_BIND_MPI_FILE;    break;
        case OMPI_ERRHANDLER_TYPE_INSTANCE: object_bind = MPI_T_BIND_MPI_SESSION; break;
        default:                            object_bind = MPI_T_BIND_NO_OBJECT;   break;
        }
        /* The MPI_Errhandler handle and the invoking object's handle must match
           the registering MPI_T tool's ABI (ompi_mpit_callback_abi).  So must
           the err_code and object_type integer values, whose encodings differ
           between the two ABIs.  The accessor loads atomically and issues the
           read barrier that synchronizes with the init path under
           MPI_THREAD_MULTIPLE. */
        ompi_mpit_abi_t abi = ompi_mpit_get_callback_abi();
        if (OMPI_MPIT_ABI_OMPI == abi) {
            /* Open MPI ABI: publish internal representations directly. */
            payload.err_code = (int32_t) err_code;
            payload.object_type = object_bind;
            payload.errhandler_handle = (uint64_t) (uintptr_t) errhandler;
            payload.object_handle = (uint64_t) (uintptr_t) mpi_object;
        } else {
            /* MPI Standard ABI: publish integer handles and Standard-ABI
               integer values.  The err_code and object_type integer values
               have different encodings in the Standard ABI (roughly a third of
               the MPI_ERR_* space differs, and MPI_T_BIND_* values are
               internal+1), so convert them along with the handles.  The
               errhandler is converted as an MPI_Errhandler; the invoking object
               is converted per its binding kind (MPI_Comm / MPI_Win / MPI_File /
               MPI_Session).  An object with no binding (e.g. a predefined
               handler routed before MPI_INIT) has object_bind == NO_OBJECT and
               a 0 object_handle, matching the Open MPI ABI's "0 when not
               available" behavior. */
            payload.err_code = ompi_mpit_abi_error((int32_t) err_code);
            payload.object_type = ompi_mpit_abi_bind(object_bind);
            payload.errhandler_handle
                = ompi_mpit_abi_handle(errhandler, MPI_T_BIND_MPI_ERRHANDLER);
            payload.object_handle
                = (MPI_T_BIND_NO_OBJECT == object_bind)
                      ? 0
                      : ompi_mpit_abi_handle(mpi_object, object_bind);
        }
        mca_base_event_raise(ompi_event_errhandler_invoked, NULL, &payload);
    }

    /* If we got no errorhandler, then route the error to the appropriate
     * predefined error handler */
    if (NULL == errhandler) {
        int32_t state = ompi_mpi_state;
        if (state < OMPI_MPI_STATE_INIT_COMPLETED ||
            state >= OMPI_MPI_STATE_FINALIZE_PAST_COMM_SELF_DESTRUCT) {
            if(NULL == ompi_initial_error_handler) {
                int rc = ompi_initial_errhandler_init();
                if(OMPI_SUCCESS != rc) {
                    /* don't know what else to do... */
                    ompi_mpi_errors_are_fatal_comm_handler(NULL, NULL, message);
                }
            }
            ompi_initial_error_handler(NULL, NULL, message);
            return err_code;
        }

        /* Invoke the error handler of MPI_COMM_WORLD or MPI_COMM_SELF
           through the same dispatch as any other communicator, so that
           the ABI converter and extended (_x) callbacks are honored */
        comm = (ompi_mpi_compat_mpi3)? &ompi_mpi_comm_world.comm: &ompi_mpi_comm_self.comm;
        errhandler = comm->error_handler;
        mpi_object = comm;
        object_type = OMPI_ERRHANDLER_TYPE_COMM;
    }

    /* The ABI converter rewrites the error code into its standard ABI
       value for the handler.  Have the converter and the handler work on
       a copy in that case, so that the internal error code is returned:
       the libmpi_abi wrapper converts the return value itself */
    int abi_err_code = err_code;
    int *eh_err_code = (NULL != errhandler->eh_converter_fn) ? &abi_err_code : &err_code;

    /* Figure out what kind of errhandler it is, figure out if it's
       fortran or C, and then invoke it */

    switch (object_type) {
    case OMPI_ERRHANDLER_TYPE_COMM:
        comm = (ompi_communicator_t *) mpi_object;
        switch (errhandler->eh_lang) {
        case OMPI_ERRHANDLER_LANG_C:
            if (NULL != errhandler->eh_converter_fn) {
                errhandler->eh_converter_fn((void *)&comm, object_type, eh_err_code);
            }
            if (NULL != errhandler->eh_comm_fn_x) {
                /* Extended callback variant - pass extra_state instead of message */
                errhandler->eh_comm_fn_x(comm, *eh_err_code, errhandler->extra_state);
            } else if (NULL != errhandler->eh_comm_fn) {
                errhandler->eh_comm_fn(&comm, eh_err_code, message, NULL);
            }
            break;

        case OMPI_ERRHANDLER_LANG_FORTRAN:
            if (NULL != errhandler->eh_fort_fn) {
                fortran_handle = OMPI_INT_2_FINT(comm->c_f_to_c_index);
                errhandler->eh_fort_fn(&fortran_handle, &fortran_err_code);
                err_code = OMPI_FINT_2_INT(fortran_err_code);
            }
            break;
        }
        break;

    case OMPI_ERRHANDLER_TYPE_WIN:
        win = (ompi_win_t *) mpi_object;
        switch (errhandler->eh_lang) {
        case OMPI_ERRHANDLER_LANG_C:
            if (NULL != errhandler->eh_converter_fn) {
                errhandler->eh_converter_fn((void *)&win, object_type, eh_err_code);
            }
            if (NULL != errhandler->eh_win_fn_x) {
                /* Extended callback variant - pass extra_state instead of message */
                errhandler->eh_win_fn_x(win, *eh_err_code, errhandler->extra_state);
            } else if (NULL != errhandler->eh_win_fn) {
                errhandler->eh_win_fn(&win, eh_err_code, message, NULL);
            }
            break;

        case OMPI_ERRHANDLER_LANG_FORTRAN:
            if (NULL != errhandler->eh_fort_fn) {
                fortran_handle = OMPI_INT_2_FINT(win->w_f_to_c_index);
                errhandler->eh_fort_fn(&fortran_handle, &fortran_err_code);
                err_code = OMPI_FINT_2_INT(fortran_err_code);
            }
            break;
        }
        break;

    case OMPI_ERRHANDLER_TYPE_FILE:
        file = (ompi_file_t *) mpi_object;
        switch (errhandler->eh_lang) {
        case OMPI_ERRHANDLER_LANG_C:
            if (NULL != errhandler->eh_converter_fn) {
                errhandler->eh_converter_fn((void *)&file, object_type, eh_err_code);
            }
            if (NULL != errhandler->eh_file_fn_x) {
                /* Extended callback variant - pass extra_state instead of message */
                errhandler->eh_file_fn_x(file, *eh_err_code, errhandler->extra_state);
            } else if (NULL != errhandler->eh_file_fn) {
                errhandler->eh_file_fn(&file, eh_err_code, message, NULL);
            }
            break;

        case OMPI_ERRHANDLER_LANG_FORTRAN:
            if (NULL != errhandler->eh_fort_fn) {
                fortran_handle = OMPI_INT_2_FINT(file->f_f_to_c_index);
                errhandler->eh_fort_fn(&fortran_handle, &fortran_err_code);
                err_code = OMPI_FINT_2_INT(fortran_err_code);
            }
            break;
        }
        break;

    case OMPI_ERRHANDLER_TYPE_INSTANCE:
        instance = (ompi_instance_t *) mpi_object;
        switch (errhandler->eh_lang) {
        case OMPI_ERRHANDLER_LANG_C:
            if (NULL != errhandler->eh_converter_fn) {
                errhandler->eh_converter_fn((void *)&instance, object_type, eh_err_code);
            }
            if (NULL != errhandler->eh_instance_fn_x) {
                /* Extended callback variant - pass extra_state instead of message */
                errhandler->eh_instance_fn_x(instance, *eh_err_code, errhandler->extra_state);
            } else if (NULL != errhandler->eh_instance_fn) {
                errhandler->eh_instance_fn(&instance, eh_err_code, message, NULL);
            }
            break;

        case OMPI_ERRHANDLER_LANG_FORTRAN:
            if (NULL != errhandler->eh_fort_fn) {
                fortran_handle = OMPI_INT_2_FINT(instance->i_f_to_c_index);
                errhandler->eh_fort_fn(&fortran_handle, &fortran_err_code);
                err_code = OMPI_FINT_2_INT(fortran_err_code);
            }
            break;
        }
        break;

    }

    /* All done */
    return err_code;
}


int ompi_errhandler_request_invoke(int count,
                                   struct ompi_request_t **requests,
                                   const char *message,
                                   int err,
                                   bool release_failed)
{
    int i, ec, type;
    ompi_mpi_object_t mpi_object;

    /* Find the *first* request that has an error -- that's the one
       that we'll invoke the error on.  In an error condition, the
       request will not have been reset back to MPI_REQUEST_NULL, so
       there's no need to cache values from before we call
       ompi_request_test(). */
    for (i = 0; i < count; ++i) {
        if (MPI_REQUEST_NULL != requests[i] &&
            MPI_SUCCESS != requests[i]->req_status.MPI_ERROR) {
            break;
        }
    }
    if (i >= count) {
        if (MPI_SUCCESS == err) {
            return MPI_SUCCESS;
        }
        /* No request carries the error, as the failing request was already
           released (e.g. a generalized request whose free_fn failed): invoke
           the default error handler with the error from the caller. */
        ec = ompi_errcode_get_mpi_code(err);
        return ompi_errhandler_invoke(NULL, NULL, -1, ec, message);
    }

    ec = ompi_errcode_get_mpi_code(requests[i]->req_status.MPI_ERROR);
    mpi_object = requests[i]->req_mpi_object;
    type = requests[i]->req_type;

    /* Since errors on requests cause them to not be freed (until we
       can examine them here), go through and free all requests with
       errors.  We only invoke the error on the *first* request
       that had an error. */
    for (; release_failed && i < count; ++i) {
        if (MPI_REQUEST_NULL != requests[i] &&
            !requests[i]->req_persistent &&
            MPI_SUCCESS != requests[i]->req_status.MPI_ERROR) {
#if OPAL_ENABLE_FT_MPI
            /* Special case for MPI_ANY_SOURCE when marked as
             * MPI_ERR_PROC_FAILED_PENDING,
             * This request should not be freed since it is still active. */
            if( MPI_ERR_PROC_FAILED_PENDING != requests[i]->req_status.MPI_ERROR ) {
                ompi_request_free(&(requests[i]));
            }
#else
            /* Ignore the error -- what are we going to do?  We're
               already going to invoke an error */
            ompi_request_free(&(requests[i]));
#endif /* OPAL_ENABLE_FT_MPI */
        }
    }

    /* Invoke the error */
    switch (type) {
    case OMPI_REQUEST_PML:
    case OMPI_REQUEST_COLL:
        return ompi_errhandler_invoke(mpi_object.comm->error_handler,
                                      mpi_object.comm,
                                      mpi_object.comm->errhandler_type,
                                      ec, message);
        break;
    case OMPI_REQUEST_IO: {
        /* An IO request whose file handle could not be determined when it was
         * created -- an ompio_file_t that no MPI_File_open owns, as the
         * sharedfp components allocate for their own bookkeeping -- still has
         * to reach an error handler rather than a NULL dereference.  Falling
         * back to MPI_FILE_NULL's handler mirrors what
         * ompi_grequest_construct does with MPI_COMM_WORLD for a generalized
         * request.
         */
        struct ompi_file_t *file = (NULL != mpi_object.file) ? mpi_object.file
                                                            : &ompi_mpi_file_null.file;
        return ompi_errhandler_invoke(file->error_handler,
                                      file,
                                      file->errhandler_type,
                                      ec, message);
        break;
    }
    case OMPI_REQUEST_WIN:
        return ompi_errhandler_invoke(mpi_object.win->error_handler,
                                      mpi_object.win,
                                      mpi_object.win->errhandler_type,
                                      ec, message);
        break;
    default:
        /* Covers REQUEST_GEN, REQUEST_NULL, REQUEST_MAX */
        return ompi_errhandler_invoke(NULL,
                                      NULL,
                                      0,
                                      ec, message);
        break;
    }
}
