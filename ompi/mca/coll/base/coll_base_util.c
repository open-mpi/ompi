/*
 * Copyright (c) 2004-2005 The Trustees of Indiana University and Indiana
 *                         University Research and Technology
 *                         Corporation.  All rights reserved.
 * Copyright (c) 2004-2022 The University of Tennessee and The University
 *                         of Tennessee Research Foundation.  All rights
 *                         reserved.
 * Copyright (c) 2004-2005 High Performance Computing Center Stuttgart,
 *                         University of Stuttgart.  All rights reserved.
 * Copyright (c) 2004-2005 The Regents of the University of California.
 *                         All rights reserved.
 * Copyright (c) 2014-2020 Research Organization for Information Science
 *                         and Technology (RIST).  All rights reserved.
 * Copyright (c) 2023-2026 Jeffrey M. Squyres.  All rights reserved.
 *
 * Copyright (c) 2024      NVIDIA CORPORATION. All rights reserved.
 * Copyright (c) 2025-2026 Triad National Security, LLC. All rights
 *                         reserved.
 *
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 * SPDX-License-Identifier: BSD-3-Clause-Open-MPI
 */

#include "ompi_config.h"

#include <string.h>

#include "mpi.h"
#include "ompi/constants.h"
#include "ompi/datatype/ompi_datatype.h"
#include "ompi/communicator/communicator.h"
#include "ompi/mca/coll/base/coll_tags.h"
#include "ompi/mca/coll/base/coll_base_functions.h"
#include "ompi/mca/topo/base/base.h"
#include "ompi/mca/coll/base/base.h"
#include "opal/mca/allocator/base/base.h"
#include "opal/mca/allocator/allocator.h"
#include "opal/mca/threads/mutex.h"
#include "opal/align.h"
#include "opal/sys/atomic.h"
#include "opal/util/sys_limits.h"
#include "ompi/mca/pml/pml.h"
#include "coll_base_util.h"
#include "coll_base_functions.h"
#include <ctype.h>

int ompi_coll_base_sendrecv_actual( const void* sendbuf, size_t scount,
                                    ompi_datatype_t* sdatatype,
                                    int dest, int stag,
                                    void* recvbuf, size_t rcount,
                                    ompi_datatype_t* rdatatype,
                                    int source, int rtag,
                                    struct ompi_communicator_t* comm,
                                    ompi_status_public_t* status )

{ /* post receive first, then send, then wait... should be fast (I hope) */
    int err, line = 0;
    size_t rtypesize, stypesize;
    ompi_request_t *req = MPI_REQUEST_NULL;
    ompi_status_public_t rstatus;

    /* post new irecv */
    ompi_datatype_type_size(rdatatype, &rtypesize);
    err = MCA_PML_CALL(irecv( recvbuf, rcount, rdatatype, source, rtag,
                              comm, &req));
    if (err != MPI_SUCCESS) { line = __LINE__; goto error_handler; }

    /* send data to children */
    ompi_datatype_type_size(sdatatype, &stypesize);
    err = MCA_PML_CALL(send( sendbuf, scount, sdatatype, dest, stag,
                             MCA_PML_BASE_SEND_STANDARD, comm));
    if (err != MPI_SUCCESS) { line = __LINE__; goto error_handler; }

    err = ompi_request_wait( &req, &rstatus);
    if (err != MPI_SUCCESS) { line = __LINE__; goto error_handler; }

    if (MPI_STATUS_IGNORE != status) {
        *status = rstatus;
    }

    return (MPI_SUCCESS);

 error_handler:
    /* Error discovered during the posting of the irecv or send,
     * and no status is available.
     */
    OPAL_OUTPUT ((ompi_coll_base_framework.framework_output, "%s:%d: Error %d occurred\n",
                  __FILE__, line, err));
    (void)line;  // silence compiler warning
    if (MPI_STATUS_IGNORE != status) {
        status->MPI_ERROR = err;
    }
    if( MPI_REQUEST_NULL != req ) {
#if OPAL_ENABLE_FT_MPI
        if( MPI_ERR_PROC_FAILED == req->req_status.MPI_ERROR
         || MPI_ERR_PROC_FAILED_PENDING == req->req_status.MPI_ERROR
         || MPI_ERR_REVOKED == req->req_status.MPI_ERROR ) {
            /* We cannot just 'free' and forget, as the PML/BTLS would still
             * be updating the request buffer after we return from the MPI
             * call!
             * For other errors that do not have a well defined post-error
             * behavior, calling the cancel/wait could deadlock, so we just
             * free, as this is the best that can be done in this case. */
            ompi_request_cancel(req);
            ompi_request_wait(&req, MPI_STATUS_IGNORE);
            if( MPI_ERR_PROC_FAILED_PENDING == err ) {
                err = MPI_ERR_PROC_FAILED;
            }
        } else /* this 'else' intentionally spills outside the ifdef */
#endif /* OPAL_ENABLE_FT_MPI */
        ompi_request_free(&req);
    }
    return (err);
}

/*
 * ompi_mirror_perm: Returns mirror permutation of nbits low-order bits
 *                   of x [*].
 * [*] Warren Jr., Henry S. Hacker's Delight (2ed). 2013.
 *     Chapter 7. Rearranging Bits and Bytes.
 */
unsigned int ompi_mirror_perm(unsigned int x, int nbits)
{
    x = (((x & 0xaaaaaaaa) >> 1) | ((x & 0x55555555) << 1));
    x = (((x & 0xcccccccc) >> 2) | ((x & 0x33333333) << 2));
    x = (((x & 0xf0f0f0f0) >> 4) | ((x & 0x0f0f0f0f) << 4));
    x = (((x & 0xff00ff00) >> 8) | ((x & 0x00ff00ff) << 8));
    x = ((x >> 16) | (x << 16));
    return x >> (sizeof(x) * CHAR_BIT - nbits);
}

/*
 * ompi_rounddown: Rounds a number down to nearest multiple.
 *     rounddown(10,4) = 8, rounddown(6,3) = 6, rounddown(14,3) = 12
 */
int ompi_rounddown(int num, int factor)
{
    num /= factor;
    return num * factor;    /* floor(num / factor) * factor */
}

/**
 * Release all objects and arrays stored into the nbc_request.
 * The release_arrays are temporary memory to stored the values
 * converted from Fortran or elsewhere, and should disappear in same time as the
 * request itself.
 */
static void
release_objs_callback(struct ompi_coll_base_nbc_request_t *request)
{
    if (NULL != request->data.refcounted.objs.objs[0]) {
        OBJ_RELEASE(request->data.refcounted.objs.objs[0]);
        request->data.refcounted.objs.objs[0] = NULL;
    }
    if (NULL != request->data.refcounted.objs.objs[1]) {
        OBJ_RELEASE(request->data.refcounted.objs.objs[1]);
        request->data.refcounted.objs.objs[1] = NULL;
    }
    for(int i = 0; i < OMPI_REQ_NB_RELEASE_ARRAYS; i++ ) {
        /* Atomically claim each slot: the post-append drain in
         * ompi_coll_base_add_release_arrays_cb() can race with this
         * callback on an asynchronous-progress completion, and the
         * swap guarantees each array is freed exactly once. */
        void *array = (void *) opal_atomic_swap_ptr(
            &request->data.release_arrays[i], (intptr_t) NULL);
        if (NULL == array) {
            break;
        }
        free(array);
    }
}

static int complete_objs_callback(struct ompi_request_t *req) {
    struct ompi_coll_base_nbc_request_t *request = (ompi_coll_base_nbc_request_t *)req;
    int rc = OMPI_SUCCESS;
    assert (NULL != request);
    if (NULL != request->cb.req_complete_cb) {
        rc = request->cb.req_complete_cb(request->req_complete_cb_data);
    }
    release_objs_callback(request);
    return rc;
}

/*
 * The free hook of a persistent request.  Release the retained objects
 * before calling the component's free function, which returns the
 * request to the component (e.g., to a free list for reuse), and restore
 * that function so that a reused request does not inherit the hook.  A
 * request that has not completed cannot be freed yet (the component
 * refuses), so it keeps its objects.
 */
static int free_retained(struct ompi_request_t **rptr,
                         void (*release)(ompi_coll_base_nbc_request_t *))
{
    ompi_coll_base_nbc_request_t *request = *(ompi_coll_base_nbc_request_t **)rptr;
    ompi_request_free_fn_t free_fn = request->cb.req_free;

    if (REQUEST_COMPLETE(&request->super)) {
        release(request);
        request->super.req_free = free_fn;
    }
    return (NULL != free_fn) ? free_fn(rptr) : OMPI_SUCCESS;
}

static int free_objs_callback(struct ompi_request_t **rptr) {
    return free_retained(rptr, release_objs_callback);
}

/*
 * The retain helpers store state in an ompi_coll_base_nbc_request_t, so
 * they can only use requests of that class (e.g., from coll/libnbc and
 * coll/adapt).  Other components return their own request types (e.g.,
 * coll/ucc), and a persistent no-op request is a plain ompi_request_t.
 */
static bool is_nbc_request(ompi_request_t *req)
{
    for (opal_class_t *cls = ((opal_object_t *) req)->obj_class;
         NULL != cls; cls = cls->cls_parent) {
        if (OBJ_CLASS(ompi_coll_base_nbc_request_t) == cls) {
            return true;
        }
    }
    return false;
}

/*
 * Nothing needs to be retained for a nonblocking request that has already
 * completed (e.g., ompi_request_null).  A persistent request is complete
 * until it is started, and must keep its objects until it is freed.
 */
static bool can_retain(ompi_request_t *req)
{
    if (!req->req_persistent && REQUEST_COMPLETE(req)) {
        return false;
    }
    return is_nbc_request(req);
}

int ompi_coll_base_retain_op( ompi_request_t *req, ompi_op_t *op,
                              ompi_datatype_t *type) {
    ompi_coll_base_nbc_request_t *request = (ompi_coll_base_nbc_request_t *)req;
    bool retain = false;
    if (!can_retain(req)) {
        return OMPI_SUCCESS;
    }
    if (!ompi_op_is_intrinsic(op)) {
        OBJ_RETAIN(op);
        request->data.refcounted.op.op = op;
        retain = true;
    }
    if (!ompi_datatype_is_predefined(type)) {
        OBJ_RETAIN(type);
        request->data.refcounted.op.datatype = type;
        retain = true;
    }
    if (OPAL_UNLIKELY(retain)) {
        /* We need to consider two cases :
         * - non blocking collectives:
         *     the objects can be released when MPI_Wait() completes
         *     and we use the req_complete_cb callback
         * - persistent non blocking collectives:
         *     the objects can only be released when the request is freed
         *     (e.g. MPI_Request_free() completes) and we use req_free callback
         */
        if (req->req_persistent) {
            request->cb.req_free = req->req_free;
            req->req_free = free_objs_callback;
        } else {
            request->cb.req_complete_cb = req->req_complete_cb;
            request->req_complete_cb_data = req->req_complete_cb_data;
            req->req_complete_cb = complete_objs_callback;
            req->req_complete_cb_data = request;
        }
    }
    return OMPI_SUCCESS;
}

int ompi_coll_base_retain_datatypes( ompi_request_t *req, ompi_datatype_t *stype,
                                     ompi_datatype_t *rtype) {
    ompi_coll_base_nbc_request_t *request = (ompi_coll_base_nbc_request_t *)req;
    bool retain = false;
    if (!can_retain(req)) {
        return OMPI_SUCCESS;
    }
    if (NULL != stype && !ompi_datatype_is_predefined(stype)) {
        OBJ_RETAIN(stype);
        request->data.refcounted.types.stype = stype;
        retain = true;
    }
    if (NULL != rtype && !ompi_datatype_is_predefined(rtype)) {
        OBJ_RETAIN(rtype);
        request->data.refcounted.types.rtype = rtype;
        retain = true;
    }
    if (OPAL_UNLIKELY(retain)) {
        if (req->req_persistent) {
            request->cb.req_free = req->req_free;
            req->req_free = free_objs_callback;
        } else {
            request->cb.req_complete_cb = req->req_complete_cb;
            request->req_complete_cb_data = req->req_complete_cb_data;
            req->req_complete_cb = complete_objs_callback;
            req->req_complete_cb_data = request;
        }
    }
    return OMPI_SUCCESS;
}

static void release_vecs_callback(ompi_coll_base_nbc_request_t *request)
{
    if (NULL != request->data.refcounted.vecs.stypes) {
        for (int i = 0; i < request->data.refcounted.vecs.scount; i++) {
            if (NULL != request->data.refcounted.vecs.stypes[i] &&
                !ompi_datatype_is_predefined(request->data.refcounted.vecs.stypes[i])) {
                OMPI_DATATYPE_RELEASE_NO_NULLIFY(request->data.refcounted.vecs.stypes[i]);
            }
        }
        request->data.refcounted.vecs.stypes = NULL;
    }
    if (NULL != request->data.refcounted.vecs.rtypes) {
        for (int i = 0; i < request->data.refcounted.vecs.rcount; i++) {
            if (NULL != request->data.refcounted.vecs.rtypes[i] &&
                !ompi_datatype_is_predefined(request->data.refcounted.vecs.rtypes[i])) {
                OMPI_DATATYPE_RELEASE_NO_NULLIFY(request->data.refcounted.vecs.rtypes[i]);
            }
        }
        request->data.refcounted.vecs.rtypes = NULL;
    }
    release_objs_callback(request);
}

static int complete_vecs_callback(struct ompi_request_t *req) {
    ompi_coll_base_nbc_request_t *request = (ompi_coll_base_nbc_request_t *)req;
    int rc = OMPI_SUCCESS;
    assert (NULL != request);
    if (NULL != request->cb.req_complete_cb) {
        rc = request->cb.req_complete_cb(request->req_complete_cb_data);
    }
    release_vecs_callback(request);
    return rc;
}

/* A persistent request owns copies of its datatype arrays (see
 * ompi_coll_base_retain_datatypes_w()); free them with the datatypes. */
static void release_owned_vecs_callback(ompi_coll_base_nbc_request_t *request)
{
    ompi_datatype_t * const *stypes = request->data.refcounted.vecs.stypes;
    ompi_datatype_t * const *rtypes = request->data.refcounted.vecs.rtypes;

    release_vecs_callback(request);
    free((void *) stypes);
    free((void *) rtypes);
}

static int free_vecs_callback(struct ompi_request_t **rptr) {
    return free_retained(rptr, release_owned_vecs_callback);
}

int ompi_coll_base_retain_datatypes_w( ompi_request_t *req,
                                       ompi_datatype_t * const stypes[],
                                       ompi_datatype_t * const rtypes[],
                                       bool use_topo)
{
    ompi_coll_base_nbc_request_t *request = (ompi_coll_base_nbc_request_t *)req;
    ompi_communicator_t *comm = request->super.req_mpi_object.comm;
    int scount, rcount;

    if (!can_retain(req)) {
        return OMPI_SUCCESS;
    }

    if (use_topo && OMPI_COMM_IS_TOPO(comm)) {
        (void)mca_topo_base_neighbor_count (comm, &rcount, &scount);
    } else {
        scount = rcount = OMPI_COMM_IS_INTER(comm)?ompi_comm_remote_size(comm):ompi_comm_size(comm);
    }

    /* A persistent request is freed long after its initialization call
     * returns, but neither the caller's arrays nor a binding's temporary
     * copy of them (e.g., the standard ABI bindings free theirs when the
     * initialization call returns) have to live that long.  Keep a copy
     * that the request owns. */
    ompi_datatype_t **owned_stypes = NULL, **owned_rtypes = NULL;
    if (req->req_persistent) {
        /* A side with no peers has nothing to copy or release; don't
         * keep (and later free) the caller's array for it. */
        if (0 == scount) {
            stypes = NULL;
        }
        if (0 == rcount) {
            rtypes = NULL;
        }
        if (NULL != stypes && scount > 0) {
            owned_stypes = malloc(scount * sizeof(*owned_stypes));
            if (NULL == owned_stypes) {
                return OMPI_ERR_OUT_OF_RESOURCE;
            }
            memcpy(owned_stypes, stypes, scount * sizeof(*owned_stypes));
            stypes = owned_stypes;
        }
        if (NULL != rtypes && rcount > 0) {
            owned_rtypes = malloc(rcount * sizeof(*owned_rtypes));
            if (NULL == owned_rtypes) {
                free(owned_stypes);
                return OMPI_ERR_OUT_OF_RESOURCE;
            }
            memcpy(owned_rtypes, rtypes, rcount * sizeof(*owned_rtypes));
            rtypes = owned_rtypes;
        }
    }

    bool retained = false;
    if (NULL != stypes) {
        for (int i = 0; i < scount; i++) {
            if (NULL != stypes[i] && !ompi_datatype_is_predefined(stypes[i])) {
                OBJ_RETAIN(stypes[i]);
                retained = true;
            }
        }
    }
    if (NULL != rtypes) {
        for (int i = 0; i < rcount; i++) {
            if (NULL != rtypes[i] && !ompi_datatype_is_predefined(rtypes[i])) {
                OBJ_RETAIN(rtypes[i]);
                retained = true;
            }
        }
    }
    if (!retained) {
        free(owned_stypes);
        free(owned_rtypes);
    } else {
        request->data.refcounted.vecs.stypes = (ompi_datatype_t **) stypes;
        request->data.refcounted.vecs.rtypes = (ompi_datatype_t **) rtypes;
        request->data.refcounted.vecs.scount = scount;
        request->data.refcounted.vecs.rcount = rcount;
        if (req->req_persistent) {
            request->cb.req_free = req->req_free;
            req->req_free = free_vecs_callback;
        } else {
            request->cb.req_complete_cb = req->req_complete_cb;
            request->req_complete_cb_data = req->req_complete_cb_data;
            req->req_complete_cb = complete_vecs_callback;
            req->req_complete_cb_data = request;
        }
    }
    return OMPI_SUCCESS;
}

/*
 * Whether a request that is not an ompi_coll_base_nbc_request_t is done
 * with the arrays handed to it: a nonblocking request that has already
 * completed (e.g., ompi_request_empty), or a persistent no-op request,
 * which never starts an operation.
 */
static bool arrays_unused(ompi_request_t *req)
{
    if (req->req_persistent) {
        return OMPI_REQUEST_NOOP == req->req_type;
    }
    return REQUEST_COMPLETE(req);
}

int ompi_coll_base_append_array_to_release(ompi_request_t *req, void *array_ptr)
{
    ompi_coll_base_nbc_request_t *request = (ompi_coll_base_nbc_request_t *)req;
    int i;

    assert(NULL != req);

    if (!is_nbc_request(req)) {
        /* There is nowhere to keep the array.  An in-flight request from
         * another component (e.g., coll/ucc) may still read it, so it
         * has to be leaked. */
        if (arrays_unused(req)) {
            free(array_ptr);
        }
        return OMPI_SUCCESS;
    }

    for (i = 0; i < OMPI_REQ_NB_RELEASE_ARRAYS; i++) {
        if (0 == request->data.release_arrays[i]) {
            break;
        }
    }

    if (OMPI_REQ_NB_RELEASE_ARRAYS <= i) {
        return OMPI_ERR_OUT_OF_RESOURCE;
    }
    request->data.release_arrays[i] = (intptr_t) array_ptr;
    ++i;
    if (OMPI_REQ_NB_RELEASE_ARRAYS > i) {
        request->data.release_arrays[i] = 0;
    }
    return OMPI_SUCCESS;
}

int ompi_coll_base_add_release_arrays_cb(ompi_request_t *req)
{
    ompi_coll_base_nbc_request_t *request = (ompi_coll_base_nbc_request_t *)req;

    assert(NULL != request);

    /* ompi_coll_base_append_array_to_release() already disposed of the
     * arrays of any other request. */
    if (!is_nbc_request(req)) {
        return OMPI_SUCCESS;
    }

    if (req->req_persistent) {
        if (req->req_free != free_objs_callback &&
            req->req_free != free_vecs_callback) {
            /* Chain whatever free hook is installed (including none),
             * the same way the retain helpers do.  Our own hooks
             * already drain the release arrays. */
            request->cb.req_free = req->req_free;
            req->req_free = free_objs_callback;
        }
    } else if (req->req_complete_cb != complete_objs_callback &&
               req->req_complete_cb != complete_vecs_callback) {
        request->cb.req_complete_cb = req->req_complete_cb;
        request->req_complete_cb_data = req->req_complete_cb_data;
        req->req_complete_cb = complete_objs_callback;
        req->req_complete_cb_data = request;
    }

    /* The operation may already have completed -- either before this
     * call (the completion callback ran too early to see the arrays,
     * or was not installed yet) or concurrently with it.  Drain
     * inline in that case; the atomic swap in release_objs_callback()
     * makes the two drains safe against each other.  Persistent
     * requests are excluded: their arrays must live until the request
     * is freed, and the req_free hook above handles that. */
    if (!req->req_persistent && REQUEST_COMPLETE(req)) {
        release_objs_callback(request);
    }
    return OMPI_SUCCESS;
}

static void nbc_req_constructor(ompi_coll_base_nbc_request_t *req)
{
    req->cb.req_complete_cb = NULL;
    req->req_complete_cb_data = NULL;
    req->data.refcounted.objs.objs[0] = NULL;
    req->data.refcounted.objs.objs[1] = NULL;
    for (int i = 0; i < OMPI_REQ_NB_RELEASE_ARRAYS; i++ ) {
        req->data.release_arrays[i] = 0;
    }
}

OBJ_CLASS_INSTANCE(ompi_coll_base_nbc_request_t, ompi_request_t, nbc_req_constructor, NULL);

/* File reading functions */
static void skiptonewline (FILE *fptr, int *fileline)
{
    char val;
    int rc;

    do {
        rc = fread(&val, 1, 1, fptr);
        if (0 == rc) {
            return;
        }
        if ('\n' == val) {
            (*fileline)++;
            return;
        }
    } while (1);
}

int ompi_coll_base_file_getnext_long(FILE *fptr, int *fileline, long* val)
{
    char trash;
    int rc;

    do {
        rc = fscanf(fptr, "%li", val);
        if (rc == EOF) {
            return -1;
        }
        if (1 == rc) {
            return 0;
        }
        /* in all other cases, skip to the end of the token */
        rc = fread(&trash, sizeof(char), 1, fptr);
        if (rc == EOF) {
            return -1;
        }
        if ('\n' == trash) (*fileline)++;
        if ('#' == trash) {
            skiptonewline (fptr, fileline);
        }
    } while (1);
}

int ompi_coll_base_file_getnext_string(FILE *fptr, int *fileline, char** val)
{
    char trash, token[33];
    int rc;

    *val = NULL;  /* security in case we fail */
    do {
        rc = fscanf(fptr, "%32s", token);
        if (rc == EOF) {
            return -1;
        }
        if (1 == rc) {
            if( '#' == token[0] ) {
                skiptonewline(fptr, fileline);
                continue;
            }
            *val = (char*)malloc(strlen(token) + 1);
            strcpy(*val, token);
            return 0;
        }
        /* in all other cases, skip to the end of the token */
        rc = fread(&trash, sizeof(char), 1, fptr);
        if (rc == EOF) {
            return -1;
        }
        if ('\n' == trash) (*fileline)++;
        if ('#' == trash) {
            skiptonewline (fptr, fileline);
        }
    } while (1);
}

int ompi_coll_base_file_getnext_size_t(FILE *fptr, int *fileline, size_t* val)
{
    char trash;
    int rc;

    do {
        rc = fscanf(fptr, "%" PRIsize_t, val);
        if (rc == EOF) {
            return -1;
        }
        if (1 == rc) {
            return 0;
        }
        /* in all other cases, skip to the end of the token */
        rc = fread(&trash, sizeof(char), 1, fptr);
        if (rc == EOF) {
            return -1;
        }
        if ('\n' == trash) (*fileline)++;
        if ('#' == trash) {
            skiptonewline (fptr, fileline);
        }
    } while (1);
}

int ompi_coll_base_file_peek_next_char_is(FILE *fptr, int *fileline, int expected)
{
    char trash;
    int rc;

    do {
        rc = fread(&trash, sizeof(char), 1, fptr);
        if (0 == rc) {  /* hit the end of the file */
            return -1;
        }
        if ('\n' == trash) {
            (*fileline)++;
            continue;
        }
        if ('#' == trash) {
            skiptonewline (fptr, fileline);
            continue;
        }
        if( trash == expected )
            return 1;  /* return true and eat the char */
        if( isblank(trash) )  /* skip all spaces if that's not what we were looking for */
            continue;
        if( 0 != fseek(fptr, -1, SEEK_CUR) )
            return -1;
        return 0;
    } while (1);
}

/**
 * return non-zero if the next non-space to read on the current line is a digit.
 * otherwise return 0.
 */
int ompi_coll_base_file_peek_next_char_isdigit(FILE *fptr)
{
    do {
        int next = fgetc(fptr);

        if ((' ' == next) || ('\t' == next)) {
            continue; /* discard space and tab. keep everything else */
        }

        ungetc(next, fptr); /* put the char back into the stream */

        return isdigit(next); /* report back whether or not next is a digit */

    } while (1);
}

/**
 * There are certainly simpler implementation for this function when performance
 * is not a critical point. But, as this function is used during the collective
 * configuration, and we can do this configurations once for each communicator,
 * I would rather have a more complex but faster implementation.
 * The approach here is to search for the largest common denominators, to create
 * something similar to a dichotomic search.
 */
int mca_coll_base_name_to_colltype(const char* name)
{
    if( 'n' == name[0] ) {
        if( 0 == strncmp(name, "neighbor_all", 12) ) {
            if( 't' != name[12] ) {
                if( 0 == strncmp(name+12, "gather", 6) ) {
                    if('\0' == name[18]) return NEIGHBOR_ALLGATHER;
                    if( 'v' == name[18]) return NEIGHBOR_ALLGATHERV;
                }
            } else {
                if( 0 == strncmp(name+12, "toall", 5) ) {
                    if( '\0' == name[17] ) return NEIGHBOR_ALLTOALL;
                    if( 'v' == name[17] ) return NEIGHBOR_ALLTOALLV;
                    if( 'w' == name[17] ) return NEIGHBOR_ALLTOALLW;
                }
            }
        }
        return -1;
    }
    if( 'a' == name[0] ) {
        if( 0 != strncmp(name, "all", 3) ) {
            return -1;
        }
        if( 't' != name[3] ) {
            if( 'r' == name[3] ) {
                if( 0 == strcmp(name+3, "reduce") )
                    return ALLREDUCE;
            } else {
                if( 0 == strncmp(name+3, "gather", 6) ) {
                    if( '\0' == name[9] ) return ALLGATHER;
                    if( 'v'  == name[9] ) return ALLGATHERV;
                }
            }
        } else {
            if( 0 == strncmp(name+3, "toall", 5) ) {
                if( '\0' == name[8] ) return ALLTOALL;
                if( 'v' == name[8] ) return ALLTOALLV;
                if( 'w' == name[8] ) return ALLTOALLW;
            }
        }
        return -1;
    }
    if( 'r' > name[0] ) {
        if( 'b' == name[0] ) {
            if( 0 == strcmp(name, "barrier") )
                return BARRIER;
            if( 0 == strcmp(name, "bcast") )
                return BCAST;
        } else if( 'g'== name[0] ) {
            if( 0 == strncmp(name, "gather", 6) ) {
                if( '\0' == name[6] ) return GATHER;
                if( 'v' == name[6] ) return GATHERV;
            }
        }
        if( 0 == strcmp(name, "exscan") )
            return EXSCAN;
        return -1;
    }
    if( 's' > name[0] ) {
        if( 0 == strncmp(name, "reduce", 6) ) {
            if( '\0' == name[6] ) return REDUCE;
            if( '_' == name[6] ) {
                if( 0 == strncmp(name+7, "scatter", 7) ) {
                    if( '\0' == name[14] ) return REDUCESCATTER;
                    if( 0 == strcmp(name+14, "_block") ) return REDUCESCATTERBLOCK;
                }
            }
        }
        return -1;
    }
    if( 0 == strcmp(name, "scan") )
        return SCAN;
    if( 0 == strcmp(name, "scatterv") )
        return SCATTERV;
    if( 0 == strcmp(name, "scatter") )
        return SCATTER;
    return -1;
}

/* conversion table for all COLLTYPE_T values defined in ompi/mca/coll/base/coll_base_functions.h */
static const char* colltype_translation_table[] = {
    [ALLGATHER] = "allgather",
    [ALLGATHERV] = "allgatherv",
    [ALLREDUCE] = "allreduce",
    [ALLTOALL] = "alltoall",
    [ALLTOALLV] = "alltoallv",
    [ALLTOALLW] = "alltoallw",
    [BARRIER] = "barrier",
    [BCAST] = "bcast",
    [EXSCAN] = "exscan",
    [GATHER] = "gather",
    [GATHERV] = "gatherv",
    [REDUCE] = "reduce",
    [REDUCESCATTER] = "reduce_scatter",
    [REDUCESCATTERBLOCK] = "reduce_scatter_block",
    [SCAN] = "scan",
    [SCATTER] = "scatter",
    [SCATTERV] = "scatterv",
    [NEIGHBOR_ALLGATHER] = "neighbor_allgather",
    [NEIGHBOR_ALLGATHERV] = "neighbor_allgatherv",
    [NEIGHBOR_ALLTOALL] = "neighbor_alltoall",
    [NEIGHBOR_ALLTOALLV] = "neighbor_alltoallv",
    [NEIGHBOR_ALLTOALLW] = "neighbor_alltoallw",
    [COLLCOUNT] = NULL
};

const char* mca_coll_base_colltype_to_str(int collid)
{
    if( (collid < 0) || (collid >= COLLCOUNT) ) {
        return NULL;
    }
    return colltype_translation_table[collid];
}

/*
 * The process-wide scratch memory, see coll_base_util.h.
 *
 * The buffers are handed out by a component of the OPAL allocator framework, the one named by
 * the coll_base_scratch_allocator parameter. That component asks us for memory through the two
 * segment callbacks below, and we answer with arenas: blocks of ompi_coll_base_scratch_arena_size
 * bytes (a little more, see COLL_BASE_SCRATCH_SLACK), at most ompi_coll_base_scratch_max_arenas
 * of them. When the limit is reached the callback refuses, the allocator returns NULL, and the
 * request is a plain malloc.
 *
 * No arena exists until the first request that is not a plain malloc: they are allocated as
 * the allocator asks for them, and kept until the coll framework is closed.
 *
 * The allocator cannot tell us whether a pointer is one of its own, and freeing a malloc'ed
 * pointer through it would corrupt the heap, so every arena is also recorded here and
 * ompi_coll_base_scratch_release() looks the pointer up before choosing how to free it.
 *
 * That lookup takes no lock, which is only sound while the list of arenas does not change
 * under it: arenas are appended while the process runs (the entries below the count are never
 * modified), and are removed only when the coll framework is closed, when no buffer is in
 * use. The allocator components give a segment back through coll_base_scratch_segment_free()
 * only when they are finalized or compacted, and nothing compacts them. A way to release
 * arenas that stay unused for a long time (see coll_base_util.h) would remove entries while
 * buffers are being released, and must then protect the lookup, with the lock or with a
 * count of the buffers in use.
 */

/* Alignment of the buffers, that of malloc */
#define COLL_BASE_SCRATCH_ALIGN OPAL_ALIGN_MIN

/* An arena is a little larger than the parameter says. The allocators put a header in front of
 * the buffers, and a power of two allocator (bucket) would otherwise lose a whole chunk of a
 * large size class to it: with 16 MiB arenas it could cut only one 8 MiB chunk out of one,
 * rather than two. */
#define COLL_BASE_SCRATCH_SLACK 64

typedef struct {
    char *base;
    size_t size;
} coll_base_scratch_arena_t;

size_t ompi_coll_base_scratch_arena_size = 16 * 1024 * 1024;
int ompi_coll_base_scratch_max_arenas = 4;
size_t ompi_coll_base_scratch_min_size = 0;
char *ompi_coll_base_scratch_allocator_name = NULL;

/* The allocator, set up on the first use. It is changed under the setup lock, and read
 * without it: it is the last thing set up, after a write barrier. If the set up fails, which
 * would fail again, that is remembered and every request is a malloc. */
static mca_allocator_base_module_t *volatile coll_base_scratch_allocator = NULL;
static volatile bool coll_base_scratch_failed = false;
static opal_mutex_t coll_base_scratch_setup_lock = OPAL_MUTEX_STATIC_INIT;

/* The arenas. Appending one, and removing them all when the framework is closed, is done under
 * the lock; the lookup in release does not take it, see the comment at the top. */
static coll_base_scratch_arena_t *coll_base_scratch_arenas = NULL;
static opal_atomic_int32_t coll_base_scratch_num_arenas = 0;
static opal_mutex_t coll_base_scratch_arenas_lock = OPAL_MUTEX_STATIC_INIT;

/* The allocator asks for memory */
static void *coll_base_scratch_segment_alloc(void *ctx __opal_attribute_unused__, size_t *size)
{
    size_t total = ompi_coll_base_scratch_arena_size + COLL_BASE_SCRATCH_SLACK;
    void *base = NULL;

    /* A request larger than an arena cannot be served, and a smaller one gets a whole arena,
     * which the allocator then cuts to its own liking. */
    if (*size > total) {
        return NULL;
    }
    OPAL_THREAD_LOCK(&coll_base_scratch_arenas_lock);
    if (coll_base_scratch_num_arenas < ompi_coll_base_scratch_max_arenas
        && 0 == posix_memalign(&base, (size_t) opal_getpagesize(), total)) {
        coll_base_scratch_arenas[coll_base_scratch_num_arenas].base = base;
        coll_base_scratch_arenas[coll_base_scratch_num_arenas].size = total;
        opal_atomic_wmb();
        coll_base_scratch_num_arenas++;
        *size = total;
    }
    OPAL_THREAD_UNLOCK(&coll_base_scratch_arenas_lock);
    return base;
}

/* The allocator gives an arena back, because every buffer cut from it has been released. This
 * happens when the allocator is finalized, at the close of the framework, when nobody looks
 * arenas up any more: see the comment at the top before calling it at any other time. */
static void coll_base_scratch_segment_free(void *ctx __opal_attribute_unused__, void *segment)
{
    OPAL_THREAD_LOCK(&coll_base_scratch_arenas_lock);
    for (int i = 0; i < coll_base_scratch_num_arenas; ++i) {
        if (coll_base_scratch_arenas[i].base == (char *) segment) {
            coll_base_scratch_arenas[i] = coll_base_scratch_arenas[coll_base_scratch_num_arenas - 1];
            coll_base_scratch_num_arenas--;
            break;
        }
    }
    OPAL_THREAD_UNLOCK(&coll_base_scratch_arenas_lock);
    free(segment);
}

/* The allocator, or NULL if there is none and the request must be a malloc */
static mca_allocator_base_module_t *coll_base_scratch_get_allocator(void)
{
    mca_allocator_base_module_t *alc = coll_base_scratch_allocator;

    if (OPAL_LIKELY(NULL != alc)) {
        opal_atomic_rmb();
        return alc;
    }
    if (coll_base_scratch_failed) {
        return NULL;
    }

    OPAL_THREAD_LOCK(&coll_base_scratch_setup_lock);
    alc = coll_base_scratch_allocator;
    if (NULL == alc && !coll_base_scratch_failed) {
        mca_allocator_base_component_t *component = NULL;

        if (NULL != ompi_coll_base_scratch_allocator_name) {
            component = mca_allocator_component_lookup(ompi_coll_base_scratch_allocator_name);
        }
        coll_base_scratch_arenas = (NULL == component)
                                       ? NULL
                                       : calloc(ompi_coll_base_scratch_max_arenas,
                                                sizeof(*coll_base_scratch_arenas));
        if (NULL != coll_base_scratch_arenas) {
            alc = component->allocator_init(true, coll_base_scratch_segment_alloc,
                                            coll_base_scratch_segment_free, NULL);
        }
        if (NULL == alc) {
            opal_output_verbose(1, ompi_coll_base_framework.framework_output,
                                "coll:base: scratch allocator \"%s\" is not available, "
                                "temporary buffers are not kept between calls",
                                (NULL == ompi_coll_base_scratch_allocator_name)
                                    ? "" : ompi_coll_base_scratch_allocator_name);
            free(coll_base_scratch_arenas);
            coll_base_scratch_arenas = NULL;
            coll_base_scratch_failed = true;
        } else {
            opal_atomic_wmb();
            coll_base_scratch_allocator = alc;
        }
    }
    OPAL_THREAD_UNLOCK(&coll_base_scratch_setup_lock);
    return alc;
}

void *ompi_coll_base_scratch_get(ompi_coll_base_scratch_type_t type __opal_attribute_unused__,
                                 size_t size)
{
    mca_allocator_base_module_t *alc;
    void *buf = NULL;

    if (0 == size) {
        size = 1;
    }
    if (size < ompi_coll_base_scratch_min_size || 0 >= ompi_coll_base_scratch_max_arenas
        || size > ompi_coll_base_scratch_arena_size) {
        return malloc(size);
    }
    alc = coll_base_scratch_get_allocator();
    if (NULL != alc) {
        buf = alc->alc_alloc(alc, size, COLL_BASE_SCRATCH_ALIGN);
    }
    /* Too large for the allocator, or every arena is taken and no more are allowed: this
     * buffer lives for the call only */
    return (NULL != buf) ? buf : malloc(size);
}

void ompi_coll_base_scratch_release(ompi_coll_base_scratch_type_t type __opal_attribute_unused__,
                                    void *buf)
{
    int num = coll_base_scratch_num_arenas;

    if (NULL == buf) {
        return;
    }
    opal_atomic_rmb();
    for (int i = 0; i < num; ++i) {
        const coll_base_scratch_arena_t *arena = &coll_base_scratch_arenas[i];
        if ((char *) buf > arena->base && (char *) buf < arena->base + arena->size) {
            mca_allocator_base_module_t *alc = coll_base_scratch_allocator;
            if (NULL != alc) {
                alc->alc_free(alc, buf);
            }
            return;
        }
    }
    free(buf);
}

void ompi_coll_base_scratch_finalize(void)
{
    mca_allocator_base_module_t *alc;

    OPAL_THREAD_LOCK(&coll_base_scratch_setup_lock);
    alc = coll_base_scratch_allocator;
    coll_base_scratch_allocator = NULL;
    coll_base_scratch_failed = false;
    OPAL_THREAD_UNLOCK(&coll_base_scratch_setup_lock);

    /* The allocator gives back, through our callback, the arenas it can tell are unused */
    if (NULL != alc) {
        (void) alc->alc_finalize(alc);
    }

    /* The coll framework is closed, so no buffer is in use any more: whatever arena is left,
     * because the allocator keeps its segments or because it could not tell, goes too */
    OPAL_THREAD_LOCK(&coll_base_scratch_arenas_lock);
    for (int i = 0; i < coll_base_scratch_num_arenas; ++i) {
        free(coll_base_scratch_arenas[i].base);
    }
    coll_base_scratch_num_arenas = 0;
    free(coll_base_scratch_arenas);
    coll_base_scratch_arenas = NULL;
    OPAL_THREAD_UNLOCK(&coll_base_scratch_arenas_lock);
}
