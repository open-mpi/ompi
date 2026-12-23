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
 * Dynamic Processes with Process Sets (DPP), see instance_dpp.h.
 *
 * The non-blocking calls are PMIx callbacks: they only queue the request
 * once the answer is in; a low priority progress function then hands the
 * answer to the application (in the application's thread) and completes
 * the request.
 */

#include "ompi_config.h"

#include <string.h>
#include <strings.h>
#include <unistd.h>

#include "opal/mca/mpool/base/base.h"
#include "opal/runtime/opal_progress.h"
#include "opal/util/argv.h"

#include "ompi/errhandler/errcode-internal.h"
#include "ompi/instance/instance_dpp.h"
#include "ompi/runtime/params.h"

#if OMPI_HAVE_DPP

typedef enum {
    DPP_PSETOP,
    DPP_LOOKUP,
} dpp_kind_t;

typedef struct {
    ompi_request_t super;
    dpp_kind_t kind;
    /* the answer */
    pmix_status_t status;
    pmix_info_t *res;
    size_t nres;
    /* what was asked, kept until the answer is in */
    pmix_info_t *req_info;
    size_t nreq_info;
    char **keys;
    bool partial;
    /* where the application wants the answer */
    int *pset_op;
    char *output;
    int output_size;
    bool fortran;
    ompi_info_t *keys_values;
} dpp_request_t;

static void dpp_request_construct (dpp_request_t *req)
{
    req->status = PMIX_SUCCESS;
    req->res = NULL;
    req->nres = 0;
    req->req_info = NULL;
    req->nreq_info = 0;
    req->keys = NULL;
    req->partial = false;
    req->keys_values = NULL;
}

static void dpp_request_destruct (dpp_request_t *req)
{
    if (NULL != req->res) {
        PMIX_INFO_FREE(req->res, req->nres);
    }
    if (NULL != req->req_info) {
        PMIX_INFO_FREE(req->req_info, req->nreq_info);
    }
    opal_argv_free (req->keys);
    if (NULL != req->keys_values) {
        OBJ_RELEASE(req->keys_values);
    }
}

OBJ_CLASS_INSTANCE(dpp_request_t, ompi_request_t, dpp_request_construct, dpp_request_destruct);

static opal_mutex_t dpp_lock;
static opal_list_t dpp_ready_list;  /* dpp_request_t to complete */
static opal_atomic_int32_t dpp_nready = 0;
static bool dpp_initialized = false;
static char *dpp_launch_pset = NULL;

/****    PSetOp types    ****/

/* MPI_PSETOP_* (the index) to PMIX_PSETOP_*. GROINK - the resource manager
 * decides whether to grow or shrink - is PMIx's REPLACE. */
static const uint8_t dpp_pmix_ops[] = {
    [MPI_PSETOP_NULL] = PMIX_PSETOP_NULL,
    [MPI_PSETOP_ADD] = PMIX_PSETOP_ADD,
    [MPI_PSETOP_SUB] = PMIX_PSETOP_SUB,
    [MPI_PSETOP_GROW] = PMIX_PSETOP_GROW,
    [MPI_PSETOP_SHRINK] = PMIX_PSETOP_SHRINK,
    [MPI_PSETOP_GROINK] = PMIX_PSETOP_REPLACE,
    [MPI_PSETOP_UNION] = PMIX_PSETOP_UNION,
    [MPI_PSETOP_DIFFERENCE] = PMIX_PSETOP_DIFFERENCE,
    [MPI_PSETOP_INTERSECTION] = PMIX_PSETOP_INTERSECTION,
    [MPI_PSETOP_SPLIT] = PMIX_PSETOP_SPLIT,
    [MPI_PSETOP_CANCEL] = PMIX_PSETOP_CANCEL,
    [MPI_PSETOP_UPDATE] = PMIX_PSETOP_UPDATE,
};

#define DPP_NUM_OPS (sizeof(dpp_pmix_ops) / sizeof(dpp_pmix_ops[0]))

/****    helpers    ****/

/* the name of the process set we were launched in, which mpi://WORLD stands for */
static const char *dpp_world (void)
{
    pmix_info_t *res = NULL, *found;
    pmix_query_t query;
    pmix_status_t rc;
    size_t nres = 0;
    bool refresh = true;

    if (NULL != dpp_launch_pset) {
        return dpp_launch_pset;
    }
    /* it is defined right after the launch: wait for it like for any set */
    for (int ms = 0 ; ms <= ompi_mpi_pset_timeout && NULL == dpp_launch_pset ; ms += 10) {
        PMIX_QUERY_CONSTRUCT(&query);
        PMIX_ARGV_APPEND(rc, query.keys, PMIX_QUERY_LAUNCH_PSET);
        query.nqual = 2;
        PMIX_INFO_CREATE(query.qualifiers, 2);
        PMIX_INFO_LOAD(&query.qualifiers[0], PMIX_PROCID, &opal_process_info.myprocid, PMIX_PROC);
        PMIX_INFO_LOAD(&query.qualifiers[1], PMIX_QUERY_REFRESH_CACHE, &refresh, PMIX_BOOL);
        rc = PMIx_Query_info (&query, 1, &res, &nres);
        PMIX_QUERY_DESTRUCT(&query);
        if ((PMIX_SUCCESS == rc || PMIX_ERR_PARTIAL_SUCCESS == rc) &&
            NULL != (found = ompi_instance_query_find (res, nres, PMIX_QUERY_LAUNCH_PSET)) &&
            PMIX_STRING == found->value.type) {
            dpp_launch_pset = strdup (found->value.data.string);
        }
        if (NULL != res) {
            PMIX_INFO_FREE(res, nres);
            res = NULL;
        }
        if (NULL == dpp_launch_pset) {
            usleep (10000);
        }
    }
    return dpp_launch_pset;
}

/* the runtime's names of comma separated process sets */
static char *dpp_names (const char *psets)
{
    char **names, *joined;

    if (NULL == psets || '\0' == psets[0]) {
        return strdup ("");
    }
    names = opal_argv_split_with_empty (psets, ',');
    for (int n = 0 ; NULL != names && NULL != names[n] ; ++n) {
        if (0 == strcasecmp (names[n], "mpi://WORLD") && NULL != dpp_world ()) {
            free (names[n]);
            names[n] = strdup (dpp_launch_pset);
        }
    }
    joined = opal_argv_join (names, ',');
    opal_argv_free (names);
    return joined;
}

static int dpp_info_to_pmix (ompi_info_t *info, pmix_info_t **pinfo, size_t *npinfo)
{
    opal_cstring_t *key, *value;
    int nkeys = 0, flag, rc;

    *pinfo = NULL;
    *npinfo = 0;
    if (NULL == info || (ompi_info_t *) MPI_INFO_NULL == info) {
        return OMPI_SUCCESS;
    }
    if (OMPI_SUCCESS != (rc = ompi_info_get_nkeys (info, &nkeys)) || 0 == nkeys) {
        return rc;
    }
    PMIX_INFO_CREATE(*pinfo, (size_t) nkeys);
    *npinfo = (size_t) nkeys;
    for (int n = 0 ; n < nkeys && OMPI_SUCCESS == rc ; ++n) {
        if (OMPI_SUCCESS != (rc = ompi_info_get_nthkey (info, n, &key))) {
            break;
        }
        rc = ompi_info_get (info, key->string, &value, &flag);
        if (OMPI_SUCCESS == rc && flag) {
            PMIX_INFO_LOAD(&(*pinfo)[n], key->string, value->string, PMIX_STRING);
            OBJ_RELEASE(value);
        }
        OBJ_RELEASE(key);
    }
    if (OMPI_SUCCESS != rc) {
        PMIX_INFO_FREE(*pinfo, *npinfo);
        *pinfo = NULL;
        *npinfo = 0;
    }
    return rc;
}

/* a boolean info value of the application */
static bool dpp_info_bool (ompi_info_t *info, const char *key)
{
    opal_cstring_t *value;
    bool result = false;
    int flag;

    if (NULL == info || (ompi_info_t *) MPI_INFO_NULL == info) {
        return false;
    }
    if (OMPI_SUCCESS == ompi_info_get (info, key, &value, &flag) && flag) {
        (void) opal_cstring_to_bool (value, &result);
        OBJ_RELEASE(value);
    }
    return result;
}

/* the data range of a dictionary: mpi_scope, by default the session */
static pmix_data_range_t dpp_scope (ompi_info_t *info)
{
    static const struct {
        const char *name;
        pmix_data_range_t range;
    } scopes[] = {
        {"session", PMIX_RANGE_SESSION},
        {"global", PMIX_RANGE_GLOBAL},
        {"job", PMIX_RANGE_NAMESPACE},
        {"node", PMIX_RANGE_LOCAL},
    };
    pmix_data_range_t range = PMIX_RANGE_SESSION;
    opal_cstring_t *value;
    int flag;

    if (NULL == info || (ompi_info_t *) MPI_INFO_NULL == info) {
        return range;
    }
    if (OMPI_SUCCESS == ompi_info_get (info, "mpi_scope", &value, &flag) && flag) {
        for (size_t n = 0 ; n < sizeof(scopes) / sizeof(scopes[0]) ; ++n) {
            if (0 == strcasecmp (value->string, scopes[n].name)) {
                range = scopes[n].range;
            }
        }
        OBJ_RELEASE(value);
    }
    return range;
}

/* the info that names a dictionary: "pset://<name>" is the data of the
 * process set <name>, which the runtime keeps as data tagged with it */
static void dpp_dict_tag (pmix_info_t *info, const char *dictname)
{
    char *name;

    if (0 == strncasecmp (dictname, "pset://", 7)) {
        name = dpp_names (dictname + 7);
    } else {
        name = strdup (dictname);
    }
    PMIX_INFO_LOAD(info, PMIX_PSET_NAME, name, PMIX_STRING);
    free (name);
}

/****    requests    ****/

static int dpp_request_free (ompi_request_t **request)
{
    OMPI_REQUEST_FINI(*request);
    OBJ_RELEASE(*request);
    *request = MPI_REQUEST_NULL;
    return OMPI_SUCCESS;
}

static int dpp_request_cancel (ompi_request_t *request, int complete)
{
    /* a PSetOp is canceled by an MPI_PSETOP_CANCEL on its input */
    (void) request;
    (void) complete;
    return OMPI_SUCCESS;
}

/* the reference it is created with belongs to the call in flight */
static dpp_request_t *dpp_request_new (dpp_kind_t kind)
{
    dpp_request_t *req = OBJ_NEW(dpp_request_t);

    if (NULL == req) {
        return NULL;
    }
    OMPI_REQUEST_INIT(&req->super, false);
    req->super.req_type = OMPI_REQUEST_NOOP;
    req->super.req_state = OMPI_REQUEST_ACTIVE;
    req->super.req_free = dpp_request_free;
    req->super.req_cancel = dpp_request_cancel;
    req->super.req_status.MPI_ERROR = MPI_SUCCESS;
    req->kind = kind;
    return req;
}

/* the answer is in (in a PMIx callback): we own res */
static void dpp_answer (dpp_request_t *req, pmix_status_t status, pmix_info_t *res, size_t nres)
{
    req->status = status;
    req->res = res;
    req->nres = nres;
    opal_mutex_lock (&dpp_lock);
    opal_list_append (&dpp_ready_list, &req->super.super.super);
    opal_mutex_unlock (&dpp_lock);
    opal_atomic_add_fetch_32 (&dpp_nready, 1);
}

/* hand the request to the application, or wait for it */
static int dpp_return (dpp_request_t *req, ompi_request_t **request)
{
    ompi_request_t *r = &req->super;

    OBJ_RETAIN(req);
    if (NULL != request) {
        *request = r;
        return OMPI_SUCCESS;
    }
    return ompi_request_wait (&r, MPI_STATUS_IGNORE);
}

/* the PSetOp was not carried out: no resources, canceled, or there was no
 * open PSetOp to cancel or update */
static bool dpp_declined (pmix_status_t status)
{
    return PMIX_ERR_EXISTS == status || PMIX_ERR_OUT_OF_RESOURCE == status ||
           PMIX_ERR_ALLOC_CANCELED == status;
}

static int dpp_finish_psetop (dpp_request_t *req)
{
    const char *names = "";
    pmix_info_t *found;
    char *copy;
    size_t len;

    if (dpp_declined (req->status)) {
        *req->pset_op = MPI_PSETOP_NULL;
    } else if (PMIX_ERR_NOT_SUPPORTED == req->status) {
        /* the runtime does not carry out set operations */
        return MPI_ERR_UNSUPPORTED_OPERATION;
    } else if (PMIX_SUCCESS != req->status) {
        return opal_pmix_convert_status (req->status);
    } else if (NULL != (found = ompi_instance_query_find (req->res, req->nres, PMIX_PSETOP_OUTPUT)) &&
               PMIX_STRING == found->value.type) {
        names = found->value.data.string;
    }

    len = strlen (names) + 1;
    if (req->fortran) {
        if (len - 1 > (size_t) req->output_size) {
            return MPI_ERR_TRUNCATE;
        }
        memcpy (req->output, names, len - 1);
        memset (req->output + len - 1, ' ', (size_t) req->output_size - (len - 1));
        return OMPI_SUCCESS;
    }
    if (-1 == req->output_size) {
        /* the application frees it with MPI_Free_mem */
        copy = (char *) mca_mpool_base_alloc (len, NULL, NULL);
        if (NULL == copy) {
            return OMPI_ERR_OUT_OF_RESOURCE;
        }
        memcpy (copy, names, len);
        *((char **) req->output) = copy;
        return OMPI_SUCCESS;
    }
    if (len > (size_t) req->output_size) {
        if (0 < req->output_size) {
            req->output[0] = '\0';
        }
        return MPI_ERR_TRUNCATE;
    }
    memcpy (req->output, names, len);
    return OMPI_SUCCESS;
}

static int dpp_finish_lookup (dpp_request_t *req)
{
    int rc = OMPI_SUCCESS;

    if (PMIX_ERR_NOT_FOUND == req->status) {
        return MPI_ERR_NAME;
    }
    if (PMIX_SUCCESS != req->status) {
        return opal_pmix_convert_status (req->status);
    }
    /* string values only */
    for (size_t n = 0 ; n < req->nres && OMPI_SUCCESS == rc ; ++n) {
        if ('\0' != req->res[n].key[0] && PMIX_STRING == req->res[n].value.type) {
            rc = ompi_info_set (req->keys_values, req->res[n].key, req->res[n].value.data.string);
        }
    }
    return rc;
}

/* complete a request in the application's thread */
static void dpp_finish (dpp_request_t *req)
{
    int rc;

    rc = (DPP_PSETOP == req->kind) ? dpp_finish_psetop (req) : dpp_finish_lookup (req);
    req->super.req_status.MPI_ERROR = (OMPI_SUCCESS == rc) ? MPI_SUCCESS
                                                           : ompi_errcode_get_mpi_code (rc);
    ompi_request_complete (&req->super, true);
    OBJ_RELEASE(req);
}

static int dpp_progress (void)
{
    opal_list_item_t *item;
    int count = 0;

    if (0 == dpp_nready) {
        return 0;
    }
    for (;;) {
        opal_mutex_lock (&dpp_lock);
        item = opal_list_remove_first (&dpp_ready_list);
        opal_mutex_unlock (&dpp_lock);
        if (NULL == item) {
            break;
        }
        opal_atomic_add_fetch_32 (&dpp_nready, -1);
        dpp_finish ((dpp_request_t *) item);
        ++count;
    }
    return count;
}

/****    PSetOps    ****/

static void dpp_psetop_cb (pmix_status_t status, pmix_info_t *info, size_t ninfo, void *cbdata,
                           pmix_release_cbfunc_t release_fn, void *release_cbdata)
{
    dpp_request_t *req = (dpp_request_t *) cbdata;
    pmix_info_t *res = NULL;

    if (0 < ninfo) {
        PMIX_INFO_CREATE(res, ninfo);
        for (size_t n = 0 ; n < ninfo ; ++n) {
            PMIX_INFO_XFER(&res[n], &info[n]);
        }
    }
    if (NULL != release_fn) {
        release_fn (release_cbdata);
    }
    dpp_answer (req, status, res, ninfo);
}

int ompi_instance_ipsetop (ompi_instance_t *instance, int *pset_op, const char *input_psets,
                           ompi_info_t *col_info, char *output_psets, int output_size,
                           bool fortran, ompi_request_t **request)
{
    if (!ompi_mpi_dpp) {
        return MPI_ERR_UNSUPPORTED_OPERATION;
    }
    pmix_info_t *col = NULL;
    pmix_data_array_t darray;
    size_t ncol = 0;
    dpp_request_t *req;
    pmix_status_t prc;
    char *inputs;
    uint8_t type;
    int rc;

    (void) instance;
    if (0 > *pset_op || DPP_NUM_OPS <= (size_t) *pset_op || NULL == output_psets ||
        -1 > output_size || (fortran && 0 > output_size)) {
        return OMPI_ERR_BAD_PARAM;
    }
    if (OMPI_SUCCESS != (rc = dpp_info_to_pmix (col_info, &col, &ncol))) {
        return rc;
    }
    /* an MPI_PSETOP_UPDATE names the type of the operation it updates
     * ("update_type") as an MPI_PSETOP_* value: the runtime knows PMIX_PSETOP_* */
    if (MPI_PSETOP_UPDATE == *pset_op) {
        for (size_t n = 0 ; n < ncol ; ++n) {
            if (PMIX_CHECK_KEY(&col[n], "update_type") && PMIX_STRING == col[n].value.type) {
                char *end, num[8];
                long op = strtol (col[n].value.data.string, &end, 10);
                if ('\0' != *end || 0 > op || DPP_NUM_OPS <= (size_t) op) {
                    PMIX_INFO_FREE(col, ncol);
                    return OMPI_ERR_BAD_PARAM;
                }
                snprintf (num, sizeof(num), "%d", (int) dpp_pmix_ops[op]);
                PMIX_INFO_DESTRUCT(&col[n]);
                PMIX_INFO_LOAD(&col[n], "update_type", num, PMIX_STRING);
            }
        }
    }
    if (NULL == (req = dpp_request_new (DPP_PSETOP))) {
        if (NULL != col) {
            PMIX_INFO_FREE(col, ncol);
        }
        return OMPI_ERR_OUT_OF_RESOURCE;
    }
    req->pset_op = pset_op;
    req->output = output_psets;
    req->output_size = output_size;
    req->fortran = fortran;

    type = dpp_pmix_ops[*pset_op];
    inputs = dpp_names (input_psets);
    req->nreq_info = 3;
    PMIX_INFO_CREATE(req->req_info, req->nreq_info);
    PMIX_INFO_LOAD(&req->req_info[0], PMIX_PSETOP_TYPE, &type, PMIX_UINT8);
    PMIX_INFO_LOAD(&req->req_info[1], PMIX_PSETOP_INPUT, inputs, PMIX_STRING);
    PMIX_DATA_ARRAY_CONSTRUCT(&darray, ncol, PMIX_INFO);
    for (size_t n = 0 ; n < ncol ; ++n) {
        PMIX_INFO_XFER(&((pmix_info_t *) darray.array)[n], &col[n]);
    }
    PMIX_INFO_LOAD(&req->req_info[2], PMIX_PSETOP_COL, &darray, PMIX_DATA_ARRAY);
    PMIX_DATA_ARRAY_DESTRUCT(&darray);
    free (inputs);
    if (NULL != col) {
        PMIX_INFO_FREE(col, ncol);
    }

    prc = PMIx_Allocation_request_nb (PMIX_ALLOC_SETOP, req->req_info, req->nreq_info,
                                      dpp_psetop_cb, req);
    if (PMIX_SUCCESS != prc) {
        dpp_answer (req, prc, NULL, 0);
    }
    return dpp_return (req, request);
}

/****    dictionaries    ****/

int ompi_dict_create (const char *dictname, ompi_info_t *info)
{
    if (!ompi_mpi_dpp) {
        return MPI_ERR_UNSUPPORTED_OPERATION;
    }
    /* the runtime keeps data under any tag: there is nothing to set up */
    (void) info;
    return (NULL == dictname || '\0' == dictname[0]) ? OMPI_ERR_BAD_PARAM : OMPI_SUCCESS;
}

int ompi_dict_remove (const char *dictname)
{
    if (!ompi_mpi_dpp) {
        return MPI_ERR_UNSUPPORTED_OPERATION;
    }
    pmix_info_t info;
    pmix_status_t rc;

    /* all keys we published in it */
    dpp_dict_tag (&info, dictname);
    rc = PMIx_Unpublish (NULL, &info, 1);
    PMIX_INFO_DESTRUCT(&info);
    return (PMIX_SUCCESS == rc || PMIX_ERR_NOT_FOUND == rc) ? OMPI_SUCCESS
                                                             : opal_pmix_convert_status (rc);
}

int ompi_dict_data_publish (const char *dictname, ompi_info_t *keys_values, ompi_info_t *info)
{
    if (!ompi_mpi_dpp) {
        return MPI_ERR_UNSUPPORTED_OPERATION;
    }
    pmix_data_range_t range = dpp_scope (info);
    pmix_info_t *data, *publish;
    size_t ndata;
    pmix_status_t rc;
    int ret;

    if (OMPI_SUCCESS != (ret = dpp_info_to_pmix (keys_values, &data, &ndata)) || 0 == ndata) {
        return ret;
    }
    PMIX_INFO_CREATE(publish, ndata + 2);
    for (size_t n = 0 ; n < ndata ; ++n) {
        PMIX_INFO_XFER(&publish[n], &data[n]);
    }
    dpp_dict_tag (&publish[ndata], dictname);
    PMIX_INFO_LOAD(&publish[ndata + 1], PMIX_RANGE, &range, PMIX_DATA_RANGE);
    rc = PMIx_Publish (publish, ndata + 2);
    PMIX_INFO_FREE(publish, ndata + 2);
    PMIX_INFO_FREE(data, ndata);
    return opal_pmix_convert_status (rc);
}

/* the looked up values as infos; a PMIX_PSET_INFO value contributes its infos */
static void dpp_lookup_cb (pmix_status_t status, pmix_pdata_t data[], size_t ndata, void *cbdata)
{
    dpp_request_t *req = (dpp_request_t *) cbdata;
    pmix_info_t *res = NULL;
    size_t nres = 0, k = 0;

    for (size_t n = 0 ; n < ndata ; ++n) {
        if (PMIX_CHECK_KEY(&data[n], PMIX_PSET_INFO) && PMIX_DATA_ARRAY == data[n].value.type) {
            nres += data[n].value.data.darray->size;
        } else if (PMIX_UNDEF != data[n].value.type) {
            ++nres;
        }
    }
    if (0 < nres) {
        PMIX_INFO_CREATE(res, nres);
    }
    for (size_t n = 0 ; n < ndata ; ++n) {
        if (PMIX_CHECK_KEY(&data[n], PMIX_PSET_INFO) && PMIX_DATA_ARRAY == data[n].value.type) {
            pmix_info_t *info = (pmix_info_t *) data[n].value.data.darray->array;
            for (size_t i = 0 ; i < data[n].value.data.darray->size ; ++i) {
                PMIX_INFO_XFER(&res[k++], &info[i]);
            }
        } else if (PMIX_UNDEF != data[n].value.type) {
            PMIX_LOAD_KEY(res[k].key, data[n].key);
            PMIx_Value_xfer (&res[k++].value, &data[n].value);
        }
    }
    /* some keys were found: a success only if the application allows it */
    if (PMIX_SUCCESS != status && 0 < nres) {
        status = req->partial ? PMIX_SUCCESS : PMIX_ERR_NOT_FOUND;
    }
    dpp_answer (req, status, res, nres);
}

int ompi_dict_data_lookup (const char *dictname, ompi_info_t *keys_values, ompi_info_t *info,
                           ompi_request_t **request)
{
    if (!ompi_mpi_dpp) {
        return MPI_ERR_UNSUPPORTED_OPERATION;
    }
    pmix_data_range_t range = dpp_scope (info);
    opal_cstring_t *key;
    dpp_request_t *req;
    pmix_status_t prc;
    int nkeys = 0, rc;
    bool wait;

    if (NULL == keys_values || (ompi_info_t *) MPI_INFO_NULL == keys_values) {
        return OMPI_ERR_BAD_PARAM;
    }
    if (OMPI_SUCCESS != (rc = ompi_info_get_nkeys (keys_values, &nkeys))) {
        return rc;
    }
    if (NULL == (req = dpp_request_new (DPP_LOOKUP))) {
        return OMPI_ERR_OUT_OF_RESOURCE;
    }
    if (NULL == request) {
        wait = dpp_info_bool (info, "mpi_wait");
        req->partial = dpp_info_bool (info, "mpi_allow_partial_success");
    } else {
        /* the non-blocking lookup has no options: it waits for all keys */
        wait = true;
    }
    OBJ_RETAIN(keys_values);
    req->keys_values = keys_values;
    if (0 == nkeys) {
        dpp_answer (req, PMIX_SUCCESS, NULL, 0);
        return dpp_return (req, request);
    }
    for (int n = 0 ; n < nkeys ; ++n) {
        if (OMPI_SUCCESS != (rc = ompi_info_get_nthkey (keys_values, n, &key))) {
            OBJ_RELEASE(req);
            return rc;
        }
        opal_argv_append_nosize (&req->keys, key->string);
        OBJ_RELEASE(key);
    }

    req->nreq_info = wait ? 3 : 2;
    PMIX_INFO_CREATE(req->req_info, req->nreq_info);
    dpp_dict_tag (&req->req_info[0], dictname);
    PMIX_INFO_LOAD(&req->req_info[1], PMIX_RANGE, &range, PMIX_DATA_RANGE);
    if (wait) {
        PMIX_INFO_LOAD(&req->req_info[2], PMIX_WAIT, &wait, PMIX_BOOL);
    }
    prc = PMIx_Lookup_nb (req->keys, req->req_info, req->nreq_info, dpp_lookup_cb, req);
    if (PMIX_SUCCESS != prc) {
        dpp_answer (req, prc, NULL, 0);
    }
    return dpp_return (req, request);
}

int ompi_dict_data_unpublish (const char *dictname, ompi_info_t *keys)
{
    if (!ompi_mpi_dpp) {
        return MPI_ERR_UNSUPPORTED_OPERATION;
    }
    char **names = NULL;
    opal_cstring_t *key;
    pmix_info_t info;
    pmix_status_t prc;
    int nkeys = 0, rc;

    if (OMPI_SUCCESS != (rc = ompi_info_get_nkeys (keys, &nkeys)) || 0 == nkeys) {
        return rc;
    }
    for (int n = 0 ; n < nkeys ; ++n) {
        if (OMPI_SUCCESS != (rc = ompi_info_get_nthkey (keys, n, &key))) {
            opal_argv_free (names);
            return rc;
        }
        opal_argv_append_nosize (&names, key->string);
        OBJ_RELEASE(key);
    }
    dpp_dict_tag (&info, dictname);
    prc = PMIx_Unpublish (names, &info, 1);
    PMIX_INFO_DESTRUCT(&info);
    opal_argv_free (names);
    return opal_pmix_convert_status (prc);
}

/****    process set info    ****/

int ompi_instance_dpp_pset_info (const char *pset_name, opal_info_t *info)
{
    if (!ompi_mpi_dpp) {
        return OMPI_SUCCESS;
    }
    bool world = (0 == strcasecmp (pset_name, "mpi://WORLD"));
    bool self = (0 == strcasecmp (pset_name, "mpi://SELF"));
    pmix_info_t *res = NULL, *found;
    const char *name = pset_name;
    bool dyn = false, refresh = true;
    pmix_query_t query;
    pmix_status_t rc;
    size_t nres = 0;
    int ret;

    if (world || self) {
        /* we are as dynamic as the set we were launched in */
        name = dpp_world ();
    } else if (0 == strncasecmp (pset_name, "mpix://", 7)) {
        name = NULL;
    }

    if (NULL != name) {
        /* the PSetOp that created the set */
        PMIX_QUERY_CONSTRUCT(&query);
        PMIX_ARGV_APPEND(rc, query.keys, PMIX_QUERY_PSET_SOURCE_OP);
        query.nqual = 2;
        PMIX_INFO_CREATE(query.qualifiers, 2);
        PMIX_INFO_LOAD(&query.qualifiers[0], PMIX_PSET_NAME, name, PMIX_STRING);
        PMIX_INFO_LOAD(&query.qualifiers[1], PMIX_QUERY_REFRESH_CACHE, &refresh, PMIX_BOOL);
        rc = PMIx_Query_info (&query, 1, &res, &nres);
        PMIX_QUERY_DESTRUCT(&query);
        if ((PMIX_SUCCESS == rc || PMIX_ERR_PARTIAL_SUCCESS == rc) &&
            NULL != (found = ompi_instance_query_find (res, nres, PMIX_QUERY_PSET_SOURCE_OP))) {
            dyn = (PMIX_PSETOP_ADD == found->value.data.uint8);
        }
        if (NULL != res) {
            PMIX_INFO_FREE(res, nres);
        }
    }

    if (OPAL_SUCCESS != (ret = opal_info_set (info, "mpi_dyn", dyn ? "True" : "False"))) {
        return ret;
    }
    /* a name the runtime defined is unique and never reused, so the set
     * is its own alias; WORLD is the set the job was launched in */
    if (world) {
        name = dpp_launch_pset;
    } else if (self || 0 == strncasecmp (pset_name, "mpi://", 6)) {
        name = NULL;
    } else {
        name = pset_name;
    }
    if (NULL != name) {
        return opal_info_set (info, "mpi_alias", name);
    }
    return OMPI_SUCCESS;
}

/****    setup    ****/

int ompi_instance_dpp_init (void)
{
    if (!ompi_mpi_dpp) {
        return OMPI_SUCCESS;
    }
    OBJ_CONSTRUCT(&dpp_lock, opal_mutex_t);
    OBJ_CONSTRUCT(&dpp_ready_list, opal_list_t);
    /* not low priority: an application polls its PSetOp with MPI_Test
     * between phases, so a single test has to complete an answered one.
     * Without one ready it is a single load. */
    opal_progress_register (dpp_progress);
    dpp_initialized = true;
    return OMPI_SUCCESS;
}

void ompi_instance_dpp_finalize (void)
{
    if (!dpp_initialized) {
        return;
    }
    opal_progress_unregister (dpp_progress);
    OBJ_DESTRUCT(&dpp_ready_list);
    OBJ_DESTRUCT(&dpp_lock);
    free (dpp_launch_pset);
    dpp_launch_pset = NULL;
    dpp_initialized = false;
}

#else /* OMPI_HAVE_DPP */

/* the PMIx does not support PSetOps */

int ompi_instance_dpp_init (void)
{
    return OMPI_SUCCESS;
}

void ompi_instance_dpp_finalize (void)
{
}

int ompi_instance_dpp_pset_info (const char *pset_name, opal_info_t *info)
{
    return OMPI_SUCCESS;
}

int ompi_instance_ipsetop (ompi_instance_t *instance, int *pset_op, const char *input_psets,
                           ompi_info_t *col_info, char *output_psets, int output_size,
                           bool fortran, ompi_request_t **request)
{
    return MPI_ERR_UNSUPPORTED_OPERATION;
}

int ompi_dict_create (const char *dictname, ompi_info_t *info)
{
    return MPI_ERR_UNSUPPORTED_OPERATION;
}

int ompi_dict_remove (const char *dictname)
{
    return MPI_ERR_UNSUPPORTED_OPERATION;
}

int ompi_dict_data_publish (const char *dictname, ompi_info_t *keys_values, ompi_info_t *info)
{
    return MPI_ERR_UNSUPPORTED_OPERATION;
}

int ompi_dict_data_lookup (const char *dictname, ompi_info_t *keys_values, ompi_info_t *info,
                           ompi_request_t **request)
{
    return MPI_ERR_UNSUPPORTED_OPERATION;
}

int ompi_dict_data_unpublish (const char *dictname, ompi_info_t *keys)
{
    return MPI_ERR_UNSUPPORTED_OPERATION;
}

#endif /* OMPI_HAVE_DPP */
