/* SPDX-License-Identifier: BSD-3-Clause-Open-MPI */
#include "opal_config.h"

#include "common_ucx.h"
#include "common_ucx_wpool.h"
#include "common_ucx_wpool_int.h"
#include "opal/mca/base/mca_base_framework.h"
#include "opal/mca/base/mca_base_var.h"
#include "opal/mca/pmix/pmix-internal.h"
#include "opal/memoryhooks/memory.h"
#include "opal/util/minmax.h"
#include "opal/util/proc.h"
#include "opal/util/sys_limits.h"
#include "opal/util/sys_limits.h"
#include <ucm/api/ucm.h>

/*******************************************************************************
 *******************************************************************************
 *
 * Worker Pool (wpool) framework
 * Used to manage multi-threaded implementation of UCX for ompi/OSC & OSHMEM
 *
 *******************************************************************************
 ******************************************************************************/

OBJ_CLASS_INSTANCE(opal_common_ucx_winfo_t, opal_list_item_t, NULL, _winfo_destructor);
OBJ_CLASS_INSTANCE(_ctx_record_t, opal_list_item_t, NULL, NULL);
OBJ_CLASS_INSTANCE(_mem_record_t, opal_list_item_t, NULL, NULL);

// TODO: Remove once debug is completed
#ifdef OPAL_COMMON_UCX_WPOOL_DBG
__thread FILE *tls_pf = NULL;
__thread int initialized = 0;
#endif

bool opal_common_ucx_thread_enabled = false;
bool opal_common_ucx_single_threaded = true;
opal_atomic_int64_t opal_common_ucx_ep_counts = 0;
opal_atomic_int64_t opal_common_ucx_unpacked_rkey_counts = 0;

static _ctx_record_t *_tlocal_add_ctx_rec(opal_common_ucx_ctx_t *ctx);
static void _tlocal_ctx_rec_cleanup(_ctx_record_t *ctx_rec);
static void _tlocal_mem_rec_cleanup(_mem_record_t *mem_rec);
static void _ctx_rec_destructor(void *arg);
static void _mem_rec_destructor(void *arg);

/* -----------------------------------------------------------------------------
 * Worker information (winfo) management functionality
 *----------------------------------------------------------------------------*/
static opal_common_ucx_winfo_t *_winfo_create(opal_common_ucx_wpool_t *wpool)
{
    ucp_worker_params_t worker_params;
    ucp_worker_h worker;
    ucs_status_t status;
    opal_common_ucx_winfo_t *winfo = NULL;

    if (opal_common_ucx_thread_enabled || wpool->dflt_winfo == NULL) {
        memset(&worker_params, 0, sizeof(worker_params));
        worker_params.field_mask = UCP_WORKER_PARAM_FIELD_THREAD_MODE;
        worker_params.thread_mode = opal_common_ucx_single_threaded ? UCS_THREAD_MODE_SINGLE : UCS_THREAD_MODE_SERIALIZED;
        status = ucp_worker_create(wpool->ucp_ctx, &worker_params, &worker);
        if (UCS_OK != status) {
            MCA_COMMON_UCX_ERROR("ucp_worker_create failed: %d", status);
            goto exit;
        }
    } else {
        /* Single threaded application can reuse the default worker */
        worker = wpool->dflt_winfo->worker;
    }

    winfo = OBJ_NEW(opal_common_ucx_winfo_t);
    if (NULL == winfo) {
        MCA_COMMON_UCX_ERROR("Cannot allocate memory for worker info");
        goto release_worker;
    }

    OBJ_CONSTRUCT(&winfo->mutex, opal_recursive_mutex_t);
    winfo->worker = worker;
    winfo->endpoints = NULL;
    winfo->comm_size = 0;
    winfo->inflight_ops = NULL;
    winfo->global_inflight_ops = 0;
    winfo->inflight_req = UCS_OK;
    winfo->is_dflt_winfo = false;

    return winfo;

release_worker:
    ucp_worker_destroy(worker);
exit:
    return winfo;
}

/* flush and close the endpoints, leaving the worker itself alive */
static void _winfo_close_eps(opal_common_ucx_winfo_t *winfo)
{
    size_t i;

    if (winfo->inflight_req != UCS_OK) {
        opal_common_ucx_wait_request_mt(winfo->inflight_req, "opal_common_ucx_flush");
        winfo->inflight_req = UCS_OK;
    }

    if (!opal_common_ucx_thread_enabled) {
        return;
    }

    for (i = 0; i < winfo->comm_size; i++) {
        if (NULL != winfo->endpoints[i]) {
            ucp_ep_destroy(winfo->endpoints[i]);
            winfo->endpoints[i] = NULL;
            OPAL_COMMON_UCX_DEBUG_ATOMIC_ADD(opal_common_ucx_ep_counts, -1);
        }
        assert(winfo->inflight_ops[i] == 0);
    }
}

static void _winfo_destructor(opal_common_ucx_winfo_t *winfo)
{
    _winfo_close_eps(winfo);

    assert(winfo->global_inflight_ops == 0);

    if (winfo->comm_size != 0) {
        free(winfo->endpoints);
        free(winfo->inflight_ops);
    }
    winfo->endpoints = NULL;
    winfo->comm_size = 0;

    OBJ_DESTRUCT(&winfo->mutex);
    if (opal_common_ucx_thread_enabled || winfo->is_dflt_winfo) {
        ucp_worker_destroy(winfo->worker);
    }

}

/* -----------------------------------------------------------------------------
 * Thread-local storage management functionality
 *----------------------------------------------------------------------------*/

/* Protects the tables of all pools and the tls_* fields of a pool. It is static
 * because an exiting thread can get here after its pool was finalized. */
static opal_mutex_t _tls_mutex = OPAL_MUTEX_STATIC_INIT;
static opal_common_ucx_tls_table_t *_tls_tables = NULL;

/* The place of a table in the list, a pointer to NULL if it is not there */
static opal_common_ucx_tls_table_t **_tls_table_find(opal_common_ucx_tls_table_t *table)
{
    opal_common_ucx_tls_table_t **link = &_tls_tables;

    while (NULL != *link && table != *link) {
        link = &(*link)->next;
    }
    return link;
}

/* Take the next record, from slot *next on, that belongs to a live key with this
 * destructor */
static opal_common_ucx_tls_key_t *_tls_table_take(opal_common_ucx_tls_table_t *table,
                                                  opal_tsd_destructor_t destructor, int *next,
                                                  void **record)
{
    while (*next < table->size) {
        int i = (*next)++;
        opal_common_ucx_tls_slot_t *slot = &table->slots[i];
        opal_common_ucx_tls_key_t *key;

        key = (opal_common_ucx_tls_key_t *) opal_pointer_array_get_item(&table->wpool->tls_keys, i);
        if (NULL != key && key->serial == slot->serial && key->destructor == destructor) {
            slot->serial = 0;
            *record = slot->record;
            return key;
        }
    }
    return NULL;
}

/* Destructor of the native key, called when a thread exits */
static void _tls_thread_exit(void *arg)
{
    opal_common_ucx_tls_table_t *table = (opal_common_ucx_tls_table_t *) arg;
    opal_common_ucx_tls_table_t **link;
    opal_common_ucx_tls_key_t *key;
    void *record;
    int next = 0;

    opal_mutex_lock(&_tls_mutex);
    /* If the table is not in the list, the pool was finalized in the meantime
     * and has freed it */
    if (NULL != *_tls_table_find(table)) {
        /* Release the rkeys before the endpoints that they were unpacked from */
        while (NULL != _tls_table_take(table, _mem_rec_destructor, &next, &record)) {
            _mem_rec_destructor(record);
        }
        next = 0;
    }
    while (NULL != *(link = _tls_table_find(table))) {
        key = _tls_table_take(table, _ctx_rec_destructor, &next, &record);
        if (NULL == key) {
            *link = table->next;
            free(table->slots);
            free(table);
            break;
        }
        /* This flushes the worker, so do not block the other threads. Only the
         * release of the same context has to wait. */
        key->exiting++;
        opal_mutex_unlock(&_tls_mutex);
        _ctx_rec_destructor(record);
        opal_mutex_lock(&_tls_mutex);
        key->exiting--;
    }
    opal_mutex_unlock(&_tls_mutex);
}

static int _tls_init(opal_common_ucx_wpool_t *wpool)
{
    int rc = opal_tsd_key_create(&wpool->tls_native_key, _tls_thread_exit);
    if (OPAL_SUCCESS != rc) {
        MCA_COMMON_UCX_ERROR("Failed to create a thread-local storage key: %d", rc);
        return rc;
    }

    OBJ_CONSTRUCT(&wpool->tls_keys, opal_pointer_array_t);
    return OPAL_SUCCESS;
}

static void _tls_finalize(opal_common_ucx_wpool_t *wpool)
{
    opal_common_ucx_tls_table_t **link = &_tls_tables;

    opal_tsd_key_delete(wpool->tls_native_key);

    /* free the tables of the threads that are still running */
    opal_mutex_lock(&_tls_mutex);
    while (NULL != *link) {
        opal_common_ucx_tls_table_t *table = *link;
        if (wpool != table->wpool) {
            link = &table->next;
            continue;
        }
        *link = table->next;
        free(table->slots);
        free(table);
    }
    opal_mutex_unlock(&_tls_mutex);

    OBJ_DESTRUCT(&wpool->tls_keys);
}

static int _tls_key_create(opal_common_ucx_wpool_t *wpool, opal_common_ucx_tls_key_t *key,
                           opal_tsd_destructor_t destructor)
{
    key->wpool = wpool;
    key->destructor = destructor;
    key->exiting = 0;

    opal_mutex_lock(&_tls_mutex);
    key->serial = ++wpool->tls_last_serial;
    key->index = opal_pointer_array_add(&wpool->tls_keys, key);
    opal_mutex_unlock(&_tls_mutex);

    return (0 > key->index) ? OPAL_ERR_OUT_OF_RESOURCE : OPAL_SUCCESS;
}

/* After this call no exiting thread touches the records stored under the key.
 * Returns with _tls_mutex locked. */
static void _tls_key_destroy(opal_common_ucx_tls_key_t *key)
{
    opal_mutex_lock(&_tls_mutex);
    while (0 < key->exiting) {
        opal_mutex_unlock(&_tls_mutex);
        opal_common_ucx_wpool_progress(key->wpool);
        opal_mutex_lock(&_tls_mutex);
    }
    opal_pointer_array_set_item(&key->wpool->tls_keys, key->index, NULL);
}

static int _tls_set(opal_common_ucx_tls_key_t *key, void *record)
{
    opal_common_ucx_wpool_t *wpool = key->wpool;
    opal_common_ucx_tls_table_t *table = NULL;

    opal_tsd_get(wpool->tls_native_key, (void **) &table);
    if (NULL == table) {
        table = calloc(1, sizeof(*table));
        if (NULL == table) {
            return OPAL_ERR_OUT_OF_RESOURCE;
        }
        table->wpool = wpool;

        int rc = opal_tsd_set(wpool->tls_native_key, table);
        if (OPAL_SUCCESS != rc) {
            free(table);
            return rc;
        }
        opal_mutex_lock(&_tls_mutex);
        table->next = _tls_tables;
        _tls_tables = table;
        opal_mutex_unlock(&_tls_mutex);
    }

    if (key->index >= table->size) {
        int size = opal_max(key->index + 1, 2 * table->size);
        opal_common_ucx_tls_slot_t *slots = realloc(table->slots, size * sizeof(*slots));
        if (NULL == slots) {
            return OPAL_ERR_OUT_OF_RESOURCE;
        }
        /* no key has the serial 0 */
        memset(slots + table->size, 0, (size - table->size) * sizeof(*slots));
        table->slots = slots;
        table->size = size;
    }

    table->slots[key->index].serial = key->serial;
    table->slots[key->index].record = record;
    return OPAL_SUCCESS;
}

/* -----------------------------------------------------------------------------
 * Worker Pool management functionality
 *----------------------------------------------------------------------------*/

OPAL_DECLSPEC opal_common_ucx_wpool_t *opal_common_ucx_wpool_allocate(void)
{
    opal_common_ucx_wpool_t *ptr = calloc(1, sizeof(opal_common_ucx_wpool_t));
    ptr->refcnt = 0;

    return ptr;
}

OPAL_DECLSPEC void opal_common_ucx_wpool_free(opal_common_ucx_wpool_t *wpool)
{
    assert(wpool->refcnt == 0);
    free(wpool);
}

static int _wpool_list_put(opal_common_ucx_wpool_t *wpool, opal_list_t *list,
                           opal_common_ucx_winfo_t *winfo);

OPAL_DECLSPEC int opal_common_ucx_wpool_init(opal_common_ucx_wpool_t *wpool)
{
    opal_common_ucx_winfo_t *winfo;
    ucs_status_t status;
    int rc = OPAL_SUCCESS;

    wpool->refcnt++;

    if (1 < wpool->refcnt) {
        return rc;
    }

    rc = _tls_init(wpool);
    if (OPAL_SUCCESS != rc) {
        ucp_cleanup(wpool->ucp_ctx);
        wpool->ucp_ctx = NULL;
        wpool->refcnt--;
        return rc;
    }

    OBJ_CONSTRUCT(&wpool->mutex, opal_mutex_t);

    /* create recv worker and add to idle pool */
    OBJ_CONSTRUCT(&wpool->idle_workers, opal_list_t);
    OBJ_CONSTRUCT(&wpool->active_workers, opal_list_t);

    wpool->dflt_winfo = NULL;

    winfo = _winfo_create(wpool);
    if (NULL == winfo) {
        MCA_COMMON_UCX_ERROR("Failed to create receive worker");
        rc = OPAL_ERROR;
        goto err_worker_create;
    }
    winfo->is_dflt_winfo = true;
    wpool->dflt_winfo = winfo;
    OBJ_RETAIN(wpool->dflt_winfo);

    status = ucp_worker_get_address(wpool->dflt_winfo->worker, &wpool->recv_waddr,
                                    &wpool->recv_waddr_len);
    if (status != UCS_OK) {
        MCA_COMMON_UCX_VERBOSE(1, "ucp_worker_get_address failed: %d", status);
        rc = OPAL_ERROR;
        goto err_get_addr;
    }

    rc = _wpool_list_put(wpool, &wpool->idle_workers, winfo);
    if (rc) {
        goto err_wpool_add;
    }

    return rc;

err_wpool_add:
    free(wpool->recv_waddr);
err_get_addr:
    OBJ_RELEASE(winfo);
    wpool->dflt_winfo = NULL;
err_worker_create:
    OBJ_DESTRUCT(&wpool->idle_workers);
    OBJ_DESTRUCT(&wpool->active_workers);
    _tls_finalize(wpool);
    ucp_cleanup(wpool->ucp_ctx);
    return rc;
}

OPAL_DECLSPEC
void opal_common_ucx_wpool_close_eps(opal_common_ucx_wpool_t *wpool)
{
    opal_common_ucx_winfo_t *winfo;

    /* refcnt 0: never initialized; > 1: still in use */
    if ((NULL == wpool) || (1 != wpool->refcnt)) {
        return;
    }

    OPAL_LIST_FOREACH (winfo, &wpool->idle_workers, opal_common_ucx_winfo_t) {
        _winfo_close_eps(winfo);
    }

    OPAL_LIST_FOREACH (winfo, &wpool->active_workers, opal_common_ucx_winfo_t) {
        _winfo_close_eps(winfo);
    }
}

OPAL_DECLSPEC
void opal_common_ucx_wpool_finalize(opal_common_ucx_wpool_t *wpool)
{
    wpool->refcnt--;
    if (wpool->refcnt > 0) {
        return;
    }

    _tls_finalize(wpool);

    /* Release the address here. recv worker will be released
     * below along with other idle workers */
    ucp_worker_release_address(wpool->dflt_winfo->worker, wpool->recv_waddr);

    /* Go over the list, free idle list items */
    if (!opal_list_is_empty(&wpool->idle_workers)) {
        opal_common_ucx_winfo_t *winfo, *next;
        OPAL_LIST_FOREACH_SAFE (winfo, next, &wpool->idle_workers, opal_common_ucx_winfo_t) {
            opal_list_remove_item(&wpool->idle_workers, &winfo->super);
            OBJ_RELEASE(winfo);
        }
    }
    OBJ_DESTRUCT(&wpool->idle_workers);

    /* Release active workers. They are no longer active actually
     * because opal_common_ucx_wpool_finalize is being called. */
    if (!opal_list_is_empty(&wpool->active_workers)) {
        opal_common_ucx_winfo_t *winfo, *next;
        OPAL_LIST_FOREACH_SAFE (winfo, next, &wpool->active_workers, opal_common_ucx_winfo_t) {
            opal_list_remove_item(&wpool->active_workers, &winfo->super);
            OBJ_RELEASE(winfo);
        }
    }
    OBJ_DESTRUCT(&wpool->active_workers);

    OBJ_RELEASE(wpool->dflt_winfo);
    wpool->dflt_winfo = NULL;

    OBJ_DESTRUCT(&wpool->mutex);
    if (NULL != wpool->ucp_ctx) {
        ucp_cleanup(wpool->ucp_ctx);
        wpool->ucp_ctx = NULL;
    }

    return;
}

OPAL_DECLSPEC int opal_common_ucx_wpool_progress(opal_common_ucx_wpool_t *wpool)
{
    opal_common_ucx_winfo_t *winfo = NULL, *next = NULL;
    int completed = 0, progressed = 0;

    /* Go over all active workers and progress them
     * TODO: may want to have some partitioning to progress only part of
     * workers */
    if (0 != opal_mutex_trylock(&wpool->mutex)) {
        return completed;
    }

    bool progress_dflt_worker = true;
    OPAL_LIST_FOREACH_SAFE (winfo, next, &wpool->active_workers, opal_common_ucx_winfo_t) {
        if (0 != opal_mutex_trylock(&winfo->mutex)) {
            continue;
        }
        do {
            if (winfo == wpool->dflt_winfo) {
                progress_dflt_worker = false;
            }
            progressed = ucp_worker_progress(winfo->worker);
            completed += progressed;
        } while (progressed);
        opal_mutex_unlock(&winfo->mutex);
    }
    opal_mutex_unlock(&wpool->mutex);

    if (progress_dflt_worker) {
        /* make sure to progress at least some */
        opal_mutex_lock(&wpool->dflt_winfo->mutex);
        completed += ucp_worker_progress(wpool->dflt_winfo->worker);
        opal_mutex_unlock(&wpool->dflt_winfo->mutex);
    }
    return completed;
}

static int _wpool_list_put(opal_common_ucx_wpool_t *wpool, opal_list_t *list,
                           opal_common_ucx_winfo_t *winfo)
{
    opal_list_append(list, &winfo->super);
    return OPAL_SUCCESS;
}

static opal_common_ucx_winfo_t *_wpool_list_get(opal_common_ucx_wpool_t *wpool, opal_list_t *list)
{
    opal_common_ucx_winfo_t *winfo = NULL;

    if (!opal_list_is_empty(list)) {
        winfo = (opal_common_ucx_winfo_t *) opal_list_get_first(list);
        opal_list_remove_item(list, &winfo->super);
    }

    return winfo;
}

static opal_common_ucx_winfo_t *_wpool_get_winfo(opal_common_ucx_wpool_t *wpool, size_t comm_size)
{
    opal_common_ucx_winfo_t *winfo;
    opal_mutex_lock(&wpool->mutex);
    winfo = _wpool_list_get(wpool, &wpool->idle_workers);
    if (!winfo) {
        winfo = _winfo_create(wpool);
        if (!winfo) {
            MCA_COMMON_UCX_ERROR("Failed to allocate worker info structure");
            opal_mutex_unlock(&wpool->mutex);
            return NULL;
        }
    }

    winfo->endpoints = calloc(comm_size, sizeof(ucp_ep_h));
    winfo->inflight_ops = calloc(comm_size, sizeof(short));
    winfo->comm_size = comm_size;

    /* Put the worker on the active list */
    _wpool_list_put(wpool, &wpool->active_workers, winfo);

    opal_mutex_unlock(&wpool->mutex);

    return winfo;
}

/* Remove the winfo from active workers and add it to idle workers */
static void _wpool_put_winfo(opal_common_ucx_wpool_t *wpool, opal_common_ucx_winfo_t *winfo)
{
    opal_mutex_lock(&wpool->mutex);
    _winfo_close_eps(winfo);
    if (winfo->comm_size != 0) {
        free(winfo->endpoints);
        free(winfo->inflight_ops);
    }
    winfo->endpoints = NULL;
    winfo->comm_size = 0;
    opal_list_remove_item(&wpool->active_workers, &winfo->super);
    opal_list_prepend(&wpool->idle_workers, &winfo->super);
    opal_mutex_unlock(&wpool->mutex);

    return;
}

/* -----------------------------------------------------------------------------
 * Worker Pool Communication context management functionality
 *----------------------------------------------------------------------------*/

OPAL_DECLSPEC int opal_common_ucx_wpctx_create(opal_common_ucx_wpool_t *wpool, int comm_size,
                                               opal_common_ucx_exchange_func_t exchange_func,
                                               void *exchange_metadata,
                                               opal_common_ucx_ctx_t **ctx_ptr)
{
    opal_common_ucx_ctx_t *ctx = calloc(1, sizeof(*ctx));
    int ret = OPAL_SUCCESS;

    OBJ_CONSTRUCT(&ctx->mutex, opal_recursive_mutex_t);
    OBJ_CONSTRUCT(&ctx->ctx_records, opal_list_t);

    ctx->wpool = wpool;
    ctx->comm_size = comm_size;

    ctx->recv_worker_addrs = NULL;
    ctx->recv_worker_displs = NULL;
    ctx->num_incomplete_req_ops = 0;
    ret = exchange_func(wpool->recv_waddr, wpool->recv_waddr_len, &ctx->recv_worker_addrs,
                        &ctx->recv_worker_displs, exchange_metadata);
    if (ret != OPAL_SUCCESS) {
        goto error;
    }

    ret = _tls_key_create(wpool, &ctx->tls_key, _ctx_rec_destructor);
    if (OPAL_SUCCESS != ret) {
        free(ctx->recv_worker_addrs);
        free(ctx->recv_worker_displs);
        goto error;
    }

    (*ctx_ptr) = ctx;
    return ret;
error:
    OBJ_DESTRUCT(&ctx->mutex);
    OBJ_DESTRUCT(&ctx->ctx_records);
    free(ctx);
    (*ctx_ptr) = NULL;
    return ret;
}

OPAL_DECLSPEC void opal_common_ucx_wpctx_release(opal_common_ucx_ctx_t *ctx)
{
    _ctx_record_t *ctx_rec = NULL, *next;

    /* Application is expected to guarantee that no operation
     * is performed on the context that is being released */

    /* destroy key so that other threads don't invoke destructors */
    _tls_key_destroy(&ctx->tls_key);
    opal_mutex_unlock(&_tls_mutex);

    /* loop through list of records */
    OPAL_LIST_FOREACH_SAFE (ctx_rec, next, &ctx->ctx_records, _ctx_record_t) {
        _tlocal_ctx_rec_cleanup(ctx_rec);
    }

    free(ctx->recv_worker_addrs);
    free(ctx->recv_worker_displs);

    OBJ_DESTRUCT(&ctx->mutex);
    OBJ_DESTRUCT(&ctx->ctx_records);

    free(ctx);
}

/* -----------------------------------------------------------------------------
 * Worker Pool Memory management functionality
 *----------------------------------------------------------------------------*/

OPAL_DECLSPEC
int opal_common_ucx_wpmem_create(opal_common_ucx_ctx_t *ctx, void **mem_base, size_t mem_size,
                                 opal_common_ucx_mem_type_t mem_type,
                                 opal_common_ucx_exchange_func_t exchange_func,
                                 opal_common_ucx_exchange_mode_t exchange_mode,
                                 void *exchange_metadata, char **my_mem_addr, int *my_mem_addr_size,
                                 opal_common_ucx_wpmem_t **mem_ptr)
{
    opal_common_ucx_wpmem_t *mem = calloc(1, sizeof(*mem));
    void *rkey_addr = NULL;
    size_t rkey_addr_len;
    ucs_status_t status;
    int ret = OPAL_SUCCESS;

    mem->ctx = ctx;
    mem->mem_addrs = NULL;
    mem->mem_displs = NULL;
    mem->skip_periodic_flush = false;

    OBJ_CONSTRUCT(&mem->mutex, opal_mutex_t);
    OBJ_CONSTRUCT(&mem->mem_records, opal_list_t);

    ret = _tls_key_create(ctx->wpool, &mem->tls_key, _mem_rec_destructor);
    if (OPAL_SUCCESS != ret) {
        goto error_tls_key;
    }

    ret = _comm_ucx_wpmem_map(ctx->wpool, mem_base, mem_size, &mem->memh, mem_type);
    if (ret != OPAL_SUCCESS) {
        MCA_COMMON_UCX_VERBOSE(1, "_comm_ucx_mem_map failed: %d", ret);
        goto error_mem_map;
    }

    status = ucp_rkey_pack(ctx->wpool->ucp_ctx, mem->memh, &rkey_addr, &rkey_addr_len);
    if (status != UCS_OK) {
        MCA_COMMON_UCX_VERBOSE(1, "ucp_rkey_pack failed: %d", status);
        ret = OPAL_ERROR;
        goto error_rkey_pack;
    }

    if (exchange_mode == OPAL_COMMON_UCX_WPMEM_ADDR_EXCHANGE_FULL) {
        ret = exchange_func(rkey_addr, rkey_addr_len, &mem->mem_addrs, &mem->mem_displs,
                            exchange_metadata);
        if (ret != OPAL_SUCCESS) {
            goto error_rkey_pack;
        }
    }

    (*mem_ptr) = mem;
    (*my_mem_addr) = rkey_addr;
    (*my_mem_addr_size) = rkey_addr_len;

    return ret;

error_rkey_pack:
    ucp_mem_unmap(ctx->wpool->ucp_ctx, mem->memh);
error_mem_map:
    _tls_key_destroy(&mem->tls_key);
    opal_mutex_unlock(&_tls_mutex);
error_tls_key:
    OBJ_DESTRUCT(&mem->mem_records);
    OBJ_DESTRUCT(&mem->mutex);
    free(mem);
    (*mem_ptr) = NULL;
    return ret;
}

static int _comm_ucx_wpmem_map(opal_common_ucx_wpool_t *wpool, void **base, size_t size,
                               ucp_mem_h *memh_ptr, opal_common_ucx_mem_type_t mem_type)
{
    ucp_mem_map_params_t mem_params;
    ucp_mem_attr_t mem_attrs;
    ucs_status_t status;
    int ret = OPAL_SUCCESS;

    memset(&mem_params, 0, sizeof(ucp_mem_map_params_t));
    mem_params.field_mask = UCP_MEM_MAP_PARAM_FIELD_ADDRESS | UCP_MEM_MAP_PARAM_FIELD_LENGTH
                            | UCP_MEM_MAP_PARAM_FIELD_FLAGS;
    mem_params.length = size;
    if (mem_type == OPAL_COMMON_UCX_MEM_ALLOCATE_MAP) {
        mem_params.address = NULL;
        mem_params.flags = UCP_MEM_MAP_ALLOCATE;
    } else {
        mem_params.address = (*base);
    }

    status = ucp_mem_map(wpool->ucp_ctx, &mem_params, memh_ptr);
    if (status != UCS_OK) {
        MCA_COMMON_UCX_VERBOSE(1, "ucp_mem_map failed: %d", status);
        ret = OPAL_ERROR;
        return ret;
    }

    mem_attrs.field_mask = UCP_MEM_ATTR_FIELD_ADDRESS | UCP_MEM_ATTR_FIELD_LENGTH;
    status = ucp_mem_query((*memh_ptr), &mem_attrs);
    if (status != UCS_OK) {
        MCA_COMMON_UCX_VERBOSE(1, "ucp_mem_query failed: %d", status);
        ret = OPAL_ERROR;
        goto error;
    }

    assert(mem_attrs.length >= size);
    if (mem_type != OPAL_COMMON_UCX_MEM_ALLOCATE_MAP) {
        /* Returned mapped address is aligned to ucs rcache->params.alignment.
         * Alignment is less than page size */
        assert(((mem_attrs.address <= (*base)) && ((*base) - opal_getpagesize()
                < mem_attrs.address)) || (size == 0 && mem_attrs.address == NULL));
    } else {
        (*base) = mem_attrs.address;
    }

    return ret;
error:
    ucp_mem_unmap(wpool->ucp_ctx, (*memh_ptr));
    return ret;
}

void opal_common_ucx_wpmem_free(opal_common_ucx_wpmem_t *mem)
{
    _mem_record_t *mem_rec, *next;

    if (NULL == mem) {
        return;
    }

    /* destroy key so that other threads don't invoke destructors */
    _tls_key_destroy(&mem->tls_key);

    /* Still locked: a thread that exits now would close the endpoints */
    OPAL_LIST_FOREACH_SAFE (mem_rec, next, &mem->mem_records, _mem_record_t) {
        _tlocal_mem_rec_cleanup(mem_rec);
    }
    opal_mutex_unlock(&_tls_mutex);

    free(mem->mem_addrs);
    free(mem->mem_displs);

    ucp_mem_unmap(mem->ctx->wpool->ucp_ctx, mem->memh);
    OBJ_DESTRUCT(&mem->mem_records);
    OBJ_DESTRUCT(&mem->mutex);
    free(mem);
}

static void _ctx_rec_destructor(void *arg)
{
    _tlocal_ctx_rec_cleanup((_ctx_record_t *) arg);
    return;
}

/* Thread local storage destructor, also called from wpool_ctx release */
static void _tlocal_ctx_rec_cleanup(_ctx_record_t *ctx_rec)
{
    if (NULL == ctx_rec) {
        return;
    }

    opal_common_ucx_winfo_t *winfo = ctx_rec->winfo;
    opal_common_ucx_wpool_t *wpool = ctx_rec->gctx->wpool;

    opal_mutex_lock(&winfo->mutex);
    int rc = opal_common_ucx_winfo_flush(winfo, 0, OPAL_COMMON_UCX_FLUSH_B, OPAL_COMMON_UCX_SCOPE_WORKER, NULL);
    winfo->global_inflight_ops = 0;
    memset(winfo->inflight_ops, 0, winfo->comm_size * sizeof(short));
    opal_mutex_unlock(&winfo->mutex);
    if (rc != OPAL_SUCCESS) {
        MCA_COMMON_UCX_ERROR("opal_common_ucx_flush failed: %d", rc);
        return;
    }

    /* Remove the context record from the ctx list first: a flush of the
     * context by another thread must not use a worker that was given back. */
    opal_mutex_lock(&ctx_rec->gctx->mutex);
    opal_list_remove_item(&ctx_rec->gctx->ctx_records, &ctx_rec->super);
    opal_mutex_unlock(&ctx_rec->gctx->mutex);

    /* Remove worker from active and return to idle list. */
    _wpool_put_winfo(wpool, winfo);

    OBJ_RELEASE(ctx_rec);

    return;
}

static _ctx_record_t *_tlocal_add_ctx_rec(opal_common_ucx_ctx_t *ctx)
{
    int rc;

    _ctx_record_t *ctx_rec = OBJ_NEW(_ctx_record_t);
    if (!ctx_rec) {
        MCA_COMMON_UCX_ERROR("Failed to allocate new ctx_rec");
        goto error1;
    }

    ctx_rec->gctx = ctx;
    ctx_rec->winfo = _wpool_get_winfo(ctx->wpool, ctx->comm_size);
    if (NULL == ctx_rec->winfo) {
        MCA_COMMON_UCX_ERROR("Failed to allocate new worker");
        goto error2;
    }

    /* Add ctx_rec to list */
    opal_mutex_lock(&ctx->mutex);
    opal_list_append(&ctx->ctx_records, &ctx_rec->super);
    opal_mutex_unlock(&ctx->mutex);

    /* Add tls reference to record */
    rc = _tls_set(&ctx->tls_key, ctx_rec);
    if (OPAL_SUCCESS != rc) {
        MCA_COMMON_UCX_ERROR("Failed to set ctx_rec tls key");
        goto error3;
    }

    /* All good - return the record */
    return ctx_rec;

error3:
    opal_mutex_lock(&ctx->mutex);
    opal_list_remove_item(&ctx->ctx_records, &ctx_rec->super);
    opal_mutex_unlock(&ctx->mutex);
    _wpool_put_winfo(ctx->wpool, ctx_rec->winfo);
error2:
    OBJ_RELEASE(ctx_rec);
error1:
    return NULL;
}

static int _tlocal_ctx_connect(_ctx_record_t *ctx_rec, int target)
{
    ucp_ep_params_t ep_params;
    opal_common_ucx_winfo_t *winfo = ctx_rec->winfo;
    opal_common_ucx_ctx_t *gctx = ctx_rec->gctx;
    ucs_status_t status;
    int displ;

    memset(&ep_params, 0, sizeof(ucp_ep_params_t));
    ep_params.field_mask = UCP_EP_PARAM_FIELD_REMOTE_ADDRESS;

    assert(winfo->endpoints[target] == NULL);
    opal_mutex_lock(&winfo->mutex);
    displ = gctx->recv_worker_displs[target];
    ep_params.address = (ucp_address_t *) &(gctx->recv_worker_addrs[displ]);
    status = ucp_ep_create(winfo->worker, &ep_params, &winfo->endpoints[target]);
    if (status != UCS_OK) {
        MCA_COMMON_UCX_VERBOSE(1, "ucp_ep_create failed: %d", status);
        opal_mutex_unlock(&winfo->mutex);
        return OPAL_ERROR;
    }
    OPAL_COMMON_UCX_DEBUG_ATOMIC_ADD(opal_common_ucx_ep_counts, 1);
    opal_mutex_unlock(&winfo->mutex);
    assert(winfo->endpoints[target] != NULL);
    return OPAL_SUCCESS;
}

static void _mem_rec_destructor(void *arg)
{
    _tlocal_mem_rec_cleanup((_mem_record_t *) arg);
    return;
}

static void _tlocal_mem_rec_cleanup(_mem_record_t *mem_rec)
{
    size_t i;
    if (NULL == mem_rec) {
        return;
    }

    opal_mutex_lock(&mem_rec->winfo->mutex);
    for (i = 0; i < mem_rec->gmem->ctx->comm_size; i++) {
        if (mem_rec->rkeys[i]) {
            ucp_rkey_destroy(mem_rec->rkeys[i]);
            OPAL_COMMON_UCX_DEBUG_ATOMIC_ADD(opal_common_ucx_unpacked_rkey_counts, -1);
        }
    }
    opal_mutex_unlock(&mem_rec->winfo->mutex);
    free(mem_rec->rkeys);

    /* Remove the memory record from the wpmem list. */
    opal_mutex_lock(&mem_rec->gmem->mutex);
    opal_list_remove_item(&mem_rec->gmem->mem_records, &mem_rec->super);
    opal_mutex_unlock(&mem_rec->gmem->mutex);

    OBJ_RELEASE(mem_rec);

    return;
}

static _mem_record_t *_tlocal_add_mem_rec(opal_common_ucx_wpmem_t *mem, _ctx_record_t *ctx_rec)
{
    int rc = OPAL_SUCCESS;
    _mem_record_t *mem_rec = OBJ_NEW(_mem_record_t);
    if (NULL == mem_rec) {
        return NULL;
    }

    mem_rec->gmem = mem;
    mem_rec->ctx_rec = ctx_rec;
    mem_rec->winfo = ctx_rec->winfo;
    mem_rec->rkeys = calloc(mem->ctx->comm_size, sizeof(*mem_rec->rkeys));

    rc = _tls_set(&mem->tls_key, mem_rec);
    if (OPAL_SUCCESS != rc) {
        MCA_COMMON_UCX_ERROR("Failed to set mem_rec tls key");
        free(mem_rec->rkeys);
        OBJ_RELEASE(mem_rec);
        return NULL;
    }

    /* Add mem_rec to list */
    opal_mutex_lock(&mem->mutex);
    opal_list_append(&mem->mem_records, &mem_rec->super);
    opal_mutex_unlock(&mem->mutex);

    return mem_rec;
}

static int _tlocal_mem_create_rkey(_mem_record_t *mem_rec, ucp_ep_h ep, int target)
{
    opal_common_ucx_wpmem_t *gmem = mem_rec->gmem;
    int displ = gmem->mem_displs[target];
    ucs_status_t status;

    opal_mutex_lock(&mem_rec->winfo->mutex);
    status = ucp_ep_rkey_unpack(ep, &gmem->mem_addrs[displ], &mem_rec->rkeys[target]);
    OPAL_COMMON_UCX_DEBUG_ATOMIC_ADD(opal_common_ucx_unpacked_rkey_counts, 1);
    opal_mutex_unlock(&mem_rec->winfo->mutex);
    if (status != UCS_OK) {
        MCA_COMMON_UCX_VERBOSE(1, "ucp_ep_rkey_unpack failed: %d", status);
        return OPAL_ERROR;
    }

    return OPAL_SUCCESS;
}

/* Get the TLS in case of slow path (not everything has been yet initialized */
OPAL_DECLSPEC int opal_common_ucx_tlocal_fetch_spath(opal_common_ucx_wpmem_t *mem, int target, ucp_ep_h *dflt_ep)
{
    _ctx_record_t *ctx_rec = NULL;
    _mem_record_t *mem_rec = NULL;
    opal_common_ucx_winfo_t *winfo = NULL;
    ucp_ep_h ep;
    int rc = OPAL_SUCCESS;

    ctx_rec = (_ctx_record_t *) opal_common_ucx_tls_get(&mem->ctx->tls_key);
    if (OPAL_UNLIKELY(!ctx_rec)) {
        ctx_rec = _tlocal_add_ctx_rec(mem->ctx);
        if (NULL == ctx_rec) {
            return OPAL_ERR_OUT_OF_RESOURCE;
        }
    }
    winfo = ctx_rec->winfo;

    /* Obtain the endpoint */
    if (OPAL_UNLIKELY(NULL == winfo->endpoints[target])) {
        if (opal_common_ucx_thread_enabled || (dflt_ep == NULL) ||
                (*dflt_ep == NULL)) {
            rc = _tlocal_ctx_connect(ctx_rec, target);
            if (rc != OPAL_SUCCESS) {
                return rc;
            }
            if (!opal_common_ucx_thread_enabled && (dflt_ep != NULL) &&
                    (*dflt_ep == NULL)) {
                /* set the proc ep */
                *dflt_ep = winfo->endpoints[target];
            }
        } else {
            /* reuse the previously created ep */
            winfo->endpoints[target] = *dflt_ep;
        }
    }
    ep = winfo->endpoints[target];

    mem_rec = (_mem_record_t *) opal_common_ucx_tls_get(&mem->tls_key);
    if (NULL == mem_rec) {
        /* Allocate a memory region info */
        mem_rec = _tlocal_add_mem_rec(mem, ctx_rec);
        if (NULL == mem_rec) {
            return OPAL_ERR_OUT_OF_RESOURCE;
        }
    }

    /* Obtain the rkey */
    if (NULL == mem_rec->rkeys[target]) {
        /* Create the rkey */
        rc = _tlocal_mem_create_rkey(mem_rec, ep, target);
        if (rc) {
            return rc;
        }
    }

    return OPAL_SUCCESS;
}

OPAL_DECLSPEC int opal_common_ucx_winfo_flush(opal_common_ucx_winfo_t *winfo, int target,
                                              opal_common_ucx_flush_type_t type,
                                              opal_common_ucx_flush_scope_t scope,
                                              ucs_status_ptr_t *req_ptr)
{
    ucs_status_ptr_t req;
    ucs_status_t status = UCS_OK;
    int rc = OPAL_SUCCESS;

#if HAVE_DECL_UCP_EP_FLUSH_NB
    if (scope == OPAL_COMMON_UCX_SCOPE_EP) {
        req = ucp_ep_flush_nb(winfo->endpoints[target], 0, opal_common_ucx_empty_complete_cb);
    } else {
        req = ucp_worker_flush_nb(winfo->worker, 0, opal_common_ucx_empty_complete_cb);
    }
    if (UCS_PTR_IS_PTR(req)) {
        ((opal_common_ucx_request_t *) req)->winfo = winfo;
    }

    if (OPAL_COMMON_UCX_FLUSH_B == type) {
        rc = opal_common_ucx_wait_request_mt(req, "ucp_ep_flush_nb");
    } else {
        *req_ptr = req;
    }
    return rc;
#endif
    switch (type) {
    case OPAL_COMMON_UCX_FLUSH_NB_PREFERRED:
    case OPAL_COMMON_UCX_FLUSH_B:
        if (scope == OPAL_COMMON_UCX_SCOPE_EP) {
            status = ucp_ep_flush(winfo->endpoints[target]);
        } else {
            status = ucp_worker_flush(winfo->worker);
        }
        rc = (status == UCS_OK) ? OPAL_SUCCESS : OPAL_ERROR;
    case OPAL_COMMON_UCX_FLUSH_NB:
    default:
        rc = OPAL_ERROR;
    }
    return rc;
}

static inline int ctx_flush(opal_common_ucx_ctx_t *ctx,
                                opal_common_ucx_flush_scope_t scope, int target)
{
    _ctx_record_t *ctx_rec;
    int rc = OPAL_SUCCESS;

    if (NULL == ctx) {
        return OPAL_SUCCESS;
    }

    opal_mutex_lock(&ctx->mutex);

    OPAL_LIST_FOREACH (ctx_rec, &ctx->ctx_records, _ctx_record_t) {
        opal_common_ucx_winfo_t *winfo = ctx_rec->winfo;
        if ((scope == OPAL_COMMON_UCX_SCOPE_EP) && (NULL == winfo->endpoints[target])) {
            continue;
        }
        opal_mutex_lock(&winfo->mutex);
        rc = opal_common_ucx_winfo_flush(winfo, target, OPAL_COMMON_UCX_FLUSH_B, scope, NULL);
        switch (scope) {
        case OPAL_COMMON_UCX_SCOPE_WORKER:
            winfo->global_inflight_ops = 0;
            memset(winfo->inflight_ops, 0, winfo->comm_size * sizeof(short));
            break;
        case OPAL_COMMON_UCX_SCOPE_EP:
            winfo->global_inflight_ops -= winfo->inflight_ops[target];
            winfo->inflight_ops[target] = 0;
            break;
        }
        opal_mutex_unlock(&winfo->mutex);

        if (rc != OPAL_SUCCESS) {
            MCA_COMMON_UCX_ERROR("opal_common_ucx_flush failed: %d", rc);
            rc = OPAL_ERROR;
            break;
        }
    }

    opal_mutex_unlock(&ctx->mutex);

    return rc;
}

OPAL_DECLSPEC int opal_common_ucx_ctx_flush(opal_common_ucx_ctx_t *ctx,
                                    opal_common_ucx_flush_scope_t scope, int target)
{
    int rc = OPAL_SUCCESS;
    int spin = 0;

    if (NULL == ctx) {
        return OPAL_SUCCESS;
    }

    rc = ctx_flush(ctx, scope, target);
    if (rc != OPAL_SUCCESS) {
        return rc;
    }

    /* progress the nonblocking operations */
    while (ctx->num_incomplete_req_ops > 0) {
        spin++;
        rc = ctx_flush(ctx, OPAL_COMMON_UCX_SCOPE_WORKER, 0);
        if (rc != OPAL_SUCCESS) {
            return rc;
        }
        if (spin == opal_common_ucx.progress_iterations) {
            opal_progress();
            spin = 0;
        }
    }

    return rc;
}


OPAL_DECLSPEC int opal_common_ucx_wpmem_flush_ep_nb(opal_common_ucx_wpmem_t *mem,
                                                    int target,
                                                    opal_common_ucx_user_req_handler_t user_req_cb,
                                                    void *user_req_ptr, ucp_ep_h *dflt_ep)
{
#if HAVE_DECL_UCP_EP_FLUSH_NB
    int rc = OPAL_SUCCESS;
    ucp_ep_h ep = NULL;
    ucp_rkey_h rkey = NULL;
    opal_common_ucx_winfo_t *winfo = NULL;

    if (NULL == mem) {
        return OPAL_SUCCESS;
    }

    rc = opal_common_ucx_tlocal_fetch(mem, target, &ep, &rkey, &winfo, dflt_ep);
    if (OPAL_UNLIKELY(OPAL_SUCCESS != rc)) {
        MCA_COMMON_UCX_ERROR("tlocal_fetch failed: %d", rc);
        return rc;
    }

    opal_mutex_lock(&winfo->mutex);
    opal_common_ucx_request_t *req;
    req = ucp_ep_flush_nb(ep, 0, opal_common_ucx_req_completion);
    if (UCS_PTR_IS_PTR(req)) {
        req->ext_req = user_req_ptr;
        req->ext_cb = user_req_cb;
        req->winfo = winfo;
    } else {
        if (user_req_cb != NULL) {
            (*user_req_cb)(user_req_ptr);
        }
    }
    opal_mutex_unlock(&winfo->mutex);
    return rc;
#else
    return OPAL_ERR_NOT_SUPPORTED;
#endif // HAVE_DECL_UCP_EP_FLUSH_NB

}

/* TODO Replace the input with opal_common_ucx_ctx_t */
OPAL_DECLSPEC int opal_common_ucx_wpmem_fence(opal_common_ucx_wpmem_t *mem)
{
    ucs_status_t status = UCS_OK;
    _ctx_record_t *ctx_rec;
    opal_common_ucx_winfo_t *winfo;
    opal_common_ucx_ctx_t *ctx;
    int rc = OPAL_SUCCESS;

    if (NULL == mem) {
        return OPAL_SUCCESS;
    }

    ctx = mem->ctx;
    opal_mutex_lock(&ctx->mutex);

    OPAL_LIST_FOREACH (ctx_rec, &ctx->ctx_records, _ctx_record_t) {
        winfo = ctx_rec->winfo;
        opal_mutex_lock(&winfo->mutex);
        status = ucp_worker_fence(winfo->worker);
        opal_mutex_unlock(&winfo->mutex);
        if (status != UCS_OK) {
            MCA_COMMON_UCX_ERROR("opal_common_ucx_fence failed: %d", rc);
            rc = OPAL_ERROR;
            break;
        }
    }

    opal_mutex_unlock(&ctx->mutex);

    return rc;
}

OPAL_DECLSPEC void opal_common_ucx_req_init(void *request)
{
    opal_common_ucx_request_t *req = (opal_common_ucx_request_t *) request;
    req->ext_req = NULL;
    req->ext_cb = NULL;
    req->winfo = NULL;
}

OPAL_DECLSPEC void opal_common_ucx_req_completion(void *request, ucs_status_t status)
{
    opal_common_ucx_request_t *req = (opal_common_ucx_request_t *) request;
    if (req->ext_cb != NULL) {
        (*req->ext_cb)(req->ext_req);
    }
    ucp_request_release(req);
}
