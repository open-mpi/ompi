/* -*- Mode: C; c-basic-offset:4 ; indent-tabs-mode:nil -*- */
/*
 * Copyright (c) 2004-2007 The Trustees of Indiana University and Indiana
 *                         University Research and Technology
 *                         Corporation.  All rights reserved.
 * Copyright (c) 2004-2013 The University of Tennessee and The University
 *                         of Tennessee Research Foundation.  All rights
 *                         reserved.
 * Copyright (c) 2004-2005 High Performance Computing Center Stuttgart,
 *                         University of Stuttgart.  All rights reserved.
 * Copyright (c) 2004-2005 The Regents of the University of California.
 *                         All rights reserved.
 * Copyright (c) 2014-2018 Los Alamos National Security, LLC. All rights
 *                         reserved.
 * Copyright (c) 2020-2025 Google, LLC. All rights reserved.
 * Copyright (c) 2026      NVIDIA Corporation.  All rights reserved.
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 * SPDX-License-Identifier: BSD-3-Clause-Open-MPI
 */

#include "opal_config.h"
#include "opal/class/opal_bitmap.h"
#include "opal/datatype/opal_convertor.h"
#include "opal/mca/btl/btl.h"
#include "opal/mca/mpool/base/base.h"
#include "opal/mca/mpool/mpool.h"
#include "opal/mca/timer/base/base.h"
#include <stdlib.h>
#include <string.h>

#include "btl_uct.h"
#include "btl_uct_am.h"
#include "btl_uct_device_context.h"
#include "btl_uct_endpoint.h"

struct mca_btl_base_endpoint_t *mca_btl_uct_get_ep(struct mca_btl_base_module_t *module,
                                                   opal_proc_t *proc)
{
    mca_btl_uct_module_t *uct_module = (mca_btl_uct_module_t *) module;
    mca_btl_base_endpoint_t *ep;
    int rc;

    opal_mutex_lock(&uct_module->endpoint_lock);

    do {
        rc = opal_hash_table_get_value_uint64(&uct_module->id_to_endpoint, (intptr_t) proc,
                                              (void **) &ep);
        if (OPAL_SUCCESS == rc) {
            BTL_VERBOSE(
                ("returning existing endpoint for proc %s", OPAL_NAME_PRINT(proc->proc_name)));
            break;
        }

        /*  Create and Init endpoints */
        ep = mca_btl_uct_endpoint_create(proc);
        if (OPAL_UNLIKELY(NULL == ep)) {
            BTL_ERROR(("btl/uct error initializing endpoint"));
            break;
        }

        BTL_VERBOSE(("endpoint initialized. new endpoint: %p", (void *) ep));

        /* add this endpoint to the connection lookup table */
        (void) opal_hash_table_set_value_uint64(&uct_module->id_to_endpoint, (intptr_t) proc, ep);
    } while (0);

    opal_mutex_unlock(&uct_module->endpoint_lock);

    return ep;
}

static int mca_btl_uct_add_procs(mca_btl_base_module_t *btl, size_t nprocs,
                                 opal_proc_t **opal_procs, mca_btl_base_endpoint_t **peers,
                                 opal_bitmap_t *status)
{
    mca_btl_uct_module_t *uct_module = (mca_btl_uct_module_t *) btl;
    int rc;

    if (false == uct_module->initialized) {
        mca_btl_uct_tl_t *am_tl = uct_module->am_tl;

        if (am_tl) {
            rc = opal_free_list_init(&uct_module->short_frags, sizeof(mca_btl_uct_base_frag_t),
                                     opal_cache_line_size, OBJ_CLASS(mca_btl_uct_base_frag_t),
                                     am_tl->uct_iface_attr.cap.am.max_short,
                                     opal_cache_line_size, 0, 1024, 64, NULL, 0, NULL, NULL, NULL);

            rc = opal_free_list_init(&uct_module->eager_frags, sizeof(mca_btl_uct_base_frag_t),
                                     opal_cache_line_size, OBJ_CLASS(mca_btl_uct_base_frag_t),
                                     btl->btl_eager_limit, opal_cache_line_size, 0, 1024, 64, NULL,
                                     0, uct_module->rcache, NULL, NULL);

            rc = opal_free_list_init(&uct_module->max_frags, sizeof(mca_btl_uct_base_frag_t),
                                     opal_cache_line_size, OBJ_CLASS(mca_btl_uct_base_frag_t),
                                     btl->btl_max_send_size, opal_cache_line_size, 0, 128, 8, NULL,
                                     0, uct_module->rcache, NULL, NULL);
        }

        uct_module->initialized = true;
    }

    for (size_t i = 0; i < nprocs; ++i) {
        mca_btl_uct_modex_t *modex = NULL;
        size_t msg_size = 0;

        /* Connection stays lazy, but the peer must publish a UCT blob. */
        OPAL_MODEX_RECV(rc, &mca_btl_uct_component.super.btl_version, &opal_procs[i]->proc_name,
                        (void **) &modex, &msg_size);
        if (OPAL_ERR_NOT_READY == rc) {
            peers[i] = NULL;
            MCA_BTL_PROC_STATUS_SET(status, i, MCA_BTL_PROC_NO_INFO);
            continue;
        }
        if (OPAL_SUCCESS != rc) {
            /* No blob: no transport we speak, and that is final. */
            peers[i] = NULL;
            continue;
        }
        free(modex);

        peers[i] = mca_btl_uct_get_ep(btl, opal_procs[i]);
        if (OPAL_UNLIKELY(NULL == peers[i])) {
            return OPAL_ERR_OUT_OF_RESOURCE;
        }

        /* The connection comes up on demand and the send path answers
         * "retry" until it does, so the endpoint counts as usable. */
        MCA_BTL_PROC_STATUS_SET(status, i, MCA_BTL_PROC_CONNECTED);
    }

    return OPAL_SUCCESS;
}

static int mca_btl_uct_del_procs(mca_btl_base_module_t *btl, size_t nprocs, opal_proc_t **procs,
                                 mca_btl_base_endpoint_t **peers)
{
    mca_btl_uct_module_t *uct_module = (mca_btl_uct_module_t *) btl;
    mca_btl_base_endpoint_t *ep;
    int rc;

    for (size_t i = 0; i < nprocs; ++i) {
        if (NULL == procs[i]) {
            continue;
        }

        rc = opal_hash_table_get_value_uint64(&uct_module->id_to_endpoint, (intptr_t) procs[i],
                                              (void **) &ep);
        if (OPAL_SUCCESS != rc) {
            continue;
        }

        (void) opal_hash_table_remove_value_uint64(&uct_module->id_to_endpoint,
                                                   (intptr_t) procs[i]);
        OBJ_RELEASE(ep);
    }

    return OPAL_SUCCESS;
}

/**
 * @brief Register a memory region for put/get/atomic operations.
 *
 * @param btl (IN)         BTL module
 * @param endpoint(IN)     BTL addressing information (or NULL for all endpoints)
 * @param base (IN)        Pointer to start of region
 * @param size (IN)        Size of region
 * @param flags (IN)       Flags indicating what memory access level is requested.
 *                         See opal/mca/rcache/rcache.h for valid access flags.
 *
 * @returns a memory registration handle valid for both local and remote operations
 * @returns NULL if the region could not be registered
 *
 * This function registers the specified region with the hardware for use with
 * the btl_put, btl_get, btl_atomic_cas, btl_atomic_op, and btl_atomic_fop
 * functions. Care should be taken to not hold an excessive number of registrations
 * as they may use limited system/NIC resources.
 */
static struct mca_btl_base_registration_handle_t *
mca_btl_uct_register_mem(struct mca_btl_base_module_t *btl,
                         struct mca_btl_base_endpoint_t *endpoint, void *base, size_t size,
                         uint32_t flags)
{
    mca_btl_uct_module_t *uct_module = (mca_btl_uct_module_t *) btl;
    mca_btl_uct_reg_t *reg;
    int access_flags = flags & MCA_BTL_REG_FLAG_ACCESS_ANY;
    int rcache_flags = 0;
    int rc;

#if OPAL_CUDA_GDR_SUPPORT
    if (MCA_BTL_REG_FLAG_CUDA_GPU_MEM & flags) {
        rcache_flags |= MCA_RCACHE_FLAGS_ACCELERATOR_MEM;
    }
#endif

    rc = uct_module->rcache->rcache_register(uct_module->rcache, base, size, rcache_flags,
                                             access_flags,
                                             (mca_rcache_base_registration_t **) &reg);
    if (OPAL_UNLIKELY(OPAL_SUCCESS != rc)) {
        return NULL;
    }

    return &reg->handle;
}

/**
 * @brief Deregister a memory region
 *
 * @param btl (IN)         BTL module region was registered with
 * @param handle (IN)      BTL registration handle to deregister
 *
 * This function deregisters the memory region associated with the specified handle. Care
 * should be taken to not perform any RDMA or atomic operation on this memory region
 * after it is deregistered. It is erroneous to specify a memory handle associated with
 * a remote node.
 */
static int mca_btl_uct_deregister_mem(mca_btl_base_module_t *btl,
                                      mca_btl_base_registration_handle_t *handle)
{
    mca_btl_uct_module_t *uct_module = (mca_btl_uct_module_t *) btl;
    mca_btl_uct_reg_t *reg = (mca_btl_uct_reg_t *) ((intptr_t) handle
                                                    - offsetof(mca_btl_uct_reg_t, handle));

    (void) uct_module->rcache->rcache_deregister(uct_module->rcache, &reg->base);

    return OPAL_SUCCESS;
}

int mca_btl_uct_reg_mem(void *reg_data, void *base, size_t size,
                        mca_rcache_base_registration_t *reg)
{
    mca_btl_uct_module_t *uct_module = (mca_btl_uct_module_t *) reg_data;
    mca_btl_uct_reg_t *uct_reg = (mca_btl_uct_reg_t *) reg;
    ucs_status_t ucs_status;
    int uct_flags = 0;

    BTL_VERBOSE(("attempting to register range {%p,%p} with uct", base, (char *) base + size));

    if (MCA_BTL_REG_FLAG_REMOTE_READ & reg->access_flags) {
        uct_flags |= UCT_MD_MEM_ACCESS_REMOTE_GET;
    }
    if (MCA_BTL_REG_FLAG_REMOTE_WRITE & reg->access_flags) {
        uct_flags |= UCT_MD_MEM_ACCESS_REMOTE_PUT;
    }
    if (MCA_BTL_REG_FLAG_REMOTE_ATOMIC & reg->access_flags) {
        uct_flags |= UCT_MD_MEM_ACCESS_REMOTE_ATOMIC;
    }

    /* UCT barfs if there are no access flags */
    if (0 == uct_flags) {
        uct_flags = UCT_MD_MEM_ACCESS_ALL;
    }

    ucs_status = uct_md_mem_reg(uct_module->md->uct_md, base, size, uct_flags, &uct_reg->uct_memh);
    if (UCS_OK != ucs_status) {
        BTL_VERBOSE(("Error registering memory with UCT. code: %d", ucs_status));
        return OPAL_ERR_OUT_OF_RESOURCE;
    }

    if (reg->access_flags
        & (MCA_BTL_REG_FLAG_REMOTE_READ | MCA_BTL_REG_FLAG_REMOTE_WRITE
           | MCA_BTL_REG_FLAG_REMOTE_ATOMIC)) {
        /* requested registration may be used by a remote process so go ahead and pack
         * the registration handle */
        ucs_status = uct_md_mkey_pack(uct_module->md->uct_md, uct_reg->uct_memh,
                                      uct_reg->handle.packed_handle);
        if (OPAL_UNLIKELY(UCS_OK != ucs_status)) {
            BTL_VERBOSE(("Could not pack remote key. code: %d", ucs_status));
            uct_md_mem_dereg(uct_module->md->uct_md, uct_reg->uct_memh);
            return OPAL_ERR_OUT_OF_RESOURCE;
        }
    }

    return OPAL_SUCCESS;
}

int mca_btl_uct_dereg_mem(void *reg_data, mca_rcache_base_registration_t *reg)
{
    mca_btl_uct_module_t *uct_module = (mca_btl_uct_module_t *) reg_data;
    mca_btl_uct_reg_t *uct_reg = (mca_btl_uct_reg_t *) reg;

    uct_md_mem_dereg(uct_module->md->uct_md, uct_reg->uct_memh);

    return OPAL_SUCCESS;
}

mca_btl_uct_module_t *mca_btl_uct_alloc_module(mca_btl_uct_md_t *md,
                                               size_t registration_size)
{
    mca_btl_uct_module_t *module;

    module = malloc(sizeof(*module));
    if (NULL == module) {
        return NULL;
    }

    /* copy the module template */
    *module = mca_btl_uct_module_template;

    OBJ_CONSTRUCT(&module->id_to_endpoint, opal_hash_table_t);
    /* Incoming connection requests can arrive before add_procs(). */
    (void) opal_hash_table_init(&module->id_to_endpoint, 512);
    OBJ_CONSTRUCT(&module->endpoint_lock, opal_mutex_t);
    OBJ_CONSTRUCT(&module->short_frags, opal_free_list_t);
    OBJ_CONSTRUCT(&module->eager_frags, opal_free_list_t);
    OBJ_CONSTRUCT(&module->max_frags, opal_free_list_t);
    OBJ_CONSTRUCT(&module->pending_frags, opal_list_t);
    OBJ_CONSTRUCT(&module->lock, opal_recursive_mutex_t);
    OBJ_CONSTRUCT(&module->allowed_transport_list, mca_btl_uct_include_list_t);

    module->md = md;
    OBJ_RETAIN(md);
    module->super.btl_registration_handle_size = registration_size;

    return module;
}

/*
 * Cleanup/release module resources.
 */

/*
 * Wait until everything posted on the interfaces of a transport has left
 * the local side, so the endpoints that carried it can be destroyed.
 * Destroying a UCT endpoint (and, for DC, the interface behind it) with
 * operations still queued on it is not defined by UCT; UCP always flushes
 * first.  The wait is bounded: a peer that no longer answers must not be
 * able to keep this process from exiting.
 */
static void mca_btl_uct_tl_flush_for_finalize(mca_btl_uct_tl_t *tl, opal_timer_t deadline_usec)
{
    if (NULL == tl) {
        return;
    }

    for (int context_id = 0; context_id < MCA_BTL_UCT_MAX_WORKERS; ++context_id) {
        mca_btl_uct_device_context_t *context = tl->uct_dev_contexts[context_id];
        ucs_status_t ucs_status;

        if (NULL == context || NULL == context->uct_iface) {
            continue;
        }

        mca_btl_uct_context_lock(context);
        do {
            uct_worker_progress(context->uct_worker);
            ucs_status = uct_iface_flush(context->uct_iface, UCT_FLUSH_FLAG_LOCAL, NULL);
        } while (UCS_INPROGRESS == ucs_status && opal_timer_base_get_usec() < deadline_usec);
        mca_btl_uct_context_unlock(context);

        if (UCS_INPROGRESS == ucs_status) {
            BTL_VERBOSE(("timed out flushing %s::%s context %d at finalize", tl->uct_md->md_name,
                         tl->uct_tl_name, context_id));
        } else {
            mca_btl_uct_device_handle_completions(context);
        }
    }
}

int mca_btl_uct_finalize(mca_btl_base_module_t *btl)
{
    mca_btl_uct_module_t *uct_module = (mca_btl_uct_module_t *) btl;
    mca_btl_uct_endpoint_t *endpoint;
    uint64_t key;

    if (0 != mca_btl_uct_component.finalize_flush_timeout) {
        const opal_timer_t deadline_usec = opal_timer_base_get_usec()
                                           + (opal_timer_t) mca_btl_uct_component.finalize_flush_timeout
                                                 * 1000;

        mca_btl_uct_tl_flush_for_finalize(uct_module->am_tl, deadline_usec);
        if (uct_module->rdma_tl != uct_module->am_tl) {
            mca_btl_uct_tl_flush_for_finalize(uct_module->rdma_tl, deadline_usec);
        }
    }

    /* clean up any leftover endpoints */
    OPAL_HASH_TABLE_FOREACH (key, uint64, endpoint, &uct_module->id_to_endpoint) {
        OBJ_RELEASE(endpoint);
    }
    OBJ_DESTRUCT(&uct_module->id_to_endpoint);
    OBJ_DESTRUCT(&uct_module->short_frags);
    OBJ_DESTRUCT(&uct_module->eager_frags);
    OBJ_DESTRUCT(&uct_module->max_frags);
    OBJ_DESTRUCT(&uct_module->pending_frags);
    OBJ_DESTRUCT(&uct_module->lock);
    OBJ_DESTRUCT(&uct_module->allowed_transport_list);

    if (uct_module->rcache) {
        mca_rcache_base_module_destroy(uct_module->rcache);
    }

    OBJ_DESTRUCT(&uct_module->endpoint_lock);

    char *tmp;
    int rc = asprintf(&tmp, "uct_%s", uct_module->md->md_name);
    if (rc > 0) {
        rc = mca_base_var_group_find("opal", "btl", tmp);
        free(tmp);
        if (rc >= 0) {
            mca_base_var_group_deregister(rc);
        }
    } else {
        BTL_ERROR(("could not deregister var group for UCT module %s", uct_module->md->md_name));
    }

    OBJ_RELEASE(uct_module->md);
    free(uct_module);

    for (int i = 0 ; i < MCA_BTL_UCT_MAX_MODULES ; ++i) {
        if (mca_btl_uct_component.modules[i] == uct_module) {
            mca_btl_uct_component.modules[i] = NULL;
            break;
        }
    }

    return OPAL_SUCCESS;
}

mca_btl_uct_module_t mca_btl_uct_module_template = {
    .super = {
        /* initialize functions. this btl only support RDMA and atomics
         * for now so it does not provide prepare_src, alloc, free, or send */
        .btl_component = &mca_btl_uct_component.super,
        .btl_add_procs = mca_btl_uct_add_procs,
        .btl_del_procs = mca_btl_uct_del_procs,
        .btl_finalize = mca_btl_uct_finalize,
        .btl_put = mca_btl_uct_put,
        .btl_get = mca_btl_uct_get,
        .btl_dump = mca_btl_base_dump,
        .btl_register_mem = mca_btl_uct_register_mem,
        .btl_deregister_mem = mca_btl_uct_deregister_mem,
        .btl_atomic_op = mca_btl_uct_aop,
        .btl_atomic_fop = mca_btl_uct_afop,
        .btl_atomic_cswap = mca_btl_uct_acswap,
        .btl_flush = mca_btl_uct_flush,

        .btl_sendi = mca_btl_uct_sendi,
        .btl_prepare_src = mca_btl_uct_prepare_src,
        .btl_send = mca_btl_uct_send,
        .btl_alloc = mca_btl_uct_alloc,
        .btl_free = mca_btl_uct_free,

        /* set the default flags for this btl. uct provides us with rdma and both
         * fetching and non-fetching atomics (though limited to add and cswap) */
        .btl_flags = MCA_BTL_FLAGS_RDMA | MCA_BTL_FLAGS_ATOMIC_FOPS | MCA_BTL_FLAGS_ATOMIC_OPS
                     | MCA_BTL_FLAGS_RDMA_REMOTE_COMPLETION | MCA_BTL_FLAGS_SEND
                     | MCA_BTL_FLAGS_ACCELERATOR_GET,
        .btl_atomic_flags = MCA_BTL_ATOMIC_SUPPORTS_ADD | MCA_BTL_ATOMIC_SUPPORTS_AND
                            | MCA_BTL_ATOMIC_SUPPORTS_OR | MCA_BTL_ATOMIC_SUPPORTS_XOR
                            | MCA_BTL_ATOMIC_SUPPORTS_CSWAP | MCA_BTL_ATOMIC_SUPPORTS_SWAP
                            | MCA_BTL_ATOMIC_SUPPORTS_32BIT,

        /* set the default limits on put and get */
        .btl_put_limit = 1 << 23,
        .btl_put_alignment = 0,
        .btl_get_limit = 1 << 23,
        .btl_get_alignment = 0,

        .btl_rndv_eager_limit = 8192,
        .btl_rdma_pipeline_frag_size = 4 * 1024 * 1024,
        .btl_rdma_pipeline_send_length = 8192,
        .btl_eager_limit = 8192,
        .btl_max_send_size = 65536,
        /* for now we want this component to lose to btl/ugni and btl/vader */
        .btl_exclusivity = MCA_BTL_EXCLUSIVITY_HIGH - 1,
    }};

OBJ_CLASS_INSTANCE(mca_btl_uct_reg_t, opal_free_list_item_t, NULL, NULL);

static void mca_btl_uct_md_construct(mca_btl_uct_md_t *md)
{
    md->uct_component = NULL;
    md->uct_md = NULL;
    md->md_name = NULL;
    md->ucs_async = NULL;
    OBJ_CONSTRUCT(&md->tls, opal_list_t);
}

static void mca_btl_uct_md_destruct(mca_btl_uct_md_t *md)
{
    /* the tls (and their device contexts, which use the async context) go first */
    OPAL_LIST_DESTRUCT(&md->tls);

    if (md->ucs_async) {
        ucs_async_context_destroy(md->ucs_async);
        md->ucs_async = NULL;
    }

    free(md->md_name);
    if (md->uct_md) {
        uct_md_close(md->uct_md);
        md->uct_md = NULL;
    }
}

OBJ_CLASS_INSTANCE(mca_btl_uct_md_t, opal_list_item_t, mca_btl_uct_md_construct,
                   mca_btl_uct_md_destruct);
