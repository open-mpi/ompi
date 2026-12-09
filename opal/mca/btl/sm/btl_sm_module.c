/* -*- Mode: C; c-basic-offset:4 ; indent-tabs-mode:nil -*- */
/*
 * Copyright (c) 2004-2011 The Trustees of Indiana University and Indiana
 *                         University Research and Technology
 *                         Corporation.  All rights reserved.
 * Copyright (c) 2004-2021 The University of Tennessee and The University
 *                         of Tennessee Research Foundation.  All rights
 *                         reserved.
 * Copyright (c) 2004-2007 High Performance Computing Center Stuttgart,
 *                         University of Stuttgart.  All rights reserved.
 * Copyright (c) 2004-2005 The Regents of the University of California.
 *                         All rights reserved.
 * Copyright (c) 2006-2007 Voltaire. All rights reserved.
 * Copyright (c) 2009-2022 Cisco Systems, Inc.  All rights reserved.
 * Copyright (c) 2010-2015 Los Alamos National Security, LLC. All rights
 *                         reserved.
 * Copyright (c) 2014-2020 Intel, Inc.  All rights reserved.
 * Copyright (c) 2014-2019 Research Organization for Information Science
 *                         and Technology (RIST).  All rights reserved.
 * Copyright (c) 2018-2019 Triad National Security, LLC. All rights
 *                         reserved.
 * Copyright (c) 2020-2022 Google, LLC. All rights reserved.
 * Copyright (c) 2021      Nanook Consulting.  All rights reserved.
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 * SPDX-License-Identifier: BSD-3-Clause-Open-MPI
 */

#include "opal_config.h"

#include "opal/mca/btl/sm/btl_sm.h"
#include "opal/mca/btl/sm/btl_sm_fbox.h"
#include "opal/mca/btl/sm/btl_sm_fifo.h"
#include "opal/mca/btl/sm/btl_sm_frag.h"
#include "opal/mca/smsc/smsc.h"
#include "opal/mca/btl/base/base.h"

#include <string.h>

static int sm_del_procs(struct mca_btl_base_module_t *btl, size_t nprocs,
                        struct opal_proc_t **procs, struct mca_btl_base_endpoint_t **peers);

static int sm_register_error_cb(struct mca_btl_base_module_t *btl,
                                mca_btl_base_module_error_cb_fn_t cbfunc);

static int sm_finalize(struct mca_btl_base_module_t *btl);

static struct mca_btl_base_descriptor_t *sm_prepare_src(struct mca_btl_base_module_t *btl,
                                                        struct mca_btl_base_endpoint_t *endpoint,
                                                        struct opal_convertor_t *convertor,
                                                        uint8_t order, size_t reserve, size_t *size,
                                                        uint32_t flags);

static int sm_add_procs(struct mca_btl_base_module_t *btl, size_t nprocs,
                        struct opal_proc_t **procs, struct mca_btl_base_endpoint_t **peers,
                        struct opal_bitmap_t *status);

mca_btl_sm_t mca_btl_sm = {
    {&mca_btl_sm_component.super, .btl_add_procs = sm_add_procs, .btl_del_procs = sm_del_procs,
     .btl_finalize = sm_finalize, .btl_alloc = mca_btl_sm_alloc, .btl_free = mca_btl_sm_free,
     .btl_prepare_src = sm_prepare_src, .btl_send = mca_btl_sm_send, .btl_sendi = mca_btl_sm_sendi,
     .btl_dump = mca_btl_base_dump, .btl_register_error = sm_register_error_cb}};

static int sm_btl_first_time_init(mca_btl_sm_t *sm_btl)
{
    mca_btl_sm_component_t *component = &mca_btl_sm_component;
    const unsigned int n = MCA_BTL_SM_MAX_ENDPOINTS;
    int rc;

    /* DPP: local peers can be added after init (PSet operations) and their local
     * ranks are not bounded by the number of peers known at init. The table is
     * indexed by local rank and holds pointers, so it can cover every local rank
     * that fits into a fifo value without reallocation (it is read without locks
     * in the progress path), and endpoints are only allocated when used. */
    component->endpoints = (struct mca_btl_base_endpoint_t **) calloc(n, sizeof(void *));
    if (NULL == component->endpoints) {
        return OPAL_ERR_OUT_OF_RESOURCE;
    }
    component->num_endpoints = n;
    component->retired_endpoints = NULL;
    component->num_retired_endpoints = 0;

    /* at most one fast box per endpoint */
    component->fbox_in_endpoints = calloc(n, sizeof(void *));
    if (NULL == component->fbox_in_endpoints) {
        free(component->endpoints);
        component->endpoints = NULL;
        return OPAL_ERR_OUT_OF_RESOURCE;
    }

    component->mpool = mca_mpool_basic_create((void *) (component->my_segment
                                                        + MCA_BTL_SM_FIFO_SIZE),
                                              (unsigned long) (mca_btl_sm_component.segment_size
                                                               - MCA_BTL_SM_FIFO_SIZE),
                                              64);
    if (NULL == component->mpool) {
        free(component->endpoints);
        return OPAL_ERR_OUT_OF_RESOURCE;
    }

    /* Fast box buffers are prepended with a metadata section. */
    rc = opal_free_list_init(&component->sm_fboxes, sizeof(opal_free_list_item_t), 8,
                             OBJ_CLASS(opal_free_list_item_t), mca_btl_sm_component.fbox_size +
                             sizeof (mca_btl_sm_fbox_metadata_t),
                             opal_cache_line_size, 0, mca_btl_sm_component.fbox_max, 4,
                             component->mpool, 0, NULL, NULL, NULL);
    if (OPAL_SUCCESS != rc) {
        return rc;
    }

    /* initialize fragment descriptor free lists */
    /* initialize free list for small send and inline fragments */
    rc = opal_free_list_init(&component->sm_frags_user, sizeof(mca_btl_sm_frag_t),
                             opal_cache_line_size, OBJ_CLASS(mca_btl_sm_frag_t),
                             mca_btl_sm_component.max_inline_send + sizeof(mca_btl_sm_hdr_t),
                             opal_cache_line_size, component->sm_free_list_num,
                             component->sm_free_list_max, component->sm_free_list_inc,
                             component->mpool, 0, NULL, mca_btl_sm_frag_init,
                             &component->sm_frags_user);
    if (OPAL_SUCCESS != rc) {
        return rc;
    }

    /* initialize free list for buffered send fragments */
    rc = opal_free_list_init(&component->sm_frags_eager, sizeof(mca_btl_sm_frag_t),
                             opal_cache_line_size, OBJ_CLASS(mca_btl_sm_frag_t),
                             mca_btl_sm.super.btl_eager_limit + sizeof(mca_btl_sm_hdr_t),
                             opal_cache_line_size, component->sm_free_list_num,
                             component->sm_free_list_max, component->sm_free_list_inc,
                             component->mpool, 0, NULL, mca_btl_sm_frag_init,
                             &component->sm_frags_eager);
    if (OPAL_SUCCESS != rc) {
        return rc;
    }

    if (!mca_smsc_base_has_feature(MCA_SMSC_FEATURE_CAN_MAP)) {
        /* initialize free list for buffered send fragments */
        rc = opal_free_list_init(&component->sm_frags_max_send, sizeof(mca_btl_sm_frag_t),
                                 opal_cache_line_size, OBJ_CLASS(mca_btl_sm_frag_t),
                                 mca_btl_sm.super.btl_max_send_size + sizeof(mca_btl_sm_hdr_t),
                                 opal_cache_line_size, component->sm_free_list_num,
                                 component->sm_free_list_max, component->sm_free_list_inc,
                                 component->mpool, 0, NULL, mca_btl_sm_frag_init,
                                 &component->sm_frags_max_send);
        if (OPAL_SUCCESS != rc) {
            return rc;
        }
    }

    /* set flag indicating btl has been inited */
    sm_btl->btl_inited = true;

    return OPAL_SUCCESS;
}

static int fini_sm_endpoint(struct mca_btl_base_endpoint_t *ep);

/* DPP: take an endpoint out of service. Its table slot is cleared at once (the fifo
 * reader then holds back fragments for that local rank until a new endpoint is
 * published), the rest is deferred to mca_btl_sm_process_retired_endpoints(): the
 * fast box and pending lists are walked by the progress function, possibly in
 * another thread or further up this thread's stack. The memory is kept until
 * finalize because upper layers (BML) of a process that left may still hold a
 * pointer to the endpoint; they must not see the endpoint of a new process that
 * reuses the local rank. */
static bool sm_endpoint_in(mca_btl_base_endpoint_t **list, unsigned int n,
                           mca_btl_base_endpoint_t *ep)
{
    for (unsigned int i = 0; i < n; ++i) {
        if (list[i] == ep) {
            return true;
        }
    }
    return false;
}

static void retire_sm_endpoint(struct mca_btl_base_endpoint_t *ep)
{
    mca_btl_sm_component_t *component = &mca_btl_sm_component;
    mca_btl_base_endpoint_t **pending;

    OPAL_THREAD_LOCK(&component->retire_lock);
    /* del_procs can be called more than once for the same peer */
    if (sm_endpoint_in(component->retired_endpoints, component->num_retired_endpoints, ep)
        || sm_endpoint_in(component->retire_pending, component->num_retire_pending, ep)) {
        OPAL_THREAD_UNLOCK(&component->retire_lock);
        return;
    }

    if (ep->peer_smp_rank < component->num_endpoints
        && component->endpoints[ep->peer_smp_rank] == ep) {
        component->endpoints[ep->peer_smp_rank] = NULL;
    }

    pending = realloc(component->retire_pending,
                      (component->num_retire_pending + 1) * sizeof(void *));
    if (NULL != pending) {
        component->retire_pending = pending;
        component->retire_pending[component->num_retire_pending] = ep;
        opal_atomic_wmb();
        ++component->num_retire_pending;
    }
    /* else: the endpoint stays attached until finalize */
    OPAL_THREAD_UNLOCK(&component->retire_lock);
}

void mca_btl_sm_process_retired_endpoints(void)
{
    mca_btl_sm_component_t *component = &mca_btl_sm_component;

    OPAL_THREAD_LOCK(&component->retire_lock);
    for (unsigned int n = 0; n < component->num_retire_pending; ++n) {
        mca_btl_base_endpoint_t *ep = component->retire_pending[n], **retired;

        for (unsigned int i = 0; i < component->num_fbox_in_endpoints; ++i) {
            if (component->fbox_in_endpoints[i] == ep) {
                memmove(component->fbox_in_endpoints + i, component->fbox_in_endpoints + i + 1,
                        (component->num_fbox_in_endpoints - i - 1) * sizeof(void *));
                --component->num_fbox_in_endpoints;
                break;
            }
        }

        if (ep->waiting) {
            opal_list_remove_item(&component->pending_endpoints, &ep->super);
            ep->waiting = false;
        }

        fini_sm_endpoint(ep);

        retired = realloc(component->retired_endpoints,
                          (component->num_retired_endpoints + 1) * sizeof(void *));
        if (NULL != retired) {
            component->retired_endpoints = retired;
            component->retired_endpoints[component->num_retired_endpoints++] = ep;
        }
        /* else: leak the (destructed) endpoint rather than free memory that may
         * still be referenced */
    }
    component->num_retire_pending = 0;
    OPAL_THREAD_UNLOCK(&component->retire_lock);
}

static int init_sm_endpoint(struct mca_btl_base_endpoint_t **ep_out, struct opal_proc_t *proc)
{
    mca_btl_sm_component_t *component = &mca_btl_sm_component;
    mca_btl_sm_modex_t *modex = NULL;
    mca_btl_base_endpoint_t *ep;
    size_t msg_size;
    int rc;

    uint16_t peer_local_rank;
    const bool is_self = (proc == opal_proc_local_get());

    if (is_self) {
        peer_local_rank = MCA_BTL_SM_LOCAL_RANK;
    } else {
        OPAL_MODEX_RECV_IMMEDIATE(rc, &component->super.btl_version, &proc->proc_name,
                                  (void **) &modex, &msg_size);
        if (OPAL_SUCCESS != rc) {
            /* DPP: a dynamically added peer may not have committed its modex yet
             * (there is no job-wide fence covering it) - wait for it */
            OPAL_MODEX_RECV(rc, &component->super.btl_version, &proc->proc_name,
                            (void **) &modex, &msg_size);
        }
        if (OPAL_SUCCESS != rc) {
            return rc;
        }
        /* DPP: take the peer's local rank from its own modex data. The runtime's job
         * info (PMIX_LOCAL_RANK) is not available for every process added after launch. */
        peer_local_rank = modex->local_rank;

        /* consistency check against the runtime's view (diagnostic only) */
        if (opal_output_check_verbosity(10, opal_btl_base_framework.framework_output)) {
            uint16_t rt_rank, *rt_ptr = &rt_rank;
            int rt_rc;
            OPAL_MODEX_RECV_VALUE_OPTIONAL(rt_rc, PMIX_LOCAL_RANK, &proc->proc_name, &rt_ptr,
                                           PMIX_UINT16);
            opal_output(opal_btl_base_framework.framework_output,
                        "btl:sm: peer %s local rank %u (sm modex), runtime PMIX_LOCAL_RANK %s%u",
                        OPAL_NAME_PRINT(proc->proc_name), (unsigned) peer_local_rank,
                        OPAL_SUCCESS == rt_rc ? "" : "NOT FOUND ",
                        OPAL_SUCCESS == rt_rc ? (unsigned) rt_rank : 0u);
        }
    }

    if (peer_local_rank >= component->num_endpoints) {
        BTL_ERROR(("local rank %u of peer %s exceeds the endpoint table (%u entries)",
                   (unsigned) peer_local_rank, OPAL_NAME_PRINT(proc->proc_name),
                   component->num_endpoints));
        free(modex);
        return OPAL_ERR_OUT_OF_RESOURCE;
    }

    ep = component->endpoints[peer_local_rank];
    if (NULL != ep) {
        if (is_self) {
            *ep_out = ep;
            return OPAL_SUCCESS;
        }
        /* DPP: local ranks are reused after processes left (SHRINK). The slot still
         * holds the endpoint of the departed process. */
        retire_sm_endpoint(ep);
    }

    ep = (mca_btl_base_endpoint_t *) calloc(1, sizeof(*ep));
    if (NULL == ep) {
        free(modex);
        return OPAL_ERR_OUT_OF_RESOURCE;
    }

    OBJ_CONSTRUCT(ep, mca_btl_sm_endpoint_t);

    ep->peer_smp_rank = peer_local_rank;

    if (!is_self) {
        /* attach to the remote segment */
        ep->smsc_endpoint = NULL;  /* assume no one sided support */
        if( NULL != mca_smsc ) {
            ep->smsc_endpoint = MCA_SMSC_CALL(get_endpoint, proc);
        }
        if (NULL == ep->smsc_endpoint) {
            /* disable RDMA */
            mca_btl_sm.super.btl_get = NULL;
            mca_btl_sm.super.btl_put = NULL;
            mca_btl_sm.super.btl_flags &= ~MCA_BTL_FLAGS_RDMA;
        }
            /* Validate the peer-supplied descriptor length before trusting it.
             * The modex must actually contain seg_ds_size bytes of seg_ds, and
             * that length must fit in opal_shmem_ds_t. */
            const size_t modex_hdr_size = sizeof(*modex) - sizeof(modex->seg_ds);
            if (modex->seg_ds_size <= 0
                || (size_t) modex->seg_ds_size > sizeof(opal_shmem_ds_t)
                || msg_size < modex_hdr_size
                || (size_t) modex->seg_ds_size > msg_size - modex_hdr_size) {
                free(modex);
                OBJ_DESTRUCT(ep);
                free(ep);
                return OPAL_ERR_BAD_PARAM;
            }

            /* Always allocate the full struct so later consumers (detach,
             * opal_shmem_sizeof_shmem_ds) cannot read or write past the end
             * of the heap object. */
            ep->seg_ds = calloc(1, sizeof(opal_shmem_ds_t));
            if (NULL == ep->seg_ds) {
                free(modex);
                OBJ_DESTRUCT(ep);
                free(ep);
                return OPAL_ERR_OUT_OF_RESOURCE;
            }

            memcpy(ep->seg_ds, &modex->seg_ds, modex->seg_ds_size);
            /* Guarantee seg_name is NUL-terminated even if the peer sent an
             * unterminated path, so opal_shmem_sizeof_shmem_ds()'s strlen
             * cannot run past the buffer. */
            ep->seg_ds->seg_name[OPAL_PATH_MAX - 1] = '\0';

            free(modex);
            ep->segment_base = opal_shmem_segment_attach(ep->seg_ds);
            if (NULL == ep->segment_base) {
                free(ep->seg_ds);
                ep->seg_ds = NULL;
                OBJ_DESTRUCT(ep);
                free(ep);
                return OPAL_ERROR;
            }

        OBJ_CONSTRUCT(&ep->lock, opal_mutex_t);
    } else {
        /* set up the segment base so we can calculate a virtual to real for local pointers */
        ep->segment_base = component->my_segment;
    }

    ep->fifo = (struct sm_fifo_t *) ep->segment_base;

    /* publish the endpoint only once it is complete: the fifo reader looks it up by
     * local rank without locks */
    opal_atomic_wmb();
    component->endpoints[peer_local_rank] = ep;
    *ep_out = ep;

    return OPAL_SUCCESS;
}

static int fini_sm_endpoint(struct mca_btl_base_endpoint_t *ep)
{
    /* check if the endpoint is initialized. avoids a double-destruct */
    if (ep->fifo) {
        OBJ_DESTRUCT(ep);
        ep->fifo = NULL;
    }

    return OPAL_SUCCESS;
}

/**
 * PML->BTL notification of change in the process list.
 * PML->BTL Notification that a receive fragment has been matched.
 * Called for message that is send from process with the virtual
 * address of the shared memory segment being different than that of
 * the receiver.
 *
 * @param btl (IN)
 * @param proc (IN)
 * @param peer (OUT)
 * @return     OPAL_SUCCESS or error status on failure.
 *
 */

static int sm_add_procs(struct mca_btl_base_module_t *btl, size_t nprocs,
                        struct opal_proc_t **procs, struct mca_btl_base_endpoint_t **peers,
                        opal_bitmap_t *status)
{
    mca_btl_sm_t *sm_btl = (mca_btl_sm_t *) btl;
    const opal_proc_t *my_proc;
    int rc = OPAL_SUCCESS;

    /* get pointer to my proc structure */
    if (NULL == (my_proc = opal_proc_local_get())) {
        return OPAL_ERR_OUT_OF_RESOURCE;
    }

    /* jump out if there's not someone we can talk to */
    if (1 > MCA_BTL_SM_NUM_LOCAL_PEERS) {
        return OPAL_SUCCESS;
    }

    if (!sm_btl->btl_inited) {
        rc = sm_btl_first_time_init(sm_btl);
        if (rc != OPAL_SUCCESS) {
            return rc;
        }
    }

    /* DPP: our own endpoint is needed to resolve fragments returned to our fifo.
     * It is normally set up with the procs known at init; a process that had no
     * local peers then gets it when its first local peer is added. */
    if (NULL == mca_btl_sm_component.endpoints[MCA_BTL_SM_LOCAL_RANK]) {
        struct mca_btl_base_endpoint_t *self_ep;
        rc = init_sm_endpoint(&self_ep, (struct opal_proc_t *) my_proc);
        if (OPAL_SUCCESS != rc) {
            return rc;
        }
    }

    mca_btl_sm_component.adding_procs = 1;
    opal_atomic_wmb();
    for (int32_t proc = 0; proc < (int32_t) nprocs; ++proc) {
        /* check to see if this proc can be reached via shmem (i.e.,
           if they're on my local host and in my job) */
        if (procs[proc]->proc_name.jobid != my_proc->proc_name.jobid
            || !OPAL_PROC_ON_LOCAL_NODE(procs[proc]->proc_flags)) {
            peers[proc] = NULL;
            continue;
        }

        /* setup endpoint */
        rc = init_sm_endpoint(peers + proc, procs[proc]);
        if (OPAL_SUCCESS == rc) {
            if (my_proc != procs[proc]) {
                /* add this proc to shared memory accessibility list */
                MCA_BTL_PROC_STATUS_SET(status, proc, MCA_BTL_PROC_CONNECTED);
            }
        } else {
            /* this peer cannot be reached via shared memory; other btls may
             * still reach it, and the remaining peers are not affected */
            BTL_VERBOSE(("could not set up sm endpoint for peer %s. rc=%d",
                         OPAL_NAME_PRINT(procs[proc]->proc_name), rc));
            peers[proc] = NULL;
            MCA_BTL_PROC_STATUS_SET(status, proc, MCA_BTL_PROC_NOT_ELIGIBLE);
            rc = OPAL_SUCCESS;
        }
    }
    opal_atomic_wmb();
    mca_btl_sm_component.adding_procs = 0;

    return rc;
}

/**
 * PML->BTL notification of change in the process list.
 *
 * @param btl (IN)     BTL instance
 * @param proc (IN)    Peer process
 * @param peer (IN)    Peer addressing information.
 * @return             Status indicating if cleanup was successful
 *
 */

static int sm_del_procs(struct mca_btl_base_module_t *btl, size_t nprocs,
                        struct opal_proc_t **procs, struct mca_btl_base_endpoint_t **peers)
{
    for (size_t i = 0; i < nprocs; ++i) {
        if (peers[i]) {
            retire_sm_endpoint(peers[i]);
            peers[i] = NULL;
        }
    }

    return OPAL_SUCCESS;
}

/**
 * MCA->BTL Clean up any resources held by BTL module
 * before the module is unloaded.
 *
 * @param btl (IN)   BTL module.
 *
 * Prior to unloading a BTL module, the MCA framework will call
 * the BTL finalize method of the module. Any resources held by
 * the BTL should be released and if required the memory corresponding
 * to the BTL module freed.
 *
 */

static int sm_finalize(struct mca_btl_base_module_t *btl)
{
    mca_btl_sm_component_t *component = &mca_btl_sm_component;
    mca_btl_sm_t *sm_btl = (mca_btl_sm_t *) btl;

    if (!sm_btl->btl_inited) {
        return OPAL_SUCCESS;
    }

    mca_btl_sm_process_retired_endpoints();
    free(component->retire_pending);
    component->retire_pending = NULL;

    /* local peers may have been added after init, so walk the whole table */
    for (unsigned int i = 0; i < component->num_endpoints; ++i) {
        if (NULL != component->endpoints[i]) {
            fini_sm_endpoint(component->endpoints[i]);
            free(component->endpoints[i]);
        }
    }

    free(component->endpoints);
    component->endpoints = NULL;
    component->num_endpoints = 0;

    for (unsigned int i = 0; i < component->num_retired_endpoints; ++i) {
        free(component->retired_endpoints[i]);
    }
    free(component->retired_endpoints);
    component->retired_endpoints = NULL;
    component->num_retired_endpoints = 0;

    sm_btl->btl_inited = false;

    free(component->fbox_in_endpoints);
    component->fbox_in_endpoints = NULL;

    /* the segment is released both here and by the opal_finalize cleanup
     * hook, whichever runs first; a second unlink would fail with ENOENT */
    if (OPAL_SHMEM_DS_IS_VALID(&mca_btl_sm_component.seg_ds)) {
        opal_shmem_unlink(&mca_btl_sm_component.seg_ds);
    }
    /* detach resets the descriptor, including the name */
    if ('\0' != mca_btl_sm_component.seg_ds.seg_name[0]) {
        opal_shmem_segment_detach(&mca_btl_sm_component.seg_ds);
    }

    return OPAL_SUCCESS;
}

/**
 * Register a callback function that is called on error..
 *
 * @param btl (IN)     BTL module
 * @param cbfunc (IN)  function to call on error
 * @return             Status indicating if cleanup was successful
 */
static int sm_register_error_cb(struct mca_btl_base_module_t *btl,
                                mca_btl_base_module_error_cb_fn_t cbfunc)
{
    ((mca_btl_sm_t *) btl)->error_cb = cbfunc;
    return OPAL_SUCCESS;
}

/**
 * Allocate a segment.
 *
 * @param btl (IN)      BTL module
 * @param size (IN)     Request segment size.
 */
mca_btl_base_descriptor_t *mca_btl_sm_alloc(struct mca_btl_base_module_t *btl,
                                            struct mca_btl_base_endpoint_t *endpoint, uint8_t order,
                                            size_t size, uint32_t flags)
{
    mca_btl_sm_frag_t *frag = NULL;

    if (size <= (size_t) mca_btl_sm_component.max_inline_send) {
        MCA_BTL_SM_FRAG_ALLOC_USER(frag, endpoint);
    } else if (size <= mca_btl_sm.super.btl_eager_limit) {
        MCA_BTL_SM_FRAG_ALLOC_EAGER(frag, endpoint);
    } else if (!mca_smsc_base_has_feature(MCA_SMSC_FEATURE_CAN_MAP)
               && size <= mca_btl_sm.super.btl_max_send_size) {
        MCA_BTL_SM_FRAG_ALLOC_MAX(frag, endpoint);
    }

    if (OPAL_LIKELY(frag != NULL)) {
        frag->segments[0].seg_len = size;

        frag->base.des_flags = flags;
        frag->base.order = order;
    }

    return (mca_btl_base_descriptor_t *) frag;
}

/**
 * Return a segment allocated by this BTL.
 *
 * @param btl (IN)      BTL module
 * @param segment (IN)  Allocated segment.
 */
int mca_btl_sm_free(struct mca_btl_base_module_t *btl, mca_btl_base_descriptor_t *des)
{
    MCA_BTL_SM_FRAG_RETURN((mca_btl_sm_frag_t *) des);

    return OPAL_SUCCESS;
}

/**
 * Pack data
 *
 * @param btl (IN)      BTL module
 */
static struct mca_btl_base_descriptor_t *sm_prepare_src(struct mca_btl_base_module_t *btl,
                                                        struct mca_btl_base_endpoint_t *endpoint,
                                                        struct opal_convertor_t *convertor,
                                                        uint8_t order, size_t reserve, size_t *size,
                                                        uint32_t flags)
{
    const size_t total_size = reserve + *size;
    mca_btl_sm_frag_t *frag;
    void *data_ptr;
    int rc;

    opal_convertor_get_current_pointer(convertor, &data_ptr);
    assert(NULL != data_ptr);

    /* in place send fragment */
    if (OPAL_UNLIKELY(opal_convertor_need_buffers(convertor) ||
                      opal_convertor_on_discrete_device(convertor) ||
                      (opal_convertor_on_unified_device(convertor) &&
                       total_size > (size_t) mca_btl_sm_component.max_inline_send))) {
        uint32_t iov_count = 1;
        struct iovec iov;

        /* non-contiguous data requires the convertor */
        if (!mca_smsc_base_has_feature(MCA_SMSC_FEATURE_CAN_MAP)
            && total_size > mca_btl_sm.super.btl_eager_limit) {
            MCA_BTL_SM_FRAG_ALLOC_MAX(frag, endpoint);
        } else {
            MCA_BTL_SM_FRAG_ALLOC_EAGER(frag, endpoint);
        }

        if (OPAL_UNLIKELY(NULL == frag)) {
            return NULL;
        }

        iov.iov_len = *size;
        iov.iov_base = (IOVBASE_TYPE *) (((uintptr_t)(frag->segments[0].seg_addr.pval)) + reserve);

        rc = opal_convertor_pack(convertor, &iov, &iov_count, size);
        if (OPAL_UNLIKELY(rc < 0)) {
            MCA_BTL_SM_FRAG_RETURN(frag);
            return NULL;
        }

        frag->segments[0].seg_len = *size + reserve;
    } else {
        if (!mca_smsc_base_has_feature(MCA_SMSC_FEATURE_CAN_MAP)) {
            if (OPAL_LIKELY(total_size <= mca_btl_sm.super.btl_eager_limit)) {
                MCA_BTL_SM_FRAG_ALLOC_EAGER(frag, endpoint);
            } else {
                MCA_BTL_SM_FRAG_ALLOC_MAX(frag, endpoint);
            }
        } else {
            MCA_BTL_SM_FRAG_ALLOC_USER(frag, endpoint);
        }

        if (OPAL_UNLIKELY(NULL == frag)) {
            return NULL;
        }

        /* use single-copy to send this segment if it is above the max inline send size */
        if (mca_smsc_base_has_feature(MCA_SMSC_FEATURE_CAN_MAP)
            && total_size > (size_t) mca_btl_sm_component.max_inline_send) {
            /* single copy send */
            frag->hdr->flags = MCA_BTL_SM_FLAG_SINGLE_COPY;

            /* set up single copy io vector */
            frag->hdr->sc_iov.iov_base = data_ptr;
            frag->hdr->sc_iov.iov_len = *size;

            frag->segments[0].seg_len = reserve;
            frag->segments[1].seg_len = *size;
            frag->segments[1].seg_addr.pval = data_ptr;
            frag->base.des_segment_count = 2;
        } else {
            /* NTH: the covertor adds some latency so we bypass it here */
            memcpy((void *) ((uintptr_t) frag->segments[0].seg_addr.pval + reserve), data_ptr,
                   *size);
            frag->segments[0].seg_len = total_size;
        }
    }

    frag->base.order = order;
    frag->base.des_flags = flags;

    return &frag->base;
}

static void mca_btl_sm_endpoint_constructor(mca_btl_sm_endpoint_t *ep)
{
    OBJ_CONSTRUCT(&ep->pending_frags, opal_list_t);
    OBJ_CONSTRUCT(&ep->pending_frags_lock, opal_mutex_t);
    ep->fifo = NULL;
    /* An endpoint is reached through storage this component allocated
     * zeroed, but it can also be constructed a second time over a peer
     * that was torn down, and a send_count left past the fast box
     * threshold would never equal it again. */
    ep->send_count = 0;
    ep->fbox_in.buffer = NULL;
    ep->fbox_out.buffer = NULL;
    ep->fbox_out.fbox = NULL;
}

static void mca_btl_sm_endpoint_destructor(mca_btl_sm_endpoint_t *ep)
{
    OBJ_DESTRUCT(&ep->pending_frags);
    OBJ_DESTRUCT(&ep->pending_frags_lock);

    if (ep->seg_ds) {
        /* ep->seg_ds is allocated full-size in init_sm_endpoint, so detach
         * cannot read or write past the end of it. */
        opal_shmem_segment_detach(ep->seg_ds);
        free(ep->seg_ds);
        ep->seg_ds = NULL;
    }

    if (ep->fbox_out.fbox) {
        opal_free_list_return(&mca_btl_sm_component.sm_fboxes, ep->fbox_out.fbox);
    }

    if (ep->smsc_endpoint) {
        MCA_SMSC_CALL(return_endpoint, ep->smsc_endpoint);
        ep->smsc_endpoint = NULL;
    }

    ep->fbox_in.buffer = ep->fbox_out.buffer = NULL;
    ep->fbox_out.fbox = NULL;
    ep->segment_base = NULL;
    ep->fifo = NULL;
}

OBJ_CLASS_INSTANCE(mca_btl_sm_endpoint_t, opal_list_item_t, mca_btl_sm_endpoint_constructor,
                   mca_btl_sm_endpoint_destructor);
