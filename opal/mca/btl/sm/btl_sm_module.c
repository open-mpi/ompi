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
 * Copyright (c) 2026      NVIDIA Corporation.  All rights reserved.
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
#include "opal/util/argv.h"

#include <stdlib.h>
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

static int init_sm_endpoint(struct mca_btl_base_endpoint_t **ep_out, struct opal_proc_t *proc);

static int sm_map_local_procs(void);

mca_btl_sm_t mca_btl_sm = {
    {&mca_btl_sm_component.super, .btl_add_procs = sm_add_procs, .btl_del_procs = sm_del_procs,
     .btl_finalize = sm_finalize, .btl_alloc = mca_btl_sm_alloc, .btl_free = mca_btl_sm_free,
     .btl_prepare_src = sm_prepare_src, .btl_send = mca_btl_sm_send, .btl_sendi = mca_btl_sm_sendi,
     .btl_dump = mca_btl_base_dump, .btl_register_error = sm_register_error_cb}};

static int sm_btl_first_time_init(mca_btl_sm_t *sm_btl, int n)
{
    mca_btl_sm_component_t *component = &mca_btl_sm_component;
    int rc;

    /* generate the endpoints, one per node rank: processes of other jobs
     * on the node get theirs as they are met. They stay unpublished until
     * every local peer has been mapped -- see
     * mca_btl_sm_attach_local_peers(). */
    component->endpoints_storage = (struct mca_btl_base_endpoint_t *)
        calloc(component->max_node_procs, sizeof(struct mca_btl_base_endpoint_t));
    if (NULL == component->endpoints_storage) {
        rc = OPAL_ERR_OUT_OF_RESOURCE;
        goto cleanup;
    }

    component->local_procs = (opal_proc_t **) calloc(n + 1, sizeof(opal_proc_t *));
    component->local_node_ranks = (uint16_t *) calloc(n + 1, sizeof(uint16_t));
    if (NULL == component->local_procs || NULL == component->local_node_ranks) {
        rc = OPAL_ERR_OUT_OF_RESOURCE;
        goto cleanup;
    }

    component->fbox_in_endpoints = calloc(component->max_node_procs + 1, sizeof(void *));
    component->num_fbox_in_endpoints = 0;
    if (NULL == component->fbox_in_endpoints) {
        rc = OPAL_ERR_OUT_OF_RESOURCE;
        goto cleanup;
    }

    component->mpool = mca_mpool_basic_create((void *) (component->my_segment
                                                        + MCA_BTL_SM_FIFO_SIZE),
                                              (unsigned long) (mca_btl_sm_component.segment_size
                                                               - MCA_BTL_SM_FIFO_SIZE),
                                              64);
    if (NULL == component->mpool) {
        rc = OPAL_ERR_OUT_OF_RESOURCE;
        goto cleanup;
    }

    /* Fast box buffers are prepended with a metadata section. */
    rc = opal_free_list_init(&component->sm_fboxes, sizeof(opal_free_list_item_t), 8,
                             OBJ_CLASS(opal_free_list_item_t), mca_btl_sm_component.fbox_size +
                             sizeof (mca_btl_sm_fbox_metadata_t),
                             opal_cache_line_size, 0, mca_btl_sm_component.fbox_max, 4,
                             component->mpool, 0, NULL, NULL, NULL);
    if (OPAL_SUCCESS != rc) {
        goto cleanup;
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
        goto cleanup;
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
        goto cleanup;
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
            goto cleanup;
        }
    }

    /* set flag indicating btl has been inited. A thread that only tests
     * the flag must see everything allocated above. */
    opal_atomic_wmb();
    sm_btl->btl_inited = 1;

    return OPAL_SUCCESS;

cleanup:
    /* sm_finalize() skips a btl that never inited, so everything taken
     * above has to go back here. Re-construct the free lists rather than
     * release them: they belong to the component and are destructed at
     * component close, and re-constructing clears fl_mpool so that
     * destruct does not reach into the mpool finalized below. */
    OBJ_DESTRUCT(&component->sm_frags_max_send);
    OBJ_CONSTRUCT(&component->sm_frags_max_send, opal_free_list_t);
    OBJ_DESTRUCT(&component->sm_frags_eager);
    OBJ_CONSTRUCT(&component->sm_frags_eager, opal_free_list_t);
    OBJ_DESTRUCT(&component->sm_frags_user);
    OBJ_CONSTRUCT(&component->sm_frags_user, opal_free_list_t);
    OBJ_DESTRUCT(&component->sm_fboxes);
    OBJ_CONSTRUCT(&component->sm_fboxes, opal_free_list_t);

    if (NULL != component->mpool) {
        component->mpool->mpool_finalize(component->mpool);
        component->mpool = NULL;
    }

    free(component->fbox_in_endpoints);
    component->fbox_in_endpoints = NULL;
    component->num_fbox_in_endpoints = 0;
    free(component->local_procs);
    component->local_procs = NULL;
    free(component->local_node_ranks);
    component->local_node_ranks = NULL;
    component->local_procs_mapped = false;
    free(component->endpoints_storage);
    component->endpoints_storage = NULL;
    component->endpoints = NULL;

    return rc;
}

/* Tell a transient Get miss from a final one; the peer's own state says
 * which. NOT_READY while the peer's data can still arrive -- the key may
 * simply not have reached the node server yet. Once
 * OPAL_PROC_FLAG_AVAILABLE promises everything that peer published is
 * local, a missing key is missing for good: the peer does not use this
 * btl. NOT_READY there would be an unbounded retry -- the peer is never
 * declared unreachable, so a send to it is re-driven from every progress
 * tick for the life of the job.
 *
 * Statuses here are OPAL, converted where they enter: PMIx numbers its
 * errors from the same small negatives and means different things by
 * them -- PMIx "not found" is -46, which is OPAL_ERR_TAKE_NEXT_OPTION. */
static int sm_modex_not_ready(const struct opal_proc_t *proc, int rc)
{
    if (OPAL_ERR_NOT_READY == rc) {
        return OPAL_ERR_NOT_READY;
    }
    if (OPAL_ERR_NOT_FOUND != rc) {
        return rc;
    }
    if (!opal_proc_known(proc, OPAL_PROC_FLAG_AVAILABLE)) {
        return OPAL_ERR_NOT_READY;
    }

    /* Final either way; the flag only decides what is reported.
     * FETCH_FAILED is never set on its own, so the check above suffices. */
    if (opal_proc_known(proc, OPAL_PROC_FLAG_FETCH_FAILED)) {
        BTL_VERBOSE(("no shared memory for peer %s: nothing this peer published was ever "
                     "fetched, so this btl is unavailable for the whole node",
                     OPAL_NAME_PRINT(proc->proc_name)));
    } else {
        BTL_VERBOSE(("peer %s published no shared memory of its own, so it does not use "
                     "this btl and neither can the rest of the node",
                     OPAL_NAME_PRINT(proc->proc_name)));
    }

    return OPAL_ERR_NOT_FOUND;
}

/*
 * Which node rank has this peer? Answered from the map sm_ensure_inited()
 * built; only a peer missing from it (of another job) needs the runtime.
 */
static int sm_node_rank_of(struct opal_proc_t *proc, uint16_t *node_rank)
{
    mca_btl_sm_component_t *component = &mca_btl_sm_component;
    uint16_t *ptr = node_rank;
    int rc;

    if (proc == opal_proc_local_get()) {
        *node_rank = MCA_BTL_SM_LOCAL_RANK;
        return OPAL_SUCCESS;
    }

    if (NULL != component->local_procs) {
        for (uint16_t lr = 0; lr <= (uint16_t) MCA_BTL_SM_NUM_LOCAL_PEERS; ++lr) {
            if (proc == component->local_procs[lr]) {
                *node_rank = component->local_node_ranks[lr];
                return OPAL_SUCCESS;
            }
        }
    }

    OPAL_MODEX_RECV_VALUE(rc, PMIX_NODE_RANK, &proc->proc_name, &ptr, PMIX_UINT16);

    /* OPAL_MODEX_RECV_VALUE reports PMIx status, unlike its
     * OPAL_MODEX_RECV_LOCAL neighbour. See sm_modex_not_ready(). */
    return opal_pmix_convert_status(rc);
}

static int init_sm_endpoint(struct mca_btl_base_endpoint_t **ep_out, struct opal_proc_t *proc)
{
    mca_btl_sm_component_t *component = &mca_btl_sm_component;
    mca_btl_sm_modex_t *modex = NULL;
    char *segment_base;
    size_t msg_size = 0;
    int rc;

    uint16_t peer_node_rank;
    rc = sm_node_rank_of(proc, &peer_node_rank);
    if (OPAL_SUCCESS != rc) {
        BTL_VERBOSE(("could not read the node rank for peer. rc=%d", rc));
        return sm_modex_not_ready(proc, rc);
    }
    if (peer_node_rank >= component->max_node_procs) {
        /* that process found its node rank out of range as well, and does
         * not use this btl */
        *ep_out = NULL;
        return OPAL_ERR_NOT_FOUND;
    }

    uint32_t peer_id = MCA_BTL_SM_PEER_ID(peer_node_rank, proc->proc_name.jobid);
    mca_btl_base_endpoint_t *ep = component->endpoints_storage + peer_node_rank;
    *ep_out = ep;
    /* segment_base is this endpoint's publication point: a setup path
     * that finds it set may use the rest of the endpoint without the
     * lock. The barrier is paid here, once per endpoint. */
    if (NULL != ep->segment_base && peer_id == ep->peer_id) {
        opal_atomic_rmb();
        return OPAL_SUCCESS;
    }

    if (peer_node_rank != MCA_BTL_SM_LOCAL_RANK) {
        OPAL_MODEX_RECV_LOCAL(rc, &component->super.btl_version, &proc->proc_name,
                              (void **) &modex, &msg_size);
        if (OPAL_SUCCESS != rc) {
            *ep_out = NULL;
            return sm_modex_not_ready(proc, rc);
        }
    }

    OPAL_THREAD_LOCK(&component->lock);
    if (NULL != ep->segment_base) {
        if (peer_id == ep->peer_id) {
            opal_atomic_rmb();
            OPAL_THREAD_UNLOCK(&component->lock);
            if (NULL != modex) {
                free(modex);
            }
            *ep_out = ep;
            return OPAL_SUCCESS;
        }
        /* The process this endpoint was set up for has left the node, and
         * this one took over its node rank. Nothing of the old one is in
         * flight any more: it finalized before it left. */
        if (ep->waiting) {
            opal_list_remove_item(&component->pending_endpoints, &ep->super);
            ep->waiting = false;
        }
        OBJ_DESTRUCT(ep);
    }

    OBJ_CONSTRUCT(ep, mca_btl_sm_endpoint_t);

    ep->peer_smp_rank = peer_node_rank;
    ep->peer_id = peer_id;

    if (!mca_btl_is_self_endpoint(ep)) {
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
                *ep_out = NULL;
                OPAL_THREAD_UNLOCK(&component->lock);
                return OPAL_ERR_BAD_PARAM;
            }

            /* Always allocate the full struct so later consumers (detach,
             * opal_shmem_sizeof_shmem_ds) cannot read or write past the end
             * of the heap object. */
            ep->seg_ds = calloc(1, sizeof(opal_shmem_ds_t));
            if (NULL == ep->seg_ds) {
                free(modex);
                OBJ_DESTRUCT(ep);
                *ep_out = NULL;
                OPAL_THREAD_UNLOCK(&component->lock);
                return OPAL_ERR_OUT_OF_RESOURCE;
            }

            memcpy(ep->seg_ds, &modex->seg_ds, modex->seg_ds_size);
            /* Guarantee seg_name is NUL-terminated even if the peer sent an
             * unterminated path, so opal_shmem_sizeof_shmem_ds()'s strlen
             * cannot run past the buffer. */
            ep->seg_ds->seg_name[OPAL_PATH_MAX - 1] = '\0';

            segment_base = opal_shmem_segment_attach(ep->seg_ds);
            if (NULL == segment_base) {
                free(modex);
                OBJ_DESTRUCT(ep);
                *ep_out = NULL;
                OPAL_THREAD_UNLOCK(&component->lock);
                return OPAL_ERROR;
            }

        OBJ_CONSTRUCT(&ep->lock, opal_mutex_t);

        free(modex);
    } else {
        /* set up the segment base so we can calculate a virtual to real for local pointers */
        segment_base = component->my_segment;
    }

    /* Publish segment_base last: a reader outside the lock decides the
     * endpoint is usable on that one store, so the fifo and the smsc
     * endpoint have to be in place before it lands. */
    ep->fifo = (struct sm_fifo_t *) segment_base;
    opal_atomic_wmb();
    ep->segment_base = segment_base;
    OPAL_THREAD_UNLOCK(&component->lock);

    return OPAL_SUCCESS;
}

static int sm_ensure_inited(void)
{
    mca_btl_sm_component_t *component = &mca_btl_sm_component;
    bool raise = false;
    int rc = OPAL_SUCCESS;

    /* A failed init is permanent -- the mpool the free lists come out of
     * never gives anything back -- so btl_inited keeps the status and
     * this btl is out for every peer, not just the one being set up. */
    if (OPAL_UNLIKELY(0 > mca_btl_sm.btl_inited)) {
        return mca_btl_sm.btl_inited;
    }

    if (0 == mca_btl_sm.btl_inited) {
        OPAL_THREAD_LOCK(&component->lock);
        if (0 == mca_btl_sm.btl_inited) {
            rc = sm_btl_first_time_init(&mca_btl_sm, 1 + MCA_BTL_SM_NUM_LOCAL_PEERS);
            if (OPAL_SUCCESS != rc) {
                mca_btl_sm.btl_inited = rc;
                raise = true;
                BTL_ERROR(("could not initialize the shared memory btl (%d). A "
                           "btl_sm_segment_size too small to hold btl_sm_free_list_num "
                           "fragments and btl_sm_fbox_max fast boxes is the usual cause.",
                           rc));
            }
        } else if (0 > mca_btl_sm.btl_inited) {
            /* Another thread failed it while we waited for the lock. */
            rc = mca_btl_sm.btl_inited;
        }
        OPAL_THREAD_UNLOCK(&component->lock);

        /* No fallback is possible: component_init already published this
         * process's segment, so local peers whose own init succeeded keep
         * writing into a fifo this process can no longer drain. Abort
         * rather than hang on it. */
        if (raise && NULL != mca_btl_sm.error_cb) {
            mca_btl_sm.error_cb(&mca_btl_sm.super, MCA_BTL_ERROR_FLAGS_FATAL, NULL,
                                "the shared memory btl could not allocate its fragment "
                                "pools, and it has already advertised its segment: local "
                                "peers can reach this process, which can no longer "
                                "receive from them");
        }
        if (OPAL_SUCCESS != rc) {
            return rc;
        }
    } else {
        /* Pairs with the write barrier in sm_btl_first_time_init(): the
         * flag was read without the lock, its allocations are read below. */
        opal_atomic_rmb();
    }

    /* A fragment names its sender by local rank alone, so this map has to
     * be in place before one is read. An incomplete map is neither fatal
     * nor final: the fragment stays in the fifo and comes back here. */
    if (!component->local_procs_mapped) {
        (void) sm_map_local_procs();
    }

    return rc;
}

/*
 * Fill in local_procs, the SMP-local-rank to proc map an incoming
 * fragment is resolved through. It must cover every local peer, not only
 * the procs an add_procs passed in: a fragment names its sender by local
 * rank alone, and that sender may be a peer this process never sent to.
 *
 * Kept off the receive path: sm_fifo_read() runs from opal_progress(),
 * where a PMIx round trip per fragment does not belong. Note that
 * opal_proc_for_name() instantiates every node-local peer.
 */
static int sm_map_local_procs(void)
{
    mca_btl_sm_component_t *component = &mca_btl_sm_component;
    opal_process_name_t wildcard, name;
    char *peers_str = NULL;
    char **peers;
    int rc;

    wildcard = OPAL_PROC_MY_NAME;
    wildcard.vpid = OPAL_VPID_WILDCARD;
    OPAL_MODEX_RECV_VALUE(rc, PMIX_LOCAL_PEERS, &wildcard, &peers_str, PMIX_STRING);
    if (PMIX_SUCCESS != rc || NULL == peers_str) {
        /* Converted because it leaves this file; see sm_modex_not_ready(). */
        return (PMIX_SUCCESS == rc) ? OPAL_ERR_NOT_FOUND : opal_pmix_convert_status(rc);
    }

    peers = opal_argv_split(peers_str, ',');
    free(peers_str);
    if (NULL == peers) {
        return OPAL_ERR_OUT_OF_RESOURCE;
    }

    name.jobid = OPAL_PROC_MY_NAME.jobid;
    for (int i = 0; NULL != peers[i]; ++i) {
        uint16_t lr, *ptr = &lr, nr, *nptr = &nr;
        name.vpid = (opal_vpid_t) strtoul(peers[i], NULL, 10);
        OPAL_MODEX_RECV_VALUE(rc, PMIX_LOCAL_RANK, &name, &ptr, PMIX_UINT16);
        if (PMIX_SUCCESS != rc || lr > MCA_BTL_SM_NUM_LOCAL_PEERS) {
            continue;
        }
        if (NULL == component->local_procs[lr]) {
            OPAL_MODEX_RECV_VALUE(rc, PMIX_NODE_RANK, &name, &nptr, PMIX_UINT16);
            if (PMIX_SUCCESS != rc) {
                continue;
            }
            component->local_node_ranks[lr] = nr;
            component->local_procs[lr] = opal_proc_for_name(name);
        }
    }
    opal_argv_free(peers);

    /* Only a complete map retires this call: a hole leaves whoever sits
     * at that local rank permanently unresolvable. */
    for (uint16_t lr = 0; lr <= (uint16_t) MCA_BTL_SM_NUM_LOCAL_PEERS; ++lr) {
        if (NULL == component->local_procs[lr]) {
            return OPAL_ERR_NOT_FOUND;
        }
    }
    component->local_procs_mapped = true;

    return OPAL_SUCCESS;
}

int mca_btl_sm_attach_local_peers(void)
{
    mca_btl_sm_component_t *component = &mca_btl_sm_component;
    int rc, missing = OPAL_SUCCESS;

    if (NULL != component->endpoints) {
        return OPAL_SUCCESS;
    }

    rc = sm_ensure_inited();
    if (OPAL_SUCCESS != rc) {
        return rc;
    }

    /* Nothing can be mapped before the map naming the peers is whole. */
    if (!component->local_procs_mapped) {
        return OPAL_ERR_NOT_READY;
    }

    /* Every peer in one pass rather than a stop at the first miss: a miss
     * is what starts the fetch of that peer's blob, so one retry can
     * finish the node instead of one peer per retry. */
    for (uint16_t lr = 0; lr <= (uint16_t) MCA_BTL_SM_NUM_LOCAL_PEERS; ++lr) {
        mca_btl_base_endpoint_t *ep = NULL;

        rc = init_sm_endpoint(&ep, component->local_procs[lr]);
        if (OPAL_SUCCESS == rc) {
            continue;
        }
        if (OPAL_ERR_NOT_READY == rc) {
            /* Still to arrive; the node stays unpublished until it does,
             * but keep asking about the rest. */
            missing = rc;
            continue;
        }
        /* Final, and the array must not be published with a hole: the
         * receive path would dereference it. This btl is therefore out in
         * this process; sm_add_procs() answers about nobody, so another
         * btl decides these peers instead of retrying them forever. */
        return rc;
    }

    if (OPAL_SUCCESS != missing) {
        return missing;
    }

    /* Publish last, behind a barrier: a fragment path takes this one
     * pointer as proof the node is mapped, and addresses everything it
     * then reads off the value it loaded, so it needs no barrier. */
    opal_atomic_wmb();
    component->endpoints = component->endpoints_storage;

    return OPAL_SUCCESS;
}

/*
 * Find the process on this node with the node rank and job tag of a peer
 * id: a process of another job, or of this one that took over the node
 * rank of a process that left. The node's server knows every process on
 * the node, of every job.
 */
static int sm_proc_of_peer_id(uint32_t peer_id, struct opal_proc_t **proc_out)
{
    uint16_t node_rank = (uint16_t) MCA_BTL_SM_PEER_ID_NODE_RANK(peer_id);
    pmix_proc_t *procs = NULL;
    size_t nprocs = 0;
    int rc;

    *proc_out = NULL;

    rc = PMIx_Resolve_peers(NULL, NULL, &procs, &nprocs);
    if (PMIX_SUCCESS != rc) {
        return opal_pmix_convert_status(rc);
    }

    for (size_t i = 0; i < nprocs && NULL == *proc_out; ++i) {
        opal_process_name_t name;
        uint16_t nr, *ptr = &nr;

        OPAL_PMIX_CONVERT_PROCT(rc, &name, &procs[i]);
        if (OPAL_SUCCESS != rc
            || MCA_BTL_SM_PEER_ID(node_rank, name.jobid) != peer_id) {
            continue;
        }
        OPAL_MODEX_RECV_VALUE(rc, PMIX_NODE_RANK, &name, &ptr, PMIX_UINT16);
        if (PMIX_SUCCESS == rc && node_rank == nr) {
            *proc_out = opal_proc_for_name(name);
        }
    }
    PMIX_PROC_FREE(procs, nprocs);

    /* the process has written into a fifo, so the server is about to
     * know it if it does not yet */
    return (NULL == *proc_out) ? OPAL_ERR_NOT_READY : OPAL_SUCCESS;
}

int mca_btl_sm_attach_peer_id(uint32_t peer_id, bool block)
{
    mca_btl_base_endpoint_t *ep;
    struct opal_proc_t *proc;
    int rc;

    if (MCA_BTL_SM_PEER_ID_NODE_RANK(peer_id) >= mca_btl_sm_component.max_node_procs) {
        rc = OPAL_ERR_BAD_PARAM;
    } else {
        do {
            rc = sm_proc_of_peer_id(peer_id, &proc);
            if (OPAL_SUCCESS == rc) {
                rc = init_sm_endpoint(&ep, proc);
            }
        } while (block && OPAL_ERR_NOT_READY == rc);
    }

    if (OPAL_SUCCESS != rc && OPAL_ERR_NOT_READY != rc) {
        BTL_ERROR(("could not map the shared memory of the local process with node rank %u "
                   "(job tag %u): %d", (unsigned int) MCA_BTL_SM_PEER_ID_NODE_RANK(peer_id),
                   (unsigned int) MCA_BTL_SM_PEER_ID_TAG(peer_id), rc));
        if (block) {
            /* a fifo value names it, and nothing else of this btl can go on */
            if (NULL != mca_btl_sm.error_cb) {
                mca_btl_sm.error_cb(&mca_btl_sm.super, MCA_BTL_ERROR_FLAGS_FATAL, NULL,
                                    "a fifo item of an unknown local process");
            }
            abort();
        }
    }

    return rc;
}

static int fini_sm_endpoint(struct mca_btl_base_endpoint_t *ep)
{
    /* check if the endpoint is initialized. avoids a double-destruct */
    if (ep->segment_base) {
        /* The published array claims every local peer is mapped, and the
         * fragment paths act on it without looking further. Withdraw the
         * claim before breaking it; the next fragment re-establishes it. */
        mca_btl_sm_component.endpoints = NULL;
        OBJ_DESTRUCT(ep);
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

static int sm_add_procs(struct mca_btl_base_module_t *btl __opal_attribute_unused__, size_t nprocs,
                        struct opal_proc_t **procs, struct mca_btl_base_endpoint_t **peers,
                        opal_bitmap_t *status)
{
    const opal_proc_t *my_proc;
    int rc = OPAL_SUCCESS;
    bool node_mapped;

    /* initializion */

    /* get pointer to my proc structure */
    if (NULL == (my_proc = opal_proc_local_get())) {
        return OPAL_ERR_OUT_OF_RESOURCE;
    }

    /* jump out if there's not someone we can talk to. Every proc keeps
     * the default MCA_BTL_PROC_NOT_ELIGIBLE. Local processes of other
     * jobs are no local peers, so with dynamic peers look at the procs. */
    if (1 > MCA_BTL_SM_NUM_LOCAL_PEERS && !mca_btl_sm_component.dynamic_peers) {
        return OPAL_SUCCESS;
    }

    /* All of them or none -- see mca_btl_sm_attach_local_peers(). */
    rc = mca_btl_sm_attach_local_peers();
    if (OPAL_SUCCESS != rc && OPAL_ERR_NOT_READY != rc) {
        return rc;
    }
    node_mapped = (OPAL_SUCCESS == rc);
    rc = OPAL_SUCCESS;

    for (int32_t proc = 0; proc < (int32_t) nprocs; ++proc) {
        /* check to see if this proc can be reached via shmem (i.e., if
           it is on my local host; of another job only with a job tag in
           the fifo values, see MCA_BTL_SM_PEER_ID()). Neither test needs
           anything the peer published, so a no is final: leave the
           default MCA_BTL_PROC_NOT_ELIGIBLE. */
        if ((procs[proc]->proc_name.jobid != my_proc->proc_name.jobid
             && (0 == MCA_BTL_SM_TAG_BITS || !mca_btl_sm_component.dynamic_peers))
            || !OPAL_PROC_ON_LOCAL_NODE(procs[proc]->proc_flags)) {
            peers[proc] = NULL;
            continue;
        }

        /* Without every local segment of this job this btl can send to
         * none. They are local peers of this job, so they will arrive:
         * NO_INFO rather than let a lower-exclusivity btl carry these
         * procs. */
        if (!node_mapped) {
            peers[proc] = NULL;
            MCA_BTL_PROC_STATUS_SET(status, proc, MCA_BTL_PROC_NO_INFO);
            continue;
        }

        /* setup endpoint */
        rc = init_sm_endpoint(peers + proc, procs[proc]);
        if (OPAL_ERR_NOT_READY == rc) {
            /* The node is mapped, so this is the peer's own local rank
             * that could not be read -- equally transient. */
            peers[proc] = NULL;
            MCA_BTL_PROC_STATUS_SET(status, proc, MCA_BTL_PROC_NO_INFO);
            rc = OPAL_SUCCESS;
            continue;
        }
        if (OPAL_ERR_NOT_FOUND == rc) {
            /* Final, and only for this peer: its data is local and names
             * no shared memory, so it does not use this btl. Leave the
             * default MCA_BTL_PROC_NOT_ELIGIBLE. */
            peers[proc] = NULL;
            rc = OPAL_SUCCESS;
            continue;
        }
        if (OPAL_SUCCESS != rc) {
            peers[proc] = NULL;
            break;
        }

        /* Self gets an endpoint -- it translates the fragments returning
         * through our own fifo -- but no claim, so that self, not this
         * btl, is picked for messaging ourselves. */
        if (my_proc != procs[proc]) {
            MCA_BTL_PROC_STATUS_SET(status, proc, MCA_BTL_PROC_CONNECTED);
        }
    }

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
            fini_sm_endpoint(peers[i]);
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

    /* Nothing to unwind unless the init ran to completion: a failed one
     * released what it had taken, and left the arrays below NULL. */
    if (1 != sm_btl->btl_inited) {
        return OPAL_SUCCESS;
    }

    for (unsigned int i = 0; i < component->max_node_procs; ++i) {
        fini_sm_endpoint(component->endpoints_storage + i);
    }

    free(component->endpoints_storage);
    component->endpoints_storage = NULL;
    component->endpoints = NULL;

    free(component->local_procs);
    component->local_procs = NULL;
    free(component->local_node_ranks);
    component->local_node_ranks = NULL;
    component->local_procs_mapped = false;

    sm_btl->btl_inited = 0;

    free(component->fbox_in_endpoints);
    component->fbox_in_endpoints = NULL;
    /* The count names entries in the array that is going away. A later
     * init reallocates it, and the poll loop trusts the count. */
    component->num_fbox_in_endpoints = 0;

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
    ep->segment_base = NULL;
    ep->fifo = NULL;
    /* An endpoint is reached through storage this component allocated
     * zeroed, but it can also be constructed a second time over a peer
     * that was torn down, and a send_count left past the fast box
     * threshold would never equal it again. */
    ep->send_count = 0;
    ep->fbox_in.buffer = NULL;
    ep->fbox_out.buffer = NULL;
    ep->fbox_out.fbox = NULL;
    ep->seg_ds = NULL;
    ep->smsc_endpoint = NULL;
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

    if (ep->fbox_in.buffer) {
        /* The component polls this endpoint by name, and nothing else
         * ever takes an entry out of that list: leaving it there means
         * the progress loop keeps reading a fast box through the NULL
         * buffer set just below. */
        mca_btl_sm_fbox_in_unregister(ep);
    }

    ep->fbox_in.buffer = ep->fbox_out.buffer = NULL;
    ep->fbox_out.fbox = NULL;
    ep->segment_base = NULL;
    ep->fifo = NULL;
}

OBJ_CLASS_INSTANCE(mca_btl_sm_endpoint_t, opal_list_item_t, mca_btl_sm_endpoint_constructor,
                   mca_btl_sm_endpoint_destructor);
