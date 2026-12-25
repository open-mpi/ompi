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
 * Copyright (c) 2018      Intel, Inc, All rights reserved
 *
 * Copyright (c) 2018-2025 Amazon.com, Inc. or its affiliates.  All Rights reserved.
 * Copyright (c) 2020      Google, LLC. All rights reserved.
 * Copyright (c) 2022-2024 Triad National Security, LLC. All rights
 *                         reserved.
 * Copyright (c) 2026      NVIDIA Corporation.  All rights reserved.
 * Copyright (c) 2026      Jeffrey M. Squyres.  All rights reserved.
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
#include "opal/mca/accelerator/accelerator.h"
#include "opal/mca/accelerator/base/base.h"
#include "opal/mca/btl/btl.h"
#include "opal/mca/common/ofi/common_ofi.h"
#include "opal/mca/mpool/base/base.h"
#include "opal/mca/mpool/mpool.h"
#include "opal/util/printf.h"
#include <string.h>

#include "btl_ofi.h"
#include "btl_ofi_endpoint.h"
#include "btl_ofi_frag.h"

static void mca_btl_ofi_drop_unwired_endpoint(mca_btl_ofi_module_t *ofi_btl, opal_proc_t *proc,
                                             mca_btl_base_endpoint_t **peer)
{
    (void) opal_hash_table_remove_value_uint64(&ofi_btl->id_to_endpoint, (intptr_t) proc);
    OBJ_RELEASE(*peer);
    *peer = NULL;
}

static int mca_btl_ofi_add_procs(mca_btl_base_module_t *btl, size_t nprocs,
                                 opal_proc_t **opal_procs, mca_btl_base_endpoint_t **peers,
                                 opal_bitmap_t *status)
{
    int rc;
    int count = 0;
    char *ep_name = NULL;
    size_t namelen = mca_btl_ofi_component.namelen;

    opal_proc_t *proc;
    mca_btl_base_endpoint_t *ep;

    mca_btl_ofi_module_t *ofi_btl = (mca_btl_ofi_module_t *) btl;

    for (size_t i = 0; i < nprocs; ++i) {

        proc = opal_procs[i];

        /* See if we already have an endpoint for this proc. */
        rc = opal_hash_table_get_value_uint64(&ofi_btl->id_to_endpoint, (intptr_t) proc,
                                              (void **) &ep);

        if (OPAL_SUCCESS == rc) {
            BTL_VERBOSE(
                ("returning existing endpoint for proc %s", OPAL_NAME_PRINT(proc->proc_name)));
            peers[i] = ep;
            MCA_BTL_PROC_STATUS_SET(status, i, MCA_BTL_PROC_CONNECTED);
            continue;
        }

        /* We don't have this endpoint yet, create one */
        peers[i] = mca_btl_ofi_endpoint_create(proc, ofi_btl->ofi_endpoint);
        BTL_VERBOSE(("creating peer %p", (void *) peers[i]));

        if (OPAL_UNLIKELY(NULL == peers[i])) {
            return OPAL_ERR_OUT_OF_RESOURCE;
        }

        /* Add this endpoint to the lookup table */
        (void) opal_hash_table_set_value_uint64(&ofi_btl->id_to_endpoint, (intptr_t) proc,
                                                peers[i]);

        OPAL_MODEX_RECV(rc, &mca_btl_ofi_component.super.btl_version, &peers[i]->ep_proc->proc_name,
                        (void **) &ep_name, &namelen);
        if (OPAL_SUCCESS != rc) {
            BTL_VERBOSE(("error receiving ofi modex for %s: %d",
                         OPAL_NAME_PRINT(proc->proc_name), rc));
            if (OPAL_ERR_NOT_READY == rc) {
                /* Any other error is final: no ofi endpoint we can
                 * address, i.e. MCA_BTL_PROC_NOT_ELIGIBLE. */
                MCA_BTL_PROC_STATUS_SET(status, i, MCA_BTL_PROC_NO_INFO);
            }
            mca_btl_ofi_drop_unwired_endpoint(ofi_btl, proc, &peers[i]);
            continue;
        }

        /* The modex blob is packed as: uint32 nmodules, then per module:
         * uint32 namelen, namelen bytes. Insert only this module's paired peer
         * (by module_index) into the AV. */
        {
            uint8_t *p = (uint8_t *) ep_name;
            uint32_t nm = 0;
            memcpy(&nm, p, sizeof(uint32_t));
            p += sizeof(uint32_t);

            if (0 == nm) {
                free(ep_name);
                BTL_VERBOSE(("peer published 0 modules"));
                mca_btl_ofi_drop_unwired_endpoint(ofi_btl, proc, &peers[i]);
                continue;
            }

            /* Module i reaches only the peer's module i, so that every pair is
             * symmetric: a fragment sent on module i lands on the peer's
             * module i, and an RDMA the peer then issues from that module
             * targets the NIC the memory key was registered on. Wrapping a
             * module the peer lacks onto one it has (i % nm) breaks that when
             * the two module counts differ: the peer reads with a key from one
             * of our NICs at another, and the NIC fails it as a bad address. */
            if (ofi_btl->module_index >= (int) nm) {
                free(ep_name);
                BTL_VERBOSE(("peer has no module %d", ofi_btl->module_index));
                mca_btl_ofi_drop_unwired_endpoint(ofi_btl, proc, &peers[i]);
                continue;
            }
            int target = ofi_btl->module_index;
            fi_addr_t peer_addr = FI_ADDR_NOTAVAIL;

            for (int k = 0; k <= target && k < (int) nm; k++) {
                uint32_t nl = 0;
                memcpy(&nl, p, sizeof(uint32_t));
                p += sizeof(uint32_t);
                if (k == target) {
                    count = fi_av_insert(ofi_btl->av, p, 1, &peer_addr, 0, NULL);
                }
                p += nl;
            }
            peers[i]->peer_addr = peer_addr;
        }
        free(ep_name);

        /* if succeed, add this proc and report it usable */
        if (peers[i]->peer_addr != FI_ADDR_NOTAVAIL && count == 1) {
            opal_list_append(&ofi_btl->endpoints, &peers[i]->super);
            MCA_BTL_PROC_STATUS_SET(status, i, MCA_BTL_PROC_CONNECTED);
        } else {
            /* Address in hand and unusable by this module: final. */
            BTL_VERBOSE(("fi_av_insert failed for module %d", ofi_btl->module_index));
            mca_btl_ofi_drop_unwired_endpoint(ofi_btl, proc, &peers[i]);
        }
    }

    return OPAL_SUCCESS;
}

static int mca_btl_ofi_del_procs(mca_btl_base_module_t *btl, size_t nprocs, opal_proc_t **procs,
                                 mca_btl_base_endpoint_t **peers)
{
    int rc;
    mca_btl_ofi_module_t *ofi_btl = (mca_btl_ofi_module_t *) btl;
    mca_btl_base_endpoint_t *ep;

    for (size_t i = 0; i < nprocs; ++i) {
        if (peers[i]) {
            rc = opal_hash_table_get_value_uint64(&ofi_btl->id_to_endpoint, (intptr_t) procs[i],
                                                  (void **) &ep);

            if (OPAL_SUCCESS == rc) {
                /* remove the address from AV. */
                rc = fi_av_remove(ofi_btl->av, &peers[i]->peer_addr, 1, 0);
                if (rc < 0) {
                    /* remove failed. this should not happen. */
                    /* Lets not crash because we failed to remove an address. */
                    BTL_ERROR(("fi_av_remove failed with error %d:%s", rc, fi_strerror(-rc)));
                }

                /* remove and free MPI endpoint from the list. */
                opal_list_remove_item(&ofi_btl->endpoints, &peers[i]->super);
                (void) opal_hash_table_remove_value_uint64(&ofi_btl->id_to_endpoint,
                                                           (intptr_t) procs[i]);
                OBJ_RELEASE(peers[i]);
            }
        }
    }

    return OPAL_SUCCESS;
}

static int mca_btl_ofi_register_error(mca_btl_base_module_t *btl,
                                      mca_btl_base_module_error_cb_fn_t cb)
{
    mca_btl_ofi_module_t *ofi_btl = (mca_btl_ofi_module_t *) btl;
    ofi_btl->ofi_error_cb = cb;
    return OPAL_SUCCESS;
}

void mca_btl_ofi_rcache_init(mca_btl_ofi_module_t *module)
{
    if (!module->initialized) {
        mca_rcache_base_resources_t rcache_resources;
        char *tmp;
        int ret;

        /* this must be called during single threaded part of the code and
         * before Libfabric configures its memory monitors.  Easiest to do
         * that before domain open.  Silently ignore not-supported errors,
         * as they are not critical to program correctness, but only
         * indicate that LIbfabric will have to pick a different, possibly
         * less optimal, monitor. */
        ret = opal_common_ofi_export_memory_monitor();
        if (0 != ret && -FI_ENOSYS != ret) {
            opal_output_verbose(1, opal_common_ofi.output,
                                "Failed to inject Libfabric memory monitor: %s",
                                fi_strerror(-ret));
        }

        (void) opal_asprintf(&tmp, "ofi.%s", module->domain_name);

        rcache_resources.cache_name = tmp;
        rcache_resources.reg_data = (void *) module;
        rcache_resources.sizeof_reg = sizeof(mca_btl_ofi_reg_t);
        rcache_resources.register_mem = mca_btl_ofi_reg_mem;
        rcache_resources.deregister_mem = mca_btl_ofi_dereg_mem;

        module->rcache = mca_rcache_base_module_create("grdma", module, &rcache_resources);
        free(tmp);

        if (NULL == module->rcache) {
            /* something when horribly wrong */
            BTL_ERROR(("cannot create rcache"));
            MCA_BTL_OFI_ABORT();
        }

        module->initialized = true;
    }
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
mca_btl_ofi_register_mem(struct mca_btl_base_module_t *btl,
                         struct mca_btl_base_endpoint_t *endpoint, void *base, size_t size,
                         uint32_t flags)
{
    mca_btl_ofi_module_t *ofi_module = (mca_btl_ofi_module_t *) btl;
    mca_btl_ofi_reg_t *reg;
    int access_flags = flags & MCA_BTL_REG_FLAG_ACCESS_ANY;
    int rc, dev_id;
    uint32_t cache_flags = 0;
    uint64_t check_addr_flags;

    if (opal_accelerator.check_addr(base, &dev_id, &check_addr_flags) > 0) {
        cache_flags |= MCA_RCACHE_FLAGS_ACCELERATOR_MEM;
    }

    rc = ofi_module->rcache->rcache_register(ofi_module->rcache, base, size, cache_flags, access_flags,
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
static int mca_btl_ofi_deregister_mem(mca_btl_base_module_t *btl,
                                      mca_btl_base_registration_handle_t *handle)
{
    mca_btl_ofi_module_t *ofi_module = (mca_btl_ofi_module_t *) btl;
    mca_btl_ofi_reg_t *reg = (mca_btl_ofi_reg_t *) ((intptr_t) handle
                                                    - offsetof(mca_btl_ofi_reg_t, handle));

    (void) ofi_module->rcache->rcache_deregister(ofi_module->rcache, &reg->base);

    return OPAL_SUCCESS;
}

int mca_btl_ofi_reg_mem(void *reg_data, void *base, size_t size,
                        mca_rcache_base_registration_t *reg)
{
    int rc, dev_id;
    uint64_t flags, mr_flags = 0;
    static uint64_t access_flags = FI_REMOTE_WRITE | FI_REMOTE_READ | FI_READ | FI_WRITE;
    struct fi_mr_attr attr = {0};
    struct iovec iov = {0};

    mca_btl_ofi_module_t *btl = (mca_btl_ofi_module_t *) reg_data;
    mca_btl_ofi_reg_t *ur = (mca_btl_ofi_reg_t *) reg;

    iov.iov_base = base;
    iov.iov_len = size;
    attr.mr_iov = &iov;
    attr.iov_count = 1;
    attr.access = access_flags;
    attr.offset = 0;
    attr.context = NULL;
    attr.requested_key = (uint64_t) reg;

#if  OPAL_OFI_HAVE_FI_MR_IFACE
    if (OPAL_LIKELY(NULL != base)) {
        rc = opal_accelerator.check_addr(base, &dev_id, &flags);
        if (rc < 0) {
            return rc;
        } else if (rc > 0 ) {
            if (0 == strcmp(opal_accelerator_base_selected_component.base_version.mca_component_name, "cuda")) {
                attr.iface = FI_HMEM_CUDA;
                opal_accelerator.get_device(&attr.device.cuda);
#if OPAL_OFI_HAVE_FI_HMEM_ROCR
            } else if (0 == strcmp(opal_accelerator_base_selected_component.base_version.mca_component_name, "rocm")) {
                attr.iface = FI_HMEM_ROCR;
                opal_accelerator.get_device(&attr.device.cuda);
#endif
#if OPAL_OFI_HAVE_FI_HMEM_ZE
            } else if (0 == strcmp(opal_accelerator_base_selected_component.base_version.mca_component_name, "ze")) {
                attr.iface = FI_HMEM_ZE;
                opal_accelerator.get_device(&attr.device.ze);
#endif
            } else {
                return OPAL_ERROR;
            }
#if OPAL_OFI_HAVE_FI_HMEM_DEVICE_ONLY
            mr_flags = flags & MCA_ACCELERATOR_FLAGS_UNIFIED_MEMORY ? 0 :
                        FI_HMEM_DEVICE_ONLY;
#endif
        }
    }
#endif

    rc = fi_mr_regattr(btl->domain, &attr, mr_flags, &ur->ur_mr);
    if (0 != rc) {
        ur->ur_mr = NULL;
        return OPAL_ERR_OUT_OF_RESOURCE;
    }

    if (btl->use_fi_mr_bind) {
        BTL_VERBOSE(("binding mr to endpoint"));
        rc = fi_mr_bind(ur->ur_mr, &btl->ofi_endpoint->fid, 0ULL);
        if (FI_SUCCESS != rc) {
            return OPAL_ERR_OUT_OF_RESOURCE;
        }
        rc = fi_mr_enable(ur->ur_mr);
        if (FI_SUCCESS != rc) {
            return OPAL_ERR_OUT_OF_RESOURCE;
        }
    }

    ur->handle.rkey = fi_mr_key(ur->ur_mr);
    ur->handle.desc = fi_mr_desc(ur->ur_mr);

    /* In case the provider doesn't support FI_MR_VIRT_ADDR,
     * we need to reference the remote address by the distance from base registered
     * address. We keep this information to use in rdma/atomic operations. */
    if (btl->use_virt_addr) {
        ur->handle.base_addr = 0;
    } else {
        ur->handle.base_addr = base;
    }

    return OPAL_SUCCESS;
}

int mca_btl_ofi_dereg_mem(void *reg_data, mca_rcache_base_registration_t *reg)
{
    mca_btl_ofi_reg_t *ur = (mca_btl_ofi_reg_t *) reg;

    if (ur->ur_mr != NULL) {
        if (0 != fi_close(&ur->ur_mr->fid)) {
            BTL_ERROR(("%s: error unpinning memory mr=%p: %s", __func__, (void *) ur->ur_mr,
                       strerror(errno)));
            return OPAL_ERROR;
        }
    }

    return OPAL_SUCCESS;
}

/*
 * Cleanup/release module resources.
 */

int mca_btl_ofi_finalize(mca_btl_base_module_t *btl)
{
    int i;
    mca_btl_ofi_module_t *ofi_btl = (mca_btl_ofi_module_t *) btl;
    mca_btl_ofi_endpoint_t *endpoint, *next;

    assert(btl);

    /* clear the rcache */
    if (ofi_btl->rcache) {
        mca_rcache_base_module_destroy(ofi_btl->rcache);
        ofi_btl->rcache = NULL;
    }

    /* Close basic ep before closing its attached resources. */
    if (NULL != ofi_btl->ofi_endpoint && !ofi_btl->is_scalable_ep) {
        fi_close(&ofi_btl->ofi_endpoint->fid);
        ofi_btl->ofi_endpoint = NULL;
    }

    /* loop over all the contexts */
    for (i = 0; i < ofi_btl->num_contexts; i++) {
        mca_btl_ofi_context_finalize(&ofi_btl->contexts[i], ofi_btl->is_scalable_ep);
    }
    free(ofi_btl->contexts);

    if (NULL != ofi_btl->ofi_endpoint) {
        fi_close(&ofi_btl->ofi_endpoint->fid);
    }

    /* close ep before closing av */
    if (NULL != ofi_btl->av) {
        fi_close(&ofi_btl->av->fid);
    }

    if (NULL != ofi_btl->domain) {
        opal_common_ofi_domain_release(ofi_btl->domain);
    }

    if (NULL != ofi_btl->fabric) {
        opal_common_ofi_fabric_release(ofi_btl->fabric);
    }

    if (NULL != ofi_btl->fabric_info) {
        fi_freeinfo(ofi_btl->fabric_info);
    }

    /* clean up any leftover endpoints */
    OPAL_LIST_FOREACH_SAFE (endpoint, next, &ofi_btl->endpoints, mca_btl_ofi_endpoint_t) {
        opal_list_remove_item(&ofi_btl->endpoints, &endpoint->super);
        OBJ_RELEASE(endpoint);
    }

    OBJ_DESTRUCT(&ofi_btl->endpoints);
    OBJ_DESTRUCT(&ofi_btl->id_to_endpoint);
    OBJ_DESTRUCT(&ofi_btl->module_lock);

    free(ofi_btl->domain_name);
    free(ofi_btl->ep_name);
    free(btl);

    return OPAL_SUCCESS;
}

/* Post wildcard recvs on the rx context. */
int mca_btl_ofi_post_recvs(mca_btl_base_module_t *module, mca_btl_ofi_context_t *context, int count)
{
    int i;
    int rc;
    mca_btl_ofi_base_frag_t *frag;
    mca_btl_ofi_frag_completion_t *comp;

    for (i = 0; i < count; i++) {
        frag = (mca_btl_ofi_base_frag_t *) mca_btl_ofi_alloc(module, NULL, 0, MCA_BTL_OFI_FRAG_SIZE,
                                                             MCA_BTL_DES_FLAGS_BTL_OWNERSHIP);
        if (NULL == frag) {
            BTL_ERROR(("cannot allocate recv frag."));
            return OPAL_ERROR;
        }

        comp = mca_btl_ofi_frag_completion_alloc(module, context, frag, MCA_BTL_OFI_TYPE_RECV);

        OFI_RETRY_UNTIL_DONE(fi_recv(context->rx_ctx, &frag->hdr, MCA_BTL_OFI_RECV_SIZE, NULL, FI_ADDR_UNSPEC,
                             &comp->comp_ctx), rc);
        if (FI_SUCCESS != rc) {
            BTL_ERROR(("cannot post recvs"));
            return OPAL_ERROR;
        }
    }
    return OPAL_SUCCESS;
}

/* Allocate and fill out the module capabilities according to operation mode. */
/* A send limit of a module is the fragment size, or the value of btl_ofi_<name> if the user set
 * one (the module template holds it), as long as it fits in a fragment. */
static size_t mca_btl_ofi_send_limit(const char *name, size_t user_value)
{
    mca_base_var_source_t source = MCA_BASE_VAR_SOURCE_DEFAULT;
    int idx = mca_base_var_find("opal", "btl", "ofi", name);

    if (0 <= idx) {
        (void) mca_base_var_get_value(idx, NULL, &source, NULL);
    }
    if (MCA_BASE_VAR_SOURCE_DEFAULT != source && 0 < user_value
        && user_value < MCA_BTL_OFI_FRAG_SIZE) {
        return user_value;
    }
    return MCA_BTL_OFI_FRAG_SIZE;
}

mca_btl_ofi_module_t *mca_btl_ofi_module_alloc(int mode)
{
    mca_btl_ofi_module_t *module;

    /* allocate module */
    module = (mca_btl_ofi_module_t *) calloc(1, sizeof(mca_btl_ofi_module_t));
    if (NULL == module) {
        return NULL;
    }

    /* fill in the defaults */
    *module = mca_btl_ofi_module_template;

    if (mode == MCA_BTL_OFI_MODE_ONE_SIDED || mode == MCA_BTL_OFI_MODE_FULL_SUPPORT) {

        module->super.btl_put = mca_btl_ofi_put;
        module->super.btl_get = mca_btl_ofi_get;
        module->super.btl_atomic_op = mca_btl_ofi_aop;
        module->super.btl_atomic_fop = mca_btl_ofi_afop;
        module->super.btl_atomic_cswap = mca_btl_ofi_acswap;
        module->super.btl_flush = mca_btl_ofi_flush;

        module->super.btl_register_mem = mca_btl_ofi_register_mem;
        module->super.btl_deregister_mem = mca_btl_ofi_deregister_mem;

        /* btl/ofi support remote completion because it required FI_DELIVERY_COMPLETE capability
         */
        module->super.btl_flags |= MCA_BTL_FLAGS_ATOMIC_FOPS | MCA_BTL_FLAGS_ATOMIC_OPS
                                   | MCA_BTL_FLAGS_RDMA | MCA_BTL_FLAGS_RDMA_REMOTE_COMPLETION;

        /* mca_btl_ofi_query_atomics() later removes operations that the
         * provider does not support */
        module->super.btl_atomic_flags = MCA_BTL_ATOMIC_SUPPORTS_ADD | MCA_BTL_ATOMIC_SUPPORTS_SWAP
                                         | MCA_BTL_ATOMIC_SUPPORTS_CSWAP
                                         | MCA_BTL_ATOMIC_SUPPORTS_AND | MCA_BTL_ATOMIC_SUPPORTS_OR
                                         | MCA_BTL_ATOMIC_SUPPORTS_XOR | MCA_BTL_ATOMIC_SUPPORTS_LAND
                                         | MCA_BTL_ATOMIC_SUPPORTS_LOR | MCA_BTL_ATOMIC_SUPPORTS_LXOR
                                         | MCA_BTL_ATOMIC_SUPPORTS_MIN | MCA_BTL_ATOMIC_SUPPORTS_MAX
                                         | MCA_BTL_ATOMIC_SUPPORTS_32BIT;

        module->super.btl_put_limit = 1 << 23;
        module->super.btl_put_alignment = 0;

        module->super.btl_get_limit = 1 << 23;
        module->super.btl_get_alignment = 0;

        module->super.btl_registration_handle_size = sizeof(mca_btl_base_registration_handle_t);
    }

    if (mode == MCA_BTL_OFI_MODE_TWO_SIDED || mode == MCA_BTL_OFI_MODE_FULL_SUPPORT) {

        module->super.btl_alloc = mca_btl_ofi_alloc;
        module->super.btl_free = mca_btl_ofi_free;
        module->super.btl_prepare_src = mca_btl_ofi_prepare_src;

        module->super.btl_send = mca_btl_ofi_send;

        module->super.btl_flags |= MCA_BTL_FLAGS_SEND;
        module->super.btl_eager_limit = mca_btl_ofi_send_limit(
            "eager_limit", mca_btl_ofi_module_template.super.btl_eager_limit);
        module->super.btl_max_send_size = mca_btl_ofi_send_limit(
            "max_send_size", mca_btl_ofi_module_template.super.btl_max_send_size);
        module->super.btl_rndv_eager_limit = mca_btl_ofi_send_limit(
            "rndv_eager_limit", mca_btl_ofi_module_template.super.btl_rndv_eager_limit);

        /* If two sided is enabled, we expected that the user knows exactly what
         * they want. We bump the priority to maximum, making this BTL the default. */
        module->super.btl_exclusivity = MCA_BTL_EXCLUSIVITY_HIGH;
    }

    if (mode == MCA_BTL_OFI_MODE_FULL_SUPPORT) {
        module->super.btl_rdma_pipeline_frag_size = 4 * 1024 * 1024;
        module->super.btl_rdma_pipeline_send_length = 8 * 1024;
    }

    return module;
}

mca_btl_ofi_module_t mca_btl_ofi_module_template = {
    .super = {
        .btl_component = &mca_btl_ofi_component.super,
        .btl_add_procs = mca_btl_ofi_add_procs,
        .btl_del_procs = mca_btl_ofi_del_procs,
        .btl_finalize = mca_btl_ofi_finalize,
        .btl_register_error = mca_btl_ofi_register_error,
    }};
