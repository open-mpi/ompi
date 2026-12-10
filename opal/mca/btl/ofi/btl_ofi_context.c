/* -*- Mode: C; c-basic-offset:4 ; indent-tabs-mode:nil -*- */
/*
 * $COPYRIGHT$
 * Copyright (c) 2018      Intel Inc. All rights reserved
 * Copyright (c) 2025      Triad National Security, LLC. All rights
 *                         reserved.
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 * SPDX-License-Identifier: BSD-3-Clause-Open-MPI
 */

#include "btl_ofi.h"
#include "btl_ofi_frag.h"
#include "btl_ofi_rdma.h"

#if OPAL_HAVE_THREAD_LOCAL
static opal_thread_local int64_t my_ctx_idx = -1;
#endif /* OPAL_HAVE_THREAD_LOCAL */

static int init_context_freelists(mca_btl_ofi_context_t *context)
{
    int rc;
    OBJ_CONSTRUCT(&context->rdma_comp_list, opal_free_list_t);
    rc = opal_free_list_init(&context->rdma_comp_list, sizeof(mca_btl_ofi_rdma_completion_t),
                             opal_cache_line_size, OBJ_CLASS(mca_btl_ofi_rdma_completion_t), 0, 0,
                             512, -1, 512, NULL, 0, NULL, NULL, NULL);
    if (rc != OPAL_SUCCESS) {
        BTL_VERBOSE(("cannot allocate completion freelist"));
        return rc;
    }

    if (TWO_SIDED_ENABLED) {
        OBJ_CONSTRUCT(&context->frag_comp_list, opal_free_list_t);
        rc = opal_free_list_init(&context->frag_comp_list, sizeof(mca_btl_ofi_frag_completion_t),
                                 opal_cache_line_size, OBJ_CLASS(mca_btl_ofi_frag_completion_t), 0,
                                 0, 512, -1, 512, NULL, 0, NULL, NULL, NULL);
        if (rc != OPAL_SUCCESS) {
            BTL_VERBOSE(("cannot allocate completion freelist"));
            return rc;
        }

        /* Initialize frag pool, growing about 4 MB at a time whatever the fragment size */
        size_t frag_elem_size = sizeof(mca_btl_ofi_base_frag_t) + MCA_BTL_OFI_FRAG_SIZE;
        int frag_batch = (int) ((4 * 1024 * 1024) / frag_elem_size);

        frag_batch = (16 > frag_batch) ? 16 : ((1024 < frag_batch) ? 1024 : frag_batch);
        OBJ_CONSTRUCT(&context->frag_list, opal_free_list_t);
        rc = opal_free_list_init(&context->frag_list, frag_elem_size,
                                 opal_cache_line_size, OBJ_CLASS(mca_btl_ofi_base_frag_t), 0, 0,
                                 frag_batch, -1, frag_batch, NULL, 0, NULL, NULL, NULL);
        if (OPAL_SUCCESS != rc) {
            BTL_VERBOSE(("failed to init frag pool (free_list)"));
        }
    }

    return rc;
}

/* mca_btl_ofi_context_alloc_normal()
 *
 * This function will allocate an ofi_context, map the endpoint to tx/rx context,
 * bind CQ,AV to the endpoint and initialize all the structure.
 * USE WITH NORMAL ENDPOINT ONLY */
mca_btl_ofi_context_t *mca_btl_ofi_context_alloc_normal(struct fi_info *info,
                                                        struct fid_domain *domain,
                                                        struct fid_ep *ep, struct fid_av *av,
                                                        struct mca_btl_ofi_module_t *btl)
{
    int rc;
    uint32_t cq_flags = FI_TRANSMIT | FI_SEND | FI_RECV;
    char *domain_name = info->domain_attr->name;

    struct fi_cq_attr cq_attr = {0};

    mca_btl_ofi_context_t *context;

    context = (mca_btl_ofi_context_t *) calloc(1, sizeof(*context));
    if (NULL == context) {
        BTL_VERBOSE(("cannot allocate context"));
        return NULL;
    }

    /* Don't really need to check, just avoiding compiler warning because
     * BTL_VERBOSE is a no op in performance build and the compiler will
     * complain about unused variable. */
    if (NULL == domain_name) {
        BTL_VERBOSE(("domain name is NULL. This shouldn't happen."));
        goto single_fail;
    }

    cq_attr.format = FI_CQ_FORMAT_CONTEXT;
    cq_attr.wait_obj = FI_WAIT_NONE;
    rc = fi_cq_open(domain, &cq_attr, &context->cq, NULL);
    if (0 != rc) {
        BTL_VERBOSE(("%s failed fi_cq_open with err=%s", domain_name, fi_strerror(-rc)));
        goto single_fail;
    }

    rc = fi_ep_bind(ep, (fid_t) av, 0);
    if (0 != rc) {
        BTL_VERBOSE(("%s failed fi_ep_bind with err=%s", domain_name, fi_strerror(-rc)));
        goto single_fail;
    }

    rc = fi_ep_bind(ep, (fid_t) context->cq, cq_flags);
    if (0 != rc) {
        BTL_VERBOSE(
            ("%s failed fi_scalable_ep_bind with err=%s", domain_name, fi_strerror(-rc)));
        goto single_fail;
    }

    rc = init_context_freelists(context);
    if (rc != OPAL_SUCCESS) {
        goto single_fail;
    }

    context->tx_ctx = ep;
    context->rx_ctx = ep;
    context->context_id = 0;
    context->btl = btl;

    return context;

single_fail:
    mca_btl_ofi_context_finalize(context, false);
    return NULL;
}

/* mca_btl_ofi_context_alloc_scalable()
 *
 * This function allocate communication contexts and return the pointer
 * to the first btl context. It also take care of all the bindings needed.
 * USE WITH SCALABLE ENDPOINT ONLY */
mca_btl_ofi_context_t *mca_btl_ofi_context_alloc_scalable(struct fi_info *info,
                                                          struct fid_domain *domain,
                                                          struct fid_ep *sep, struct fid_av *av,
                                                          struct mca_btl_ofi_module_t* btl,
                                                          size_t num_contexts)
{
    BTL_VERBOSE(("creating %zu contexts", num_contexts));

    int rc;
    size_t i;
    char *domain_name = info->domain_attr->name;

    struct fi_cq_attr cq_attr = {0};
    struct fi_tx_attr tx_attr = {0};
    struct fi_rx_attr rx_attr = {0};

    mca_btl_ofi_context_t *contexts;
    /* Same default as the endpoint: put and atomics ask for delivery
     * complete per operation (see mca_btl_ofi_init_device). */
    tx_attr.op_flags = info->tx_attr->op_flags;

    contexts = (mca_btl_ofi_context_t *) calloc(num_contexts, sizeof(*contexts));
    if (NULL == contexts) {
        BTL_VERBOSE(("cannot allocate communication contexts."));
        return NULL;
    }

    /* Don't really need to check, just avoiding compiler warning because
     * BTL_VERBOSE is a no op in performance build and the compiler will
     * complain about unused variable. */
    if (NULL == domain_name) {
        BTL_VERBOSE(("domain name is NULL. This shouldn't happen."));
        goto scalable_fail;
    }

    /* bind AV to endpoint */
    rc = fi_scalable_ep_bind(sep, (fid_t) av, 0);
    if (0 != rc) {
        BTL_VERBOSE(
            ("%s failed fi_scalable_ep_bind with err=%s", domain_name, fi_strerror(-rc)));
        goto scalable_fail;
    }

    for (i = 0; i < num_contexts; i++) {
        rc = fi_tx_context(sep, i, &tx_attr, &contexts[i].tx_ctx, NULL);
        if (0 != rc) {
            BTL_VERBOSE(
                ("%s failed fi_tx_context with err=%s", domain_name, fi_strerror(-rc)));
            goto scalable_fail;
        }

        /* We don't actually need a receiving context as we only do one-sided.
         * However, sockets provider will hang if we dont have one. It is
         * also nice to have equal number of tx/rx context. */
        rc = fi_rx_context(sep, i, &rx_attr, &contexts[i].rx_ctx, NULL);
        if (0 != rc) {
            BTL_VERBOSE(
                ("%s failed fi_rx_context with err=%s", domain_name, fi_strerror(-rc)));
            goto scalable_fail;
        }

        /* create CQ */
        cq_attr.format = FI_CQ_FORMAT_CONTEXT;
        cq_attr.wait_obj = FI_WAIT_NONE;
        rc = fi_cq_open(domain, &cq_attr, &contexts[i].cq, NULL);
        if (0 != rc) {
            BTL_VERBOSE(("%s failed fi_cq_open with err=%s", domain_name, fi_strerror(-rc)));
            goto scalable_fail;
        }

        /* bind cq to transmit context */
        rc = fi_ep_bind(contexts[i].tx_ctx, (fid_t) contexts[i].cq, FI_TRANSMIT);
        if (0 != rc) {
            BTL_VERBOSE(("%s failed fi_ep_bind with err=%s", domain_name, fi_strerror(-rc)));
            goto scalable_fail;
        }

        /* bind cq to receiving  context */
        if (TWO_SIDED_ENABLED) {
            rc = fi_ep_bind(contexts[i].rx_ctx, (fid_t) contexts[i].cq, FI_RECV);
            if (0 != rc) {
                BTL_VERBOSE(
                    ("%s failed fi_ep_bind with err=%s", domain_name, fi_strerror(-rc)));
                goto scalable_fail;
            }
        }

        /* enable the context. */
        rc = fi_enable(contexts[i].tx_ctx);
        if (0 != rc) {
            BTL_VERBOSE(("%s failed fi_enable with err=%s", domain_name, fi_strerror(-rc)));
            goto scalable_fail;
        }

        rc = fi_enable(contexts[i].rx_ctx);
        if (0 != rc) {
            BTL_VERBOSE(("%s failed fi_enable with err=%s", domain_name, fi_strerror(-rc)));
            goto scalable_fail;
        }

        /* initialize freelists. */
        rc = init_context_freelists(&contexts[i]);
        if (rc != OPAL_SUCCESS) {
            goto scalable_fail;
        }

        /* assign the id */
        contexts[i].context_id = i;
        contexts[i].btl = btl;
    }

    return contexts;

scalable_fail:
    /* close and free */
    for (i = 0; i < num_contexts; i++) {
        mca_btl_ofi_context_finalize(&contexts[i], true);
    }
    free(contexts);

    return NULL;
}

void mca_btl_ofi_context_finalize(mca_btl_ofi_context_t *context, bool scalable_ep)
{

    /* if it is a scalable ep, we have to close all contexts. */
    if (scalable_ep) {
        if (NULL != context->tx_ctx) {
            fi_close(&context->tx_ctx->fid);
        }

        if (NULL != context->rx_ctx) {
            fi_close(&context->rx_ctx->fid);
        }
    }

    if (NULL != context->cq) {
        fi_close(&context->cq->fid);
    }

    /* Can we destruct the object that hasn't been constructed? */
    if (context->rdma_comp_list.fl_num_allocated != 0){
        OBJ_DESTRUCT(&context->rdma_comp_list);
    }

    if (TWO_SIDED_ENABLED) {
        OBJ_DESTRUCT(&context->frag_comp_list);
        OBJ_DESTRUCT(&context->frag_list);
    }
}

/* Get a context to use for communication.
 * If TLS is supported, it will use the cached endpoint.
 * If not, it will invoke the normal round-robin assignment. */
mca_btl_ofi_context_t *get_ofi_context(mca_btl_ofi_module_t *btl)
{
#if OPAL_HAVE_THREAD_LOCAL
    /* With TLS, we cache a per-thread context slot index and always index
     * into the requested module's own contexts array. Caching the context
     * pointer itself would pin every module's traffic to whichever module
     * was used first. */
    static opal_atomic_int64_t cur_num = 0;

    if (OPAL_UNLIKELY(my_ctx_idx < 0)) {
        my_ctx_idx = opal_atomic_fetch_add_64(&cur_num, 1);
    }

    return &btl->contexts[my_ctx_idx % btl->num_contexts];
#else
    return get_ofi_context_rr(btl);
#endif
}

/* return the context in a round-robin. */
/* There is no need for atomics here as it might hurt the performance. */
mca_btl_ofi_context_t *get_ofi_context_rr(mca_btl_ofi_module_t *btl)
{
    static volatile uint64_t rr_num = 0;
    return &btl->contexts[rr_num++ % btl->num_contexts];
}

static void inline complete_op_context(mca_btl_ofi_context_t* context,
                                       void *op_context, int rc)
{
    mca_btl_ofi_completion_context_t *c_ctx =
        (mca_btl_ofi_completion_context_t*) op_context;
    /* We are casting to every type  here just for simplicity. */
    mca_btl_ofi_base_completion_t *comp =
        (mca_btl_ofi_base_completion_t *) c_ctx->comp;
    mca_btl_ofi_frag_completion_t *frag_comp =
        (mca_btl_ofi_frag_completion_t *) c_ctx->comp;
    mca_btl_ofi_rdma_completion_t *rdma_comp
        = (mca_btl_ofi_rdma_completion_t *) c_ctx->comp;

    switch (comp->type) {
    case MCA_BTL_OFI_TYPE_GET:
    case MCA_BTL_OFI_TYPE_PUT:
    case MCA_BTL_OFI_TYPE_AOP:
    case MCA_BTL_OFI_TYPE_AFOP:
    case MCA_BTL_OFI_TYPE_CSWAP:
        /* call the callback */
        if (rdma_comp->cbfunc) {
            rdma_comp->cbfunc(comp->btl, comp->endpoint, rdma_comp->local_address,
                              rdma_comp->local_handle, rdma_comp->cbcontext,
                              rdma_comp->cbdata, rc);
        }

        MCA_BTL_OFI_NUM_RDMA_DEC((mca_btl_ofi_module_t *) comp->btl);
        break;

    case MCA_BTL_OFI_TYPE_RECV:
        mca_btl_ofi_recv_frag((mca_btl_ofi_module_t *) comp->btl,
                              (mca_btl_ofi_endpoint_t *) comp->endpoint, context,
                              frag_comp->frag, rc);
        break;

    case MCA_BTL_OFI_TYPE_SEND:
        MCA_BTL_OFI_NUM_SEND_DEC((mca_btl_ofi_module_t *) comp->btl);
        mca_btl_ofi_frag_complete(frag_comp->frag, rc);
        break;

    default:
        /* catasthrophic */
        BTL_ERROR(("unknown completion type"));
        MCA_BTL_OFI_ABORT();
    }

    /* return the completion handler */
    opal_free_list_return(comp->my_list, (opal_free_list_item_t *) comp);
}

int mca_btl_ofi_context_progress(mca_btl_ofi_context_t *context)
{

    int ret = 0;
    int events_read;
    int events = 0;
    struct fi_cq_entry cq_entry[MCA_BTL_OFI_DEFAULT_MAX_CQE];
    struct fi_cq_err_entry cqerr = {0};

    ret = fi_cq_read(context->cq, &cq_entry, mca_btl_ofi_component.num_cqe_read);

    if (0 < ret) {
        events_read = ret;
        for (int i = 0; i < events_read; i++) {
            if (NULL != cq_entry[i].op_context) {
                ++events;
                complete_op_context(context, cq_entry[i].op_context, OPAL_SUCCESS);
            }
        }
    } else if (OPAL_UNLIKELY(ret == -FI_EAVAIL)) {
        ret = fi_cq_readerr(context->cq, &cqerr, 0);

        /* cq readerr failed!? */
        if (0 > ret) {
            BTL_ERROR(("%s:%d: Error returned from fi_cq_readerr: %s(%d)", __FILE__, __LINE__,
                       fi_strerror(-ret), ret));
            MCA_BTL_OFI_ABORT();
        } else {
            switch(cqerr.err) {
#ifdef EREMOTEIO
            case FI_EREMOTEIO:
#endif
            case FI_EHOSTUNREACH:
            case FI_ECONNABORTED:
            case FI_ECONNRESET:
            case FI_ENOTCONN:
#ifdef FI_EHOSTDOWN
            // FI_EHOSTDOWN added in libfabric 1.6.0
            case FI_EHOSTDOWN:
#endif
            case FI_EIO: {
                if (context->btl->ofi_error_cb) {
                    opal_proc_t* proc = NULL;
                    if (NULL != cqerr.op_context) {
                        mca_btl_ofi_completion_context_t *c_ctx =
                            (mca_btl_ofi_completion_context_t*) cqerr.op_context;
                        mca_btl_ofi_base_completion_t *comp =
                            (mca_btl_ofi_base_completion_t*) c_ctx->comp;
                        if (NULL != comp->endpoint) {
                            proc = comp->endpoint->ep_proc;
                        }
                    }
#if (FI_MAJOR_VERSION > 1) || ((FI_MAJOR_VERSION > 0) && (FI_MINOR_VERSION >= 20))
                    // Starting with v1.20, cqerr provides an fi_addr_t
                    if (NULL == proc) {
                        mca_btl_ofi_endpoint_t *ep = NULL;
                        OPAL_LIST_FOREACH(ep, &context->btl->endpoints, mca_btl_ofi_endpoint_t){
                            if (ep->peer_addr == cqerr.src_addr) {
                                proc = ep->ep_proc;
                                break;
                            }
                        }
                    }
#endif
                    const char* base_str = "IO error reported by libfabric: ";
                    const char* fi_str = fi_strerror(cqerr.err);
                    size_t base_len = strlen(base_str);
                    size_t fi_len = strlen(fi_str);
                    char* err_str = malloc(base_len + fi_len + 1);
                    for(size_t i = 0; i < base_len; i++) err_str[i] = base_str[i];
                    for(size_t i = 0; i < fi_len; i++) err_str[i+base_len] = fi_str[i];
                    err_str[base_len+fi_len] = '\0';
                    if (cqerr.op_context || proc) {
                        // Report any errors linked to an operation or known proc
                        context->btl->ofi_error_cb(&context->btl->super, 0, proc, err_str);
                    }
                    free(err_str);
                }

                if (NULL != cqerr.op_context) {
                    ++events;
                    complete_op_context(context, cqerr.op_context, OPAL_ERR_UNREACH);
                }
                break;
            }
            default:
                BTL_ERROR(("fi_cq_readerr: %s(%d) (provider err_code = %d)\n",
                           fi_strerror(-cqerr.err), cqerr.err, cqerr.prov_errno));
                MCA_BTL_OFI_ABORT();
            }
        }
    }
#ifdef FI_EINTR
    /* sometimes, sockets provider complain about interrupt. We do nothing. */
    else if (OPAL_UNLIKELY(ret == -FI_EINTR)) {

    }
#endif
    /* If the error is not FI_EAGAIN, report the error and abort. */
    else if (OPAL_UNLIKELY(ret != -FI_EAGAIN)) {
        BTL_ERROR(("fi_cq_read returned error %d:%s", ret, fi_strerror(-ret)));
        MCA_BTL_OFI_ABORT();
    }

    return events;
}
