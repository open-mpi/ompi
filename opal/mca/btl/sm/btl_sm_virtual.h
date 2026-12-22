/* -*- Mode: C; c-basic-offset:4 ; indent-tabs-mode:nil -*- */
/*
 * Copyright (c) 2004-2007 The Trustees of Indiana University and Indiana
 *                         University Research and Technology
 *                         Corporation.  All rights reserved.
 * Copyright (c) 2004-2009 The University of Tennessee and The University
 *                         of Tennessee Research Foundation.  All rights
 *                         reserved.
 * Copyright (c) 2004-2005 High Performance Computing Center Stuttgart,
 *                         University of Stuttgart.  All rights reserved.
 * Copyright (c) 2004-2005 The Regents of the University of California.
 *                         All rights reserved.
 * Copyright (c) 2006-2007 Voltaire. All rights reserved.
 * Copyright (c) 2009-2010 Cisco Systems, Inc.  All rights reserved.
 * Copyright (c) 2010-2018 Los Alamos National Security, LLC.
 *                         All rights reserved.
 * Copyright (c) 2020      Google, LLC. All rights reserved.
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 * SPDX-License-Identifier: BSD-3-Clause-Open-MPI
 */
/**
 * @file
 */
#ifndef MCA_BTL_SM_VIRTUAL_H
#define MCA_BTL_SM_VIRTUAL_H

#include "opal_config.h"

#include "opal/mca/btl/sm/btl_sm_types.h"

#if SIZEOF_VOID_P == 8
#    define MCA_BTL_SM_OFFSET_MASK 0xffffffffll
#    define MCA_BTL_SM_OFFSET_BITS 32
#    define MCA_BTL_SM_BITNESS     64
#else
#    define MCA_BTL_SM_OFFSET_MASK 0x00ffffffl
#    define MCA_BTL_SM_OFFSET_BITS 24
#    define MCA_BTL_SM_BITNESS     32
#endif

/* A fifo value names the process that owns the memory it points to by a
 * peer id above the offset: the node rank, and above it a tag of the job.
 * Node ranks are unique among the processes alive on a node, but a node
 * rank is handed out again once its process has left, and a process of
 * another job may take it over. The tag - the job number - tells the
 * newcomer from the process an endpoint was set up for, so that this
 * endpoint is not used for it. Without room for a tag (32 bits) only the
 * processes of this job use this btl. */
#if SIZEOF_VOID_P == 8
#    define MCA_BTL_SM_NODE_RANK_BITS 16
#    define MCA_BTL_SM_TAG_BITS       15
#else
#    define MCA_BTL_SM_NODE_RANK_BITS 7
#    define MCA_BTL_SM_TAG_BITS       0
#endif
#define MCA_BTL_SM_NODE_RANK_MASK ((1u << MCA_BTL_SM_NODE_RANK_BITS) - 1)
#define MCA_BTL_SM_TAG_MASK       ((1u << MCA_BTL_SM_TAG_BITS) - 1)
#define MCA_BTL_SM_PEER_ID(node_rank, jobid)                                        \
    ((uint32_t) (((uint32_t) (jobid) & MCA_BTL_SM_TAG_MASK) << MCA_BTL_SM_NODE_RANK_BITS) \
     | ((uint32_t) (node_rank) & MCA_BTL_SM_NODE_RANK_MASK))
#define MCA_BTL_SM_PEER_ID_NODE_RANK(peer_id) ((peer_id) & MCA_BTL_SM_NODE_RANK_MASK)
#define MCA_BTL_SM_PEER_ID_TAG(peer_id)       ((peer_id) >> MCA_BTL_SM_NODE_RANK_BITS)

/***
 * One or more FIFO components may be a pointer that must be
 * accessed by multiple processes.  Since the shared region may
 * be mmapped differently into each process's address space,
 * these pointers will be relative to some base address.  Here,
 * we define inline functions to translate between relative
 * addresses and virtual addresses.
 */

/* This only works for finding the relative address for a pointer within my_segment */
static inline fifo_value_t virtual2relative(char *addr)
{
    return (fifo_value_t)((intptr_t)(addr - mca_btl_sm_component.my_segment))
           | ((fifo_value_t) mca_btl_sm_component.my_peer_id << MCA_BTL_SM_OFFSET_BITS);
}

static inline fifo_value_t virtual2relativepeer(struct mca_btl_base_endpoint_t *endpoint,
                                                char *addr)
{
    return (fifo_value_t)((intptr_t)(addr - endpoint->segment_base))
           | ((fifo_value_t) endpoint->peer_id << MCA_BTL_SM_OFFSET_BITS);
}

/* The endpoint of the process owning the memory a fifo value points to --
 * on the posting path neither the sender nor the destination, but whoever
 * wrote the destination's fifo before. NULL only if that process cannot be
 * mapped (yet, unless block). */
static inline struct mca_btl_base_endpoint_t *sm_value_endpoint(fifo_value_t value, bool block)
{
    uint32_t peer_id = (uint32_t) (value >> MCA_BTL_SM_OFFSET_BITS);
    struct mca_btl_base_endpoint_t *ep = mca_btl_sm_component.endpoints_storage
                                         + MCA_BTL_SM_PEER_ID_NODE_RANK(peer_id);

    if (OPAL_UNLIKELY(peer_id != ep->peer_id || NULL == ep->segment_base)) {
        if (OPAL_SUCCESS != mca_btl_sm_attach_peer_id(peer_id, block)) {
            return NULL;
        }
    }

    return ep;
}

static inline void *relative2virtual(fifo_value_t offset)
{
    return (void *) (intptr_t)((offset & MCA_BTL_SM_OFFSET_MASK)
                               + sm_value_endpoint(offset, true)->segment_base);
}

#endif /* MCA_BTL_SM_VIRTUAL_H */
