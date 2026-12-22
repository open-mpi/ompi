/* -*- Mode: C; c-basic-offset:4 ; -*- */
/*
 * Copyright (c) 2004-2006 The Trustees of Indiana University and Indiana
 *                         University Research and Technology
 *                         Corporation.  All rights reserved.
 * Copyright (c) 2004-2019 The University of Tennessee and The University
 *                         of Tennessee Research Foundation.  All rights
 *                         reserved.
 * Copyright (c) 2004-2006 High Performance Computing Center Stuttgart,
 *                         University of Stuttgart.  All rights reserved.
 * Copyright (c) 2004-2006 The Regents of the University of California.
 *                         All rights reserved.
 * Copyright (c) 2009      Oak Ridge National Labs.  All rights reserved.
 * Copyright (c) 2011-2026 NVIDIA Corporation.  All rights reserved.
 * Copyright (c) 2013-2018 Research Organization for Information Science
 *                         and Technology (RIST).  All rights reserved.
 * Copyright (c) 2017      Intel, Inc. All rights reserved
 * Copyright (c) 2022      Amazon.com, Inc. or its affiliates.  All Rights reserved.
 * Copyright (c) 2022      Advanced Micro Devices, Inc. All rights reserved.
 * Copyright (c) 2026      Stony Brook University.  All rights reserved.
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 * SPDX-License-Identifier: BSD-3-Clause-Open-MPI
 */

#include "opal_config.h"

#include <stddef.h>
#include <stdint.h>
#include <stdio.h>

#include "opal/prefetch.h"
#include "opal/sys/atomic.h"
#include "opal/util/arch.h"
#include "opal/util/output.h"

#include "opal/datatype/opal_convertor.h"
#include "opal/datatype/opal_convertor_internal.h"
#include "opal/datatype/opal_datatype.h"
#include "opal/datatype/opal_datatype_internal.h"
#include "opal/datatype/opal_datatype_memcpy.h"
#include "opal/datatype/opal_datatype_prototypes.h"
#include "opal/mca/accelerator/accelerator.h"

/*
 * Convertor backends. See opal_convertor_backend_t.
 *
 *  cpu                      the user buffer is host memory: plain memcpy, no begin/end.
 *  accelerator sync         every copy is a blocking accelerator copy, no begin/end. Correct for
 *                           any code path that moves data through the convertor.
 *  accelerator async        copies are only enqueued on a stream (strided ones as a single 2D
 *                           copy when available); end() records an event behind them and waits
 *                           for it. Only installed for the accelerator pack/unpack movers, which
 *                           call end().
 */
int opal_datatype_accelerator_async_mode = OPAL_DATATYPE_ACCELERATOR_ASYNC_2D;

static void *opal_convertor_cpu_memcpy(void *dest, const void *src, size_t size,
                                       opal_convertor_t *convertor)
{
    (void) convertor;
    return MEMCPY(dest, src, size);
}

static void *opal_convertor_accelerator_memcpy(void *dest, const void *src, size_t size,
                                               opal_convertor_t *convertor)
{
    int res;

    res = opal_accelerator.mem_copy(convertor->accelerator_dest_dev_id,
                                    convertor->accelerator_src_dev_id, dest, src, size,
                                    MCA_ACCELERATOR_TRANSFER_UNSPEC);
    if (OPAL_UNLIKELY(OPAL_SUCCESS != res)) {
        opal_output(0, "opal_convertor_accelerator_memcpy: accelerator mem_copy failed "
                       "(rc=%d, dest=%p, src=%p, size=%" PRIsize_t "); aborting",
                    res, dest, (void *) src, size);
        abort();
    }
    return dest;
}

/* The stream the asynchronous backend enqueues on: the caller's when the convertor carries one
 * (CONVERTOR_ACCELERATOR_ASYNC), otherwise a process-wide stream created on first use. */
static opal_atomic_intptr_t opal_convertor_backend_stream = 0;
static opal_accelerator_event_t *opal_convertor_backend_event = NULL;
static opal_atomic_lock_t opal_convertor_backend_event_lock = OPAL_ATOMIC_LOCK_INIT;

static opal_accelerator_stream_t *opal_convertor_backend_get_stream(opal_convertor_t *convertor)
{
    intptr_t current, created;
    opal_accelerator_stream_t *stream;

    if ((convertor->flags & CONVERTOR_ACCELERATOR_ASYNC) && (NULL != convertor->stream)) {
        return convertor->stream;
    }

    current = opal_convertor_backend_stream;
    if (OPAL_LIKELY(0 != current)) {
        return (opal_accelerator_stream_t *) current;
    }

    /* First use: several threads may race here; the loser discards its stream. */
    if (OPAL_SUCCESS != opal_accelerator.create_stream(MCA_ACCELERATOR_NO_DEVICE_ID, &stream)) {
        opal_output(0, "opal_convertor_backend_get_stream: cannot create an accelerator stream; "
                       "aborting");
        abort();
    }
    created = (intptr_t) stream;
    current = 0;
    if (!opal_atomic_compare_exchange_strong_ptr(&opal_convertor_backend_stream, &current,
                                                 created)) {
        OBJ_RELEASE(stream);
        return (opal_accelerator_stream_t *) current;
    }
    return stream;
}

void opal_convertor_backend_finalize(void)
{
    opal_accelerator_stream_t *stream = (opal_accelerator_stream_t *)
        opal_atomic_swap_ptr(&opal_convertor_backend_stream, 0);

    if (NULL != opal_convertor_backend_event) {
        OBJ_RELEASE(opal_convertor_backend_event);
        opal_convertor_backend_event = NULL;
    }
    if (NULL != stream) {
        OBJ_RELEASE(stream);
    }
}

static void *opal_convertor_accelerator_memcpy_async(void *dest, const void *src, size_t size,
                                                     opal_convertor_t *convertor)
{
    int res = opal_accelerator.mem_copy_async(convertor->accelerator_dest_dev_id,
                                              convertor->accelerator_src_dev_id, dest, src, size,
                                              opal_convertor_backend_get_stream(convertor),
                                              MCA_ACCELERATOR_TRANSFER_UNSPEC);
    if (OPAL_UNLIKELY(OPAL_SUCCESS != res)) {
        opal_output(0, "opal_convertor_accelerator_memcpy_async: accelerator mem_copy_async failed "
                       "(rc=%d, dest=%p, src=%p, size=%" PRIsize_t "); aborting",
                    res, dest, (void *) src, size);
        abort();
    }
    return dest;
}

static void opal_convertor_accelerator_memcpy_2d_async(void *dest, ptrdiff_t dpitch,
                                                       const void *src, ptrdiff_t spitch,
                                                       size_t width, size_t height,
                                                       opal_convertor_t *convertor)
{
    /* 2D copy engines take unsigned, bounded pitches that cover a row: negative or overlapping
     * strides (and huge ones) keep using one copy per row. */
    if ((1 < height) && (NULL != opal_accelerator.mem_copy_2d_async)
        && (dpitch >= 0 && (size_t) dpitch >= width && dpitch <= INT32_MAX)
        && (spitch >= 0 && (size_t) spitch >= width && spitch <= INT32_MAX)) {
        int res = opal_accelerator.mem_copy_2d_async(convertor->accelerator_dest_dev_id,
                                                     convertor->accelerator_src_dev_id, dest,
                                                     (size_t) dpitch, src, (size_t) spitch, width,
                                                     height,
                                                     opal_convertor_backend_get_stream(convertor),
                                                     MCA_ACCELERATOR_TRANSFER_UNSPEC);
        if (OPAL_UNLIKELY(OPAL_SUCCESS != res)) {
            opal_output(0, "opal_convertor_accelerator_memcpy_2d_async: accelerator "
                           "mem_copy_2d_async failed (rc=%d, dest=%p, src=%p, width=%" PRIsize_t
                           ", height=%" PRIsize_t "); aborting", res, dest, src, width, height);
            abort();
        }
        return;
    }

    /* The component cannot offload strided copies, or the strides do not allow it: one copy
     * per row. */
    for (size_t row = 0; row < height; row++) {
        (void) opal_convertor_accelerator_memcpy_async(dest, src, width, convertor);
        dest = (char *) dest + dpitch;
        src = (const char *) src + spitch;
    }
}

/* Wait for every copy enqueued so far: enqueue an event behind them and wait for it. The event is
 * shared, so recording it and waiting for it is one critical section.
 *
 * When the stream was handed to the convertor by someone else (CONVERTOR_ACCELERATOR_ASYNC, e.g.
 * the PML) the copies are only enqueued: that caller owns the completion and synchronizes on its
 * own (the PML records its own event behind the copies and polls it). */
static void opal_convertor_accelerator_async_end(opal_convertor_t *convertor)
{
    opal_accelerator_stream_t *stream;
    int res;

    if ((convertor->flags & CONVERTOR_ACCELERATOR_ASYNC) && (NULL != convertor->stream)) {
        return;
    }
    stream = opal_convertor_backend_get_stream(convertor);

    opal_atomic_lock(&opal_convertor_backend_event_lock);
    if (NULL == opal_convertor_backend_event) {
        res = opal_accelerator.create_event(MCA_ACCELERATOR_NO_DEVICE_ID,
                                            &opal_convertor_backend_event, false);
        if (OPAL_SUCCESS != res) {
            opal_convertor_backend_event = NULL;
        }
    }
    if (NULL != opal_convertor_backend_event) {
        res = opal_accelerator.record_event(MCA_ACCELERATOR_NO_DEVICE_ID,
                                            opal_convertor_backend_event, stream);
        if (OPAL_SUCCESS == res) {
            do {
                res = opal_accelerator.query_event(MCA_ACCELERATOR_NO_DEVICE_ID,
                                                   opal_convertor_backend_event);
            } while (OPAL_ERR_RESOURCE_BUSY == res);
        }
    } else {
        /* The component has no usable events: drain the stream instead. */
        res = opal_accelerator.sync_stream(stream);
    }
    opal_atomic_unlock(&opal_convertor_backend_event_lock);

    if (OPAL_UNLIKELY(OPAL_SUCCESS != res)) {
        opal_output(0, "opal_convertor_accelerator_async_end: waiting for the accelerator copies "
                       "failed (rc=%d); aborting", res);
        abort();
    }
}

const opal_convertor_backend_t opal_convertor_backend_cpu
    = {NULL, NULL, opal_convertor_cpu_memcpy, NULL};
static const opal_convertor_backend_t opal_convertor_backend_accelerator_sync
    = {NULL, NULL, opal_convertor_accelerator_memcpy, NULL};
static const opal_convertor_backend_t opal_convertor_backend_accelerator_async
    = {NULL, opal_convertor_accelerator_async_end, opal_convertor_accelerator_memcpy_async, NULL};
static const opal_convertor_backend_t opal_convertor_backend_accelerator_async_2d
    = {NULL, opal_convertor_accelerator_async_end, opal_convertor_accelerator_memcpy_async,
       opal_convertor_accelerator_memcpy_2d_async};

/*
 * Upgrade a convertor on a device from the synchronous backend (installed by
 * opal_convertor_accelerator_init) to the asynchronous one. Only meant for the dispatch of the
 * accelerator pack/unpack movers: they are the only code that calls begin/end and therefore the
 * only one that may run an asynchronous backend. A contiguous (NO_OP) convertor never goes through
 * the movers, so it keeps the synchronous backend.
 */
static void opal_convertor_accelerator_use_async_backend(opal_convertor_t *convertor)
{
    if ((convertor->flags & CONVERTOR_NO_OP)
        || (OPAL_DATATYPE_ACCELERATOR_SYNC == opal_datatype_accelerator_async_mode)
        || (NULL == opal_accelerator.mem_copy_async) || (NULL == opal_accelerator.create_stream)) {
        return;
    }
    if ((OPAL_DATATYPE_ACCELERATOR_ASYNC_2D <= opal_datatype_accelerator_async_mode)
        && (NULL != opal_accelerator.mem_copy_2d_async)) {
        convertor->backend = &opal_convertor_backend_accelerator_async_2d;
    } else {
        convertor->backend = &opal_convertor_backend_accelerator_async;
    }
}

static void opal_convertor_construct(opal_convertor_t *convertor)
{
    convertor->pStack = convertor->static_stack;
    convertor->stack_size = DT_STATIC_STACK_SIZE;
    convertor->partial_length = 0;
    convertor->remoteArch = opal_local_arch;
    convertor->flags = OPAL_DATATYPE_FLAG_NO_GAPS | CONVERTOR_COMPLETED;
    convertor->backend = &opal_convertor_backend_cpu;
    convertor->accelerator_dest_dev_id = MCA_ACCELERATOR_NO_DEVICE_ID;
    convertor->accelerator_src_dev_id = MCA_ACCELERATOR_NO_DEVICE_ID;
    /* Safe defaults until create/clone/prepare selects the remote architecture: a
     * homogeneous local master so public prepare_for_recv/send on a bare
     * OBJ_CONSTRUCTed convertor can read master->remote_sizes (a copy of the
     * local sizes) without going through an uninitialised pointer. */
    convertor->sizes = opal_datatype_local_sizes;
    convertor->master = opal_convertor_find_or_create_master(opal_local_arch);
    convertor->fPosition = NULL;
}

static void opal_convertor_destruct(opal_convertor_t *convertor)
{
    opal_convertor_cleanup(convertor);
}

OBJ_CLASS_INSTANCE(opal_convertor_t, opal_object_t, opal_convertor_construct,
                   opal_convertor_destruct);

static opal_convertor_master_t *opal_convertor_master_list = NULL;

extern conversion_fct_t opal_datatype_heterogeneous_copy_functions[OPAL_DATATYPE_MAX_PREDEFINED];
extern conversion_fct_t opal_datatype_copy_functions[OPAL_DATATYPE_MAX_PREDEFINED];

void opal_convertor_destroy_masters(void)
{
    opal_convertor_master_t *master = opal_convertor_master_list;

    while (NULL != master) {
        opal_convertor_master_list = master->next;
        master->next = NULL;
        /* Cleanup the conversion function if not one of the defaults */
        if ((master->pFunctions != opal_datatype_heterogeneous_copy_functions)
            && (master->pFunctions != opal_datatype_copy_functions)) {
            free(master->pFunctions);
        }

        free(master);
        master = opal_convertor_master_list;
    }
}

/**
 * Find or create a convertor suitable for the remote architecture. If there
 * is already a master convertor for this architecture then return it.
 * Otherwise, create and initialize a full featured master convertor.
 */
opal_convertor_master_t *opal_convertor_find_or_create_master(uint32_t remote_arch)
{
    opal_convertor_master_t *master = opal_convertor_master_list;
    int i;
    size_t *remote_sizes;

    while (NULL != master) {
        if (master->remote_arch == remote_arch) {
            return master;
        }
        master = master->next;
    }
    /**
     * Create a new convertor matching the specified architecture and add it to the
     * master convertor list.
     */
    master = (opal_convertor_master_t *) malloc(sizeof(opal_convertor_master_t));
    master->next = opal_convertor_master_list;
    opal_convertor_master_list = master;
    master->remote_arch = remote_arch;
    master->flags = 0;
    master->hetero_mask = 0;
    master->size_mismatch_mask = 0;
    /**
     * Most of the sizes will be identical, so for now just make a copy of
     * the local ones. As master->remote_sizes is defined as being an array of
     * consts we have to manually cast it before using it for writing purposes.
     */
    remote_sizes = (size_t *) master->remote_sizes;
    memcpy(remote_sizes, opal_datatype_local_sizes, sizeof(size_t) * OPAL_DATATYPE_MAX_PREDEFINED);
    /**
     * If the local and remote architecture are the same there is no need
     * to check for the remote data sizes. They will always be the same as
     * the local ones.
     */
    if (master->remote_arch == opal_local_arch) {
        master->pFunctions = opal_datatype_copy_functions;
        master->flags |= CONVERTOR_HOMOGENEOUS;
        return master;
    }

    /* Find out the remote bool size */
    if (opal_arch_checkmask(&master->remote_arch, OPAL_ARCH_BOOLIS8)) {
        remote_sizes[OPAL_DATATYPE_BOOL] = 1;
    } else if (opal_arch_checkmask(&master->remote_arch, OPAL_ARCH_BOOLIS16)) {
        remote_sizes[OPAL_DATATYPE_BOOL] = 2;
    } else if (opal_arch_checkmask(&master->remote_arch, OPAL_ARCH_BOOLIS32)) {
        remote_sizes[OPAL_DATATYPE_BOOL] = 4;
    } else {
        opal_output(0, "Unknown sizeof(bool) for the remote architecture\n");
    }
    if (opal_arch_checkmask(&master->remote_arch, OPAL_ARCH_LONGIS64)) {
        remote_sizes[OPAL_DATATYPE_LONG] = 8;
        remote_sizes[OPAL_DATATYPE_UNSIGNED_LONG] = 8;
    } else {
        remote_sizes[OPAL_DATATYPE_LONG] = 4;
        remote_sizes[OPAL_DATATYPE_UNSIGNED_LONG] = 4;
    }
    /**
     * Now we can compute the conversion mask. For all sizes where the remote
     * and local architecture differ a conversion is needed. Moreover, if the
     * 2 architectures don't have the same endianness all data with a length
     * over 2 bytes (with the exception of logicals) have to be byte-swapped.
     */
    for (i = OPAL_DATATYPE_FIRST_TYPE; i < OPAL_DATATYPE_MAX_PREDEFINED; i++) {
        if (remote_sizes[i] != opal_datatype_local_sizes[i]) {
            master->hetero_mask |= (((uint32_t) 1) << i);
        }
    }
    /*
     * Snapshot the size-changing types before the byte-swap pass below folds same-size swaps into
     * hetero_mask. These are the only types whose predefined elements must never be split across a
     * fragment boundary (CONVERTOR_UNSAFE_SPLIT).
     */
    master->size_mismatch_mask = master->hetero_mask;
    if (opal_arch_checkmask(&master->remote_arch, OPAL_ARCH_ISBIGENDIAN)
        != opal_arch_checkmask(&opal_local_arch, OPAL_ARCH_ISBIGENDIAN)) {
        uint32_t hetero_mask = 0;

        for (i = OPAL_DATATYPE_FIRST_TYPE; i < OPAL_DATATYPE_MAX_PREDEFINED; i++) {
            if (remote_sizes[i] > 1) {
                hetero_mask |= (((uint32_t) 1) << i);
            }
        }
        hetero_mask &= ~(((uint32_t) 1) << OPAL_DATATYPE_BOOL);
        master->hetero_mask |= hetero_mask;
    }
    master->pFunctions = (conversion_fct_t *) malloc(
        sizeof(opal_datatype_heterogeneous_copy_functions));
    /**
     * Usually the heterogeneous functions are slower than the copy ones. Let's
     * try to minimize the usage of the heterogeneous versions.
     */
    for (i = OPAL_DATATYPE_FIRST_TYPE; i < OPAL_DATATYPE_MAX_PREDEFINED; i++) {
        if (master->hetero_mask & (((uint32_t) 1) << i)) {
            master->pFunctions[i] = opal_datatype_heterogeneous_copy_functions[i];
        } else {
            master->pFunctions[i] = opal_datatype_copy_functions[i];
        }
    }

    /* We're done so far, return the master convertor */
    return master;
}

opal_convertor_t *opal_convertor_create(int32_t remote_arch, int32_t mode)
{
    opal_convertor_t *convertor = OBJ_NEW(opal_convertor_t);
    opal_convertor_master_t *master;

    if (OPAL_UNLIKELY(NULL == convertor)) {
        return NULL;
    }

    master = opal_convertor_find_or_create_master(remote_arch);

    convertor->remoteArch = remote_arch;
    convertor->stack_pos = 0;
    convertor->flags = master->flags;
    convertor->master = master;

    return convertor;
}

#define OPAL_CONVERTOR_SET_STATUS_BEFORE_PACK_UNPACK(CONVERTOR, IOV, OUT, MAX_DATA) \
    do {                                                                            \
        /* protect against over packing data */                                     \
        if (OPAL_UNLIKELY((CONVERTOR)->flags & CONVERTOR_COMPLETED)) {              \
            (IOV)[0].iov_len = 0;                                                   \
            *(OUT) = 0;                                                             \
            *(MAX_DATA) = 0;                                                        \
            return 1; /* nothing to do */                                           \
        }                                                                           \
    } while (0)

/**
 * Return 0 if everything went OK and if there is still room before the complete
 *          conversion of the data (need additional call with others input buffers )
 *        1 if everything went fine and the data was completely converted
 *       -1 something wrong occurs.
 */
int32_t opal_convertor_pack(opal_convertor_t *pConv, struct iovec *iov, uint32_t *out_size,
                            size_t *max_data)
{
    OPAL_CONVERTOR_SET_STATUS_BEFORE_PACK_UNPACK(pConv, iov, out_size, max_data);
    assert(pConv->bConverted < ((pConv->flags & CONVERTOR_SEND_CONVERSION)
                                ? pConv->remote_size : pConv->local_size));

    if (OPAL_LIKELY(pConv->flags & CONVERTOR_NO_OP)) {
        /**
         * We are doing conversion on a contiguous datatype on a homogeneous
         * environment. The convertor contain minimal information, we only
         * use the bConverted to manage the conversion.
         */
        size_t i;
        unsigned char *base_pointer;
        size_t pending_length = pConv->local_size - pConv->bConverted;

        *max_data = pending_length;
        opal_convertor_get_current_pointer(pConv, (void **) &base_pointer);

        for (i = 0; i < *out_size; i++) {
            if (iov[i].iov_len >= pending_length) {
                goto complete_contiguous_data_pack;
            }
            if (OPAL_LIKELY(NULL == iov[i].iov_base)) {
                iov[i].iov_base = (IOVBASE_TYPE *) base_pointer;
            } else {
                pConv->backend->memcpy_fct(iov[i].iov_base, base_pointer, iov[i].iov_len, pConv);
            }
            pending_length -= iov[i].iov_len;
            base_pointer += iov[i].iov_len;
        }
        *max_data -= pending_length;
        pConv->bConverted += (*max_data);
        return 0;

    complete_contiguous_data_pack:
        iov[i].iov_len = pending_length;
        if (OPAL_LIKELY(NULL == iov[i].iov_base)) {
            iov[i].iov_base = (IOVBASE_TYPE *) base_pointer;
        } else {
            pConv->backend->memcpy_fct(iov[i].iov_base, base_pointer, iov[i].iov_len, pConv);
        }
        pConv->bConverted = pConv->local_size;
        *out_size = i + 1;
        pConv->flags |= CONVERTOR_COMPLETED;
        return 1;
    }

    return pConv->fAdvance(pConv, iov, out_size, max_data);
}

int32_t opal_convertor_unpack(opal_convertor_t *pConv, struct iovec *iov, uint32_t *out_size,
                              size_t *max_data)
{
    OPAL_CONVERTOR_SET_STATUS_BEFORE_PACK_UNPACK(pConv, iov, out_size, max_data);
    assert(pConv->bConverted < pConv->remote_size);

    if (OPAL_LIKELY(pConv->flags & CONVERTOR_NO_OP)) {
        /**
         * We are doing conversion on a contiguous datatype on a homogeneous
         * environment. The convertor contain minimal information, we only
         * use the bConverted to manage the conversion.
         */
        size_t i;
        unsigned char *base_pointer;
        size_t pending_length = pConv->local_size - pConv->bConverted;

        *max_data = pending_length;
        opal_convertor_get_current_pointer(pConv, (void **) &base_pointer);

        for (i = 0; i < *out_size; i++) {
            if (iov[i].iov_len >= pending_length) {
                goto complete_contiguous_data_unpack;
            }
            pConv->backend->memcpy_fct(base_pointer, iov[i].iov_base, iov[i].iov_len, pConv);

            pending_length -= iov[i].iov_len;
            base_pointer += iov[i].iov_len;
        }
        *max_data -= pending_length;
        pConv->bConverted += (*max_data);
        return 0;

    complete_contiguous_data_unpack:
        iov[i].iov_len = pending_length;
        pConv->backend->memcpy_fct(base_pointer, iov[i].iov_base, iov[i].iov_len, pConv);
        pConv->bConverted = pConv->local_size;
        *out_size = i + 1;
        pConv->flags |= CONVERTOR_COMPLETED;
        return 1;
    }

    return pConv->fAdvance(pConv, iov, out_size, max_data);
}

static inline int opal_convertor_create_stack_with_pos_contig(opal_convertor_t *pConvertor,
                                                              size_t starting_point,
                                                              const size_t *sizes)
{
    dt_stack_t *pStack; /* pointer to the position on the stack */
    const opal_datatype_t *pData = pConvertor->pDesc;
    dt_elem_desc_t *pElems;
    size_t count;
    ptrdiff_t extent;

    pStack = pConvertor->pStack;
    /**
     * The prepare function already make the selection on which data representation
     * we have to use: normal one or the optimized version ?
     */
    pElems = pConvertor->use_desc->desc;

    count = starting_point / pData->size;
    extent = pData->ub - pData->lb;

    pStack[0].type = OPAL_DATATYPE_LOOP; /* the first one is always the loop */
    pStack[0].count = pConvertor->count - count;
    pStack[0].index = -1;
    pStack[0].disp = count * extent;

    /* now compute the number of pending bytes */
    count = starting_point % pData->size;
    /**
     * We save the current displacement starting from the beginning
     * of this data.
     */
    if (OPAL_LIKELY(0 == count)) {
        pStack[1].type = pElems->elem.common.type;
        pStack[1].count = pElems->elem.blocklen;
    } else {
        pStack[1].type = OPAL_DATATYPE_UINT1;
        pStack[1].count = pData->size - count;
    }
    pStack[1].disp = count;
    pStack[1].index = 0; /* useless */

    pConvertor->bConverted = starting_point;
    pConvertor->stack_pos = 1;
    assert(0 == pConvertor->partial_length);
    return OPAL_SUCCESS;
}

static inline int opal_convertor_create_stack_at_begining(opal_convertor_t *convertor,
                                                          const size_t *sizes)
{
    dt_stack_t *pStack = convertor->pStack;
    dt_elem_desc_t *pElems;

    /**
     * The prepare function already make the selection on which data representation
     * we have to use: normal one or the optimized version ?
     */
    pElems = convertor->use_desc->desc;

    convertor->stack_pos = 1;
    convertor->partial_length = 0;
    convertor->bConverted = 0;
    /**
     * Fill the first position on the stack. This one correspond to the
     * last fake OPAL_DATATYPE_END_LOOP that we add to the data representation and
     * allow us to move quickly inside the datatype when we have a count.
     */
    pStack[0].index = -1;
    pStack[0].count = convertor->count;
    pStack[0].disp = 0;
    pStack[0].type = OPAL_DATATYPE_LOOP;

    pStack[1].index = 0;
    pStack[1].disp = 0;
    if (pElems[0].elem.common.type == OPAL_DATATYPE_LOOP) {
        pStack[1].count = pElems[0].loop.loops;
        pStack[1].type = OPAL_DATATYPE_LOOP;
    } else {
        pStack[1].count = (size_t) pElems[0].elem.count * pElems[0].elem.blocklen;
        pStack[1].type = pElems[0].elem.common.type;
    }
    return OPAL_SUCCESS;
}

int32_t opal_convertor_position_contig(opal_convertor_t *convertor, size_t *position)
{
    int32_t rc;

    rc = opal_convertor_create_stack_with_pos_contig(convertor, (*position),
                                                     opal_datatype_local_sizes);
    *position = convertor->bConverted;
    return rc;
}

int32_t opal_convertor_position_generic(opal_convertor_t *convertor, size_t *position)
{
    int32_t rc;

    /**
     * The generic walk always sets the position relative to the current stack. If we
     * plan to roll the convertor back then first reset it at the beginning.
     *
     * Send convertors must not stop in the middle of a predefined datatype: they cannot
     * copy out leftovers. Snap to the previous predefined-type boundary. Contiguous
     * send convertors use position_contig instead and may land mid-element; a receiver
     * convertor will still accept that stream.
     */
    if ((0 == (*position)) || ((*position) < convertor->bConverted)) {
        rc = opal_convertor_create_stack_at_begining(convertor, opal_datatype_local_sizes);
        if (0 == (*position)) {
            return rc;
        }
    }
    rc = opal_convertor_generic_simple_position(convertor, position);
    if (CONVERTOR_SEND & convertor->flags) {
        convertor->bConverted -= convertor->partial_length;
        convertor->partial_length = 0;
    }
    *position = convertor->bConverted;
    return rc;
}

/**
 * Compute the remote size. If necessary remove the homogeneous flag
 * and redirect the convertor description toward the non-optimized
 * datatype representation.
 */
size_t opal_convertor_compute_remote_size(opal_convertor_t *pConvertor)
{
    opal_datatype_t *datatype = (opal_datatype_t *) pConvertor->pDesc;

    pConvertor->remote_size = pConvertor->local_size;
    if (OPAL_UNLIKELY(datatype->bdt_used & pConvertor->master->hetero_mask)) {
        pConvertor->flags &= (~CONVERTOR_HOMOGENEOUS);
        /*
         * If any predefined type in this datatype is size-changing on the wire, mark the convertor
         * "unsafe to split" so the packer only ever stops on whole predefined-element boundaries.
         * Same-size byte-swap conversions leave this clear and may still split freely.
         */
        if (datatype->bdt_used & pConvertor->master->size_mismatch_mask) {
            pConvertor->flags |= CONVERTOR_UNSAFE_SPLIT;
        }
        /*
         * Heterogeneous conversions may use the optimized description, but only when it is a
         * faithful, type-preserving rewrite of the datatype. The optimizer sets
         * OPAL_DATATYPE_OPTIMIZED_RESTRICTED whenever it changed a predefined element's type while
         * keeping its local byte layout (e.g. merging same-size types into one block): that rewrite
         * is correct locally but wrong on the wire, where the merged types can have different remote
         * sizes. So fall back to the unoptimized desc exactly when RESTRICTED is set; otherwise the
         * optimized desc is safe. The flag is a whole-datatype summary of the per-element
         * OPAL_DATATYPE_OPTIMIZED_TYPE_CHANGED markers and is kept in lockstep with them across every
         * optimizer pass, so "not RESTRICTED" reliably means "no element changed type".
         */
        if (datatype->flags & OPAL_DATATYPE_OPTIMIZED_RESTRICTED) {
            pConvertor->use_desc = &(datatype->desc);
        }
        if (0 == (pConvertor->flags & CONVERTOR_HAS_REMOTE_SIZE)) {
            /* This is for a single datatype, we must update it with the count */
            pConvertor->remote_size =
                opal_datatype_compute_remote_size(datatype,
                                                  pConvertor->master->remote_sizes);
            pConvertor->remote_size *= pConvertor->count;
        }
    }
    pConvertor->flags |= CONVERTOR_HAS_REMOTE_SIZE;
    return pConvertor->remote_size;
}

/**
 * This macro will initialize a convertor based on a previously created
 * convertor. The idea is the move outside these function the heavy
 * selection of architecture features for the convertors. I consider
 * here that the convertor is clean, either never initialized or already
 * cleaned.
 */
#define OPAL_CONVERTOR_PREPARE(convertor, datatype, count, pUserBuf)                            \
    {                                                                                           \
        convertor->local_size = count * datatype->size;                                         \
        convertor->pBaseBuf = (unsigned char *) pUserBuf;                                       \
        convertor->count = count;                                                               \
        convertor->pDesc = (opal_datatype_t *) datatype;                                        \
        convertor->bConverted = 0;                                                              \
        convertor->use_desc = &(datatype->opt_desc);                                            \
        convertor->fPosition = NULL;                                                            \
        /* If the data is empty we just mark the convertor as                                   \
         * completed. With this flag set the pack and unpack functions                          \
         * will not do anything.                                                                \
         */                                                                                     \
        if (OPAL_UNLIKELY((0 == count) || (0 == datatype->size))) {                             \
            convertor->flags |= (OPAL_DATATYPE_FLAG_NO_GAPS | CONVERTOR_COMPLETED               \
                                 | CONVERTOR_HAS_REMOTE_SIZE);                                  \
            convertor->local_size = convertor->remote_size = 0;                                 \
            return OPAL_SUCCESS;                                                                \
        }                                                                                       \
                                                                                                \
        /* Grab the datatype part of the flags */                                               \
        convertor->flags &= CONVERTOR_TYPE_MASK;                                                \
        convertor->flags |= (CONVERTOR_DATATYPE_MASK & datatype->flags);                        \
        convertor->flags |= (CONVERTOR_NO_OP | CONVERTOR_HOMOGENEOUS);                          \
                                                                                                \
        /* Select the packed-stream element sizes: the remote sizes whenever this convertor     \
         * touches the wire representation (a receive, or a send that converts), the local      \
         * sizes otherwise. Homogeneous masters hold a copy of the local sizes, so a homogeneous \
         * receive still lands on the correct values. */                                         \
        if (convertor->flags & (CONVERTOR_RECV | CONVERTOR_SEND_CONVERSION)) {                   \
            convertor->sizes = convertor->master->remote_sizes;                                 \
        } else {                                                                                \
            convertor->sizes = opal_datatype_local_sizes;                                       \
        }                                                                                       \
                                                                                                \
        convertor->remote_size = convertor->local_size;                                         \
        if (OPAL_LIKELY(convertor->remoteArch == opal_local_arch)) {                            \
            if ((convertor->flags & OPAL_DATATYPE_FLAG_NO_GAPS)                                \
                || ((convertor->flags & OPAL_DATATYPE_FLAG_CONTIGUOUS) && (1 == count))) {      \
                return OPAL_SUCCESS;                                                            \
            }                                                                                   \
        }                                                                                       \
                                                                                                \
        assert((convertor)->pDesc == (datatype));                                               \
        opal_convertor_compute_remote_size(convertor);                                          \
        assert(NULL != convertor->use_desc->desc);                                              \
        /* For predefined datatypes (contiguous) do nothing more */                             \
        if ((convertor->flags & OPAL_DATATYPE_FLAG_NO_GAPS)                                     \
            && ((convertor->flags & (CONVERTOR_SEND | CONVERTOR_HOMOGENEOUS))                   \
                == (CONVERTOR_SEND | CONVERTOR_HOMOGENEOUS))) {                                 \
            return OPAL_SUCCESS;                                                                \
        }                                                                                       \
        convertor->flags &= ~CONVERTOR_NO_OP;                                                   \
        {                                                                                       \
            /* Slot 0 = count, slot 1 = current; nested LOOPs PUSH. */                           \
            uint32_t required_stack_length = datatype->stack_depth + 2;                         \
                                                                                                \
            if (required_stack_length > convertor->stack_size) {                                \
                assert(convertor->pStack == convertor->static_stack);                           \
                convertor->stack_size = required_stack_length;                                  \
                convertor->pStack = (dt_stack_t *) malloc(sizeof(dt_stack_t)                    \
                                                          * convertor->stack_size);             \
            }                                                                                   \
        }                                                                                       \
        opal_convertor_create_stack_at_begining(convertor, opal_datatype_local_sizes);          \
    }

static void opal_convertor_accelerator_init(opal_convertor_t *convertor, const void *addr)
{
    uint64_t flags = 0;
    int dev_id = MCA_ACCELERATOR_NO_DEVICE_ID;

    if (opal_accelerator.check_addr(addr, &dev_id, &flags) > 0) {
        convertor->flags |= CONVERTOR_ACCELERATOR;
        /* The default backend is the CPU one; a device buffer needs (at least) the synchronous
         * accelerator one. The accelerator movers may upgrade it, see
         * opal_convertor_accelerator_use_async_backend(). */
        convertor->backend = &opal_convertor_backend_accelerator_sync;
        /* Remember where the user buffer lives instead of letting every copy rediscover it. */
        if (convertor->flags & CONVERTOR_SEND) {
            convertor->accelerator_src_dev_id = dev_id;
        } else {
            convertor->accelerator_dest_dev_id = dev_id;
        }
    }
    if (flags & MCA_ACCELERATOR_FLAGS_UNIFIED_MEMORY) {
        convertor->flags |= CONVERTOR_ACCELERATOR_UNIFIED;
    }
    return;
}

#define OPAL_CONVERTOR_SET_DISPATCH(CONV, ADVANCE, POSITION) \
    do {                                                     \
        (CONV)->fAdvance = (ADVANCE);                        \
        (CONV)->fPosition = (POSITION);                      \
    } while (0)

int32_t opal_convertor_prepare_for_recv(opal_convertor_t *convertor,
                                        const struct opal_datatype_t *datatype, size_t count,
                                        const void *pUserBuf)
{
    /* Here I should check that the data is not overlapping */

    convertor->flags |= CONVERTOR_RECV;
    if (!(convertor->flags & CONVERTOR_SKIP_ACCELERATOR_INIT)) {
        opal_convertor_accelerator_init(convertor, pUserBuf);
    }

    assert(!(convertor->flags & CONVERTOR_SEND));
    OPAL_CONVERTOR_PREPARE(convertor, datatype, count, pUserBuf);

    if (OPAL_UNLIKELY(!(convertor->flags & CONVERTOR_HOMOGENEOUS))) {
        OPAL_CONVERTOR_SET_DISPATCH(convertor, opal_unpack_general,
                                    opal_convertor_position_generic);
    } else if (convertor->flags & CONVERTOR_ACCELERATOR) {
        OPAL_CONVERTOR_SET_DISPATCH(convertor, opal_unpack_accelerator_simple,
                                    opal_convertor_position_generic);
        opal_convertor_accelerator_use_async_backend(convertor);
    } else {
        if (convertor->pDesc->flags & OPAL_DATATYPE_FLAG_CONTIGUOUS) {
            OPAL_CONVERTOR_SET_DISPATCH(convertor, opal_unpack_homogeneous_contig,
                                        opal_convertor_position_contig);
        } else {
            OPAL_CONVERTOR_SET_DISPATCH(convertor, opal_generic_inlined_unpack,
                                        opal_convertor_position_generic);
        }
    }
    return OPAL_SUCCESS;
}

int32_t opal_convertor_prepare_for_send(opal_convertor_t *convertor,
                                        const struct opal_datatype_t *datatype, size_t count,
                                        const void *pUserBuf)
{
    convertor->flags |= CONVERTOR_SEND;
    if (!(convertor->flags & CONVERTOR_SKIP_ACCELERATOR_INIT)) {
        opal_convertor_accelerator_init(convertor, pUserBuf);
    }

    OPAL_CONVERTOR_PREPARE(convertor, datatype, count, pUserBuf);

    /* CONVERTOR_SEND_CONVERSION is set only in "sender makes right" mode; without
     * it the sender packs its native representation and the receiver converts.
     * A non-homogeneous convertor without CONVERTOR_SEND_CONVERSION therefore
     * still takes the raw-copy paths below -- that is correct for same-size
     * conversions (byte-swap). Size-changing conversions (CONVERTOR_UNSAFE_SPLIT)
     * must not use the byte-granular contig copiers: those can stop mid predefined
     * element, and the receiver cannot reassemble a split element whose local and
     * remote widths differ (see opal_unpack_partial_predefined). pack_general
     * would convert to the remote representation, which is wrong for
     * receiver-converts, so those convertors use the inlined packer (native
     * bytes, whole predefined elements). */
    if (CONVERTOR_SEND_CONVERSION
        == (convertor->flags & (CONVERTOR_SEND_CONVERSION | CONVERTOR_HOMOGENEOUS))) {
        OPAL_CONVERTOR_SET_DISPATCH(convertor, opal_pack_general,
                                    opal_convertor_position_generic);
    } else if (convertor->flags & CONVERTOR_UNSAFE_SPLIT) {
        OPAL_CONVERTOR_SET_DISPATCH(convertor, opal_generic_inlined_pack,
                                    opal_convertor_position_generic);
    } else if (convertor->flags & CONVERTOR_ACCELERATOR) {
        OPAL_CONVERTOR_SET_DISPATCH(convertor, opal_pack_accelerator_simple,
                                    opal_convertor_position_generic);
        opal_convertor_accelerator_use_async_backend(convertor);
    } else {
        if (datatype->flags & OPAL_DATATYPE_FLAG_CONTIGUOUS) {
            if (((datatype->ub - datatype->lb) == (ptrdiff_t) datatype->size)
                || (1 >= convertor->count)) {
                OPAL_CONVERTOR_SET_DISPATCH(convertor, opal_pack_homogeneous_contig,
                                            opal_convertor_position_contig);
            } else {
                OPAL_CONVERTOR_SET_DISPATCH(convertor, opal_pack_homogeneous_contig_with_gaps,
                                            opal_convertor_position_contig);
            }
        } else {
            OPAL_CONVERTOR_SET_DISPATCH(convertor, opal_generic_inlined_pack,
                                        opal_convertor_position_generic);
        }
    }
    return OPAL_SUCCESS;
}

/*
 * These functions can be used in order to create an IDENTICAL copy of one convertor. In this
 * context IDENTICAL means that the datatype and count and all other properties of the basic
 * convertor get replicated on this new convertor. However, the references to the datatype
 * are not increased. This function take special care about the stack. If all the cases the
 * stack is created with the correct number of entries but if the copy_stack is true (!= 0)
 * then the content of the old stack is copied on the new one. The result will be a convertor
 * ready to use starting from the old position. If copy_stack is false then the convertor
 * is created with a empty stack (you have to use opal_convertor_set_position before using it).
 */
int opal_convertor_clone(const opal_convertor_t *source, opal_convertor_t *destination,
                         int32_t copy_stack)
{
    destination->remoteArch = source->remoteArch;
    destination->flags = source->flags;
    destination->pDesc = source->pDesc;
    destination->use_desc = source->use_desc;
    destination->count = source->count;
    destination->pBaseBuf = source->pBaseBuf;
    destination->fAdvance = source->fAdvance;
    destination->fPosition = source->fPosition;
    destination->master = source->master;
    destination->sizes = source->sizes;
    destination->local_size = source->local_size;
    destination->remote_size = source->remote_size;
    /* create the stack */
    if (OPAL_UNLIKELY(source->stack_size > DT_STATIC_STACK_SIZE)) {
        destination->pStack = (dt_stack_t *) malloc(sizeof(dt_stack_t) * source->stack_size);
    } else {
        destination->pStack = destination->static_stack;
    }
    destination->stack_size = source->stack_size;

    /* initialize the stack */
    if (OPAL_LIKELY(0 == copy_stack)) {
        destination->bConverted = -1;
        destination->stack_pos = -1;
    } else {
        memcpy(destination->pStack, source->pStack, sizeof(dt_stack_t) * (source->stack_pos + 1));
        destination->bConverted = source->bConverted;
        destination->stack_pos = source->stack_pos;
        /*
         * We copy the progress stack but not partial_length, so the clone would silently
         * restart any partially-consumed predefined element at offset 0. That is only safe
         * because every caller that copies the stack either repositions afterwards (see
         * opal_convertor_clone_with_position, which re-runs set_position) or clones a send
         * convertor -- and a send convertor never carries a nonzero partial_length (the pack
         * movers never set it, and send-side set_position zeroes it). A receive convertor
         * paused mid-element (partial_length != 0) resumed from this clone without an
         * intervening set_position would consume the wrong bytes; nothing does that today,
         * so assert the invariant rather than teaching clone to reassemble a split element.
         */
        assert(0 == source->partial_length || (source->flags & CONVERTOR_SEND));
    }

    destination->backend = source->backend;
    destination->accelerator_dest_dev_id = source->accelerator_dest_dev_id;
    destination->accelerator_src_dev_id = source->accelerator_src_dev_id;

    return OPAL_SUCCESS;
}

void opal_convertor_dump(opal_convertor_t *convertor)
{
    opal_output(0,
                "Convertor %p count %" PRIsize_t " stack position %u bConverted %" PRIsize_t "\n"
                "\tlocal_size %" PRIsize_t " remote_size %" PRIsize_t
                " flags %X stack_size %u pending_length %" PRIsize_t "\n"
                "\tremote_arch %u local_arch %u\n",
                (void *) convertor, convertor->count, convertor->stack_pos, convertor->bConverted,
                convertor->local_size, convertor->remote_size, convertor->flags,
                convertor->stack_size, convertor->partial_length, convertor->remoteArch,
                opal_local_arch);
    if (convertor->flags & CONVERTOR_RECV) {
        opal_output(0, "unpack ");
    }
    if (convertor->flags & CONVERTOR_SEND) {
        opal_output(0, "pack ");
    }
    if (convertor->flags & CONVERTOR_SEND_CONVERSION) {
        opal_output(0, "conversion ");
    }
    if (convertor->flags & CONVERTOR_HOMOGENEOUS) {
        opal_output(0, "homogeneous ");
    } else {
        opal_output(0, "heterogeneous ");
    }
    if (convertor->flags & CONVERTOR_NO_OP) {
        opal_output(0, "no_op ");
    }
    if (convertor->flags & CONVERTOR_ACCELERATOR) {
        opal_output(0, "ACCELERATOR ");
    }
    if (convertor->flags & CONVERTOR_ACCELERATOR_ASYNC) {
        opal_output(0, "ACCELERATOR Async ");
    }
    if (convertor->flags & CONVERTOR_COMPLETED) {
        opal_output(0, "COMPLETED ");
    }

    opal_datatype_dump(convertor->pDesc);
    if (!((0 == convertor->stack_pos)
          && ((size_t) convertor->pStack[convertor->stack_pos].index
              > convertor->pDesc->desc.length))) {
        /* only if the convertor is completely initialized */
        opal_output(0, "Actual stack representation\n");
        opal_datatype_dump_stack(convertor->pStack, convertor->stack_pos,
                                 convertor->pDesc->desc.desc, convertor->pDesc->name);
    }
}

void opal_datatype_dump_stack(const dt_stack_t *pStack, int stack_pos,
                              const union dt_elem_desc *pDesc, const char *name)
{
    opal_output(0, "\nStack %p stack_pos %d name %s\n", (void *) pStack, stack_pos, name);
    for (; stack_pos >= 0; stack_pos--) {
        opal_output(0, "%d: pos %d count %" PRIsize_t " disp %ld ", stack_pos,
                    pStack[stack_pos].index, pStack[stack_pos].count, pStack[stack_pos].disp);
        if (pStack->index != -1) {
            opal_output(0, "\t[desc count %lu disp %ld extent %ld]\n",
                        (unsigned long) pDesc[pStack[stack_pos].index].elem.count,
                        (long) pDesc[pStack[stack_pos].index].elem.disp,
                        (long) pDesc[pStack[stack_pos].index].elem.extent);
        } else {
            opal_output(0, "\n");
        }
    }
    opal_output(0, "\n");
}
