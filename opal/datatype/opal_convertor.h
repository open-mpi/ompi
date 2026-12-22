/* -*- Mode: C; c-basic-offset:4 ; indent-tabs-mode:nil -*- */
/*
 * Copyright (c) 2004-2006 The Trustees of Indiana University and Indiana
 *                         University Research and Technology
 *                         Corporation.  All rights reserved.
 * Copyright (c) 2004-2017 The University of Tennessee and The University
 *                         of Tennessee Research Foundation.  All rights
 *                         reserved.
 * Copyright (c) 2004-2006 High Performance Computing Center Stuttgart,
 *                         University of Stuttgart.  All rights reserved.
 * Copyright (c) 2004-2006 The Regents of the University of California.
 *                         All rights reserved.
 * Copyright (c) 2009      Oak Ridge National Labs.  All rights reserved.
 * Copyright (c) 2014-2026 NVIDIA Corporation.  All rights reserved.
 * Copyright (c) 2017-2018 Research Organization for Information Science
 *                         and Technology (RIST).  All rights reserved.
 * Copyright (c) 2017      Intel, Inc. All rights reserved
 * Copyright (c) 2022      Advanced Micro Devices, Inc. All rights reserved.
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 * SPDX-License-Identifier: BSD-3-Clause-Open-MPI
 */

#ifndef OPAL_CONVERTOR_H_HAS_BEEN_INCLUDED
#define OPAL_CONVERTOR_H_HAS_BEEN_INCLUDED

#include "opal_config.h"

#ifdef HAVE_SYS_UIO_H
#    include <sys/uio.h>
#endif

#include "opal/constants.h"
#include "opal/datatype/opal_datatype.h"
#include "opal/prefetch.h"
#include "opal/mca/accelerator/accelerator.h"

BEGIN_C_DECLS
/*
 * CONVERTOR SECTION
 */
/*
 * The low 16 bits are reserved for the datatype "data" flags: OPAL_CONVERTOR_PREPARE copies
 * datatype->flags & CONVERTOR_DATATYPE_MASK into the convertor. The convertor's own control flags
 * are packed at the top of the word, downward from bit 31. The two lowest control bits (0x00010000
 * and 0x00020000) are intentionally left to the datatype-only shape hints in opal_datatype.h; the
 * _Static_assert below keeps the two sets disjoint so a mistaken cross-field test cannot misfire.
 * By convention any layer above OPAL places its own datatype flags in the top 16 bits of the flags
 * word, so they too sit above this mask and are never copied into a convertor; such flags may share
 * bit values with the control flags here, but they live in opal_datatype_t::flags rather than a
 * convertor, so no convertor word ever carries an upper-layer meaning.
 */
#define CONVERTOR_DATATYPE_MASK          0x0000FFFF
/*
 * Set when the packed (remote) representation of at least one predefined type in this convertor's
 * datatype has a different size than the local one (e.g. a 4- vs 8-byte long, or a 1/2/4-byte bool
 * across mismatched architectures). Such a conversion is not a byte permutation, so a predefined
 * element cannot be split across a fragment boundary and later reassembled: the pack side must stop
 * only on whole predefined-element boundaries ("unsafe to split"). Homogeneous and same-size
 * byte-swap conversions do not set this flag and remain free to split anywhere.
 */
#define CONVERTOR_UNSAFE_SPLIT           0x00100000
#define CONVERTOR_SEND_CONVERSION        0x00200000
#define CONVERTOR_RECV                   0x00400000
#define CONVERTOR_SEND                   0x00800000
#define CONVERTOR_HOMOGENEOUS            0x01000000
#define CONVERTOR_NO_OP                  0x02000000
#define CONVERTOR_COMPLETED              0x04000000
#define CONVERTOR_HAS_REMOTE_SIZE        0x08000000
/* Accelerator-related flags, kept adjacent. */
#define CONVERTOR_ACCELERATOR            0x10000000
#define CONVERTOR_ACCELERATOR_ASYNC      0x20000000
#define CONVERTOR_ACCELERATOR_UNIFIED    0x40000000
#define CONVERTOR_SKIP_ACCELERATOR_INIT  0x80000000
/* The type-defining flags preserved across a re-prepare; everything else is reset. */
#define CONVERTOR_TYPE_MASK                                                                     \
    (CONVERTOR_SEND_CONVERSION | CONVERTOR_RECV | CONVERTOR_SEND | CONVERTOR_HOMOGENEOUS         \
     | CONVERTOR_NO_OP | CONVERTOR_ACCELERATOR | CONVERTOR_ACCELERATOR_ASYNC                     \
     | CONVERTOR_ACCELERATOR_UNIFIED)

/*
 * The datatype-only shape-hint flags (opal_datatype.h) share this 32-bit width but live in a
 * different field (opal_datatype_t::flags), are kept outside CONVERTOR_DATATYPE_MASK so they are
 * never copied into a convertor, and are read only from the datatype. Guarantee their bit values do
 * not coincide with any convertor control flag, so a mistaken test of the wrong field cannot read as
 * an active convertor bit.
 */
_Static_assert(0
                   == ((CONVERTOR_SEND_CONVERSION | CONVERTOR_RECV | CONVERTOR_SEND
                        | CONVERTOR_HOMOGENEOUS | CONVERTOR_NO_OP | CONVERTOR_COMPLETED
                        | CONVERTOR_HAS_REMOTE_SIZE | CONVERTOR_UNSAFE_SPLIT
                        | CONVERTOR_ACCELERATOR | CONVERTOR_ACCELERATOR_ASYNC
                        | CONVERTOR_ACCELERATOR_UNIFIED | CONVERTOR_SKIP_ACCELERATOR_INIT)
                       & (OPAL_DATATYPE_OPTIMIZED_RESTRICTED | OPAL_DATATYPE_FLAG_COUNT_OPTIMIZABLE)),
               "datatype shape-hint flags must not alias a convertor control flag");

union dt_elem_desc;
typedef struct opal_convertor_t opal_convertor_t;

typedef int32_t (*convertor_advance_fct_t)(opal_convertor_t *pConvertor, struct iovec *iov,
                                           uint32_t *out_size, size_t *max_data);
typedef int32_t (*convertor_position_fct_t)(opal_convertor_t *pConvertor, size_t *position);
typedef void *(*memalloc_fct_t)(size_t *pLength, void *userdata);
typedef void *(*memcpy_fct_t)(void *dest, const void *src, size_t n, opal_convertor_t *pConvertor);
typedef void (*memcpy_2d_fct_t)(void *dest, ptrdiff_t dpitch, const void *src, ptrdiff_t spitch,
                                size_t width, size_t height, opal_convertor_t *pConvertor);
typedef void (*convertor_backend_begin_fct_t)(opal_convertor_t *pConvertor);
typedef void (*convertor_backend_end_fct_t)(opal_convertor_t *pConvertor);

/**
 * How a convertor moves bytes between the user buffer and the packed stream. Selected when the
 * convertor is prepared (see opal_convertor_prepare_for_send/recv), from where the user buffer
 * lives and on how the movers bracket their work:
 *
 *  - memcpy_fct (mandatory) copy @n bytes. Either completes the copy before returning (host or
 *              synchronous accelerator backends) or only enqueues it (asynchronous backends).
 *  - memcpy2d_fct (optional) copy @height rows of @width bytes, rows @dpitch / @spitch bytes apart.
 *              When NULL, callers issue one memcpy_fct per row.
 *  - begin     (optional)  called by a mover before its first copy of one pack/unpack call.
 *  - end       (optional)  called by a mover after its last copy; an asynchronous backend
 *              guarantees here that every copy it enqueued has completed.
 *
 * The movers that call begin/end are the only ones allowed to run with a backend whose memcpy_fct is
 * asynchronous; every other path sees a backend that completes each copy before returning.
 */
typedef struct opal_convertor_backend_t {
    convertor_backend_begin_fct_t begin;
    convertor_backend_end_fct_t end;
    memcpy_fct_t memcpy_fct;
    memcpy_2d_fct_t memcpy2d_fct;
} opal_convertor_backend_t;

/** The backend of a convertor whose user buffer is in host memory (the default). */
OPAL_DECLSPEC extern const opal_convertor_backend_t opal_convertor_backend_cpu;

/* The master convertor struct (defined in convertor_internal.h) */
struct opal_convertor_master_t;

struct dt_stack_t {
    int32_t index; /**< index in the element description */
    int16_t type;  /**< the type used for the last pack/unpack (original or OPAL_DATATYPE_UINT1) */
    int16_t padding;
    size_t count;   /**< number of times we still have to do it */
    ptrdiff_t disp; /**< actual displacement depending on the count field */
};
typedef struct dt_stack_t dt_stack_t;

/**
 *
 */
#define DT_STATIC_STACK_SIZE 5 /**< This should be sufficient for most applications */

struct opal_convertor_t {
    opal_object_t super; /**< basic superclass */

    /* Descriptor and dispatch state is fixed after convertor preparation. */
    const opal_datatype_t *pDesc;   /**< the datatype description associated with the convertor */
    const dt_type_desc_t *use_desc; /**< the version used by the convertor (normal or optimized) */
    opal_datatype_count_t count;    /**< the total number of full datatype elements */
    size_t remote_size;             /**< overall length data on the remote machine */
    struct opal_convertor_master_t *master; /**< the master convertor */
    convertor_advance_fct_t fAdvance;       /**< pack/unpack; paired with fPosition at prepare */

    /* --- cacheline boundary (64 bytes - if 64bits arch and !OPAL_ENABLE_DEBUG) --- */
    /* Keep mutable runtime state together on the cache line used by pack and unpack. */
    size_t bConverted;           /**< # of bytes already converted */
    size_t partial_length;       /**< amount of data left over from the last unpack */
    size_t local_size;           /**< overall length data on the local machine */
    unsigned char *pBaseBuf;     /**< initial buffer as supplied by the user */
    dt_stack_t *pStack;          /**< the local stack for the actual conversion */
    const opal_convertor_backend_t *backend; /**< how bytes are moved (host or accelerator) */
    uint32_t flags;              /**< the properties of this convertor */
    uint32_t stack_pos;          /**< the actual position on the stack */
    uint32_t stack_size;         /**< size of the allocated stack */
    uint32_t remoteArch;         /**< the remote architecture */

    /* --- cacheline boundary (128 bytes - if 64bits arch and !OPAL_ENABLE_DEBUG) --- */
    /**
     * Per predefined type, the size of one element in the packed stream this convertor reads from
     * or writes to: the master's remote_sizes for a receive convertor (or a send convertor doing
     * the conversion, CONVERTOR_SEND_CONVERSION), the local sizes otherwise. Conversion and
     * positioning code denominates its packed-stream byte accounting in these sizes; the in-memory
     * layout still uses the local basic-type sizes and the datatype extent. Only read on the
     * heterogeneous and repositioning paths, so it is kept off the two hot pack/unpack cachelines
     * above.
     */
    const size_t *sizes;
    /**
     * set_position helper paired with fAdvance at prepare time. NULL means CONVERTOR_NO_OP:
     * set_position updates bConverted only, with no call. Kept off the pack/unpack cachelines:
     * repositioning is a rendezvous/retransmit path. Wrappers that replace fAdvance (e.g.
     * vprotocol) must leave this pointing at the original mover's positioner.
     */
    convertor_position_fct_t fPosition;
    dt_stack_t static_stack[DT_STATIC_STACK_SIZE]; /**< local stack for small datatypes */

    opal_accelerator_stream_t *stream; /**< accelerator stream for async copy */
    /**
     * Devices handed to the accelerator copy routines, from the point of view of the copy: the
     * side holding the user buffer carries the device id found by check_addr when the convertor
     * was prepared; the other side (the packed stream, whose location is not known) and every
     * non-accelerator convertor carry MCA_ACCELERATOR_NO_DEVICE_ID.
     */
    int accelerator_dest_dev_id;
    int accelerator_src_dev_id;
};
OPAL_DECLSPEC OBJ_CLASS_DECLARATION(opal_convertor_t);

/**
 * Positioners selected at prepare time and stored in convertor->fPosition. NULL means
 * CONVERTOR_NO_OP: set_position writes bConverted directly. Tests that override fAdvance
 * (for example to force the general interpreter) must assign the matching positioner as
 * well. Wrappers that only interpose on pack/unpack must not.
 */
OPAL_DECLSPEC int32_t opal_convertor_position_contig(opal_convertor_t *convertor,
                                                     size_t *position);
OPAL_DECLSPEC int32_t opal_convertor_position_generic(opal_convertor_t *convertor,
                                                      size_t *position);

/*
 *
 */
OPAL_DECLSPEC int32_t opal_convertor_pack(opal_convertor_t *pConv, struct iovec *iov,
                                          uint32_t *out_size, size_t *max_data);

/*
 *
 */
OPAL_DECLSPEC int32_t opal_convertor_unpack(opal_convertor_t *pConv, struct iovec *iov,
                                            uint32_t *out_size, size_t *max_data);

/*
 *
 */
OPAL_DECLSPEC opal_convertor_t *opal_convertor_create(int32_t remote_arch, int32_t mode);

/**
 * The cleanup function will put the convertor in exactly the same state as after a call
 * to opal_convertor_construct. Therefore, all PML can call OBJ_DESTRUCT on the request's
 * convertors without having to call OBJ_CONSTRUCT everytime they grab a new one from the
 * cache. The OBJ_CONSTRUCT on the convertor should be called only on the first creation
 * of a request (not when extracted from the cache).
 */
static inline int opal_convertor_cleanup(opal_convertor_t *convertor)
{
    if (OPAL_UNLIKELY(convertor->stack_size > DT_STATIC_STACK_SIZE)) {
        free(convertor->pStack);
        convertor->pStack = convertor->static_stack;
        convertor->stack_size = DT_STATIC_STACK_SIZE;
    }
    convertor->pDesc = NULL;
    convertor->stack_pos = 0;
    convertor->flags = OPAL_DATATYPE_FLAG_NO_GAPS | CONVERTOR_COMPLETED;
    convertor->fPosition = NULL;
    convertor->backend = &opal_convertor_backend_cpu;
    convertor->accelerator_dest_dev_id = MCA_ACCELERATOR_NO_DEVICE_ID;
    convertor->accelerator_src_dev_id = MCA_ACCELERATOR_NO_DEVICE_ID;

    return OPAL_SUCCESS;
}

/**
 * Return:   0 if no packing is required for sending (the upper layer
 *             can use directly the pointer to the contiguous user
 *             buffer).
 *           1 if data does need to be packed, i.e. heterogeneous peers
 *             (source arch != dest arch) or non contiguous memory
 *             layout.
 */
static inline int32_t opal_convertor_need_buffers(const opal_convertor_t *pConvertor)
{
    if (OPAL_UNLIKELY(0 == (pConvertor->flags & CONVERTOR_HOMOGENEOUS)))
        return 1;
    if (pConvertor->flags & OPAL_DATATYPE_FLAG_NO_GAPS)
        return 0;
    if ((pConvertor->count == 1) && (pConvertor->flags & OPAL_DATATYPE_FLAG_CONTIGUOUS))
        return 0;
    return 1;
}

static inline int32_t opal_convertor_on_device(const opal_convertor_t *pConvertor)
{
    return !!(pConvertor->flags & CONVERTOR_ACCELERATOR);
}

static inline int32_t opal_convertor_on_discrete_device(const opal_convertor_t *pConvertor)
{
    return (CONVERTOR_ACCELERATOR == ((pConvertor->flags & CONVERTOR_ACCELERATOR) |
                                      (pConvertor->flags & CONVERTOR_ACCELERATOR_UNIFIED)));
}

static inline int32_t opal_convertor_on_unified_device(const opal_convertor_t *pConvertor)
{
    return (!!(pConvertor->flags & CONVERTOR_ACCELERATOR) &&
            !!(pConvertor->flags & CONVERTOR_ACCELERATOR_UNIFIED));
}

/**
 * Update the size of the remote datatype representation. The size will
 * depend on the configuration of the master convertor. In homogeneous
 * environments, the local and remote sizes are identical.
 */
size_t opal_convertor_compute_remote_size(opal_convertor_t *pConv);

/**
 * Return the packed size of the memory layout represented by this
 * convertor. This is the size of the buffer that would be needed
 * for the conversion (takes in account the type of the operation,
 * aka pack or unpack, as well as which side is supposed to do the
 * type conversion).
 */
static inline void
opal_convertor_get_packed_size(const opal_convertor_t *pConv, size_t *pSize)
{
    /* Same rule as OPAL_CONVERTOR_PREPARE's convertor->sizes selection: the
     * packed stream is in remote units when this convertor touches the wire
     * representation (RECV, or SEND_CONVERSION), and in local units otherwise
     * (a send that leaves conversion to the receiver). Homogeneous convertors
     * have local_size == remote_size. A RECV convertor that also carries
     * SEND_CONVERSION (external32 pack-size, some hetero tests) is still a
     * receive of the wire representation, so it uses remote units. */
    if ((pConv->flags & CONVERTOR_HOMOGENEOUS)
        || (0 == (pConv->flags & (CONVERTOR_RECV | CONVERTOR_SEND_CONVERSION)))) {
        *pSize = pConv->local_size;
        return;
    }
    if (0 == (CONVERTOR_HAS_REMOTE_SIZE & pConv->flags)) {
        assert(!(pConv->flags & CONVERTOR_SEND));
        opal_convertor_compute_remote_size((opal_convertor_t *) pConv);
    }
    *pSize = pConv->remote_size;
}

/**
 * Return the current absolute position of the next pack/unpack. This function is
 * mostly useful for contiguous datatypes, when we need to get the pointer to the
 * contiguous piece of memory.
 */
static inline void opal_convertor_get_current_pointer(const opal_convertor_t *pConv,
                                                      void **position)
{
    unsigned char *base = pConv->pBaseBuf + pConv->bConverted + pConv->pDesc->true_lb;
    *position = (void *) base;
}

static inline void opal_convertor_get_offset_pointer(const opal_convertor_t *pConv, size_t offset,
                                                     void **position)
{
    unsigned char *base = pConv->pBaseBuf + offset + pConv->pDesc->true_lb;
    *position = (void *) base;
}

/*
 *
 */
OPAL_DECLSPEC int32_t opal_convertor_prepare_for_send(opal_convertor_t *convertor,
                                                      const struct opal_datatype_t *datatype,
                                                      size_t count, const void *pUserBuf);

static inline int32_t opal_convertor_copy_and_prepare_for_send(
    const opal_convertor_t *pSrcConv, const struct opal_datatype_t *datatype, size_t count,
    const void *pUserBuf, int32_t flags, opal_convertor_t *convertor)
{
    convertor->remoteArch = pSrcConv->remoteArch;
    convertor->flags = pSrcConv->flags | flags;
    convertor->master = pSrcConv->master;

    return opal_convertor_prepare_for_send(convertor, datatype, count, pUserBuf);
}

/*
 *
 */
OPAL_DECLSPEC int32_t opal_convertor_prepare_for_recv(opal_convertor_t *convertor,
                                                      const struct opal_datatype_t *datatype,
                                                      size_t count, const void *pUserBuf);
static inline int32_t opal_convertor_copy_and_prepare_for_recv(
    const opal_convertor_t *pSrcConv, const struct opal_datatype_t *datatype, size_t count,
    const void *pUserBuf, int32_t flags, opal_convertor_t *convertor)
{
    convertor->remoteArch = pSrcConv->remoteArch;
    convertor->flags = (pSrcConv->flags | flags);
    convertor->master = pSrcConv->master;

    return opal_convertor_prepare_for_recv(convertor, datatype, count, pUserBuf);
}

/*
 * Give access to the raw memory layout based on the datatype.
 */
OPAL_DECLSPEC int32_t opal_convertor_raw(opal_convertor_t *convertor, /* [IN/OUT] */
                                         struct iovec *iov,           /* [IN/OUT] */
                                         uint32_t *iov_count,         /* [IN/OUT] */
                                         size_t *length);             /* [OUT]    */

static inline int32_t opal_convertor_set_position(opal_convertor_t *convertor, size_t *position)
{
    size_t packed_size;

    /*
     * Do not allow the convertor to go outside the packed-stream boundaries. This
     * test includes datatypes with size zero as well as convertors with a count of
     * zero. *position and bConverted are packed-stream byte offsets, so the limit
     * is the size opal_convertor_get_packed_size() reports: remote_size for a
     * receive or a converting send, local_size otherwise (including a
     * heterogeneous plain send, where the sender packs its native representation).
     * Using remote_size unconditionally would truncate that send when remote_size
     * < local_size, and would miss end-of-stream when remote_size > local_size.
     */
    opal_convertor_get_packed_size(convertor, &packed_size);
    if (OPAL_UNLIKELY(packed_size <= *position)) {
        convertor->flags |= CONVERTOR_COMPLETED;
        convertor->bConverted = packed_size;
        *position = convertor->bConverted;
        return OPAL_SUCCESS;
    }

    /*
     * If the convertor is already at the correct position we are happy.
     */
    if (OPAL_LIKELY((*position) == convertor->bConverted)) {
        return OPAL_SUCCESS;
    }

    /* Remove the completed flag if it's already set */
    convertor->flags &= ~CONVERTOR_COMPLETED;

    if (OPAL_LIKELY(NULL == convertor->fPosition)) {
        convertor->bConverted = *position;
        return OPAL_SUCCESS;
    }
    return convertor->fPosition(convertor, position);
}

OPAL_DECLSPEC int opal_convertor_clone(const opal_convertor_t *source,
                                       opal_convertor_t *destination, int32_t copy_stack);

static inline int opal_convertor_clone_with_position(const opal_convertor_t *source,
                                                     opal_convertor_t *destination,
                                                     int32_t copy_stack, size_t *position)
{
    (void) opal_convertor_clone(source, destination, copy_stack);
    return opal_convertor_set_position(destination, position);
}

/*
 *
 */
OPAL_DECLSPEC void opal_convertor_dump(opal_convertor_t *convertor);

OPAL_DECLSPEC void opal_datatype_dump_stack(const dt_stack_t *pStack, int stack_pos,
                                            const union dt_elem_desc *pDesc, const char *name);

/*
 *
 */
OPAL_DECLSPEC int opal_convertor_generic_simple_position(opal_convertor_t *pConvertor,
                                                         size_t *position);

END_C_DECLS

#endif /* OPAL_CONVERTOR_H_HAS_BEEN_INCLUDED */
