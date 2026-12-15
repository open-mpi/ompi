/*
 * Copyright (c) 2004-2005 The Trustees of Indiana University and Indiana
 *                         University Research and Technology
 *                         Corporation.  All rights reserved.
 * Copyright (c) 2004-2022 The University of Tennessee and The University
 *                         of Tennessee Research Foundation.  All rights
 *                         reserved.
 * Copyright (c) 2004-2007 High Performance Computing Center Stuttgart,
 *                         University of Stuttgart.  All rights reserved.
 * Copyright (c) 2004-2005 The Regents of the University of California.
 *                         All rights reserved.
 * Copyright (c) 2014-2020 Research Organization for Information Science
 *                         and Technology (RIST).  All rights reserved.
 * Copyright (c) 2024      NVIDIA CORPORATION. All rights reserved.
 * Copyright (c) 2025-2026 Triad National Security, LLC. All rights
 *                         reserved.
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 * SPDX-License-Identifier: BSD-3-Clause-Open-MPI
 */

#ifndef MCA_COLL_BASE_UTIL_EXPORT_H
#define MCA_COLL_BASE_UTIL_EXPORT_H

#include "ompi_config.h"

#include "opal/sys/atomic.h"

#include "mpi.h"
#include "ompi/mca/mca.h"
#include "ompi/datatype/ompi_datatype.h"
#include "ompi/request/request.h"
#include "ompi/communicator/communicator.h"
#include "ompi/mca/coll/base/coll_tags.h"
#include "ompi/op/op.h"
#include "ompi/mca/pml/pml.h"

BEGIN_C_DECLS

/**
 * The largest array we need to track collective temporary memory. Right now
 * the record is for ialltoallw, for the array of send and receive types,
 * count and displacements.
 */
#define OMPI_REQ_NB_RELEASE_ARRAYS 7

/**
 * Request structure to be returned by non-blocking
 * collective operations.
 */
struct ompi_coll_base_nbc_request_t {
    ompi_request_t super;
    union {
        ompi_request_complete_fn_t req_complete_cb;
        ompi_request_free_fn_t req_free;
    } cb;
    void *req_complete_cb_data;
    struct {
        /* The refcounted modes are mutually exclusive (each retain
         * helper uses exactly one of them), so they share a union.
         * release_arrays is NOT part of that union: temporary arrays
         * (e.g. the Fortran bindings' converted count/displacement and
         * datatype arrays for the *w collectives) are appended to the
         * same request whose refcounted.vecs entries were populated by
         * ompi_coll_base_retain_datatypes_w().  When the two aliased,
         * releasing the vecs NULLed the leading release_arrays slots
         * and every appended array leaked. */
        union {
            struct {
                ompi_op_t *op;
                ompi_datatype_t *datatype;
            } op;
            struct {
                ompi_datatype_t *stype;
                ompi_datatype_t *rtype;
            } types;
            struct {
                opal_object_t *objs[2];
            } objs;
            struct {
                ompi_datatype_t * const *stypes;
                ompi_datatype_t * const *rtypes;
                int scount;
                int rcount;
            } vecs;
        } refcounted;
        /* Slots are claimed by ompi_coll_base_append_array_to_release()
         * and drained (with an atomic swap, so a completion callback
         * racing with the post-append drain in
         * ompi_coll_base_add_release_arrays_cb() cannot double-free)
         * by release_objs_callback(). */
        opal_atomic_intptr_t release_arrays[OMPI_REQ_NB_RELEASE_ARRAYS];
    } data;
};

OMPI_DECLSPEC OBJ_CLASS_DECLARATION(ompi_coll_base_nbc_request_t);

static inline int32_t
ompi_coll_base_nbc_reserve_tags(ompi_communicator_t* comm, int32_t reserve)
{
    int32_t tag, old_tag;
    assert( reserve > 0 );
  reread_tag:  /* In case we fail to atomically update the tag */
    tag = old_tag = comm->c_nbc_tag;
    if ((tag - reserve) < MCA_COLL_BASE_TAG_NONBLOCKING_END) {
        tag = MCA_COLL_BASE_TAG_NONBLOCKING_BASE;
    }
    if( !OPAL_ATOMIC_COMPARE_EXCHANGE_STRONG_32(&comm->c_nbc_tag, &old_tag, tag - reserve) ) {
        goto reread_tag;
    }
    return tag;
}

/**
 * Hand an array over to a request object, to be freed upon completion
 * of the associated operation (or when a persistent request is freed;
 * see ompi_coll_base_add_release_arrays_cb()).
 *
 * Any request can be passed, but only an ompi_coll_base_nbc_request_t
 * can store the array.  For other requests, the array is freed right
 * away if the request no longer needs it, and leaked otherwise.
 */
OMPI_DECLSPEC int ompi_coll_base_append_array_to_release(struct ompi_request_t *req,
                                                         void *array_ptr);

typedef struct ompi_coll_base_nbc_request_t ompi_coll_base_nbc_request_t;

/*
 * Structure to store an available module
 */
struct mca_coll_base_avail_coll_t {
    opal_list_item_t super;

    int ac_priority;
    mca_coll_base_module_t *ac_module;
    const char * ac_component_name;
};
typedef struct mca_coll_base_avail_coll_t mca_coll_base_avail_coll_t;
OMPI_DECLSPEC OBJ_CLASS_DECLARATION(mca_coll_base_avail_coll_t);

/**
 * A MPI_like function doing a send and a receive simultaneously.
 * Posts a irecv, does a send, then gets irecv completion.
 */
int ompi_coll_base_sendrecv_actual( const void* sendbuf, size_t scount,
                                    ompi_datatype_t* sdatatype,
                                    int dest, int stag,
                                    void* recvbuf, size_t rcount,
                                    ompi_datatype_t* rdatatype,
                                    int source, int rtag,
                                    struct ompi_communicator_t* comm,
                                    ompi_status_public_t* status );


/**
 * A wrapper around ompi_coll_base_sendrecv_actual, with an optimized
 * path for self-directed send/recv.
 */
static inline int
ompi_coll_base_sendrecv( void* sendbuf, size_t scount, ompi_datatype_t* sdatatype,
                          int dest, int stag,
                          void* recvbuf, size_t rcount, ompi_datatype_t* rdatatype,
                          int source, int rtag,
                          struct ompi_communicator_t* comm,
                          ompi_status_public_t* status, int myid )
{
    if ((dest == source) && (source == myid)) {
        return (int) ompi_datatype_sndrcv(sendbuf, (int32_t) scount, sdatatype,
                                          recvbuf, (int32_t) rcount, rdatatype);
    }
    return ompi_coll_base_sendrecv_actual (sendbuf, scount, sdatatype,
                                           dest, stag,
                                           recvbuf, rcount, rdatatype,
                                           source, rtag, comm, status);
}

/**
 * ompi_mirror_perm: Returns mirror permutation of nbits low-order bits
 *                   of x [*].
 * [*] Warren Jr., Henry S. Hacker's Delight (2ed). 2013.
 *     Chapter 7. Rearranging Bits and Bytes.
 */
unsigned int ompi_mirror_perm(unsigned int x, int nbits);

/*
 * ompi_rounddown: Rounds a number down to nearest multiple.
 *     rounddown(10,4) = 8, rounddown(6,3) = 6, rounddown(14,3) = 12
 */
int ompi_rounddown(int num, int factor);

/**
 * If necessary, retain op and store it in the
 * request object, which should be of type ompi_coll_base_nbc_request_t
 * (will be cast internally).
 */
int ompi_coll_base_retain_op( ompi_request_t *request,
                              ompi_op_t *op,
                              ompi_datatype_t *type);

/**
 * If necessary, retain the datatypes and store them in the
 * request object, which should be of type ompi_coll_base_nbc_request_t
 * (will be cast internally).
 */
int ompi_coll_base_retain_datatypes( ompi_request_t *request,
                                     ompi_datatype_t *stype,
                                     ompi_datatype_t *rtype);

/**
 * If necessary, retain the datatypes and store them in the
 * request object, which should be of type ompi_coll_base_nbc_request_t
 * (will be cast internally).
 */
int ompi_coll_base_retain_datatypes_w( ompi_request_t *request,
                                       ompi_datatype_t * const stypes[],
                                       ompi_datatype_t * const rtypes[],
                                       bool use_topo);

/**
 * If necessary, set callback to free extra memory regions
 * set in release_arrays.  Not set if a callback is already
 * associated with the request.
 */
int ompi_coll_base_add_release_arrays_cb(ompi_request_t *request);

/* File reading function */
int ompi_coll_base_file_getnext_long(FILE *fptr, int *fileline, long* val);
int ompi_coll_base_file_getnext_size_t(FILE *fptr, int *fileline, size_t* val);
int ompi_coll_base_file_getnext_string(FILE *fptr, int *fileline, char** val);
/* peek at the next valid token to see if it begins with the expected value. If yes
 * eat the value, otherwise put it back into the file.
 */
int ompi_coll_base_file_peek_next_char_is(FILE *fptr, int *fileline, int expected);
int ompi_coll_base_file_peek_next_char_isdigit(FILE *fptr);

/* Miscellaneous function */
/**
 * Scratch memory for the temporary buffers of collectives, kept by the process.
 *
 * A temporary buffer malloc'ed and freed on every call is handed back to the system once it is
 * large enough (an mmap, or a heap trim), and the next call then faults it in again and has its
 * memory registered again by the network.
 *
 * The process keeps arenas instead, shared by all communicators and by all the algorithms that
 * use them. The buffers are handed out by a component of the OPAL allocator framework (the
 * coll_base_scratch_allocator parameter: "basic", which is the default, or "bucket"), which gets
 * its memory from us in arenas of ompi_coll_base_scratch_arena_size bytes (the
 * coll_base_scratch_arena_size parameter). When the arenas in hand have no room for a request the
 * allocator asks for a new one, up to ompi_coll_base_scratch_max_arenas of them (the
 * coll_base_scratch_max_arenas parameter). No arena exists at start: the first one is allocated
 * by the first request that needs it, so a process that never uses the pool holds nothing.
 * Arenas are kept until the coll framework is closed, so at most arena size times maximum
 * number of arenas bytes are held between calls; 0 for either keeps none.
 *
 * Once allocated, an arena is never given back before that: a process that used a lot of
 * scratch memory once, and never again, keeps it. A way to release the arenas that stay unused
 * for a long time (a timestamp per arena, checked when the pool is used or from the progress
 * engine, and the arena returned to the system once every buffer cut from it has been
 * released) may be worth adding. It would have to make the lookup in
 * ompi_coll_base_scratch_release() safe against an arena disappearing, see coll_base_util.c.
 *
 * A request that does not fit in an arena, because it is larger than one or because the
 * arenas are all full and no more are allowed, is a plain malloc, and so is one smaller than
 * ompi_coll_base_scratch_min_size (the coll_base_scratch_min_size parameter). The minimum is 0
 * by default: every buffer, however small, is taken from the arenas, and so pays for the lock
 * of the allocator and for the search of its free list, which a malloc of that size, served from
 * a per-thread cache, does not. The memory of a small buffer is not given back to the system by
 * free() either, so it gains nothing from the pool but a buffer that stays in the same place; a
 * non-zero minimum (a few tens of KiB, below the size at which malloc starts to use mmap) keeps
 * small requests off the pool. The default is not tuned: measure it before changing it. Give
 * a buffer back with ompi_coll_base_scratch_release(), which frees whatever did not come from
 * an arena.
 *
 * What the allocator does with an arena is its own business: bucket rounds a request up to a
 * power of two and keeps each size class in arenas of its own, basic cuts the arena at will and
 * merges what is released. Neither returns an arena to the system before the framework closes
 * (see above for releasing idle ones). With bucket the first request of a size class takes
 * a whole arena, and a size class that finds no arena left is a plain malloc, so only as many
 * sizes (powers of two) as there are arenas can be served from the pool at a time, and what is
 * released is not merged: basic is the better default.
 *
 * The arenas are locked, so any number of threads, on any communicators, may use them. Buffers
 * are not cleared and not tied to a communicator or a module. A buffer may be held across calls
 * into the progress engine and across the life of a non-blocking request; one that is not
 * released keeps its space for good.
 *
 * The type says where the memory lives. Only OMPI_COLL_BASE_SCRATCH_HOST is implemented, and
 * the argument is not looked at yet: every caller passes it, and the same type must be given to
 * ompi_coll_base_scratch_release() as to ompi_coll_base_scratch_get() for the buffer. Memory of
 * an accelerator will be kept apart from host memory, in arenas of its own.
 */
typedef enum {
    OMPI_COLL_BASE_SCRATCH_HOST = 0,   /* CPU memory */
    OMPI_COLL_BASE_SCRATCH_DEVICE      /* accelerator memory, reserved: not implemented yet */
} ompi_coll_base_scratch_type_t;

OMPI_DECLSPEC extern size_t ompi_coll_base_scratch_arena_size;
OMPI_DECLSPEC extern int ompi_coll_base_scratch_max_arenas;
OMPI_DECLSPEC extern size_t ompi_coll_base_scratch_min_size;
extern char *ompi_coll_base_scratch_allocator_name;
OMPI_DECLSPEC void *ompi_coll_base_scratch_get(ompi_coll_base_scratch_type_t type, size_t size);
OMPI_DECLSPEC void ompi_coll_base_scratch_release(ompi_coll_base_scratch_type_t type, void *buf);
void ompi_coll_base_scratch_finalize(void);

const char* mca_coll_base_colltype_to_str(int collid);
int mca_coll_base_name_to_colltype(const char* name);

END_C_DECLS
#endif /* MCA_COLL_BASE_UTIL_EXPORT_H */
