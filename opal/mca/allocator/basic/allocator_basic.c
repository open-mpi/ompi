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
 * Copyright (c) 2006      Sun Microsystems, Inc.  All rights reserved.
 * Copyright (c) 2008      Cisco Systems, Inc.  All rights reserved.
 * Copyright (c) 2011      NVIDIA Corporation.  All rights reserved.
 * Copyright (c) 2015      Los Alamos National Security, LLC. All rights
 *                         reserved.
 * Copyright (c) 2026      Triad National Security, LLC. All rights
 *                         reserved.
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 * SPDX-License-Identifier: BSD-3-Clause-Open-MPI
 */

#include "opal_config.h"
#include "allocator_basic.h"
#include "opal/constants.h"

mca_allocator_base_component_t mca_allocator_basic_component = {

    /* First, the mca_base_module_t struct containing meta information
       about the module itself */

    {
        MCA_ALLOCATOR_BASE_VERSION_2_0_0,

        "basic", /* MCA module name */
        OPAL_MAJOR_VERSION, OPAL_MINOR_VERSION, OPAL_RELEASE_VERSION,
        mca_allocator_basic_component_open, /* module open */
        mca_allocator_basic_component_close /* module close */
    },
    {/* The component is checkpoint ready */
     MCA_BASE_METADATA_PARAM_CHECKPOINT},
    mca_allocator_basic_component_init};
MCA_BASE_COMPONENT_INIT(opal, allocator, basic)

OBJ_CLASS_INSTANCE(mca_allocator_basic_segment_t, opal_free_list_item_t, NULL, NULL);

int mca_allocator_basic_component_open(void)
{
    return OPAL_SUCCESS;
}

int mca_allocator_basic_component_close(void)
{
    return OPAL_SUCCESS;
}

/**
 *
 */

mca_allocator_base_module_t *mca_allocator_basic_component_init(
    bool enable_mpi_threads, mca_allocator_base_component_segment_alloc_fn_t segment_alloc,
    mca_allocator_base_component_segment_free_fn_t segment_free, void *context)
{
    mca_allocator_basic_module_t *module = (mca_allocator_basic_module_t *) malloc(
        sizeof(mca_allocator_basic_module_t));
    if (NULL == module) {
        return NULL;
    }

    module->super.alc_alloc = mca_allocator_basic_alloc;
    module->super.alc_realloc = mca_allocator_basic_realloc;
    module->super.alc_free = mca_allocator_basic_free;
    module->super.alc_compact = mca_allocator_basic_compact;
    module->super.alc_finalize = mca_allocator_basic_finalize;
    module->super.alc_context = context;
    module->seg_alloc = segment_alloc;
    module->seg_free = segment_free;
    OBJ_CONSTRUCT(&module->seg_list, opal_list_t);
    OBJ_CONSTRUCT(&module->seg_lock, opal_mutex_t);
    OBJ_CONSTRUCT(&module->seg_descriptors, opal_free_list_t);

    opal_free_list_init(&module->seg_descriptors, sizeof(mca_allocator_basic_segment_t),
                        opal_cache_line_size, OBJ_CLASS(mca_allocator_basic_segment_t), 0,
                        opal_cache_line_size, 0, /* initial size */
                        -1,                      /* maximum size */
                        16,                      /* increment to grow by */
                        NULL, 0, NULL, NULL, NULL);

    return &module->super;
}

/**
 * Combine adjacent segments together.
 */

static void mca_allocator_basic_combine_prev(mca_allocator_basic_module_t *module,
                                             mca_allocator_basic_segment_t *seg)
{
    opal_list_item_t *item = opal_list_get_prev(seg);
    if (item != opal_list_get_begin(&module->seg_list)) {
        mca_allocator_basic_segment_t *prev = (mca_allocator_basic_segment_t *) item;
        if (prev->seg_addr + prev->seg_size == seg->seg_addr) {
            prev->seg_size += seg->seg_size;
            opal_list_remove_item(&module->seg_list, &seg->seg_item.super);
            opal_free_list_return(&module->seg_descriptors, &seg->seg_item);
            return;
        }
    }
}

static void mca_allocator_basic_combine_next(mca_allocator_basic_module_t *module,
                                             mca_allocator_basic_segment_t *seg)
{
    opal_list_item_t *item = opal_list_get_next(seg);
    if (item != opal_list_get_end(&module->seg_list)) {
        mca_allocator_basic_segment_t *next = (mca_allocator_basic_segment_t *) item;
        if (seg->seg_addr + seg->seg_size == next->seg_addr) {
            next->seg_addr = seg->seg_addr;
            next->seg_size += seg->seg_size;
            opal_list_remove_item(&module->seg_list, &seg->seg_item.super);
            opal_free_list_return(&module->seg_descriptors, &seg->seg_item);
            return;
        }
    }
}

/**
 * How far in front of a segment the block has to start for the buffer, which comes after the
 * size_t header, to be aligned. Anything up to the size_t alignment is already met by blocks
 * that are multiples of sizeof(size_t) in size and in address.
 */
static size_t mca_allocator_basic_lead(const unsigned char *addr, size_t align)
{
    size_t offset;

    if (align <= sizeof(size_t)) {
        return 0;
    }
    offset = ((uintptr_t) addr + sizeof(size_t)) & (align - 1);
    return (0 == offset) ? 0 : align - offset;
}

/**
 * Accepts a request for memory in a specific region defined by the
 * mca_allocator_basic_options_t struct and returns a pointer to memory in that
 * region or NULL if there was an error
 *
 * @param mem A pointer to the appropriate struct for the area of memory.
 * @param size The size of the requested area of memory
 * @param align The alignment of the area, zero or a power of two
 *
 * @retval Pointer to the area of memory if the allocation was successful
 * @retval NULL if the allocation was unsuccessful, or the alignment is not valid
 */

void *mca_allocator_basic_alloc(mca_allocator_base_module_t *base, size_t size, size_t align)
{
    mca_allocator_basic_module_t *module = (mca_allocator_basic_module_t *) base;
    mca_allocator_basic_segment_t *seg;
    unsigned char *addr;
    mca_allocator_basic_segment_t *lead_seg, *tail_seg;
    size_t allocated_size, lead;

    /* The alignment is zero, for none, or a power of two */
    if (0 != (align & (align - 1))) {
        return NULL;
    }

    OPAL_THREAD_LOCK(&module->seg_lock);

    /* add the size of the header into the amount we need to request */
    size += sizeof(size_t);
    /* normalize size so we don't end up with seg_addr on an odd boundary */
    size += sizeof(size_t) - (size & (sizeof(size_t) - 1));
    /* search the list for a segment of the required size */
    OPAL_LIST_FOREACH (seg, &module->seg_list, mca_allocator_basic_segment_t) {
        lead = mca_allocator_basic_lead(seg->seg_addr, align);
        if (seg->seg_size < lead + size) {
            continue;
        }
        addr = seg->seg_addr + lead;
        if (0 == lead) {
            /* take the front of the segment, all of it if it is that size */
            if (seg->seg_size > size) {
                seg->seg_addr += size;
                seg->seg_size -= size;
            } else {
                opal_list_remove_item(&module->seg_list, (opal_list_item_t *) seg);
                opal_free_list_return(&module->seg_descriptors, (opal_free_list_item_t *) seg);
            }
        } else {
            /* the segment keeps what is in front of the aligned block, and what is behind
             * it becomes a segment of its own */
            size_t tail = seg->seg_size - lead - size;
            if (0 != tail) {
                mca_allocator_basic_segment_t *after = (mca_allocator_basic_segment_t *)
                    opal_free_list_get(&module->seg_descriptors);
                if (NULL == after) {
                    OPAL_THREAD_UNLOCK(&module->seg_lock);
                    return NULL;
                }
                after->seg_addr = addr + size;
                after->seg_size = tail;
                opal_list_insert_pos(&module->seg_list, opal_list_get_next(seg),
                                     (opal_list_item_t *) after);
            }
            seg->seg_size = lead;
        }
        OPAL_THREAD_UNLOCK(&module->seg_lock);
        *(size_t *) addr = size;
        return addr + sizeof(size_t);
    }

    /* request additional block, with room to align the buffer in it */
    allocated_size = size + ((align > sizeof(size_t)) ? align : 0);
    if (NULL
        == (addr = (unsigned char *) module->seg_alloc(module->super.alc_context,
                                                       &allocated_size))) {
        OPAL_THREAD_UNLOCK(&module->seg_lock);
        return NULL;
    }
    lead = mca_allocator_basic_lead(addr, align);

    /* The space in front of the block and the space behind it become segments of their own.
     * Take their descriptors before touching the list: if they cannot all be had, the new
     * block is given back rather than lost, and the list is as it was. */
    lead_seg = NULL;
    tail_seg = NULL;
    if (allocated_size >= lead + size) {
        if (0 != lead) {
            lead_seg = (mca_allocator_basic_segment_t *)
                opal_free_list_get(&module->seg_descriptors);
        }
        if (allocated_size > lead + size) {
            tail_seg = (mca_allocator_basic_segment_t *)
                opal_free_list_get(&module->seg_descriptors);
        }
    }
    if (allocated_size < lead + size || (0 != lead && NULL == lead_seg)
        || (allocated_size > lead + size && NULL == tail_seg)) {
        if (NULL != lead_seg) {
            opal_free_list_return(&module->seg_descriptors, (opal_free_list_item_t *) lead_seg);
        }
        if (NULL != tail_seg) {
            opal_free_list_return(&module->seg_descriptors, (opal_free_list_item_t *) tail_seg);
        }
        if (NULL != module->seg_free) {
            module->seg_free(module->super.alc_context, addr);
        }
        OPAL_THREAD_UNLOCK(&module->seg_lock);
        return NULL;
    }

    if (NULL != lead_seg) {
        lead_seg->seg_addr = addr;
        lead_seg->seg_size = lead;
        opal_list_append(&module->seg_list, (opal_list_item_t *) lead_seg);
    }
    if (NULL != tail_seg) {
        tail_seg->seg_addr = addr + lead + size;
        tail_seg->seg_size = allocated_size - lead - size;
        opal_list_append(&module->seg_list, (opal_list_item_t *) tail_seg);
    }

    addr += lead;
    *(size_t *) addr = size;
    OPAL_THREAD_UNLOCK(&module->seg_lock);
    return addr + sizeof(size_t);
}

/**
 * Attempts to resize the passed region of memory into a larger or a smaller
 * region. If it is unsuccessful, it will return NULL and the passed area of
 * memory will be untouched.
 *
 * @param mem A pointer to the appropriate struct for the area of
 * memory.
 * @param size The size of the requested area of memory
 * @param ptr A pointer to the region of memory to be resized
 *
 * @retval Pointer to the area of memory if the reallocation was successful
 * @retval NULL if the allocation was unsuccessful
 *
 */

void *mca_allocator_basic_realloc(mca_allocator_base_module_t *base, void *ptr, size_t size)
{
    unsigned char *addr = ((unsigned char *) ptr) - sizeof(size_t);
    /* the size in the header counts the header itself: take it off to get
     * what the caller can use */
    size_t usable_size = *(size_t *) addr - sizeof(size_t);
    if (size <= usable_size) {
        return ptr;
    }
    addr = (unsigned char *) mca_allocator_basic_alloc(base, size, 0);
    if (NULL == addr) {
        return addr;
    }
    memcpy(addr, ptr, usable_size);
    mca_allocator_basic_free(base, ptr);
    return addr;
}

/**
 * Frees the passed region of memory
 *
 * @param mem A pointer to the appropriate struct for the area of
 * memory.
 * @param ptr A pointer to the region of memory to be freed
 *
 * @retval None
 *
 */
void mca_allocator_basic_free(mca_allocator_base_module_t *base, void *ptr)
{
    mca_allocator_basic_module_t *module = (mca_allocator_basic_module_t *) base;
    mca_allocator_basic_segment_t *seg;
    unsigned char *addr = (unsigned char *) ptr - sizeof(size_t);
    size_t size = *(size_t *) addr;
    OPAL_THREAD_LOCK(&module->seg_lock);

    /* maintain the free list in sorted order by address */
    OPAL_LIST_FOREACH (seg, &module->seg_list, mca_allocator_basic_segment_t) {
        if (seg->seg_addr < addr) {

            /* can we grow the current entry */
            if (seg->seg_addr + seg->seg_size == addr) {
                seg->seg_size += size;
                mca_allocator_basic_combine_next(module, seg);
                OPAL_THREAD_UNLOCK(&module->seg_lock);
                return;
            }
            /* otherwise continue to check next larger entry */

        } else {

            /* can this be combined with current entry */
            if (addr + size == seg->seg_addr) {
                seg->seg_addr = addr;
                seg->seg_size += size;
                mca_allocator_basic_combine_prev(module, seg);
                OPAL_THREAD_UNLOCK(&module->seg_lock);
                return;

                /* insert before larger entry */
            } else {
                mca_allocator_basic_segment_t *new_seg;
                new_seg = (mca_allocator_basic_segment_t *) opal_free_list_get(
                    &module->seg_descriptors);
                if (NULL == new_seg) {
                    OPAL_THREAD_UNLOCK(&module->seg_lock);
                    return;
                }
                new_seg->seg_addr = addr;
                new_seg->seg_size = size;
                opal_list_insert_pos(&module->seg_list, &seg->seg_item.super,
                                     (opal_list_item_t *) new_seg);
                OPAL_THREAD_UNLOCK(&module->seg_lock);
                return;
            }
        }
    }

    /* append to the end of the list */
    seg = (mca_allocator_basic_segment_t *) opal_free_list_get(&module->seg_descriptors);
    if (NULL == seg) {
        OPAL_THREAD_UNLOCK(&module->seg_lock);
        return;
    }
    seg->seg_addr = addr;
    seg->seg_size = size;
    opal_list_append(&module->seg_list, (opal_list_item_t *) seg);
    OPAL_THREAD_UNLOCK(&module->seg_lock);
}

/**
 * Frees all the memory from all the basics back to the system. Note that
 * this function only frees memory that was previously freed with
 * mca_allocator_basic_free().
 *
 * @param mem A pointer to the appropriate struct for the area of
 * memory.
 *
 * @retval None
 *
 */

int mca_allocator_basic_compact(mca_allocator_base_module_t *mem)
{
    return OPAL_SUCCESS;
}

/**
 * Cleanup all resources held by this allocator.
 *
 * @param mem A pointer to the appropriate struct for the area of
 * memory.
 *
 * @retval None
 *
 */

int mca_allocator_basic_finalize(mca_allocator_base_module_t *base)
{
    mca_allocator_basic_module_t *module = (mca_allocator_basic_module_t *) base;
    // clear the list as we don't own these bits
    while (NULL != opal_list_remove_first(&module->seg_list)) {
        continue;
    }
    OBJ_DESTRUCT(&module->seg_list);
    OBJ_DESTRUCT(&module->seg_lock);
    OBJ_DESTRUCT(&module->seg_descriptors);
    free(module);
    return OPAL_SUCCESS;
}
