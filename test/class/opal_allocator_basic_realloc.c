/* -*- Mode: C; c-basic-offset:4 ; indent-tabs-mode:nil -*- */
/*
 * Copyright (c) 2026      Triad National Security, LLC. All rights
 *                         reserved.
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 * SPDX-License-Identifier: BSD-3-Clause-Open-MPI
 */

/*
 * Unit test for alc_realloc of the "basic" allocator component.  Each block
 * carries a size_t header that is counted in the size the allocator records
 * for it, so realloc must take that header off before deciding whether the
 * block is already large enough and before copying the old contents:
 *
 *  - a block grown "in place" must not reach into the block that follows it;
 *  - growing a block that ends at the very end of its segment must not read
 *    past the end of the segment (checked with a guard page where mmap is
 *    available);
 *  - the contents are preserved, and shrinking returns the same buffer.
 */

#include "opal_config.h"

#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#if HAVE_SYS_MMAN_H
#    include <sys/mman.h>
#endif

#include "support.h"

#include "opal/constants.h"
#include "opal/mca/allocator/allocator.h"
#include "opal/mca/allocator/base/base.h"
#include "opal/mca/base/base.h"
#include "opal/runtime/opal.h"
#include "opal/util/sys_limits.h"

#define MAX_SEGMENTS 16

static void *segments[MAX_SEGMENTS];
static int num_segments;

/* Plain segments, from malloc, with room for several small blocks */
static void *segment_alloc(void *ctx, size_t *size)
{
    void *seg;

    (void) ctx;
    if (*size < 4096) {
        *size = 4096;
    }
    if (num_segments >= MAX_SEGMENTS || NULL == (seg = malloc(*size))) {
        return NULL;
    }
    segments[num_segments++] = seg;
    return seg;
}

static void segments_release(void)
{
    for (int i = 0; i < num_segments; ++i) {
        free(segments[i]);
        segments[i] = NULL;
    }
    num_segments = 0;
}

static mca_allocator_base_module_t *basic_create(mca_allocator_base_component_segment_alloc_fn_t seg_alloc)
{
    mca_allocator_base_component_t *component = mca_allocator_component_lookup("basic");

    if (NULL == component) {
        return NULL;
    }
    return component->allocator_init(true, seg_alloc, NULL, NULL);
}

static int check(const unsigned char *buf, size_t size, unsigned char value)
{
    for (size_t i = 0; i < size; ++i) {
        if (buf[i] != value) {
            return 0;
        }
    }
    return 1;
}

/* A block grown in place must not overlap the live block behind it */
static void test_grow_in_place(void)
{
    mca_allocator_base_module_t *allocator = basic_create(segment_alloc);
    unsigned char *a, *b, *a2;

    test_verify("basic", NULL != allocator);
    if (NULL == allocator) {
        return;
    }
    /* a and b come out of the same segment, back to back */
    a = allocator->alc_alloc(allocator, 8, 0);
    b = allocator->alc_alloc(allocator, 8, 0);
    test_verify("allocation succeeds", NULL != a && NULL != b);
    if (NULL == a || NULL == b) {
        goto out;
    }
    memset(a, 0x11, 8);
    memset(b, 0x22, 8);

    /* Up to the usable size the block is kept; past it, it must not reach b, nor the
     * size_t header in front of b */
    for (size_t size = 1; size <= 64; ++size) {
        a2 = allocator->alc_realloc(allocator, a, size);
        test_verify("realloc succeeds", NULL != a2);
        if (NULL == a2) {
            break;
        }
        test_verify("contents are preserved", check(a2, size > 9 ? size - 1 : 8, 0x11));
        test_verify("buffer is kept while the request fits",
                    a2 == a || a + size > b - sizeof(size_t));
        test_verify("grown buffer does not overlap the next block",
                    a2 + size <= b - sizeof(size_t) || b + 8 <= a2);
        if (size > 8) {
            memset(a2 + 8, 0x11, size - 8);
        }
        test_verify("next block is untouched", check(b, 8, 0x22));
        a = a2;
    }
    allocator->alc_free(allocator, a);
    allocator->alc_free(allocator, b);

out:
    allocator->alc_finalize(allocator);
    segments_release();
}

/* Shrinking, or asking for no more than the buffer has, returns the same buffer */
static void test_shrink(void)
{
    mca_allocator_base_module_t *allocator = basic_create(segment_alloc);
    unsigned char *a;

    test_verify("basic", NULL != allocator);
    if (NULL == allocator) {
        return;
    }
    a = allocator->alc_alloc(allocator, 100, 0);
    test_verify("allocation succeeds", NULL != a);
    if (NULL != a) {
        memset(a, 0x33, 100);
        test_verify("shrink keeps the buffer", a == allocator->alc_realloc(allocator, a, 50));
        test_verify("same size keeps the buffer", a == allocator->alc_realloc(allocator, a, 100));
        test_verify("contents are preserved", check(a, 100, 0x33));
        allocator->alc_free(allocator, a);
    }
    allocator->alc_finalize(allocator);
    segments_release();
}

#if HAVE_SYS_MMAN_H && defined(MAP_ANONYMOUS)
/* Segments that end right before a PROT_NONE page, so that reading past their end faults */
static void *guard_maps[MAX_SEGMENTS];
static int num_guard_maps;

static void *guarded_segment_alloc(void *ctx, size_t *size)
{
    size_t page = (size_t) opal_getpagesize();
    char *map;

    (void) ctx;
    if (num_guard_maps >= MAX_SEGMENTS || *size > page) {
        return NULL;
    }
    map = mmap(NULL, 2 * page, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
    if (MAP_FAILED == map) {
        return NULL;
    }
    if (0 != mprotect(map + page, page, PROT_NONE)) {
        munmap(map, 2 * page);
        return NULL;
    }
    guard_maps[num_guard_maps++] = map;
    /* exactly the size asked for, so the block the allocator makes of it ends at the guard */
    return map + page - *size;
}

static void test_grow_at_segment_end(void)
{
    size_t page = (size_t) opal_getpagesize();
    mca_allocator_base_module_t *allocator = basic_create(guarded_segment_alloc);
    unsigned char *a, *a2;

    test_verify("basic", NULL != allocator);
    if (NULL == allocator) {
        return;
    }
    a = allocator->alc_alloc(allocator, 16, 0);
    test_verify("allocation succeeds", NULL != a);
    if (NULL != a) {
        memset(a, 0x44, 16);
        /* realloc copies the old buffer: a copy that reads past it faults here */
        a2 = allocator->alc_realloc(allocator, a, 200);
        test_verify("realloc succeeds", NULL != a2);
        if (NULL != a2) {
            test_verify("contents are preserved", check(a2, 16, 0x44));
            allocator->alc_free(allocator, a2);
        }
    }
    allocator->alc_finalize(allocator);
    for (int i = 0; i < num_guard_maps; ++i) {
        munmap(guard_maps[i], 2 * page);
    }
    num_guard_maps = 0;
}
#endif

int main(int argc, char *argv[])
{
    int rc;

    test_init("opal_allocator_basic_realloc");

    rc = opal_init_util(&argc, &argv);
    test_verify_int(OPAL_SUCCESS, rc);
    if (OPAL_SUCCESS != rc) {
        return test_finalize();
    }
    rc = mca_base_framework_open(&opal_allocator_base_framework, 0);
    test_verify_int(OPAL_SUCCESS, rc);
    if (OPAL_SUCCESS != rc) {
        opal_finalize_util();
        return test_finalize();
    }

    test_grow_in_place();
    test_shrink();
#if HAVE_SYS_MMAN_H && defined(MAP_ANONYMOUS)
    test_grow_at_segment_end();
#endif

    mca_base_framework_close(&opal_allocator_base_framework);
    opal_finalize_util();
    return test_finalize();
}
