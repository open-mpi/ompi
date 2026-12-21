/* -*- Mode: C; c-basic-offset:4 ; indent-tabs-mode:nil -*- */
/*
 * Copyright (c) 2026      NVIDIA Corporation.  All rights reserved.
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 * SPDX-License-Identifier: BSD-3-Clause-Open-MPI
 */

/*
 * Unit test for the "basic" and "bucket" components of the allocator framework, with segment
 * callbacks that hand out arenas of a fixed size and count them.  What is checked:
 *
 *  - the alignment that is asked for is the alignment that is returned, and the buffers
 *    do not overlap;
 *  - a buffer that is released is reused: asking for the same size and alignment again and again
 *    takes one arena, not one per request (an allocator that did not reuse would fall back on
 *    the segment callback, which refuses once its arenas are gone);
 *  - basic only: what is released merges with its neighbours, and an alignment that is not a
 *    power of two is refused.
 */

#include "opal_config.h"

#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "support.h"

#include "opal/constants.h"
#include "opal/mca/allocator/allocator.h"
#include "opal/mca/allocator/base/base.h"
#include "opal/mca/base/base.h"
#include "opal/runtime/opal.h"

/* An arena is a little larger than a power of two, as coll/base makes them: an allocator that
 * puts a header in front of a power of two chunk would otherwise lose a whole chunk to it. */
#define ARENA_SIZE (1024 * 1024 + 64)
#define MAX_ARENAS_LIMIT 64

static void *arenas[MAX_ARENAS_LIMIT];
static int num_arenas;      /* arenas taken since the allocator was created */
static int max_arenas;      /* the callback refuses past this many */

static void *segment_alloc(void *ctx, size_t *size)
{
    void *arena = NULL;

    (void) ctx;
    if (*size > ARENA_SIZE || num_arenas >= max_arenas) {
        return NULL;
    }
    if (0 != posix_memalign(&arena, 4096, ARENA_SIZE)) {
        return NULL;
    }
    arenas[num_arenas++] = arena;
    *size = ARENA_SIZE;
    return arena;
}

static void segment_free(void *ctx, void *segment)
{
    (void) ctx;
    for (int i = 0; i < num_arenas; ++i) {
        if (arenas[i] == segment) {
            free(segment);
            arenas[i] = NULL;
            return;
        }
    }
}

static mca_allocator_base_module_t *allocator_create(const char *name, int arenas_allowed)
{
    mca_allocator_base_component_t *component = mca_allocator_component_lookup(name);

    num_arenas = 0;
    max_arenas = arenas_allowed;
    memset(arenas, 0, sizeof(arenas));
    if (NULL == component) {
        return NULL;
    }
    return component->allocator_init(true, segment_alloc, segment_free, NULL);
}

static void allocator_destroy(mca_allocator_base_module_t *allocator)
{
    allocator->alc_finalize(allocator);
    /* whatever the allocator did not give back */
    for (int i = 0; i < num_arenas; ++i) {
        free(arenas[i]);
        arenas[i] = NULL;
    }
}

static void fill(void *buf, size_t size, unsigned char value)
{
    memset(buf, value, size);
}

static int check(const void *buf, size_t size, unsigned char value)
{
    const unsigned char *bytes = (const unsigned char *) buf;

    for (size_t i = 0; i < size; ++i) {
        if (bytes[i] != value) {
            return 0;
        }
    }
    return 1;
}

static void test_alignment(const char *name)
{
    static const size_t aligns[] = {0, 8, 16, 32, 64, 256, 4096};
    static const size_t sizes[] = {1, 17, 1000, 70000};
    enum { NUM_ALIGNS = sizeof(aligns) / sizeof(aligns[0]), NUM_SIZES = sizeof(sizes) / sizeof(sizes[0]) };
    void *buffers[NUM_ALIGNS * NUM_SIZES];
    int count = 0;
    mca_allocator_base_module_t *allocator = allocator_create(name, MAX_ARENAS_LIMIT);

    test_verify(name, NULL != allocator);
    if (NULL == allocator) {
        return;
    }
    for (size_t a = 0; a < NUM_ALIGNS; ++a) {
        for (size_t s = 0; s < NUM_SIZES; ++s) {
            void *buf = allocator->alc_alloc(allocator, sizes[s], aligns[a]);

            test_verify("allocation succeeds", NULL != buf);
            if (NULL == buf) {
                continue;
            }
            if (0 != aligns[a]) {
                test_verify("buffer is aligned", 0 == ((uintptr_t) buf & (aligns[a] - 1)));
            }
            fill(buf, sizes[s], (unsigned char) (count + 1));
            buffers[count++] = buf;
        }
    }
    /* nothing was written over by a later buffer */
    for (int i = 0; i < count; ++i) {
        size_t s = (size_t) i % NUM_SIZES;

        test_verify("buffers do not overlap", check(buffers[i], sizes[s], (unsigned char) (i + 1)));
        allocator->alc_free(allocator, buffers[i]);
    }
    allocator_destroy(allocator);
}

/* The buffers of the same size, the same alignment, are taken and released again and again,
 * as the temporary buffers of a collective are.  One arena is enough for ever. */
static void test_reuse(const char *name, size_t align)
{
    enum { LIVE = 6, ROUNDS = 100 };
    const size_t size = 100 * 1024;
    void *buffers[LIVE];
    mca_allocator_base_module_t *allocator = allocator_create(name, 4);
    int failures = 0;

    test_verify(name, NULL != allocator);
    if (NULL == allocator) {
        return;
    }
    for (int round = 0; round < ROUNDS; ++round) {
        int live = 1 + round % LIVE;

        for (int i = 0; i < live; ++i) {
            buffers[i] = allocator->alc_alloc(allocator, size, align);
            if (NULL == buffers[i]) {
                ++failures;
                continue;
            }
            fill(buffers[i], size, (unsigned char) (i + 1));
        }
        for (int i = 0; i < live; ++i) {
            if (NULL == buffers[i]) {
                continue;
            }
            test_verify("buffers do not overlap", check(buffers[i], size, (unsigned char) (i + 1)));
            allocator->alc_free(allocator, buffers[i]);
        }
    }
    test_verify("every request is served", 0 == failures);
    test_verify("released buffers are reused: one arena", 1 == num_arenas);
    allocator_destroy(allocator);
}

/* basic: what is released merges with what is next to it */
static void test_coalescing(void)
{
    enum { MAX_BLOCKS = 32 };
    const size_t size = 100 * 1024;
    void *blocks[MAX_BLOCKS];
    int count = 0;
    unsigned seed = 12345;
    mca_allocator_base_module_t *allocator = allocator_create("basic", 1);
    void *whole;

    test_verify("basic", NULL != allocator);
    if (NULL == allocator) {
        return;
    }
    while (count < MAX_BLOCKS && NULL != (blocks[count] = allocator->alc_alloc(allocator, size, 16))) {
        ++count;
    }
    test_verify("the arena holds several blocks", count > 4 && count < MAX_BLOCKS);
    /* a random order, so that blocks are released next to free space on either side */
    for (int i = count - 1; i > 0; --i) {
        int j;

        seed = seed * 1103515245u + 12345u;
        j = (int) ((seed >> 16) % (unsigned) (i + 1));
        void *tmp = blocks[i];
        blocks[i] = blocks[j];
        blocks[j] = tmp;
    }
    for (int i = 0; i < count; ++i) {
        allocator->alc_free(allocator, blocks[i]);
    }
    /* All of it is free again: in one piece, a block of almost the arena fits */
    whole = allocator->alc_alloc(allocator, 1000 * 1024, 16);
    test_verify("released blocks merged", NULL != whole && 1 == num_arenas);
    if (NULL != whole) {
        fill(whole, 1000 * 1024, 0x5a);
        allocator->alc_free(allocator, whole);
    }
    allocator_destroy(allocator);
}

static void test_bad_alignment(void)
{
    mca_allocator_base_module_t *allocator = allocator_create("basic", 1);

    test_verify("basic", NULL != allocator);
    if (NULL == allocator) {
        return;
    }
    test_verify("an alignment that is not a power of two is refused",
                NULL == allocator->alc_alloc(allocator, 100, 24));
    allocator_destroy(allocator);
}

int main(int argc, char *argv[])
{
    static const char *names[] = {"basic", "bucket"};
    int rc;

    test_init("opal_allocator");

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

    for (size_t i = 0; i < sizeof(names) / sizeof(names[0]); ++i) {
        test_alignment(names[i]);
        test_reuse(names[i], 0);
        test_reuse(names[i], 8);
        test_reuse(names[i], 16);
    }
    test_coalescing();
    test_bad_alignment();

    mca_base_framework_close(&opal_allocator_base_framework);
    opal_finalize_util();
    return test_finalize();
}
