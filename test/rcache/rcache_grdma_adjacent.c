/* -*- Mode: C; c-basic-offset:4 ; indent-tabs-mode:nil -*- */
/*
 * Copyright (c) 2026      Dezhen Lu.  All rights reserved.
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 * SPDX-License-Identifier: BSD-3-Clause-Open-MPI
 */

/*
 * Check what grdma does with the neighbors of an accelerator
 * allocation that was freed and allocated again at the same address:
 * registrations that only touch it must stay cached, and registrations
 * of it that are still in use must be retired without crashing.
 *
 * No accelerator is needed: the two driver calls grdma makes are
 * replaced by functions describing three adjacent allocations.
 * Runs with whichever memory component the memory framework selects,
 * and is skipped if none provides memory hooks, as grdma cannot cache
 * registrations without them (see rcache_grdma_reuse).
 */

#include "opal_config.h"

#include <stdio.h>
#include <string.h>
#include <sys/mman.h>
#include <unistd.h>

#include "opal/constants.h"
#include "opal/mca/accelerator/accelerator.h"
#include "opal/mca/base/base.h"
#include "opal/mca/memory/base/base.h"
#include "opal/mca/memory/memory.h"
#include "opal/mca/rcache/base/base.h"
#include "opal/mca/rcache/rcache.h"
#include "opal/memoryhooks/memory.h"
#include "opal/runtime/opal.h"
#include "opal/runtime/opal_params.h"

#define SKIP 77

enum { BEFORE, TEMP, AFTER, ALLOCATIONS };

static unsigned char *memory;
static size_t page;
static opal_accelerator_buffer_id_t buffer_ids[ALLOCATIONS] = {1, 2, 3};
static int registered;

static unsigned char *allocation(int i)
{
    return memory + i * page;
}

static int test_get_address_range(int dev_id, const void *ptr, void **base, size_t *size)
{
    (void) dev_id;
    *base = allocation((int) (((const unsigned char *) ptr - memory) / page));
    *size = page;
    return OPAL_SUCCESS;
}

static int test_get_buffer_id(int dev_id, const void *addr, opal_accelerator_buffer_id_t *buf_id)
{
    (void) dev_id;
    *buf_id = buffer_ids[((const unsigned char *) addr - memory) / page];
    return OPAL_SUCCESS;
}

static int test_register_mem(void *reg_data, void *base, size_t size,
                             mca_rcache_base_registration_t *reg)
{
    (void) reg_data;
    (void) base;
    (void) size;
    (void) reg;
    ++registered;
    return OPAL_SUCCESS;
}

static int test_deregister_mem(void *reg_data, mca_rcache_base_registration_t *reg)
{
    (void) reg_data;
    (void) reg;
    return OPAL_SUCCESS;
}

static int check(const char *what, bool ok)
{
    printf("%s: %s\n", ok ? "PASS" : "FAIL", what);
    fflush(stdout);
    return ok ? 0 : 1;
}

static bool have_memory_hooks(void)
{
    int support = opal_mem_hooks_support_level();

    return NULL != opal_memory->memoryc_valid
           || (OPAL_MEMORY_FREE_SUPPORT | OPAL_MEMORY_MUNMAP_SUPPORT)
                  == ((OPAL_MEMORY_FREE_SUPPORT | OPAL_MEMORY_MUNMAP_SUPPORT) & support);
}

static mca_rcache_base_registration_t *get(mca_rcache_base_module_t *rcache, int i, uint32_t flags)
{
    mca_rcache_base_registration_t *reg = NULL;

    (void) rcache->rcache_register(rcache, allocation(i), page,
                                   MCA_RCACHE_FLAGS_ACCELERATOR_MEM | flags, MCA_RCACHE_ACCESS_ANY,
                                   &reg);
    return reg;
}

static void put(mca_rcache_base_module_t *rcache, mca_rcache_base_registration_t *reg)
{
    (void) rcache->rcache_deregister(rcache, reg);
}

int main(int argc, char *argv[])
{
    static char cache_name[] = "rcache_grdma_adjacent";
    mca_rcache_base_resources_t resources = {
        .cache_name = cache_name,
        .reg_data = NULL,
        .sizeof_reg = sizeof(mca_rcache_base_registration_t),
        .register_mem = test_register_mem,
        .deregister_mem = test_deregister_mem,
    };
    mca_rcache_base_registration_t *before, *temp, *after, *reg, *again;
    mca_rcache_base_module_t *rcache;
    int failures = 0, count;

#if !defined(__linux__)
    /* patcher's mmap interception is only reliable on Linux (see
       rcache_grdma_reuse) */
    printf("SKIP: only runs on Linux\n");
    return SKIP;
#endif

    if (OPAL_SUCCESS != opal_init(&argc, &argv)) {
        fprintf(stderr, "opal_init failed\n");
        return 1;
    }
    if (OPAL_SUCCESS != mca_base_framework_open(&opal_memory_base_framework, 0)
        || !have_memory_hooks()) {
        printf("SKIP: no memory hooks\n");
        opal_finalize();
        return SKIP;
    }
    if (OPAL_SUCCESS != mca_base_framework_open(&opal_rcache_base_framework, 0)) {
        fprintf(stderr, "cannot open the rcache framework\n");
        return 1;
    }

    page = (size_t) getpagesize();
    memory = mmap(NULL, ALLOCATIONS * page, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANONYMOUS, -1,
                  0);
    if (MAP_FAILED == memory) {
        fprintf(stderr, "mmap failed\n");
        return 1;
    }
    opal_accelerator.get_address_range = test_get_address_range;
    opal_accelerator.get_buffer_id = test_get_buffer_id;

    /* cache registrations after they are released */
    opal_leave_pinned = 1;
    rcache = mca_rcache_base_module_create("grdma", NULL, &resources);
    if (NULL == rcache) {
        fprintf(stderr, "cannot create a grdma rcache\n");
        return 1;
    }

    /* one neighbor in use, the other one only cached */
    before = get(rcache, BEFORE, 0);
    after = get(rcache, AFTER, 0);
    put(rcache, after);
    temp = get(rcache, TEMP, 0);
    put(rcache, temp);

    ++buffer_ids[TEMP];
    count = registered;
    temp = get(rcache, TEMP, 0);
    failures += check("a reallocated buffer is registered again", count + 1 == registered);
    failures += check("an in-use neighbor stays valid",
                      !(before->flags & MCA_RCACHE_FLAGS_INVALID));
    count = registered;
    reg = get(rcache, AFTER, 0);
    failures += check("a cached neighbor stays cached", count == registered);
    put(rcache, reg);
    put(rcache, before);
    count = registered;
    before = get(rcache, BEFORE, 0);
    failures += check("a released neighbor stays cached", count == registered);
    put(rcache, before);

    /* the buffer is reallocated while a registration of it is still held. A
     * persistent request goes straight to the walk over the freed range. */
    ++buffer_ids[TEMP];
    reg = get(rcache, TEMP, MCA_RCACHE_FLAGS_PERSIST);
    failures += check("an in-use stale registration is retired",
                      NULL != reg && reg != temp && (temp->flags & MCA_RCACHE_FLAGS_INVALID));

    /* the retired registration stays in the tree until it is released. It
     * must not make a later walk retire the registrations made after it */
    again = get(rcache, TEMP, MCA_RCACHE_FLAGS_PERSIST);
    failures += check("a retired registration does not retire its replacement",
                      NULL != again && !(reg->flags & MCA_RCACHE_FLAGS_INVALID));
    put(rcache, again);
    put(rcache, reg);
    put(rcache, temp);

    (void) mca_rcache_base_module_destroy(rcache);
    munmap(memory, ALLOCATIONS * page);
    (void) mca_base_framework_close(&opal_rcache_base_framework);
    (void) mca_base_framework_close(&opal_memory_base_framework);
    opal_finalize();

    return 0 == failures ? 0 : 1;
}
