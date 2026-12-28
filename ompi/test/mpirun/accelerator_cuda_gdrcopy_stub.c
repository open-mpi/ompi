/* -*- Mode: C; c-basic-offset:4 ; indent-tabs-mode:nil -*- */
/*
 * Copyright (c) 2026      Amazon.com, Inc. or its affiliates.  All Rights reserved.
 * Copyright (c) 2026      NVIDIA Corporation.  All rights reserved.
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 * SPDX-License-Identifier: BSD-3-Clause-Open-MPI
 *
 * A GDRCopy library whose gdr_open fails, as it does on a node without
 * the gdrdrv driver.  Preloaded as libgdrapi.so.2 so that accelerator/cuda
 * finds it instead of the real one.
 */

#include <stddef.h>

void gdr_runtime_get_version(int *major, int *minor)
{
    *major = 2;
    *minor = 5;
}

void *gdr_open(void)
{
    return NULL;
}

int gdr_close(void *g)
{
    (void) g;
    return 0;
}

#define STUB(name) \
    int name(void) \
    { \
        return -1; \
    }
STUB(gdr_pin_buffer)
STUB(gdr_unpin_buffer)
STUB(gdr_get_info_v2)
STUB(gdr_map)
STUB(gdr_unmap)
STUB(gdr_copy_to_mapping)
STUB(gdr_copy_from_mapping)
