/*
 * Copyright (c) 2026      NVIDIA CORPORATION & AFFILIATES. All rights reserved.
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 */

#ifndef PML_UCX_DETECT_H
#define PML_UCX_DETECT_H

#include "ompi_config.h"
#include <stdbool.h>

typedef enum {
    PML_UCX_REUSE_UNKNOWN,
    PML_UCX_REUSE_ALLTOALL,
    PML_UCX_REUSE_CANDIDATE,
    PML_UCX_REUSE_MIXED
} mca_pml_ucx_reuse_result_t;

mca_pml_ucx_reuse_result_t mca_pml_ucx_detect_reuse_dest(void);

#endif
