/* -*- Mode: C; c-basic-offset:4 ; indent-tabs-mode:nil -*- */
/*
 * Copyright (c) 2026      Jeffrey M. Squyres.  All rights reserved.
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 * SPDX-License-Identifier: BSD-3-Clause-Open-MPI
 */

/**
 * @file
 *
 * Translate MPI datatypes to Portals datatypes, for the Portals
 * collective and one-sided components.  Include portals4.h before this
 * file.  This file does not do that itself so that a unit test can use it
 * on systems that do not have Portals (see
 * ompi/test/general/datatype_kind.c).
 */

#ifndef OMPI_MTL_PORTALS4_DATATYPE_H
#define OMPI_MTL_PORTALS4_DATATYPE_H

#include "ompi_config.h"

#include <stdbool.h>

#include "ompi/datatype/ompi_datatype_kind.h"

/**
 * Get the Portals datatype for a predefined MPI datatype
 *
 * @returns false if there is none
 */
static inline bool ompi_mtl_portals4_get_datatype(const ompi_datatype_t *type,
                                                  ptl_datatype_t *ptl_type)
{
    size_t size;

    switch (ompi_datatype_get_kind(type, &size)) {
    case OMPI_DATATYPE_KIND_SIGNED:
        switch (size) {
        case 1:
            *ptl_type = PTL_INT8_T;
            return true;
        case 2:
            *ptl_type = PTL_INT16_T;
            return true;
        case 4:
            *ptl_type = PTL_INT32_T;
            return true;
        case 8:
            *ptl_type = PTL_INT64_T;
            return true;
        }
        break;

    case OMPI_DATATYPE_KIND_UNSIGNED:
        switch (size) {
        case 1:
            *ptl_type = PTL_UINT8_T;
            return true;
        case 2:
            *ptl_type = PTL_UINT16_T;
            return true;
        case 4:
            *ptl_type = PTL_UINT32_T;
            return true;
        case 8:
            *ptl_type = PTL_UINT64_T;
            return true;
        }
        break;

    case OMPI_DATATYPE_KIND_FLOAT:
        if (sizeof(float) == size) {
            *ptl_type = PTL_FLOAT;
            return true;
        } else if (sizeof(double) == size) {
            *ptl_type = PTL_DOUBLE;
            return true;
        } else if (sizeof(long double) == size) {
            *ptl_type = PTL_LONG_DOUBLE;
            return true;
        }
        break;

    case OMPI_DATATYPE_KIND_COMPLEX:
        if (2 * sizeof(float) == size) {
            *ptl_type = PTL_FLOAT_COMPLEX;
            return true;
        } else if (2 * sizeof(double) == size) {
            *ptl_type = PTL_DOUBLE_COMPLEX;
            return true;
        } else if (2 * sizeof(long double) == size) {
            *ptl_type = PTL_LONG_DOUBLE_COMPLEX;
            return true;
        }
        break;

    case OMPI_DATATYPE_KIND_OTHER:
        break;
    }

    return false;
}

#endif /* OMPI_MTL_PORTALS4_DATATYPE_H */
