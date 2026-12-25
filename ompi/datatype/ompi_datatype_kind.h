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
 * Describe a predefined datatype by its kind (e.g., signed integer) and
 * size.  Components that give reductions to a network or to an external
 * library need this to choose the matching type of that library.  Using
 * this is safer than listing the MPI datatypes one by one: many of them
 * have the same representation, and the sizes of some depend on the
 * platform or on the Fortran compiler.
 */

#ifndef OMPI_DATATYPE_KIND_H
#define OMPI_DATATYPE_KIND_H

#include "ompi_config.h"

#include <float.h>
#include <stdbool.h>
#include <stddef.h>

#include "ompi/datatype/ompi_datatype.h"
#include "ompi/datatype/ompi_datatype_internal.h"
#include "opal/datatype/opal_datatype_internal.h"

typedef enum {
    /** anything that is not one of the kinds below: characters, logical
     * types, pairs such as MPI_2INT, floating point types that are not known
     * to match a C type, unavailable types, and derived datatypes */
    OMPI_DATATYPE_KIND_OTHER,
    /** signed integer */
    OMPI_DATATYPE_KIND_SIGNED,
    /** unsigned integer, and MPI_BYTE */
    OMPI_DATATYPE_KIND_UNSIGNED,
    /** same representation as C float, double, or long double */
    OMPI_DATATYPE_KIND_FLOAT,
    /** two values of OMPI_DATATYPE_KIND_FLOAT */
    OMPI_DATATYPE_KIND_COMPLEX,
} ompi_datatype_kind_t;

/* Check whether a real number, or each half of a complex number, has the
 * same representation as a C type.  Fortran reals that are larger than a
 * double are usually quad precision, but long double can be something else
 * (e.g., on x86_64).  Hence, only accept them if long double is quad
 * precision.  This is conservative: it may reject a type that does match
 * (e.g., on some PowerPC systems). */
static inline bool ompi_datatype_real_matches_c(const ompi_datatype_t *type, size_t real_size)
{
    const bool is_fortran = OMPI_DATATYPE_FLAG_DATA_FORTRAN
                            == (type->super.flags & OMPI_DATATYPE_FLAG_DATA_LANGUAGE);

    return sizeof(double) >= real_size || !is_fortran || 113 == LDBL_MANT_DIG;
}

/**
 * Get the kind and size of a predefined datatype
 *
 * @param[in]  type  datatype, may be NULL
 * @param[out] size  size of one element in bytes, if the kind is not
 *                   OMPI_DATATYPE_KIND_OTHER
 */
static inline ompi_datatype_kind_t ompi_datatype_get_kind(const ompi_datatype_t *type,
                                                          size_t *size)
{
    if (NULL == type || !ompi_datatype_is_predefined(type)) {
        return OMPI_DATATYPE_KIND_OTHER;
    }

    *size = type->super.size;

    switch (type->super.id) {
    case OPAL_DATATYPE_INT1:
    case OPAL_DATATYPE_INT2:
    case OPAL_DATATYPE_INT4:
    case OPAL_DATATYPE_INT8:
    case OPAL_DATATYPE_INT16:
    case OPAL_DATATYPE_LONG:
        /* character and logical types also use these, but are not integers */
        return OMPI_DATATYPE_FLAG_DATA_INT == (type->super.flags & OMPI_DATATYPE_FLAG_DATA_TYPE)
                   ? OMPI_DATATYPE_KIND_SIGNED
                   : OMPI_DATATYPE_KIND_OTHER;

    case OPAL_DATATYPE_UINT1:
    case OPAL_DATATYPE_UINT2:
    case OPAL_DATATYPE_UINT4:
    case OPAL_DATATYPE_UINT8:
    case OPAL_DATATYPE_UINT16:
    case OPAL_DATATYPE_UNSIGNED_LONG:
        return OMPI_DATATYPE_FLAG_DATA_INT == (type->super.flags & OMPI_DATATYPE_FLAG_DATA_TYPE)
                   ? OMPI_DATATYPE_KIND_UNSIGNED
                   : OMPI_DATATYPE_KIND_OTHER;

    case OPAL_DATATYPE_FLOAT4:
    case OPAL_DATATYPE_FLOAT8:
        return OMPI_DATATYPE_KIND_FLOAT;

    case OPAL_DATATYPE_FLOAT12:
    case OPAL_DATATYPE_FLOAT16:
        return ompi_datatype_real_matches_c(type, type->super.size) ? OMPI_DATATYPE_KIND_FLOAT
                                                                    : OMPI_DATATYPE_KIND_OTHER;

    case OPAL_DATATYPE_FLOAT_COMPLEX:
    case OPAL_DATATYPE_DOUBLE_COMPLEX:
    case OPAL_DATATYPE_LONG_DOUBLE_COMPLEX:
    case OPAL_DATATYPE_FLOAT128_COMPLEX:
        return ompi_datatype_real_matches_c(type, type->super.size / 2)
                   ? OMPI_DATATYPE_KIND_COMPLEX
                   : OMPI_DATATYPE_KIND_OTHER;

    default:
        return OMPI_DATATYPE_KIND_OTHER;
    }
}

#endif /* OMPI_DATATYPE_KIND_H */
