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

/*
 * Unit test for ompi_datatype_get_kind(), and for the translation from MPI
 * to Portals datatypes that is built on it.  Compare both to the C types
 * that the MPI standard specifies.  This does not need the Portals
 * library.
 */

#include "ompi_config.h"

#include <float.h>
#include <stdint.h>

#include "support.h"

#include "ompi/datatype/ompi_datatype.h"
#include "ompi/datatype/ompi_datatype_kind.h"

/* Stand-ins for portals4.h, which must come before
 * mtl_portals4_datatype.h.  As in the real header, a valid type is 0. */
typedef enum {
    PTL_INT8_T,
    PTL_UINT8_T,
    PTL_INT16_T,
    PTL_UINT16_T,
    PTL_INT32_T,
    PTL_UINT32_T,
    PTL_INT64_T,
    PTL_UINT64_T,
    PTL_FLOAT,
    PTL_FLOAT_COMPLEX,
    PTL_DOUBLE,
    PTL_DOUBLE_COMPLEX,
    PTL_LONG_DOUBLE,
    PTL_LONG_DOUBLE_COMPLEX,
} ptl_datatype_t;
#include "ompi/mca/mtl/portals4/mtl_portals4_datatype.h"

#include "mpi.h"

static void check(bool ok, const char *type, const char *what)
{
    if (ok) {
        test_success();
    } else {
        char msg[256];
        snprintf(msg, sizeof(msg), "%s: %s", type, what);
        test_failure(msg);
    }
}

static void check_type(const char *name, MPI_Datatype type, ompi_datatype_kind_t kind,
                       size_t size, bool has_ptl_type, ptl_datatype_t expected_ptl_type)
{
    size_t actual_size = 0;
    ptl_datatype_t ptl_type = PTL_INT8_T;

    check(kind == ompi_datatype_get_kind(type, &actual_size), name, "wrong kind");
    if (OMPI_DATATYPE_KIND_OTHER != kind) {
        check(size == actual_size, name, "wrong size");
    }

    const bool found = ompi_mtl_portals4_get_datatype(type, &ptl_type);
    check(has_ptl_type == found, name, "unexpected choice of whether Portals supports it");
    if (has_ptl_type && found) {
        check(expected_ptl_type == ptl_type, name, "wrong Portals datatype");
    }
}

static void check_integer(const char *name, MPI_Datatype type, bool is_signed, size_t size)
{
    const ompi_datatype_kind_t kind = is_signed ? OMPI_DATATYPE_KIND_SIGNED
                                                : OMPI_DATATYPE_KIND_UNSIGNED;

    switch (size) {
    case 1:
        check_type(name, type, kind, size, true, is_signed ? PTL_INT8_T : PTL_UINT8_T);
        break;
    case 2:
        check_type(name, type, kind, size, true, is_signed ? PTL_INT16_T : PTL_UINT16_T);
        break;
    case 4:
        check_type(name, type, kind, size, true, is_signed ? PTL_INT32_T : PTL_UINT32_T);
        break;
    case 8:
        check_type(name, type, kind, size, true, is_signed ? PTL_INT64_T : PTL_UINT64_T);
        break;
    default:
        check_type(name, type, kind, size, false, PTL_INT8_T);
        break;
    }
}

static void check_real(const char *name, MPI_Datatype type, size_t size)
{
    const ptl_datatype_t expected = sizeof(float) == size    ? PTL_FLOAT
                                    : sizeof(double) == size ? PTL_DOUBLE
                                                             : PTL_LONG_DOUBLE;
    check_type(name, type, OMPI_DATATYPE_KIND_FLOAT, size, true, expected);
}

static void check_complex(const char *name, MPI_Datatype type, size_t real_size)
{
    const ptl_datatype_t expected = sizeof(float) == real_size    ? PTL_FLOAT_COMPLEX
                                    : sizeof(double) == real_size ? PTL_DOUBLE_COMPLEX
                                                                  : PTL_LONG_DOUBLE_COMPLEX;
    check_type(name, type, OMPI_DATATYPE_KIND_COMPLEX, 2 * real_size, true, expected);
}

/* Converting -1 to an unsigned type gives its largest value */
#define INTEGER(mpitype, ctype) \
    check_integer(#mpitype, mpitype, (ctype) -1 < (ctype) 1, sizeof(ctype))
#define FORTRAN_INTEGER(mpitype, size) check_integer(#mpitype, mpitype, true, size)
#define REAL(mpitype, size) check_real(#mpitype, mpitype, size)
#define COMPLEX(mpitype, real_size) check_complex(#mpitype, mpitype, real_size)
#define OTHER(mpitype) \
    check_type(#mpitype, mpitype, OMPI_DATATYPE_KIND_OTHER, 0, false, PTL_INT8_T)

/* A Fortran compiler can have quad precision types, also as the default
 * types.  Those match a C type only if long double is quad precision. */
#define MATCHES_C(real_size) (sizeof(double) >= (real_size) || 113 == LDBL_MANT_DIG)
#define FORTRAN_REAL(mpitype, size) \
    do {                            \
        if (MATCHES_C(size)) {      \
            REAL(mpitype, size);    \
        } else {                    \
            OTHER(mpitype);         \
        }                           \
    } while (0)
#define FORTRAN_COMPLEX(mpitype, real_size) \
    do {                                    \
        if (MATCHES_C(real_size)) {         \
            COMPLEX(mpitype, real_size);    \
        } else {                            \
            OTHER(mpitype);                 \
        }                                   \
    } while (0)

static void test_c_types(void)
{
    INTEGER(MPI_SIGNED_CHAR, signed char);
    INTEGER(MPI_UNSIGNED_CHAR, unsigned char);
    INTEGER(MPI_SHORT, short);
    INTEGER(MPI_UNSIGNED_SHORT, unsigned short);
    INTEGER(MPI_INT, int);
    INTEGER(MPI_UNSIGNED, unsigned int);
    INTEGER(MPI_LONG, long);
    INTEGER(MPI_UNSIGNED_LONG, unsigned long);
    INTEGER(MPI_LONG_LONG, long long);
    INTEGER(MPI_LONG_LONG_INT, long long);
    INTEGER(MPI_UNSIGNED_LONG_LONG, unsigned long long);
    INTEGER(MPI_INT8_T, int8_t);
    INTEGER(MPI_UINT8_T, uint8_t);
    INTEGER(MPI_INT16_T, int16_t);
    INTEGER(MPI_UINT16_T, uint16_t);
    INTEGER(MPI_INT32_T, int32_t);
    INTEGER(MPI_UINT32_T, uint32_t);
    INTEGER(MPI_INT64_T, int64_t);
    INTEGER(MPI_UINT64_T, uint64_t);
    INTEGER(MPI_AINT, MPI_Aint);
    INTEGER(MPI_OFFSET, MPI_Offset);
    INTEGER(MPI_COUNT, MPI_Count);
    INTEGER(MPI_BYTE, unsigned char);

    REAL(MPI_FLOAT, sizeof(float));
    REAL(MPI_DOUBLE, sizeof(double));
    REAL(MPI_LONG_DOUBLE, sizeof(long double));

    COMPLEX(MPI_C_COMPLEX, sizeof(float));
    COMPLEX(MPI_C_FLOAT_COMPLEX, sizeof(float));
    COMPLEX(MPI_C_DOUBLE_COMPLEX, sizeof(double));
    COMPLEX(MPI_C_LONG_DOUBLE_COMPLEX, sizeof(long double));
    COMPLEX(MPI_CXX_FLOAT_COMPLEX, sizeof(float));
    COMPLEX(MPI_CXX_DOUBLE_COMPLEX, sizeof(double));
    COMPLEX(MPI_CXX_LONG_DOUBLE_COMPLEX, sizeof(long double));

    OTHER(MPI_CHAR);
    OTHER(MPI_WCHAR);
    OTHER(MPI_C_BOOL);
    OTHER(MPI_CXX_BOOL);
    OTHER(MPI_PACKED);
    OTHER(MPI_FLOAT_INT);
    OTHER(MPI_DOUBLE_INT);
    OTHER(MPI_LONG_INT);
    OTHER(MPI_2INT);
    OTHER(MPI_SHORT_INT);
    OTHER(MPI_LONG_DOUBLE_INT);
    OTHER(MPI_DATATYPE_NULL);
}

static void test_fortran_types(void)
{
    /* The sizes are 0 if there is no Fortran compiler */
#if OMPI_SIZEOF_FORTRAN_INTEGER > 0
    FORTRAN_INTEGER(MPI_INTEGER, OMPI_SIZEOF_FORTRAN_INTEGER);
    FORTRAN_REAL(MPI_REAL, OMPI_SIZEOF_FORTRAN_REAL);
    FORTRAN_REAL(MPI_DOUBLE_PRECISION, OMPI_SIZEOF_FORTRAN_DOUBLE_PRECISION);
#endif
#if OMPI_HAVE_FORTRAN_COMPLEX
    FORTRAN_COMPLEX(MPI_COMPLEX, OMPI_SIZEOF_FORTRAN_REAL);
#endif
#if OMPI_HAVE_FORTRAN_DOUBLE_COMPLEX
    FORTRAN_COMPLEX(MPI_DOUBLE_COMPLEX, OMPI_SIZEOF_FORTRAN_DOUBLE_PRECISION);
#endif
#if OMPI_HAVE_FORTRAN_INTEGER1
    FORTRAN_INTEGER(MPI_INTEGER1, 1);
#endif
#if OMPI_HAVE_FORTRAN_INTEGER2
    FORTRAN_INTEGER(MPI_INTEGER2, 2);
#endif
#if OMPI_HAVE_FORTRAN_INTEGER4
    FORTRAN_INTEGER(MPI_INTEGER4, 4);
#endif
#if OMPI_HAVE_FORTRAN_INTEGER8
    FORTRAN_INTEGER(MPI_INTEGER8, 8);
#endif
#if OMPI_HAVE_FORTRAN_REAL4
    REAL(MPI_REAL4, 4);
#endif
#if OMPI_HAVE_FORTRAN_REAL8
    REAL(MPI_REAL8, 8);
#endif
#if OMPI_HAVE_FORTRAN_REAL16
    FORTRAN_REAL(MPI_REAL16, 16);
#endif
#if OMPI_HAVE_FORTRAN_COMPLEX32
    FORTRAN_COMPLEX(MPI_COMPLEX32, 16);
#endif
#if OMPI_HAVE_FORTRAN_INTEGER16
    FORTRAN_INTEGER(MPI_INTEGER16, 16);
#endif
#if OMPI_HAVE_FORTRAN_COMPLEX8
    COMPLEX(MPI_COMPLEX8, 4);
#endif
#if OMPI_HAVE_FORTRAN_COMPLEX16
    COMPLEX(MPI_COMPLEX16, 8);
#endif
#if OMPI_HAVE_FORTRAN_REAL2
    OTHER(MPI_REAL2);
#endif
#if OMPI_HAVE_FORTRAN_COMPLEX4
    OTHER(MPI_COMPLEX4);
#endif
#if OMPI_HAVE_FORTRAN_LOGICAL16
    OTHER(MPI_LOGICAL16);
#endif
#if OMPI_HAVE_FORTRAN_LOGICAL1
    OTHER(MPI_LOGICAL1);
#endif
#if OMPI_HAVE_FORTRAN_LOGICAL2
    OTHER(MPI_LOGICAL2);
#endif
#if OMPI_HAVE_FORTRAN_LOGICAL4
    OTHER(MPI_LOGICAL4);
#endif
#if OMPI_HAVE_FORTRAN_LOGICAL8
    OTHER(MPI_LOGICAL8);
#endif

    OTHER(MPI_LOGICAL);
    OTHER(MPI_CHARACTER);
    OTHER(MPI_2REAL);
    OTHER(MPI_2DOUBLE_PRECISION);
    OTHER(MPI_2INTEGER);
}

static void test_derived_types(void)
{
    MPI_Datatype type;

    MPI_Type_contiguous(2, MPI_INT, &type);
    MPI_Type_commit(&type);
    check_type("derived datatype", type, OMPI_DATATYPE_KIND_OTHER, 0, false, PTL_INT8_T);
    MPI_Type_free(&type);

    MPI_Type_dup(MPI_INT, &type);
    check_type("MPI_Type_dup", type, OMPI_DATATYPE_KIND_OTHER, 0, false, PTL_INT8_T);
    MPI_Type_free(&type);

    /* These are predefined datatypes, and must not be freed */
    MPI_Type_create_f90_integer(2, &type);
    check_integer("MPI_Type_create_f90_integer(2)", type, true, 1);
    MPI_Type_create_f90_integer(4, &type);
    check_integer("MPI_Type_create_f90_integer(4)", type, true, 2);
    MPI_Type_create_f90_integer(9, &type);
    check_integer("MPI_Type_create_f90_integer(9)", type, true, 4);
    MPI_Type_create_f90_integer(18, &type);
    check_integer("MPI_Type_create_f90_integer(18)", type, true, 8);
    MPI_Type_create_f90_real(FLT_DIG, MPI_UNDEFINED, &type);
    check_real("MPI_Type_create_f90_real(FLT_DIG)", type, sizeof(float));
    MPI_Type_create_f90_real(DBL_DIG, MPI_UNDEFINED, &type);
    check_real("MPI_Type_create_f90_real(DBL_DIG)", type, sizeof(double));
#if OMPI_HAVE_FORTRAN_DOUBLE_COMPLEX && OMPI_SIZEOF_FORTRAN_DOUBLE_PRECISION == SIZEOF_DOUBLE
    /* This uses the Fortran types */
    MPI_Type_create_f90_complex(DBL_DIG, MPI_UNDEFINED, &type);
    check_complex("MPI_Type_create_f90_complex(DBL_DIG)", type, sizeof(double));
#endif

    /* osc/portals4 can pass NULL */
    check_type("NULL", NULL, OMPI_DATATYPE_KIND_OTHER, 0, false, PTL_INT8_T);
}

int main(int argc, char *argv[])
{
    test_init("datatype kinds");

    int rc = MPI_Init(&argc, &argv);
    test_verify("MPI_Init succeeds", MPI_SUCCESS == rc);

    test_c_types();
    test_fortran_types();
    test_derived_types();

    int r = test_finalize();
    MPI_Finalize();
    return r;
}
