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
 * Test reductions on all C integer types and some others.
 *
 * Components that give reductions to a network or to an external library
 * translate the MPI datatype to a type of that library.  A mistake there
 * silently gives wrong results.  Hence, try every operation that is valid
 * for each type (see MPI-5.0 section 6.9.2), and compare to what is
 * expected.  The expected results are computed here, without using MPI.
 *
 * Usage: reduce_op_types [datatype [operation]]
 *
 * For example, "reduce_op_types MPI_OFFSET MPI_MAX".  With an operation,
 * this does a single MPI_Allreduce.
 *
 * Every process prints its own number of errors, so that the reductions
 * that are tested are not needed to report the result.
 */

#include <mpi.h>

#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>

#define NUM_VALUES 7

static int rank, size;
static int num_checks = 0;
static int num_errors = 0;
static const char *only_type = NULL;
static const char *only_op = NULL;

/* C integer types allow logical operations; multi-language types do not */
enum { MULTI_LANGUAGE = 0, C_INTEGER = 1 };

static void check(bool ok, const char *function, const char *type, const char *op)
{
    ++num_checks;
    if (!ok) {
        ++num_errors;
        printf("FAIL: rank %d: %s of %s with %s: wrong result\n", rank, function, type, op);
    }
}

/* The values of each process are the same ones, in a different order */
#define TEST_OP(ctype, mpitype, op, expr)                                                     \
    do {                                                                                      \
        if (NULL != only_op && 0 != strcmp(only_op, #op)) {                                   \
            break;                                                                            \
        }                                                                                     \
        ctype in[NUM_VALUES], out[NUM_VALUES], expected[NUM_VALUES];                          \
        bool ok = true;                                                                       \
        for (int i = 0; i < NUM_VALUES; ++i) {                                                \
            in[i] = values[(i + rank) % NUM_VALUES];                                          \
            expected[i] = values[i];                                                          \
            for (int r = 1; r < size; ++r) {                                                  \
                const ctype a = expected[i], b = values[(i + r) % NUM_VALUES];                \
                expected[i] = (ctype) (expr);                                                 \
            }                                                                                 \
        }                                                                                     \
        /* make sure that the buffer does not have the expected result yet */                 \
        for (int i = 0; i < NUM_VALUES; ++i) {                                                \
            out[i] = (ctype) !expected[i];                                                    \
        }                                                                                     \
        MPI_Allreduce(in, out, NUM_VALUES, mpitype, op, MPI_COMM_WORLD);                      \
        for (int i = 0; i < NUM_VALUES; ++i) {                                                \
            ok = ok && expected[i] == out[i];                                                 \
        }                                                                                     \
        check(ok, "MPI_Allreduce", type_name, #op);                                           \
        if (NULL != only_op) {                                                                \
            break;                                                                            \
        }                                                                                     \
        /* again */                                                                           \
        for (int i = 0; i < NUM_VALUES; ++i) {                                                \
            out[i] = (ctype) !expected[i];                                                    \
        }                                                                                     \
        MPI_Reduce(in, out, NUM_VALUES, mpitype, op, 0, MPI_COMM_WORLD);                      \
        if (0 == rank) {                                                                      \
            ok = true;                                                                        \
            for (int i = 0; i < NUM_VALUES; ++i) {                                            \
                ok = ok && expected[i] == out[i];                                             \
            }                                                                                 \
            check(ok, "MPI_Reduce", type_name, #op);                                          \
        }                                                                                     \
    } while (0)

/* Compute sums and products as uintmax_t so that overflow is well defined */
#define TEST_INTEGER(ctype, mpitype, category)                                                \
    do {                                                                                      \
        /* -1 has all bits set: it is the largest value of an unsigned type.                  \
         * 256 and 255 show if a larger type is reduced as separate bytes. */                 \
        const ctype values[NUM_VALUES] = {(ctype) -1, 5,           0, (ctype) -7,             \
                                          12,         (ctype) 256, (ctype) 255};              \
        const char *type_name = #mpitype;                                                     \
        if (NULL != only_type && 0 != strcmp(only_type, type_name)) {                         \
            break;                                                                            \
        }                                                                                     \
        TEST_OP(ctype, mpitype, MPI_MAX, a > b ? a : b);                                      \
        TEST_OP(ctype, mpitype, MPI_MIN, a < b ? a : b);                                      \
        TEST_OP(ctype, mpitype, MPI_SUM, (uintmax_t) a + (uintmax_t) b);                      \
        TEST_OP(ctype, mpitype, MPI_PROD, (uintmax_t) a * (uintmax_t) b);                     \
        TEST_OP(ctype, mpitype, MPI_BAND, a & b);                                             \
        TEST_OP(ctype, mpitype, MPI_BOR, a | b);                                              \
        TEST_OP(ctype, mpitype, MPI_BXOR, a ^ b);                                             \
        if (C_INTEGER == (category)) {                                                        \
            TEST_OP(ctype, mpitype, MPI_LAND, a && b);                                        \
            TEST_OP(ctype, mpitype, MPI_LOR, a || b);                                         \
            TEST_OP(ctype, mpitype, MPI_LXOR, !a != !b);                                      \
        }                                                                                     \
    } while (0)

#define TEST_BYTE(ctype, mpitype)                                                             \
    do {                                                                                      \
        const ctype values[NUM_VALUES] = {0xff, 5, 0, 0xf9, 12, 1, 0x80};                     \
        const char *type_name = #mpitype;                                                     \
        if (NULL != only_type && 0 != strcmp(only_type, type_name)) {                         \
            break;                                                                            \
        }                                                                                     \
        TEST_OP(ctype, mpitype, MPI_BAND, a & b);                                             \
        TEST_OP(ctype, mpitype, MPI_BOR, a | b);                                              \
        TEST_OP(ctype, mpitype, MPI_BXOR, a ^ b);                                             \
    } while (0)

#define TEST_LOGICAL(ctype, mpitype)                                                          \
    do {                                                                                      \
        const ctype values[NUM_VALUES] = {1, 1, 0, 1, 0, 0, 1};                               \
        const char *type_name = #mpitype;                                                     \
        if (NULL != only_type && 0 != strcmp(only_type, type_name)) {                         \
            break;                                                                            \
        }                                                                                     \
        TEST_OP(ctype, mpitype, MPI_LAND, a && b);                                            \
        TEST_OP(ctype, mpitype, MPI_LOR, a || b);                                             \
        TEST_OP(ctype, mpitype, MPI_LXOR, !a != !b);                                          \
    } while (0)

/* The results are exact for a reasonable number of processes */
#define TEST_REAL(ctype, mpitype)                                                             \
    do {                                                                                      \
        const ctype values[NUM_VALUES] = {-1, 5, 0, -7.5, 12, 256, 255};                      \
        const char *type_name = #mpitype;                                                     \
        if (NULL != only_type && 0 != strcmp(only_type, type_name)) {                         \
            break;                                                                            \
        }                                                                                     \
        TEST_OP(ctype, mpitype, MPI_MAX, a > b ? a : b);                                      \
        TEST_OP(ctype, mpitype, MPI_MIN, a < b ? a : b);                                      \
        TEST_OP(ctype, mpitype, MPI_SUM, a + b);                                              \
        TEST_OP(ctype, mpitype, MPI_PROD, a * b);                                             \
    } while (0)

int main(int argc, char *argv[])
{
    MPI_Init(&argc, &argv);
    MPI_Comm_rank(MPI_COMM_WORLD, &rank);
    MPI_Comm_size(MPI_COMM_WORLD, &size);
    if (size < 2) {
        fprintf(stderr, "This test needs at least 2 processes\n");
        MPI_Abort(MPI_COMM_WORLD, 1);
    }
    if (argc > 1) {
        only_type = argv[1];
    }
    if (argc > 2) {
        only_op = argv[2];
    }

    TEST_INTEGER(signed char, MPI_SIGNED_CHAR, C_INTEGER);
    TEST_INTEGER(unsigned char, MPI_UNSIGNED_CHAR, C_INTEGER);
    TEST_INTEGER(short, MPI_SHORT, C_INTEGER);
    TEST_INTEGER(unsigned short, MPI_UNSIGNED_SHORT, C_INTEGER);
    TEST_INTEGER(int, MPI_INT, C_INTEGER);
    TEST_INTEGER(unsigned int, MPI_UNSIGNED, C_INTEGER);
    TEST_INTEGER(long, MPI_LONG, C_INTEGER);
    TEST_INTEGER(unsigned long, MPI_UNSIGNED_LONG, C_INTEGER);
    TEST_INTEGER(long long, MPI_LONG_LONG, C_INTEGER);
    TEST_INTEGER(unsigned long long, MPI_UNSIGNED_LONG_LONG, C_INTEGER);
    TEST_INTEGER(int8_t, MPI_INT8_T, C_INTEGER);
    TEST_INTEGER(uint8_t, MPI_UINT8_T, C_INTEGER);
    TEST_INTEGER(int16_t, MPI_INT16_T, C_INTEGER);
    TEST_INTEGER(uint16_t, MPI_UINT16_T, C_INTEGER);
    TEST_INTEGER(int32_t, MPI_INT32_T, C_INTEGER);
    TEST_INTEGER(uint32_t, MPI_UINT32_T, C_INTEGER);
    TEST_INTEGER(int64_t, MPI_INT64_T, C_INTEGER);
    TEST_INTEGER(uint64_t, MPI_UINT64_T, C_INTEGER);
    TEST_INTEGER(MPI_Aint, MPI_AINT, MULTI_LANGUAGE);
    TEST_INTEGER(MPI_Offset, MPI_OFFSET, MULTI_LANGUAGE);
    TEST_INTEGER(MPI_Count, MPI_COUNT, MULTI_LANGUAGE);
    TEST_BYTE(unsigned char, MPI_BYTE);
    TEST_LOGICAL(bool, MPI_C_BOOL);

    /* Fortran integers are signed, and do not allow logical operations */
    MPI_Datatype f90_integer_r2;
    MPI_Type_create_f90_integer(2, &f90_integer_r2);
    TEST_INTEGER(signed char, f90_integer_r2, MULTI_LANGUAGE);

    TEST_REAL(float, MPI_FLOAT);
    TEST_REAL(double, MPI_DOUBLE);
    TEST_REAL(long double, MPI_LONG_DOUBLE);

    /* This also catches a wrong argument */
    const bool ok = 0 == num_errors && 0 < num_checks;
    printf("%s: rank %d: %d checks, %d errors\n", ok ? "PASS" : "FAIL", rank, num_checks,
           num_errors);
    fflush(stdout);

    MPI_Finalize();
    return ok ? 0 : 1;
}
