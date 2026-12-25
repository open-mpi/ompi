/* -*- Mode: C; c-basic-offset:4 ; indent-tabs-mode:nil -*- */
/*
 * Copyright (c) 2026      Jeffrey M. Squyres.  All rights reserved.
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 * SPDX-License-Identifier: BSD-3-Clause-Open-MPI
 *
 * Predefined operations on predefined types through MPI_Accumulate,
 * MPI_Get_accumulate, MPI_Fetch_and_op, and MPI_Compare_and_swap.
 * This also checks that data after a fetched result is not overwritten.
 *
 * One-sided components may hand these operations to a network instead
 * of using Open MPI's own reduction functions, so they have to describe
 * both the operation and the datatype to that network correctly.  Two
 * ways to get that wrong are:
 *
 * - comparing unsigned values as signed ones (or vice versa) in MPI_MAX
 *   and MPI_MIN, which only matters if the top bit of a value is set;
 * - using an operation that the network does not support, in which case
 *   the target may silently be left unchanged.
 *
 * Hence, try every operation that is valid for each type (see MPI-5.0
 * sections 6.9.2 and 12.3.4) on values with and without the top bit set.
 * The expected results are computed here, without using MPI.
 *
 * The window is made with MPI_Win_create because windows made with
 * MPI_Win_allocate on a single node are in shared memory, where the
 * network is not used.
 */

#include <mpi.h>

#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>

/* The origin is rank 0 and the target is rank 1 */
#define ORIGIN 0
#define TARGET 1

#define NUM_PAIRS 5

static int rank;
static int num_checks = 0;
static int num_errors = 0;

/* C integer types allow logical operations; multi-language types do not */
enum { MULTI_LANGUAGE = 0, C_INTEGER = 1 };

enum method {
    ACCUMULATE,
    ACCUMULATE_ALL,
    GET_ACCUMULATE,
    GET_ACCUMULATE_ALL,
    FETCH_AND_OP,
    NUM_METHODS
};
static const char *method_names[] = {"MPI_Accumulate", "MPI_Accumulate (count>1)",
                                     "MPI_Get_accumulate", "MPI_Get_accumulate (count>1)",
                                     "MPI_Fetch_and_op"};

static void check(bool ok, const char *type, const char *op, const char *method, const char *what)
{
    ++num_checks;
    if (!ok) {
        ++num_errors;
        printf("FAIL: %s of %s with %s: wrong %s\n", method, type, op, what);
    }
}

/* Run one operation, and compare the target buffer (and for the fetching
 * methods, the fetched values) to what is expected. */
#define TEST_OP(ctype, mpitype, op, expr)                                                     \
    do {                                                                                      \
        for (int method = 0; method < NUM_METHODS; ++method) {                                \
            const bool all = ACCUMULATE_ALL == method || GET_ACCUMULATE_ALL == method;        \
            const bool fetch = ACCUMULATE != method && ACCUMULATE_ALL != method;              \
            const int count = all ? NUM_PAIRS : 1;                                            \
            const bool no_op = MPI_NO_OP == op;                                               \
            if (no_op && !fetch) {                                                            \
                continue; /* not allowed */                                                   \
            }                                                                                 \
            for (int first = 0; first + count <= NUM_PAIRS; ++first) {                        \
                ctype fetched[NUM_PAIRS] = {0};                                               \
                memcpy(window, target, sizeof(target));                                       \
                MPI_Win_fence(0, win);                                                        \
                if (ORIGIN == rank) {                                                         \
                    if (FETCH_AND_OP == method) {                                             \
                        MPI_Fetch_and_op(&origin[first], fetched, mpitype, TARGET, first, op, \
                                         win);                                                \
                    } else if (fetch) {                                                       \
                        /* MPI_NO_OP ignores the origin buffer */                             \
                        MPI_Get_accumulate(no_op ? NULL : &origin[first], count, mpitype,     \
                                           fetched, count,                                    \
                                           mpitype, TARGET, first, count, mpitype, op, win);  \
                    } else {                                                                  \
                        MPI_Accumulate(&origin[first], count, mpitype, TARGET, first, count,  \
                                       mpitype, op, win);                                     \
                    }                                                                         \
                }                                                                             \
                MPI_Win_fence(0, win);                                                        \
                if (ORIGIN == rank && fetch) {                                                \
                    check(0 == memcmp(fetched, &target[first], count * sizeof(ctype)),        \
                          type_name, #op, method_names[method], "fetched value");             \
                    const ctype untouched[NUM_PAIRS] = {0};                                   \
                    check(0 == memcmp(&fetched[count], untouched,                             \
                                      (NUM_PAIRS - count) * sizeof(ctype)),                   \
                          type_name, #op, method_names[method], "data after the result");     \
                }                                                                             \
                bool ok = true;                                                               \
                for (int i = 0; i < NUM_PAIRS; ++i) {                                         \
                    const ctype a = origin[i], b = target[i];                                 \
                    (void) a; /* MPI_NO_OP does not use it */                                 \
                    const bool updated = TARGET == rank && i >= first && i < first + count;   \
                    const ctype expected = updated ? (ctype) (expr) : b;                      \
                    ok = ok && expected == window[i];                                         \
                }                                                                             \
                check(ok, type_name, #op, method_names[method], "result");                    \
            }                                                                                 \
        }                                                                                     \
    } while (0)

/* Compare-and-swap with a value that matches the target, and with one that
 * does not */
#define TEST_CAS(ctype, mpitype)                                                              \
    do {                                                                                      \
        for (int i = 0; i < NUM_PAIRS; ++i) {                                                 \
            for (int match = 0; match < 2; ++match) {                                         \
                const ctype compare = match ? target[i] : origin[i];                          \
                ctype fetched[2] = {0};                                                       \
                memcpy(window, target, sizeof(target));                                       \
                MPI_Win_fence(0, win);                                                        \
                if (ORIGIN == rank) {                                                         \
                    MPI_Compare_and_swap(&origin[i], &compare, fetched, mpitype, TARGET, i,  \
                                         win);                                                \
                }                                                                             \
                MPI_Win_fence(0, win);                                                        \
                if (ORIGIN == rank) {                                                         \
                    check(target[i] == fetched[0], type_name, "compare-and-swap",             \
                          "MPI_Compare_and_swap", "fetched value");                           \
                    check(0 == fetched[1], type_name, "compare-and-swap",                     \
                          "MPI_Compare_and_swap", "data after the result");                   \
                }                                                                             \
                bool ok = true;                                                               \
                for (int j = 0; j < NUM_PAIRS; ++j) {                                         \
                    const bool updated = TARGET == rank && j == i && match;                   \
                    ok = ok && (updated ? origin[j] : target[j]) == window[j];                \
                }                                                                             \
                check(ok, type_name, "compare-and-swap", "MPI_Compare_and_swap", "result");   \
            }                                                                                 \
        }                                                                                     \
    } while (0)

/* These use the variables of the macros below.  MPI_REPLACE and MPI_NO_OP are
 * valid for all types. */
#define CREATE_WINDOW(ctype)                                                                  \
    do {                                                                                      \
        MPI_Win_create(window, sizeof(window), sizeof(ctype), MPI_INFO_NULL, MPI_COMM_WORLD,  \
                       &win);                                                                 \
    } while (0)

#define TEST_ANY(ctype, mpitype)                                                              \
    do {                                                                                      \
        TEST_OP(ctype, mpitype, MPI_REPLACE, a);                                              \
        TEST_OP(ctype, mpitype, MPI_NO_OP, b);                                                \
    } while (0)

#define TEST_ARITHMETIC(ctype, mpitype, wide)                                                 \
    do {                                                                                      \
        TEST_OP(ctype, mpitype, MPI_MAX, a > b ? a : b);                                      \
        TEST_OP(ctype, mpitype, MPI_MIN, a < b ? a : b);                                      \
        TEST_OP(ctype, mpitype, MPI_SUM, (wide) a + (wide) b);                                \
        TEST_OP(ctype, mpitype, MPI_PROD, (wide) a * (wide) b);                               \
    } while (0)

#define TEST_BITWISE(ctype, mpitype)                                                          \
    do {                                                                                      \
        TEST_OP(ctype, mpitype, MPI_BAND, a & b);                                             \
        TEST_OP(ctype, mpitype, MPI_BOR, a | b);                                              \
        TEST_OP(ctype, mpitype, MPI_BXOR, a ^ b);                                             \
    } while (0)

#define TEST_LOGICAL(ctype, mpitype)                                                          \
    do {                                                                                      \
        TEST_OP(ctype, mpitype, MPI_LAND, a && b);                                            \
        TEST_OP(ctype, mpitype, MPI_LOR, a || b);                                             \
        TEST_OP(ctype, mpitype, MPI_LXOR, !a != !b);                                          \
    } while (0)

/* -1 has all bits set: it is the largest value of an unsigned type */
#define TEST_INTEGER(ctype, mpitype, category)                                                \
    do {                                                                                      \
        const ctype origin[NUM_PAIRS] = {(ctype) -1, 5, 0, (ctype) -7, 12};                   \
        const ctype target[NUM_PAIRS] = {5, (ctype) -1, 3, (ctype) -2, 10};                   \
        const char *type_name = #mpitype;                                                     \
        ctype window[NUM_PAIRS];                                                              \
        MPI_Win win;                                                                          \
        CREATE_WINDOW(ctype);                                                                 \
        TEST_ANY(ctype, mpitype);                                                             \
        /* use uintmax_t so that overflow is well defined */                                  \
        TEST_ARITHMETIC(ctype, mpitype, uintmax_t);                                           \
        TEST_BITWISE(ctype, mpitype);                                                         \
        if (C_INTEGER == (category)) {                                                        \
            TEST_LOGICAL(ctype, mpitype);                                                     \
        }                                                                                     \
        TEST_CAS(ctype, mpitype);                                                             \
        MPI_Win_free(&win);                                                                   \
    } while (0)

#define TEST_BYTE(ctype, mpitype)                                                             \
    do {                                                                                      \
        const ctype origin[NUM_PAIRS] = {0xff, 5, 0, 0xf9, 12};                               \
        const ctype target[NUM_PAIRS] = {5, 0xff, 3, 0xfe, 10};                               \
        const char *type_name = #mpitype;                                                     \
        ctype window[NUM_PAIRS];                                                              \
        MPI_Win win;                                                                          \
        CREATE_WINDOW(ctype);                                                                 \
        TEST_ANY(ctype, mpitype);                                                             \
        TEST_BITWISE(ctype, mpitype);                                                         \
        TEST_CAS(ctype, mpitype);                                                             \
        MPI_Win_free(&win);                                                                   \
    } while (0)

#define TEST_BOOL(ctype, mpitype)                                                             \
    do {                                                                                      \
        const ctype origin[NUM_PAIRS] = {1, 1, 0, 0, 1};                                      \
        const ctype target[NUM_PAIRS] = {1, 0, 1, 0, 0};                                      \
        const char *type_name = #mpitype;                                                     \
        ctype window[NUM_PAIRS];                                                              \
        MPI_Win win;                                                                          \
        CREATE_WINDOW(ctype);                                                                 \
        TEST_ANY(ctype, mpitype);                                                             \
        TEST_LOGICAL(ctype, mpitype);                                                         \
        TEST_CAS(ctype, mpitype);                                                             \
        MPI_Win_free(&win);                                                                   \
    } while (0)

/* The results are exact.  MPI_Compare_and_swap does not allow these types. */
#define TEST_REAL(ctype, mpitype)                                                             \
    do {                                                                                      \
        const ctype origin[NUM_PAIRS] = {-1, 5, 0, -7.5, 12};                                 \
        const ctype target[NUM_PAIRS] = {5, -1, 3, -2, 10};                                   \
        const char *type_name = #mpitype;                                                     \
        ctype window[NUM_PAIRS];                                                              \
        MPI_Win win;                                                                          \
        CREATE_WINDOW(ctype);                                                                 \
        TEST_ANY(ctype, mpitype);                                                             \
        TEST_ARITHMETIC(ctype, mpitype, ctype);                                               \
        MPI_Win_free(&win);                                                                   \
    } while (0)

int main(int argc, char *argv[])
{
    int size, total_errors;

    MPI_Init(&argc, &argv);
    MPI_Comm_rank(MPI_COMM_WORLD, &rank);
    MPI_Comm_size(MPI_COMM_WORLD, &size);
    if (size < 2) {
        fprintf(stderr, "This test needs at least 2 processes\n");
        MPI_Abort(MPI_COMM_WORLD, 1);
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

    /* Fortran integers are signed, and do not allow logical operations */
    MPI_Datatype f90_integer_r2, f90_integer_r9;
    MPI_Type_create_f90_integer(2, &f90_integer_r2);
    MPI_Type_create_f90_integer(9, &f90_integer_r9);
    TEST_INTEGER(signed char, f90_integer_r2, MULTI_LANGUAGE);
    TEST_INTEGER(int, f90_integer_r9, MULTI_LANGUAGE);

    TEST_BYTE(unsigned char, MPI_BYTE);
    TEST_REAL(float, MPI_FLOAT);
    TEST_REAL(double, MPI_DOUBLE);
    TEST_BOOL(bool, MPI_C_BOOL);

    fflush(stdout);
    MPI_Allreduce(&num_errors, &total_errors, 1, MPI_INT, MPI_SUM, MPI_COMM_WORLD);
    if (TARGET == rank) {
        printf("%s: %d checks on rank %d, %d errors in total\n",
               0 == total_errors ? "PASS" : "FAIL", num_checks, rank, total_errors);
    }

    MPI_Finalize();
    return 0 == total_errors ? 0 : 1;
}
