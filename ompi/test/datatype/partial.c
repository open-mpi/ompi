/* -*- Mode: C; c-basic-offset:4 ; indent-tabs-mode:nil -*- */
/*
 * Copyright (c) 2018-2020 The University of Tennessee and The University
 *                         of Tennessee Research Foundation.  All rights
 *                         reserved.
 * Copyright (c) 2018      Triad National Security, LLC. All rights
 *                         reserved.
 * Copyright (c) 2022      Cisco Systems, Inc.  All rights reserved
 * Copyright (c) 2026      NVIDIA Corporation.  All rights reserved.
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 * SPDX-License-Identifier: BSD-3-Clause-Open-MPI
 */

#include "ompi_config.h"
#include "ompi/datatype/ompi_datatype.h"
#include "opal/datatype/opal_convertor.h"
#include "opal/runtime/opal.h"

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>

#define TYPE_COUNT  3
#define TYPE_BLEN   2
#define TYPE_STRIDE 4

#define CONT_COUNT 2

#define COUNT 3

#define CHUNK ((TYPE_BLEN * 8) * 2 - 4)

/**
 * Print how many elements on both sides of ptr.
 */
static void show_neighborhood(double *ptr, int how_many, bool show_hex)
{
    int i;

    printf("%12p: ", (void *) ptr);
    for (i = -how_many; i < how_many; i++) {
        if (0 == i) {
            printf(" <%g> ", ptr[i]);
        } else {
            printf("  %g  ", ptr[i]);
        }
    }
    if (show_hex) {
        char *cptr = (char *) ptr;
        printf("\n            : ");
        for (i = -how_many; i < how_many; i++) {
            if (0 == i)
                printf(" <");
            for (size_t j = 0; j < sizeof(double); j++) {
                printf("%02x", cptr[i * sizeof(double) + j]);
            }
            if (0 == i)
                printf("> ");
            else
                printf(" ");
        }
    }
    printf("\n\n");
}

/**
 * One contiguous piece of data in one instance of a datatype.
 */
typedef struct {
    ptrdiff_t disp;
    size_t len;
} segment_t;

#define SENTINEL 0xA5

/* Newer branches pass the block lengths and displacements as wrapped arrays. */
#ifndef OMPI_COUNT_ARRAY_CREATE
#    define OMPI_COUNT_ARRAY_CREATE(array) (array)
#    define OMPI_DISP_ARRAY_CREATE(array)  (array)
#endif

/**
 * The number of bytes from position to the end of the element (a single
 * predefined datatype) that position falls in, in the packed data of count
 * instances of a type described by segs.
 */
static size_t to_element_end(const segment_t *segs, int nseg, size_t position)
{
    size_t end = 0;

    for (int i = 0;; i = (i + 1) % nseg) {
        end += segs[i].len;
        if (end > position) {
            return end - position;
        }
    }
}

/**
 * Pack or unpack total bytes in fragments of at most chunk bytes, and return how
 * many bytes were processed. Some convertors only stop on element boundaries,
 * and make no progress on a fragment smaller than the next element. For these
 * the fragment is enlarged to the end of that element, which is what a caller
 * must do to make progress.
 */
static size_t convert_fragments(opal_convertor_t *convertor, bool pack, unsigned char *buffer,
                                size_t total, size_t chunk, const segment_t *segs, int nseg)
{
    size_t length, max_data, want, end;
    struct iovec iov;
    uint32_t iov_count;
    int ret;

    for (length = 0; length < total; length += max_data) {
        want = (chunk < (total - length)) ? chunk : (total - length);
        for (;;) {
            iov.iov_base = buffer + length;
            iov.iov_len = want;
            max_data = want;
            iov_count = 1;
            ret = pack ? opal_convertor_pack(convertor, &iov, &iov_count, &max_data)
                       : opal_convertor_unpack(convertor, &iov, &iov_count, &max_data);
            if (ret < 0) {
                return length;
            }
            if (0 != max_data) {
                break;
            }
            end = to_element_end(segs, nseg, length);
            if (want >= end) {
                return length; /* no progress is possible */
            }
            want = end;
        }
    }
    return length;
}

/**
 * Pack and unpack count instances of type, in every fragment size from a single
 * byte up to the whole message, and compare against a reference built piece by
 * piece from the segments describing one instance. The unpack also verifies
 * that none of the bytes between the pieces is touched.
 */
static int check_type(const char *name, ompi_datatype_t *type, const segment_t *segs, int nseg,
                      int count)
{
    opal_convertor_t *convertor;
    unsigned char *src, *dst, *expected, *ref, *packed;
    size_t span = 0, total = 0, per_instance = 0, chunk, length, off;
    ptrdiff_t extent;
    int i, k, rc = 0;

    opal_datatype_type_extent(&type->super, &extent);
    for (i = 0; i < nseg; i++) {
        per_instance += segs[i].len;
        if ((size_t) (segs[i].disp + segs[i].len) > span) {
            span = (size_t) (segs[i].disp + segs[i].len);
        }
    }
    span += (size_t) (count - 1) * extent;
    total = (size_t) count * per_instance;

    src = (unsigned char *) malloc(span);
    dst = (unsigned char *) malloc(span);
    expected = (unsigned char *) malloc(span);
    ref = (unsigned char *) malloc(total);
    packed = (unsigned char *) malloc(total);

    for (i = 0; i < (int) span; i++) {
        src[i] = (unsigned char) ((i * 7 + 1) % 251);
    }
    /* what a correct pack produces, and a correct unpack leaves in the buffer */
    memset(expected, SENTINEL, span);
    for (off = 0, k = 0; k < count; k++) {
        for (i = 0; i < nseg; i++) {
            ptrdiff_t pos = (ptrdiff_t) k * extent + segs[i].disp;
            memcpy(ref + off, src + pos, segs[i].len);
            memcpy(expected + pos, src + pos, segs[i].len);
            off += segs[i].len;
        }
    }

    for (chunk = 1; (chunk <= total) && (0 == rc); chunk++) {
        memset(packed, 0, total);
        convertor = opal_convertor_create(opal_local_arch, 0);
        opal_convertor_prepare_for_send(convertor, &type->super, count, src);
        length = convert_fragments(convertor, true, packed, total, chunk, segs, nseg);
        OBJ_RELEASE(convertor);
        if ((length != total) || (0 != memcmp(packed, ref, total))) {
            fprintf(stderr, "%s: pack of %d instances with chunk %" PRIsize_t " failed\n", name,
                    count, chunk);
            rc = 1;
        }

        memset(dst, SENTINEL, span);
        convertor = opal_convertor_create(opal_local_arch, 0);
        opal_convertor_prepare_for_recv(convertor, &type->super, count, dst);
        length = convert_fragments(convertor, false, ref, total, chunk, segs, nseg);
        OBJ_RELEASE(convertor);
        if ((length != total) || (0 != memcmp(dst, expected, span))) {
            for (i = 0; (i < (int) span) && (dst[i] == expected[i]); i++) {
                /* find the first difference */
            }
            fprintf(stderr, "%s: unpack of %d instances with chunk %" PRIsize_t
                    " failed (first difference at byte %d of %" PRIsize_t ")\n",
                    name, count, chunk, i, span);
            rc = 1;
        }
    }

    free(src);
    free(dst);
    free(expected);
    free(ref);
    free(packed);
    return rc;
}

/**
 * Check a type for a single instance and for several of them, as the extent
 * is what separates the instances.
 */
static int check_type_counts(const char *name, ompi_datatype_t *type, const segment_t *segs,
                             int nseg)
{
    int rc;

    rc = check_type(name, type, segs, nseg, 1);
    rc |= check_type(name, type, segs, nseg, 3);
    return rc;
}

/**
 * An hvector of nelem elements, whose byte stride is not a multiple of the element
 * size. If resized_extent is not 0 the extent of the vector is changed to it.
 */
static int check_hvector(ompi_datatype_t *elem_type, size_t elem_size, ptrdiff_t stride,
                         int nelem, ptrdiff_t resized_extent)
{
    ompi_datatype_t *vector = NULL, *type;
    segment_t segs[16];
    char name[128];
    int i, rc;

    for (i = 0; i < nelem; i++) {
        segs[i].disp = i * stride;
        segs[i].len = elem_size;
    }
    ompi_datatype_create_hvector(nelem, 1, stride, elem_type, &vector);
    type = vector;
    if (0 != resized_extent) {
        ompi_datatype_create_resized(vector, 0, resized_extent, &type);
    }
    ompi_datatype_commit(&type);

    snprintf(name, sizeof(name), "%s hvector stride %td extent %td", elem_type->name, stride,
             resized_extent);
    rc = check_type_counts(name, type, segs, nelem);

    if (type != vector) {
        ompi_datatype_destroy(&type);
    }
    ompi_datatype_destroy(&vector);
    return rc;
}

/**
 * A packed struct { int; char; } of extent 5, repeated 7 times: neither of
 * its fields has a stride that is a multiple of its size.
 */
static int check_packed_struct(void)
{
    ompi_datatype_t *types[2] = {MPI_INT, MPI_CHAR};
    ompi_datatype_t *aligned_struct = NULL, *packed_struct = NULL, *array = NULL;
    const int blens[2] = {1, 1};
    const ptrdiff_t disps[2] = {0, sizeof(int)};
    const int nstruct = 7;
    ptrdiff_t extent = sizeof(int) + 1;
    segment_t segs[16];
    int i, rc;

    for (i = 0; i < nstruct; i++) {
        segs[2 * i].disp = i * extent;
        segs[2 * i].len = sizeof(int);
        segs[2 * i + 1].disp = i * extent + sizeof(int);
        segs[2 * i + 1].len = 1;
    }
    /* the extent of the struct is padded for alignment: shrink it back */
    ompi_datatype_create_struct(2, OMPI_COUNT_ARRAY_CREATE(blens), OMPI_DISP_ARRAY_CREATE(disps),
                                types, &aligned_struct);
    ompi_datatype_create_resized(aligned_struct, 0, extent, &packed_struct);
    ompi_datatype_create_contiguous(nstruct, packed_struct, &array);
    ompi_datatype_commit(&array);

    rc = check_type_counts("packed struct", array, segs, 2 * nstruct);

    ompi_datatype_destroy(&array);
    ompi_datatype_destroy(&packed_struct);
    ompi_datatype_destroy(&aligned_struct);
    return rc;
}

/**
 * A sparse struct mixing basic and pair types, at displacements that are not
 * aligned for them (the pair types are a basic type followed by an int):
 *
 *   field  type                size  disp  bytes  gap before
 *     0    MPI_LONG_LONG_INT     8     0    0-7        -
 *     1    MPI_LONG_LONG_INT     8    15   15-22       7
 *     2    MPI_DOUBLE_INT       12    32   32-43       9
 *     3    MPI_UNSIGNED_LONG     8    48   48-55       4
 *     4    MPI_LONG_INT         12    63   63-74       7
 *     5    MPI_UNSIGNED          4    81   81-84       6
 *     6    MPI_UNSIGNED          4    87   87-90       2
 *
 * It is checked with its natural extent and with an extent shrunk to the end of
 * the last field, and with a contiguous array of it, where successive structs
 * start at an unaligned displacement.
 */
static int check_sparse_struct(void)
{
    ompi_datatype_t *types[7] = {MPI_LONG_LONG_INT, MPI_LONG_LONG_INT, MPI_DOUBLE_INT,
                                 MPI_UNSIGNED_LONG, MPI_LONG_INT,      MPI_UNSIGNED,
                                 MPI_UNSIGNED};
    const int blens[7] = {1, 1, 1, 1, 1, 1, 1};
    const ptrdiff_t disps[7] = {0, 15, 32, 48, 63, 81, 87};
    /* the pair types are a basic type, then an int right after it */
    const segment_t segs[9] = {{0, 8},  {15, 8}, {32, 8}, {40, 4}, {48, 8},
                               {63, 8}, {71, 4}, {81, 4}, {87, 4}};
    const ptrdiff_t packed_extent = 91;
    ompi_datatype_t *natural = NULL, *packed = NULL, *array = NULL;
    segment_t array_segs[2 * 9];
    int i, k, rc;

    ompi_datatype_create_struct(7, OMPI_COUNT_ARRAY_CREATE(blens), OMPI_DISP_ARRAY_CREATE(disps),
                                types, &natural);
    ompi_datatype_commit(&natural);
    rc = check_type_counts("sparse struct", natural, segs, 9);

    ompi_datatype_create_resized(natural, 0, packed_extent, &packed);
    ompi_datatype_commit(&packed);
    rc |= check_type_counts("sparse struct, extent 91", packed, segs, 9);

    ompi_datatype_create_contiguous(2, packed, &array);
    ompi_datatype_commit(&array);
    for (k = 0; k < 2; k++) {
        for (i = 0; i < 9; i++) {
            array_segs[k * 9 + i].disp = k * packed_extent + segs[i].disp;
            array_segs[k * 9 + i].len = segs[i].len;
        }
    }
    rc |= check_type_counts("array of sparse structs, extent 91", array, array_segs, 2 * 9);

    ompi_datatype_destroy(&array);
    ompi_datatype_destroy(&packed);
    ompi_datatype_destroy(&natural);
    return rc;
}

/**
 * -------G---[---][---]    OPAL_LOOP_S 19 times the next 2 elements extent 18432
 * -cC---P-DB-[---][---]    OPAL_FLOAT8 count 72 disp 0x80 (128) blen 16 extent 256 (size 9216)
 * -------G---[---][---]    OPAL_LOOP_E prev 2 elements first elem displacement 128 size of data
 * 9216
 * -------G---[---][---]    OPAL_LOOP_E prev 3 elements first elem displacement 128 size of data
 * 175104
 */

int main(int argc, char *argv[])
{
    ompi_datatype_t *vector;
    ompi_datatype_t *base;
    uint32_t iov_count;
    size_t max_data, size, length;
    struct iovec iov[2];
    opal_convertor_t *convertor;
    ptrdiff_t extent, base_extent;
    double *array, *packed;
    char *bpacked;
    int i, j, rc;

    opal_init(NULL, NULL);
    ompi_datatype_init();

    ompi_datatype_create_vector(TYPE_COUNT, TYPE_BLEN, TYPE_STRIDE, MPI_DOUBLE, &base);
    ompi_datatype_create_contiguous(CONT_COUNT, base, &vector);

    opal_datatype_commit(&vector->super);

    ompi_datatype_dump(vector);

    opal_datatype_type_size(&vector->super, &size);
    opal_datatype_type_extent(&vector->super, &extent);
    opal_datatype_type_extent(&base->super, &base_extent);

    array = (double *) malloc(extent * COUNT);
    packed = (double *) malloc(size * COUNT);
    bpacked = (char *) packed;

    /**
     * Initialize the sparse data using the index.
     */
    for (i = 0; i < (TYPE_BLEN * TYPE_COUNT * CONT_COUNT * COUNT); i++) {
        packed[i] = (double) (i % TYPE_BLEN);
    }
    memset(array, extent * COUNT, TYPE_BLEN + 1);

    /**
     * Pack the sparse data into the packed array. This simulate the first step
     * of the buffered operation.
     */
    convertor = opal_convertor_create(opal_local_arch, 0);
    opal_convertor_prepare_for_recv(convertor, &vector->super, COUNT, array);

    for (length = 0; length < (size * COUNT);) {
        iov[0].iov_base = bpacked + length;
        iov[0].iov_len = CHUNK;
        max_data = iov[0].iov_len;

        iov_count = 1;
        opal_convertor_unpack(convertor, iov, &iov_count, &max_data);
        length += max_data;

        int idx = 0;
        size_t checked = 0;
        for (int m = 0; m < COUNT; m++) {
            char *mptr = (char *) array + m * extent;
            for (int k = 0; k < CONT_COUNT; k++) {
                char *kptr = mptr + k * base_extent;
                for (j = 0; j < TYPE_COUNT; j++) {
                    double *jarray = (double *) kptr + j * TYPE_STRIDE;
                    for (i = 0; i < TYPE_BLEN; i++) {
                        checked += sizeof(double);
                        if (checked > length)
                            goto next_iteration;
                        if (jarray[i] != (double) (idx % TYPE_BLEN)) {
                            fprintf(
                                stderr,
                                "\n\n\nError during check for the %d element, length %" PRIsize_t
                                " (chunk %d)\n",
                                idx, length, CHUNK);
                            fprintf(stderr,
                                    "Error at position %d [%d:%d:%d:%d] found %g expected %g\n\n\n",
                                    idx, m, k, j, i, jarray[i], (double) (idx % TYPE_BLEN));
                            show_neighborhood(jarray + i, 4, true);
                            exit(-1);
                        }
                        idx++;
                    }
                }
            }
        }
    next_iteration:
        /* nothing special to do here, just move to the next conversion */
        continue;
    }

    OBJ_RELEASE(convertor);

    /**
     * The datatype is not useful anymore
     */
    OBJ_RELEASE(vector);

    free(array);
    free(packed);

    /* odd strides for int and double, and a complex stride that is a multiple of
     * its alignment but not of its size */
    rc = check_hvector(MPI_INT, sizeof(int), 5, 7, 0);
    rc |= check_hvector(MPI_DOUBLE, sizeof(double), 11, 7, 0);
    rc |= check_hvector(MPI_C_DOUBLE_COMPLEX, 2 * sizeof(double), 24, 7, 0);
    /* the same, with an extent that is not a multiple of the element size either */
    rc |= check_hvector(MPI_INT, sizeof(int), 5, 7, 7 * 5);
    rc |= check_hvector(MPI_DOUBLE, sizeof(double), 11, 7, 7 * 11 + 3);
    /* misaligned fields of a packed struct */
    rc |= check_packed_struct();
    rc |= check_sparse_struct();

    /* clean-ups all data allocations */
    opal_finalize();

    return rc;
}
