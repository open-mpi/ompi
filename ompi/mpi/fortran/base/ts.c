/* -*- Mode: C; c-basic-offset:4 ; -*- */
/*
 * Copyright (c) 2014      Argonne National Laboratory.
 * Copyright (c) 2019      Research Organization for Information Science
 *                         and Technology (RIST).  All rights reserved.
 * Copyright (c) 2026      Jeffrey M. Squyres.  All rights reserved.
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 * SPDX-License-Identifier: BSD-3-Clause-Open-MPI
 */

#include "ts.h"

#include <assert.h>

int ompi_ts_create_datatype(CFI_cdesc_t *cdesc, MPI_Count oldcount, MPI_Datatype oldtype, MPI_Datatype *newtype)
{
    const int MAX_RANK = 15; /* Fortran 2008 specifies a maximum rank of 15 */
    MPI_Datatype types[MAX_RANK + 1]; /* Use a fixed size array to avoid malloc. + 1 for oldtype */
    int mpi_errno = MPI_SUCCESS;
    /* Element counts and byte strides can exceed INT_MAX for large
       arrays, so use the large-count datatype constructors. */
    MPI_Count accum_elems = 1;
    MPI_Count accum_sm = cdesc->elem_len;
    int done = false; /* Have we created a datatype for oldcount of oldtype? */
    int last; /* Index of the last successfully created datatype in types[] */
    MPI_Count extent;
    int i, j;

#if OPAL_ENABLE_DEBUG
    {
        MPI_Count size;
        assert(cdesc->rank <= MAX_RANK);
        PMPI_Type_size_c(oldtype, &size);
        /* When cdesc->elem_len != size, things suddenly become complicated. Generally, it is hard to create
         * a composite datatype based on two datatypes. Currently we don't support it and doubt it is useful.
         */
        assert((MPI_Count) cdesc->elem_len == size);
    }
#endif

    types[0] = oldtype;
    i = 0;
    done = false;
    while (i < cdesc->rank && !done) {
        if (oldcount % accum_elems) {
            /* oldcount should be a multiple of accum_elems, otherwise we might need an
             * MPI indexed datatype to describle the irregular region, which is not supported yet.
             */
            mpi_errno = MPI_ERR_INTERN;
            last = i;
            goto fn_exit;
        }

        extent = oldcount / accum_elems;
        if (extent > cdesc->dim[i].extent) {
            if (0 == cdesc->dim[i].extent) {
                /* cdesc describes no elements at all, so it cannot hold
                 * "oldcount oldtype".  Stop here rather than divide by a
                 * zero accum_elems on the next iteration.
                 */
                last = i;
                mpi_errno = MPI_ERR_ARG;
                goto fn_exit;
            }
            extent = cdesc->dim[i].extent;
        } else {
            /* Up to now, we have accumlated enough elements */
            done = true;
        }

        if (cdesc->dim[i].sm == accum_sm) {
            mpi_errno = PMPI_Type_contiguous_c(extent, types[i], &types[i+1]);
        } else {
            mpi_errno = PMPI_Type_create_hvector_c(extent, 1, cdesc->dim[i].sm, types[i], &types[i+1]);
        }
        if (mpi_errno != MPI_SUCCESS) {
            last = i;
            goto fn_exit;
        }

        accum_sm = (MPI_Count) cdesc->dim[i].sm * cdesc->dim[i].extent;
        accum_elems *= cdesc->dim[i].extent;
        i++;
    }

    if (done) {
        *newtype = types[i];
        PMPI_Type_commit(newtype);
        last = i - 1; /* To avoid freeing newtype */
        mpi_errno = MPI_SUCCESS;
    } else {
        /* If # of elements given by "oldcount oldtype" is bigger than
         * what cdesc describles, then we will reach here.
         */
        last = i;
        mpi_errno = MPI_ERR_ARG;
        goto fn_exit;
    }

fn_exit:
    for (j = 1; j <= last; j++) {
        PMPI_Type_free(&types[j]);
    }
    return mpi_errno;
}

static void copy(CFI_dim_t *dim, int rank, char * base, char **dest, size_t len) {
    for (CFI_index_t i=0; i<dim->extent; i++) {
        if (rank > 1) {
            copy(dim-1, rank-1, base, dest, len);
        } else {
            memcpy(*dest, base, len);
            *dest += len;
        }
        base += dim->sm;
    }
}

int ompi_ts_copy(CFI_cdesc_t *cdesc, char *buffer) {
    copy(&cdesc->dim[cdesc->rank - 1], cdesc->rank, cdesc->base_addr, &buffer, cdesc->elem_len);
    return OMPI_SUCCESS;
}

static void copy_back(CFI_dim_t *dim, int rank, char * base, char **source, size_t len) {
    for (CFI_index_t i=0; i<dim->extent; i++) {
        if (rank > 1) {
            copy_back(dim-1, rank-1, base, source, len);
        } else {
            memcpy(base, *source, len);
            *source += len;
        }
        base += dim->sm;
    }
}

int ompi_ts_copy_back(char *buffer, CFI_cdesc_t *cdesc) {
    copy_back(&cdesc->dim[cdesc->rank - 1], cdesc->rank, cdesc->base_addr, &buffer, cdesc->elem_len);
    return OMPI_SUCCESS;
}

size_t ompi_ts_size(CFI_cdesc_t *cdesc) {
    size_t res = cdesc->elem_len;
    for (int i=0; i<cdesc->rank; i++) {
         res *= cdesc->dim[i].extent;
    }
    return res;
}
