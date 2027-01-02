/*
 * Copyright (c) 2004-2005 The Trustees of Indiana University and Indiana
 *                         University Research and Technology
 *                         Corporation.  All rights reserved.
 * Copyright (c) 2004-2017 The University of Tennessee and The University
 *                         of Tennessee Research Foundation.  All rights
 *                         reserved.
 * Copyright (c) 2004-2005 High Performance Computing Center Stuttgart,
 *                         University of Stuttgart.  All rights reserved.
 * Copyright (c) 2004-2005 The Regents of the University of California.
 *                         All rights reserved.
 * Copyright (c) 2006-2010 University of Houston. All rights reserved.
 * Copyright (c) 2015-2016 Research Organization for Information Science
 *                         and Technology (RIST). All rights reserved.
 * Copyright (c) 2022      IBM Corporation.  All rights reserved.
 * Copyright (c) 2026      Stony Brook University.  All rights reserved.
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 * SPDX-License-Identifier: BSD-3-Clause-Open-MPI
 */

#include "ompi_config.h"
#include "coll_inter.h"

#include <stdint.h>

#include "mpi.h"
#include "ompi/constants.h"
#include "ompi/datatype/ompi_datatype.h"
#include "ompi/mca/coll/coll.h"
#include "ompi/mca/coll/base/coll_tags.h"
#include "ompi/mca/pml/pml.h"


/*
 *	scatterv_inter
 *
 *	Function:	- scatterv operation
 *	Accepts:	- same arguments as MPI_Scatterv()
 *	Returns:	- MPI_SUCCESS or error code
 */
int
mca_coll_inter_scatterv_inter(const void *sbuf, ompi_count_array_t scounts,
                              ompi_disp_array_t disps, struct ompi_datatype_t *sdtype,
                              void *rbuf, size_t rcount,
                              struct ompi_datatype_t *rdtype, int root,
                              struct ompi_communicator_t *comm,
                              mca_coll_base_module_t *module)
{
    int i, rank, size, err, size_local;
    size_t total = 0;
    size_t rsize = 0;
    size_t *counts = NULL;
    ptrdiff_t *displace = NULL;
    ompi_count_array_t counts_arg;
    ompi_disp_array_t displace_arg;
    char *ptmp = NULL;
    ompi_datatype_t *ndtype = NULL;

    /* Initialize */

    rank = ompi_comm_rank(comm);
    size = ompi_comm_remote_size(comm);
    size_local = ompi_comm_size(comm);

    if (MPI_PROC_NULL == root) {
        /* do nothing */
        return OMPI_SUCCESS;
    }

    if (MPI_ROOT == root) {
        err = ompi_datatype_create_indexed(size, scounts, disps, sdtype, &ndtype);
        if (OMPI_SUCCESS != err) {
            return err;
        }
        err = ompi_datatype_commit(&ndtype);
        if (OMPI_SUCCESS != err) {
            ompi_datatype_destroy(&ndtype);
            return err;
        }

        err = MCA_PML_CALL(send(sbuf, 1, ndtype, 0,
                                MCA_COLL_BASE_TAG_SCATTERV,
                                MCA_PML_BASE_SEND_STANDARD, comm));
        ompi_datatype_destroy(&ndtype);
        return err;
    }

    /* Single receiver in the local group: receive directly without a bounce buffer. */
    if (1 == size_local) {
        return MCA_PML_CALL(recv(rbuf, rcount, rdtype,
                                 root, MCA_COLL_BASE_TAG_SCATTERV,
                                 comm, MPI_STATUS_IGNORE));
    }

    /*
     * Compute each receiver's byte count from its own (rcount, rdtype) rather
     * than using the root's scounts (which are in units of sdtype).  Receiving
     * and scattering as MPI_PACKED also allows receivers to differ from both
     * the root's sdtype and from each other's rdtype.
     */
    if (rcount > 0) {
        size_t rdsize = 0;
        ompi_datatype_type_size(rdtype, &rdsize);
        if (rdsize > 0 && rcount > (size_t)PTRDIFF_MAX / rdsize) {
            return OMPI_ERR_VALUE_OUT_OF_BOUNDS;
        }
        rsize = rdsize * rcount;
    }

    if (0 == rank) {
        counts = (size_t *)malloc(sizeof(size_t) * size_local);
        displace = (ptrdiff_t *)malloc(sizeof(ptrdiff_t) * size_local);
        if (NULL == counts || NULL == displace) {
            err = OMPI_ERR_OUT_OF_RESOURCE;
            goto exit;
        }
    }

    /* Gather each local receiver's packed receive size in bytes. */
    err = comm->c_local_comm->c_coll->coll_gather(&rsize, sizeof(size_t), MPI_BYTE,
                                                  counts, sizeof(size_t), MPI_BYTE,
                                                  0, comm->c_local_comm,
                                                  comm->c_local_comm->c_coll->coll_gather_module);
    if (OMPI_SUCCESS != err) {
        goto exit;
    }

    if (0 == rank) {
        displace[0] = 0;
        total = counts[0];
        for (i = 1; i < size_local; i++) {
            if (counts[i] > (size_t)PTRDIFF_MAX - total) {
                err = OMPI_ERR_VALUE_OUT_OF_BOUNDS;
                goto exit;
            }
            displace[i] = (ptrdiff_t)total;
            total += counts[i];
        }
        if (total > 0) {
            ptmp = (char *)malloc(total);
            if (NULL == ptmp) {
                err = OMPI_ERR_OUT_OF_RESOURCE;
                goto exit;
            }
        }
        err = MCA_PML_CALL(recv(ptmp, total, MPI_PACKED,
                                root, MCA_COLL_BASE_TAG_SCATTERV,
                                comm, MPI_STATUS_IGNORE));
        if (OMPI_SUCCESS != err) {
            goto exit;
        }
    }

    OMPI_COUNT_ARRAY_INIT(&counts_arg, counts);
    OMPI_DISP_ARRAY_INIT(&displace_arg, displace);
    /* Perform the scatterv locally using packed byte counts/displacements. */
    err = comm->c_local_comm->c_coll->coll_scatterv(ptmp, counts_arg, displace_arg,
                                                    MPI_PACKED, rbuf, rcount,
                                                    rdtype, 0, comm->c_local_comm,
                                                    comm->c_local_comm->c_coll->coll_scatterv_module);

exit:
    if (NULL != ptmp) {
        free(ptmp);
    }
    if (NULL != displace) {
        free(displace);
    }
    if (NULL != counts) {
        free(counts);
    }

    /* All done */
    return err;
}
