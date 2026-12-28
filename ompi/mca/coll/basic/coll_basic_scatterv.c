/*
 * Copyright (c) 2004-2005 The Trustees of Indiana University and Indiana
 *                         University Research and Technology
 *                         Corporation.  All rights reserved.
 * Copyright (c) 2004-2016 The University of Tennessee and The University
 *                         of Tennessee Research Foundation.  All rights
 *                         reserved.
 * Copyright (c) 2004-2005 High Performance Computing Center Stuttgart,
 *                         University of Stuttgart.  All rights reserved.
 * Copyright (c) 2004-2005 The Regents of the University of California.
 *                         All rights reserved.
 * Copyright (c) 2015-2021 Research Organization for Information Science
 *                         and Technology (RIST).  All rights reserved.
 * Copyright (c) 2017-2022 IBM Corporation.  All rights reserved.
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 * SPDX-License-Identifier: BSD-3-Clause-Open-MPI
 */

#include "ompi_config.h"
#include "coll_basic.h"

#include "mpi.h"
#include "ompi/constants.h"
#include "ompi/datatype/ompi_datatype.h"
#include "ompi/mca/coll/coll.h"
#include "ompi/mca/coll/base/coll_tags.h"
#include "ompi/mca/coll/base/coll_base_functions.h"
#include "ompi/mca/pml/pml.h"
#include "coll_basic.h"


/* Wait for one send of the root and free its request, which ompi_request_wait() leaves
 * allocated when the send failed. */
static int scatterv_wait_send(ompi_request_t **req)
{
    int err = ompi_request_wait(req, MPI_STATUS_IGNORE);

    if (MPI_SUCCESS != err && MPI_REQUEST_NULL != *req) {
        (void) ompi_request_free(req);
    }
    *req = MPI_REQUEST_NULL;
    return err;
}

/*
 *	scatterv_intra
 *
 *	Function:	- scatterv operation
 *	Accepts:	- same arguments as MPI_Scatterv()
 *	Returns:	- MPI_SUCCESS or error code
 */
int
mca_coll_basic_scatterv_intra(const void *sbuf, ompi_count_array_t scounts,
                              ompi_disp_array_t disps, struct ompi_datatype_t *sdtype,
                              void *rbuf, size_t rcount,
                              struct ompi_datatype_t *rdtype, int root,
                              struct ompi_communicator_t *comm,
                              mca_coll_base_module_t *module)
{
    int i, rank, size, err, max_reqs, posted = 0, completed = 0;
    char *ptmp;
    ptrdiff_t lb, extent;
    size_t sdsize;
    ompi_request_t **reqs;

    /* Initialize */

    rank = ompi_comm_rank(comm);
    size = ompi_comm_size(comm);

    /* If not root, receive data. */

    if (rank != root) {
        size_t rdsize;
        ompi_datatype_type_size(rdtype, &rdsize);
        /* Only receive if there is something to receive */
        if (rcount > 0 && rdsize > 0) {
            return MCA_PML_CALL(recv(rbuf, rcount, rdtype,
                                     root, MCA_COLL_BASE_TAG_SCATTERV,
                                     comm, MPI_STATUS_IGNORE));
        }
        return MPI_SUCCESS;
    }

    ompi_datatype_type_size(sdtype, &sdsize);
    if (OPAL_UNLIKELY(0 == sdsize)) {
        /* bozzo case */
        return MPI_SUCCESS;
    }

    /* I am the root, loop sending data. */

    err = ompi_datatype_get_extent(sdtype, &lb, &extent);
    if (OMPI_SUCCESS != err) {
        return OMPI_ERROR;
    }

    /* Start the sends before waiting for them: a blocking send of a rendezvous message waits
     * for its receiver, and the receivers after it would wait in turn. At most max_reqs are in
     * flight, in a circular array: send number n is in reqs[n % max_reqs], and the sends
     * numbered completed to posted - 1 are the ones in flight. */
    max_reqs = mca_coll_basic_scatterv_max_requests;
    if (0 >= max_reqs || size < max_reqs) {
        max_reqs = size;
    }
    reqs = ompi_coll_base_comm_get_reqs(module->base_data, max_reqs);
    if (NULL == reqs) {
        return OMPI_ERR_OUT_OF_RESOURCE;
    }
    for (i = 0; i < size; ++i) {
        /* Only send if there is something to send */
        if (i == rank || 0 == ompi_count_array_get(scounts, i)) {
            continue;
        }
        if (posted - completed == max_reqs) {
            err = scatterv_wait_send(&reqs[completed++ % max_reqs]);
            if (MPI_SUCCESS != err) {
                break;
            }
        }
        ptmp = ((char *) sbuf) + (extent * ompi_disp_array_get(disps, i));
        err = MCA_PML_CALL(isend(ptmp, ompi_count_array_get(scounts, i), sdtype, i,
                                 MCA_COLL_BASE_TAG_SCATTERV,
                                 MCA_PML_BASE_SEND_STANDARD, comm, &reqs[posted % max_reqs]));
        if (MPI_SUCCESS != err) {
            /* The PML may have set the request even so, but it was not started and may never
             * complete, so it is not counted as posted and not waited for. */
            reqs[posted % max_reqs] = MPI_REQUEST_NULL;
            break;
        }
        ++posted;
    }

    /* simple optimization or a local operation */
    if (MPI_SUCCESS == err && ompi_count_array_get(scounts, rank) > 0 && MPI_IN_PLACE != rbuf) {
        ptmp = ((char *) sbuf) + (extent * ompi_disp_array_get(disps, rank));
        err = ompi_datatype_sndrcv(ptmp, ompi_count_array_get(scounts, rank), sdtype, rbuf, rcount,
                                   rdtype);
    }

    /* Complete every posted send, also after an error: they read sbuf, which belongs to the
     * caller again once this returns. They are waited for one by one because
     * ompi_request_wait_all() can return with some still pending when one of them fails. The
     * first error is the one returned. */
    while (completed < posted) {
        int rc = scatterv_wait_send(&reqs[completed++ % max_reqs]);
        if (MPI_SUCCESS == err) {
            err = rc;
        }
    }

    /* All done */

    return err;
}


/*
 *	scatterv_inter
 *
 *	Function:	- scatterv operation
 *	Accepts:	- same arguments as MPI_Scatterv()
 *	Returns:	- MPI_SUCCESS or error code
 */
int
mca_coll_basic_scatterv_inter(const void *sbuf, ompi_count_array_t scounts,
                              ompi_disp_array_t disps, struct ompi_datatype_t *sdtype,
                              void *rbuf, size_t rcount,
                              struct ompi_datatype_t *rdtype, int root,
                              struct ompi_communicator_t *comm,
                              mca_coll_base_module_t *module)
{
    int i, size, err;
    char *ptmp;
    ptrdiff_t lb, extent;
    ompi_request_t **reqs;

    /* Initialize */
    size = ompi_comm_remote_size(comm);

    /* If not root, receive data.  Note that we will only get here if
     * rcount > 0 or rank == root. */

    if (MPI_PROC_NULL == root) {
        /* do nothing */
        err = OMPI_SUCCESS;
    } else if (MPI_ROOT != root) {
        /* If not root, receive data. */
        err = MCA_PML_CALL(recv(rbuf, rcount, rdtype,
                                root, MCA_COLL_BASE_TAG_SCATTERV,
                                comm, MPI_STATUS_IGNORE));
    } else {
        /* I am the root, loop sending data. */
        err = ompi_datatype_get_extent(sdtype, &lb, &extent);
        if (OMPI_SUCCESS != err) {
            return OMPI_ERROR;
        }

        reqs = ompi_coll_base_comm_get_reqs(module->base_data, size);
        if( NULL == reqs ) { return OMPI_ERR_OUT_OF_RESOURCE; }

        for (i = 0; i < size; ++i) {
            ptmp = ((char *) sbuf) + (extent * ompi_disp_array_get(disps, i));
            err = MCA_PML_CALL(isend(ptmp, ompi_count_array_get(scounts, i), sdtype, i,
                                     MCA_COLL_BASE_TAG_SCATTERV,
                                     MCA_PML_BASE_SEND_STANDARD, comm,
                                     &(reqs[i])));
            if (OMPI_SUCCESS != err) {
                ompi_coll_base_free_reqs(reqs, i + 1);
                return err;
            }
        }

        err = ompi_request_wait_all(size, reqs, MPI_STATUSES_IGNORE);
        if (OMPI_SUCCESS != err) {
            ompi_coll_base_free_reqs(reqs, size);
        }
    }

    /* All done */
    return err;
}
