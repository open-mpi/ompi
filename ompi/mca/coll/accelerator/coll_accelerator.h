/*
 * Copyright (c) 2024      NVIDIA Corporation. All rights reserved.
 * Copyright (c) 2014      The University of Tennessee and The University
 *                         of Tennessee Research Foundation.  All rights
 *                         reserved.
 * Copyright (c) 2014-2024 NVIDIA Corporation.  All rights reserved.
 * Copyright (c) 2024      Triad National Security, LLC. All rights reserved.
 * Copyright (c) 2024      Advanced Micro Devices, Inc. All Rights reserved.
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 * SPDX-License-Identifier: BSD-3-Clause-Open-MPI
 */

#ifndef MCA_COLL_ACCELERATOR_EXPORT_H
#define MCA_COLL_ACCELERATOR_EXPORT_H

#include "ompi_config.h"

#include "mpi.h"

#include "opal/class/opal_object.h"
#include "ompi/mca/mca.h"

#include "ompi/constants.h"
#include "ompi/mca/coll/coll.h"
#include "ompi/mca/coll/base/base.h"
#include "ompi/communicator/communicator.h"
#include "opal/mca/accelerator/accelerator.h"
#include "opal/mca/accelerator/base/base.h"
#include "opal/util/sys_limits.h"

BEGIN_C_DECLS

/* API functions */


extern int mca_coll_accelerator_bcast_thresh;
extern int mca_coll_accelerator_allgather_thresh;
extern int mca_coll_accelerator_alltoall_thresh;
extern size_t mca_coll_accelerator_staging_max;

int mca_coll_accelerator_init_query(bool enable_progress_threads,
                             bool enable_mpi_threads);
mca_coll_base_module_t
*mca_coll_accelerator_comm_query(struct ompi_communicator_t *comm,
                          int *priority);

int
mca_coll_accelerator_allreduce(const void *sbuf, void *rbuf, size_t count,
                        struct ompi_datatype_t *dtype,
                        struct ompi_op_t *op,
                        struct ompi_communicator_t *comm,
                        mca_coll_base_module_t *module);

int mca_coll_accelerator_reduce_local(const void *sbuf, void *rbuf, size_t count,
                         struct ompi_datatype_t *dtype,
                         struct ompi_op_t *op,
                         mca_coll_base_module_t *module);

int mca_coll_accelerator_reduce(const void *sbuf, void *rbuf, size_t count,
                         struct ompi_datatype_t *dtype,
                         struct ompi_op_t *op,
                         int root,
                         struct ompi_communicator_t *comm,
                         mca_coll_base_module_t *module);

int mca_coll_accelerator_exscan(const void *sbuf, void *rbuf, size_t count,
                         struct ompi_datatype_t *dtype,
                         struct ompi_op_t *op,
                         struct ompi_communicator_t *comm,
                         mca_coll_base_module_t *module);

int mca_coll_accelerator_scan(const void *sbuf, void *rbuf, size_t count,
                       struct ompi_datatype_t *dtype,
                       struct ompi_op_t *op,
                       struct ompi_communicator_t *comm,
                       mca_coll_base_module_t *module);

int
mca_coll_accelerator_reduce_scatter_block(const void *sbuf, void *rbuf, size_t rcount,
                                   struct ompi_datatype_t *dtype,
                                   struct ompi_op_t *op,
                                   struct ompi_communicator_t *comm,
                                   mca_coll_base_module_t *module);

int
mca_coll_accelerator_reduce_scatter(const void *sbuf, void *rbuf, ompi_count_array_t rcounts,
                                   struct ompi_datatype_t *dtype,
                                   struct ompi_op_t *op,
                                   struct ompi_communicator_t *comm,
                                   mca_coll_base_module_t *module);

int
mca_coll_accelerator_allgather(const void *sbuf, size_t scount,
			       struct ompi_datatype_t *sdtype,
			       void *rbuf, size_t rcount,
			       struct ompi_datatype_t *rdtype,
			       struct ompi_communicator_t *comm,
			       mca_coll_base_module_t *module);

int
mca_coll_accelerator_alltoall(const void *sbuf, size_t scount,
			      struct ompi_datatype_t *sdtype,
			      void *rbuf, size_t rcount,
			      struct ompi_datatype_t *rdtype,
			      struct ompi_communicator_t *comm,
			      mca_coll_base_module_t *module);

int
mca_coll_accelerator_bcast(void *buff, size_t count,
			   struct ompi_datatype_t *datatype,
			   int root,
			   struct ompi_communicator_t *comm,
			   mca_coll_base_module_t *module);

/* Checks the type of pointer
 *
 * @param addr   One pointer to check
 * @retval <0                An error has occurred.
 * @retval 0                 The buffer is NULL or it does not belong to a managed buffer
 *                           in device memory.
 * @retval >0                The buffer belongs to a managed buffer in
 *                           device memory.
 */
static inline int mca_coll_accelerator_check_buf(void *addr, int *dev_id)
{
    uint64_t flags;

    if (OPAL_LIKELY(NULL != addr)) {
        return opal_accelerator.check_addr(addr, dev_id, &flags);
    } else {
        *dev_id = MCA_ACCELERATOR_NO_DEVICE_ID;
        return 0;
    }
}

static inline void *mca_coll_accelerator_memcpy(void *dest, int dest_dev, const void *src, int src_dev, size_t size,
						opal_accelerator_transfer_type_t type)
{
    int res;

    res = opal_accelerator.mem_copy(dest_dev, src_dev, dest, src, size, type);
    if (res != 0) {
        opal_output(0, "coll/accelerator: Error in mem_copy: res=%d, dest=%p, src=%p, size=%d", res, dest, src,
                    (int) size);
        abort();
    } else {
        return dest;
    }
}

/* Types */
/* Module */

typedef struct mca_coll_accelerator_module_t {
    mca_coll_base_module_t super;

    /* Pointers to all the "real" collective functions */
    mca_coll_base_comm_coll_t c_coll;

    /* Host staging buffers for device data, kept across calls (grow only, up to
     * mca_coll_accelerator_staging_max). Allocating them per call hands the network fresh
     * memory every time, so registration caches can never hit. The blocking collectives of
     * one communicator do not run concurrently, so two slots suffice; reduce_local is local
     * and can run from several threads at once, so it does not use them. */
    void *staging[2];
    size_t staging_size[2];
    /* whether staging[i] is registered (page-locked) with the accelerator */
    bool staging_registered[2];
} mca_coll_accelerator_module_t;

OBJ_CLASS_DECLARATION(mca_coll_accelerator_module_t);

/* Unregister and free the buffer kept in a staging slot */
static inline void mca_coll_accelerator_free_staging(mca_coll_accelerator_module_t *s, int slot)
{
    if (s->staging_registered[slot]) {
        (void) opal_accelerator.host_unregister(MCA_ACCELERATOR_NO_DEVICE_ID, s->staging[slot]);
        s->staging_registered[slot] = false;
    }
    free(s->staging[slot]);
    s->staging[slot] = NULL;
    s->staging_size[slot] = 0;
}

/* Host buffer of at least size bytes for staging slot 0 or 1. Release it with
 * mca_coll_accelerator_release_host_buf() when the collective is done with it. */
static inline void *mca_coll_accelerator_get_host_buf(mca_coll_base_module_t *module, int slot,
                                                 size_t size)
{
    mca_coll_accelerator_module_t *s = (mca_coll_accelerator_module_t *) module;

    /* A buffer larger than the coll_accelerator_staging_max parameter is allocated for the
     * call and freed by mca_coll_accelerator_release_host_buf(), so one big collective does
     * not hold that much host memory for the life of the communicator; 0 keeps none. */
    if (0 == mca_coll_accelerator_staging_max || size > mca_coll_accelerator_staging_max) {
        return malloc(0 < size ? size : 1);
    }
    /* a rank may contribute nothing (a zero count in a v-collective): it still gets a valid
     * buffer, as malloc(0) gave it before */
    if (NULL == s->staging[slot] || s->staging_size[slot] < size) {
        /* Whole pages, so that registering the buffer below never touches a page that
         * belongs to some other allocation; this also covers a zero size. */
        size_t pagesize = (size_t) opal_getpagesize();
        size_t len = (size + pagesize - 1) / pagesize * pagesize;
        void *buf = NULL;

        mca_coll_accelerator_free_staging(s, slot);
        if (0 == len) {
            len = pagesize;
        }
        if (0 == posix_memalign(&buf, pagesize, len)) {
            s->staging[slot] = buf;
            s->staging_size[slot] = len;
            /* Page-lock the kept buffer with the accelerator, so that the copies between it
             * and device memory do not go through the driver's own staging. Registration is
             * only an optimization: a buffer it fails for is still used. */
            s->staging_registered[slot] =
                (OPAL_SUCCESS == opal_accelerator.host_register(MCA_ACCELERATOR_NO_DEVICE_ID,
                                                                buf, len));
        }
    }
    return s->staging[slot];
}

/* Give back a buffer from mca_coll_accelerator_get_host_buf(): the kept buffer stays with the
 * module, anything else is freed. NULL is accepted. */
static inline void mca_coll_accelerator_release_host_buf(mca_coll_base_module_t *module, int slot,
                                                    void *buf)
{
    mca_coll_accelerator_module_t *s = (mca_coll_accelerator_module_t *) module;

    if (NULL != buf && buf != s->staging[slot]) {
        free(buf);
    }
}

/* Component */

typedef struct mca_coll_accelerator_component_t {
    mca_coll_base_component_3_0_0_t super;

    int priority; /* Priority of this component */
    int disable_accelerator_coll;  /* Force disable of the accelerator collective component */
} mca_coll_accelerator_component_t;

/* Globally exported variables */

OMPI_DECLSPEC extern mca_coll_accelerator_component_t mca_coll_accelerator_component;

END_C_DECLS

#endif /* MCA_COLL_ACCELERATOR_EXPORT_H */
