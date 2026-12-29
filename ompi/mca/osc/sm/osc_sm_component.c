/* -*- Mode: C; c-basic-offset:4 ; indent-tabs-mode:nil -*- */
/*
 * Copyright (c) 2012      Sandia National Laboratories.  All rights reserved.
 * Copyright (c) 2014-2018 Los Alamos National Security, LLC. All rights
 *                         reserved.
 * Copyright (c) 2014      Intel, Inc. All rights reserved.
 * Copyright (c) 2015      Cisco Systems, Inc.  All rights reserved.
 * Copyright (c) 2015-2018 Research Organization for Information Science
 *                         and Technology (RIST). All rights reserved.
 * Copyright (c) 2017      The University of Tennessee and The University
 *                         of Tennessee Research Foundation.  All rights
 *                         reserved.
 * Copyright (c) 2016-2017 IBM Corporation. All rights reserved.
 * Copyright (c) 2018-2022 Amazon.com, Inc. or its affiliates.  All Rights reserved.
 * Copyright (c) 2020      FUJITSU LIMITED.  All rights reserved.
 * Copyright (c) 2020      High Performance Computing Center Stuttgart,
 *                         University of Stuttgart.  All rights reserved.
 * Copyright (c) 2025      Stony Brook University.  All rights reserved.
 * Copyright (c) 2026      SAI contributors.
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 * SPDX-License-Identifier: BSD-3-Clause-Open-MPI
 */

#include "ompi_config.h"

#include "ompi/mca/osc/osc.h"
#include "ompi/mca/osc/base/base.h"
#include "ompi/mca/osc/base/osc_base_obj_convert.h"
#include "ompi/request/request.h"
#include "opal/util/sys_limits.h"
#include "opal/align.h"
#include "opal/util/printf.h"
#include "opal/mca/mpool/base/base.h"
#include "opal/mca/hwloc/base/base.h"
#include "opal/mca/hwloc/hwloc-internal.h"
#include "opal/mca/accelerator/base/base.h"
#include <limits.h>
#if defined(__linux__)
#include <linux/magic.h>
#include <linux/mempolicy.h>
#include <errno.h>
#include <unistd.h>
#include <sys/syscall.h>
#include <sys/vfs.h>
#endif

#include "osc_sm.h"

/* The allocation collective exchanges a length and, on supported systems,
 * the PCI address and NUMA node of the caller's existing CUDA context. */
enum { SM_LENGTH, SM_DEVICE, SM_NODE, SM_FIELDS };
typedef unsigned long sm_region_t[SM_FIELDS];

#if defined(SYS_get_mempolicy) && HWLOC_API_VERSION >= 0x00020000
static void sm_gpu_region(sm_region_t region)
{
    opal_accelerator_pci_attr_t attr;
    hwloc_obj_t pci, ancestor;
    int mode;

    if (0 != syscall(SYS_get_mempolicy, &mode, NULL, 0UL, NULL, 0UL)
        || MPOL_DEFAULT != mode
        || 0 != strcmp("cuda", opal_accelerator_base_selected_component.base_version.mca_component_name)
        || NULL == opal_accelerator.get_device_pci_attr
        || OPAL_SUCCESS != opal_accelerator.get_device_pci_attr(MCA_ACCELERATOR_NO_DEVICE_ID, &attr)
        || OPAL_SUCCESS != opal_hwloc_base_get_topology()
        || !hwloc_topology_is_thissystem(opal_hwloc_topology)) {
        return;
    }
    pci = hwloc_get_pcidev_by_busid(opal_hwloc_topology, attr.domain_id, attr.bus_id,
                                   attr.device_id, attr.function_id);
    if (NULL == pci) {
        return;
    }
    ancestor = hwloc_get_non_io_ancestor_obj(opal_hwloc_topology, pci);
    if (NULL == ancestor || NULL == ancestor->nodeset || 1 != hwloc_bitmap_weight(ancestor->nodeset)) {
        return;
    }
    region[SM_NODE] = hwloc_bitmap_first(ancestor->nodeset);
    region[SM_DEVICE] = ((unsigned long) attr.domain_id << 16) |
                        (attr.bus_id << 8) | (attr.device_id << 3) | attr.function_id;
}

/* Each peer may have a different mems_allowed. A shared policy affects all
 * mappings of the object, so every rank must permit all requested nodes. */
static bool sm_nodes_allowed(const sm_region_t *regions, int count)
{
    const unsigned long bits = 8 * sizeof(unsigned long);
    unsigned long *mask;
    unsigned long n = 1024;
    for (;;) {
        mask = calloc(n / bits, sizeof(unsigned long));
        if (!mask) {
            return false;
        }
        if (0 == syscall(SYS_get_mempolicy, NULL, mask, n, NULL, MPOL_F_MEMS_ALLOWED)) {
            break;
        }
        int error = errno;
        free(mask);
        if (EINVAL != error || n >= 1024 * 1024) {
            return false;
        }
        n *= 2;
    }
    bool ok = true;
    for (int i = 0; i < count; ++i) {
        unsigned long node = regions[i][SM_NODE];
        if (node >= n || !(mask[node / bits] & (1UL << (node % bits))) ||
            !hwloc_bitmap_isset(hwloc_topology_get_allowed_nodeset(opal_hwloc_topology), node)) {
            ok = false;
            break;
        }
    }
    free(mask);
    return ok;
}

static bool sm_default_pages(const char *file, char *base, size_t size, size_t page)
{
    struct statfs fs;
    int mode;
    if (!size || !page || size % page || (uintptr_t) base % page || !file || '/' != file[0] ||
        0 != statfs(file, &fs) || TMPFS_MAGIC != fs.f_type) {
        return false;
    }
    for (size_t off = 0; off < size; off += page) {
        if (0 != syscall(SYS_get_mempolicy, &mode, NULL, 0UL, base + off, MPOL_F_ADDR) ||
            MPOL_DEFAULT != mode) {
            return false;
        }
    }
    return true;
}

static int sm_localize_window(ompi_osc_sm_module_t *module, const sm_region_t *regions,
                              int count, size_t offset, size_t page)
{
    ompi_communicator_t *comm = module->comm;
    const int me = ompi_comm_rank(comm);
    for (int i = 0; i < count; ++i) {
        if (ULONG_MAX == regions[i][SM_NODE]) {
            return OMPI_SUCCESS;
        }
        for (int j = 0; j < i; ++j) {
            if (regions[i][SM_DEVICE] == regions[j][SM_DEVICE]) {
                return OMPI_SUCCESS;
            }
        }
        if (i < me) {
            offset += regions[i][SM_LENGTH];
        }
    }
    char *base = (char *) module->segment_base + offset;
    size_t size = regions[me][SM_LENGTH];
    hwloc_nodeset_t nodes = hwloc_bitmap_alloc();
    int eligible = nodes && !hwloc_bitmap_only(nodes, regions[me][SM_NODE]) &&
                   sm_nodes_allowed(regions, count) &&
                   sm_default_pages(module->seg_ds.seg_name, base, size, page);
    int rc = comm->c_coll->coll_allreduce(MPI_IN_PLACE, &eligible, 1, MPI_INT, MPI_MIN, comm,
                                         comm->c_coll->coll_allreduce_module);
    if (OMPI_SUCCESS == rc && eligible) {
        int flags = HWLOC_MEMBIND_BYNODESET | HWLOC_MEMBIND_NOCPUBIND;
        /* Prefer the local node, with normal kernel fallback under pressure.
         * Leave policy for the calling thread and all resident pages alone. */
        int result = hwloc_set_area_membind(opal_hwloc_topology, base, size, nodes,
                                            HWLOC_MEMBIND_BIND, flags);
        opal_output_verbose(MCA_BASE_VERBOSE_DEBUG, ompi_osc_base_framework.framework_output,
                            "osc/sm GPU-local window rank %d node %lu size %zu rc %d",
                            me, regions[me][SM_NODE], size, result);
    }
    if (NULL != nodes) {
        hwloc_bitmap_free(nodes);
    }
    return rc;
}
#endif

static int component_open(void);
static int component_init(bool enable_progress_threads, bool enable_mpi_threads);
static int component_finalize(void);
static int component_query(struct ompi_win_t *win, void **base, size_t size, ptrdiff_t disp_unit,
                           struct ompi_communicator_t *comm, struct opal_info_t *info,
                           int flavor);
static int component_register (void);
static int component_select(struct ompi_win_t *win, void **base, size_t size, ptrdiff_t disp_unit,
                            struct ompi_communicator_t *comm, struct opal_info_t *info,
                            int flavor, int *model);

ompi_osc_sm_component_t mca_osc_sm_component = {
    { /* ompi_osc_base_component_t */
        .osc_version = {
            OMPI_OSC_BASE_VERSION_4_0_0,
            .mca_component_name = "sm",
            MCA_BASE_MAKE_VERSION(component, OMPI_MAJOR_VERSION, OMPI_MINOR_VERSION,
                                  OMPI_RELEASE_VERSION),
            .mca_open_component = component_open,
            .mca_register_component_params = component_register,
        },
        .osc_data = { /* mca_base_component_data */
            /* The component is not checkpoint ready */
            MCA_BASE_METADATA_PARAM_NONE
        },
        .osc_init = component_init,
        .osc_query = component_query,
        .osc_select = component_select,
        .osc_finalize = component_finalize,
    }
};
MCA_BASE_COMPONENT_INIT(ompi, osc, sm)


ompi_osc_sm_module_t ompi_osc_sm_module_template = {
    {
        .osc_win_shared_query = ompi_osc_sm_shared_query,

        .osc_win_attach = ompi_osc_sm_attach,
        .osc_win_detach = ompi_osc_sm_detach,
        .osc_free = ompi_osc_sm_free,

        .osc_put = ompi_osc_sm_put,
        .osc_get = ompi_osc_sm_get,
        .osc_accumulate = ompi_osc_sm_accumulate,
        .osc_compare_and_swap = ompi_osc_sm_compare_and_swap,
        .osc_fetch_and_op = ompi_osc_sm_fetch_and_op,
        .osc_get_accumulate = ompi_osc_sm_get_accumulate,

        .osc_rput = ompi_osc_sm_rput,
        .osc_rget = ompi_osc_sm_rget,
        .osc_raccumulate = ompi_osc_sm_raccumulate,
        .osc_rget_accumulate = ompi_osc_sm_rget_accumulate,

        .osc_fence = ompi_osc_sm_fence,

        .osc_start = ompi_osc_sm_start,
        .osc_complete = ompi_osc_sm_complete,
        .osc_post = ompi_osc_sm_post,
        .osc_wait = ompi_osc_sm_wait,
        .osc_test = ompi_osc_sm_test,

        .osc_lock = ompi_osc_sm_lock,
        .osc_unlock = ompi_osc_sm_unlock,
        .osc_lock_all = ompi_osc_sm_lock_all,
        .osc_unlock_all = ompi_osc_sm_unlock_all,

        .osc_sync = ompi_osc_sm_sync,
        .osc_flush = ompi_osc_sm_flush,
        .osc_flush_all = ompi_osc_sm_flush_all,
        .osc_flush_local = ompi_osc_sm_flush_local,
        .osc_flush_local_all = ompi_osc_sm_flush_local_all,
    }
};

static int component_register (void)
{
    char *description_str;

    if (0 == access ("/dev/shm", W_OK)) {
        mca_osc_sm_component.backing_directory = "/dev/shm";
    } else {
        mca_osc_sm_component.backing_directory = ompi_process_info.proc_session_dir;
    }

    (void) mca_base_component_var_register (&mca_osc_sm_component.super.osc_version, "backing_directory",
                                            "Directory to place backing files for shared memory windows. "
                                            "This directory should be on a local filesystem such as /tmp or "
                                            "/dev/shm (default: (linux) /dev/shm, (others) session directory)",
                                            MCA_BASE_VAR_TYPE_STRING, NULL, 0, 0, OPAL_INFO_LVL_3,
                                            MCA_BASE_VAR_SCOPE_READONLY, &mca_osc_sm_component.backing_directory);

    mca_osc_sm_component.priority = 100;
    opal_asprintf(&description_str, "Priority of the osc/sm component (default: %d)",
                  mca_osc_sm_component.priority);
    (void)mca_base_component_var_register(&mca_osc_sm_component.super.osc_version,
                                          "priority", description_str,
                                          MCA_BASE_VAR_TYPE_UNSIGNED_INT, NULL, 0, 0,
                                          OPAL_INFO_LVL_3, MCA_BASE_VAR_SCOPE_GROUP,
                                          &mca_osc_sm_component.priority);
    free(description_str);

    return OPAL_SUCCESS;
}

static int
component_open(void)
{
    return OMPI_SUCCESS;
}


static int
component_init(bool enable_progress_threads, bool enable_mpi_threads)
{
    return OMPI_SUCCESS;
}


static int
component_finalize(void)
{
    /* clean up requests free list */

    return OMPI_SUCCESS;
}


static int
component_query(struct ompi_win_t *win, void **base, size_t size, ptrdiff_t disp_unit,
                struct ompi_communicator_t *comm, struct opal_info_t *info,
                int flavor)
{
    /* component only supports shared or allocate flavors */
    if (! (MPI_WIN_FLAVOR_SHARED == flavor ||
           MPI_WIN_FLAVOR_ALLOCATE == flavor)) {
        return -1;
    }

    /* If flavor is win_allocate, we can't run if there are remote
     * peers in the group.  The same check for flavor_shared happens
     * in select(), so that we can return an error to the user (since
     * we should be able to run for all flavor_shared use cases.
     * There's no way to return an error from component_query to the
     * user, hence the delayed check.  */
    if (MPI_WIN_FLAVOR_ALLOCATE == flavor) {
        if (ompi_group_have_remote_peers(comm->c_local_group)) {
            return -1;
        }
    }

    return mca_osc_sm_component.priority;
}


static int
component_select(struct ompi_win_t *win, void **base, size_t size, ptrdiff_t disp_unit,
                 struct ompi_communicator_t *comm, struct opal_info_t *info,
                 int flavor, int *model)
{
    ompi_osc_sm_module_t *module = NULL;
    int comm_size = ompi_comm_size (comm);
    bool unlink_needed = false;
    int ret = OMPI_ERROR;
    size_t memory_alignment = OPAL_ALIGN_MIN;

    assert(MPI_WIN_FLAVOR_SHARED == flavor || MPI_WIN_FLAVOR_ALLOCATE == flavor);

    if (ompi_group_have_remote_peers(comm->c_local_group)) {
        return OMPI_ERR_RMA_SHARED;
    }

    /* create module structure */
    module = (ompi_osc_sm_module_t*)
        calloc(1, sizeof(ompi_osc_sm_module_t));
    if (NULL == module) return OMPI_ERR_TEMP_OUT_OF_RESOURCE;

    win->w_osc_module = &module->super;

    OBJ_CONSTRUCT(&module->lock, opal_mutex_t);

    if (NULL != info) {
        ompi_osc_base_set_memory_alignment(info, &memory_alignment);
    }

    /* fill in the function pointer part */
    memcpy(module, &ompi_osc_sm_module_template,
           sizeof(ompi_osc_base_module_t));

    /* need our communicator for collectives in next phase */
    ret = ompi_comm_dup(comm, &module->comm);
    if (OMPI_SUCCESS != ret) goto error;

    module->flavor = flavor;

    /* create the segment */
    if (1 == comm_size) {
        module->segment_base = NULL;
        module->sizes = malloc(sizeof(size_t));
        if (NULL == module->sizes) return OMPI_ERR_TEMP_OUT_OF_RESOURCE;
        module->bases = malloc(sizeof(void*));
        if (NULL == module->bases) return OMPI_ERR_TEMP_OUT_OF_RESOURCE;

        module->sizes[0] = size;
        module->bases[0] = mca_mpool_base_default_module->mpool_alloc(mca_mpool_base_default_module, size,
                                                                      memory_alignment, 0);
        if (NULL == module->bases[0]) return OMPI_ERR_TEMP_OUT_OF_RESOURCE;

        module->global_state = malloc(sizeof(ompi_osc_sm_global_state_t));
        if (NULL == module->global_state) return OMPI_ERR_TEMP_OUT_OF_RESOURCE;
        module->node_states = malloc(sizeof(ompi_osc_sm_node_state_t));
        if (NULL == module->node_states) return OMPI_ERR_TEMP_OUT_OF_RESOURCE;
        module->posts = calloc (1, sizeof(module->posts[0]) + sizeof (module->posts[0][0]));
        if (NULL == module->posts) return OMPI_ERR_TEMP_OUT_OF_RESOURCE;
        module->posts[0] = (osc_sm_post_atomic_type_t *) (module->posts + 1);
    } else {
        unsigned long total;
        sm_region_t mine = {0, 0, ULONG_MAX};
        sm_region_t *rbuf;
        int i, flag;
        size_t pagesize;
        size_t state_size;
        size_t posts_size, post_size = (comm_size + OSC_SM_POST_MASK) / (OSC_SM_POST_MASK + 1);
        size_t data_base_size;

        opal_output_verbose(MCA_BASE_VERBOSE_DEBUG, ompi_osc_base_framework.framework_output,
                            "allocating shared memory region of size %ld\n", (long) size);

        /* get the pagesize */
        pagesize = opal_getpagesize();

        rbuf = malloc(sizeof(*rbuf) * comm_size);
        if (NULL == rbuf) return OMPI_ERR_TEMP_OUT_OF_RESOURCE;

        /* Note that the alloc_shared_noncontig info key only has
         * meaning during window creation.  Once the window is
         * created, we can't move memory around without making
         * everything miserable.  So we intentionally do not subscribe
         * to updates on the info key, because there's no useful
         * update to occur. */
        module->noncontig = false;
        if (OMPI_SUCCESS != opal_info_get_bool(info, "alloc_shared_noncontig",
                                               &module->noncontig, &flag)) {
            free(rbuf);
            goto error;
        }

        if (module->noncontig) {
            opal_output_verbose(MCA_BASE_VERBOSE_DEBUG, ompi_osc_base_framework.framework_output,
                                "allocating window using non-contiguous strategy");
        } else {
            opal_output_verbose(MCA_BASE_VERBOSE_DEBUG, ompi_osc_base_framework.framework_output,
                                "allocating window using contiguous strategy");
        }

        mine[SM_LENGTH] = size;
#if defined(SYS_get_mempolicy) && HWLOC_API_VERSION >= 0x00020000
        bool local = false;
        if (MPI_WIN_FLAVOR_SHARED == flavor && !module->noncontig && size && pagesize
            && 0 == size % pagesize
            && OMPI_SUCCESS == opal_info_get_bool(info, "ompi_sm_gpu_locality", &local, &flag)
            && flag && local) {
            sm_gpu_region(mine);
        }
#endif
        ret = module->comm->c_coll->coll_allgather(mine, SM_FIELDS, MPI_UNSIGNED_LONG,
                                                  rbuf, SM_FIELDS, MPI_UNSIGNED_LONG,
                                                  module->comm,
                                                  module->comm->c_coll->coll_allgather_module);
        if (OMPI_SUCCESS != ret) {
            free(rbuf);
            goto error;
        }

        total = 0;
        for (i = 0 ; i < comm_size ; ++i) {
            total += rbuf[i][SM_LENGTH];
            if (module->noncontig) {
                total += OPAL_ALIGN_PAD_AMOUNT(total, pagesize);
            }
        }

        /* user opal/shmem directly to create a shared memory segment */
        state_size = sizeof(ompi_osc_sm_global_state_t) + sizeof(ompi_osc_sm_node_state_t) * comm_size;
        state_size += OPAL_ALIGN_PAD_AMOUNT(state_size, 64);
        posts_size = comm_size * post_size * sizeof (module->posts[0][0]);
        posts_size += OPAL_ALIGN_PAD_AMOUNT(posts_size, 64);
        data_base_size = state_size + posts_size;
        data_base_size += OPAL_ALIGN_PAD_AMOUNT(data_base_size, pagesize);
        if (0 == ompi_comm_rank (module->comm)) {
            char *data_file;
            ret = opal_asprintf (&data_file, "%s" OPAL_PATH_SEP "osc_sm.%s.%x.%d.%s",
                                 mca_osc_sm_component.backing_directory, ompi_process_info.nodename,
                                 OMPI_PROC_MY_NAME->jobid, (int) OMPI_PROC_MY_NAME->vpid,
                                 ompi_comm_print_cid(module->comm));
            if (ret < 0) {
                free(rbuf);
                ret = OMPI_ERR_OUT_OF_RESOURCE;
                goto error;
            }

            ret = opal_shmem_segment_create (&module->seg_ds, data_file, total + data_base_size);
            free(data_file);
            if (OPAL_SUCCESS != ret) {
                free(rbuf);
                goto error;
            }

            unlink_needed = true;
        }

        ret = module->comm->c_coll->coll_bcast (&module->seg_ds, sizeof (module->seg_ds), MPI_BYTE, 0,
                                                module->comm, module->comm->c_coll->coll_bcast_module);
        if (OMPI_SUCCESS != ret) {
            free(rbuf);
            goto error;
        }

        module->segment_base = opal_shmem_segment_attach (&module->seg_ds);
        if (NULL == module->segment_base) {
            free(rbuf);
            goto error;
        }

#if defined(SYS_get_mempolicy) && HWLOC_API_VERSION >= 0x00020000
        /* The backing object must still be visible to all ranks. */
        ret = sm_localize_window(module, rbuf, comm_size, data_base_size, pagesize);
        if (OMPI_SUCCESS != ret) {
            free(rbuf);
            goto error;
        }
#endif
        /* wait for all processes to attach */
        ret = module->comm->c_coll->coll_barrier (module->comm, module->comm->c_coll->coll_barrier_module);
        if (OMPI_SUCCESS != ret) {
            free(rbuf);
            goto error;
        }

        if (0 == ompi_comm_rank (module->comm)) {
            opal_shmem_unlink (&module->seg_ds);
            unlink_needed = false;
        }

        module->sizes = malloc(sizeof(size_t) * comm_size);
        if (NULL == module->sizes) return OMPI_ERR_TEMP_OUT_OF_RESOURCE;
        module->bases = malloc(sizeof(void*) * comm_size);
        if (NULL == module->bases) return OMPI_ERR_TEMP_OUT_OF_RESOURCE;
        module->posts = calloc (comm_size, sizeof (module->posts[0]));
        if (NULL == module->posts) return OMPI_ERR_TEMP_OUT_OF_RESOURCE;

        /* set module->posts[0] first to ensure 64-bit alignment */
        module->posts[0] = (osc_sm_post_atomic_type_t *) (module->segment_base);
        module->global_state = (ompi_osc_sm_global_state_t *) (module->posts[0] + comm_size * post_size);
        module->node_states = (ompi_osc_sm_node_state_t *) (module->global_state + 1);

        for (i = 0, total = data_base_size ; i < comm_size ; ++i) {
            if (i > 0) {
                module->posts[i] = module->posts[i - 1] + post_size;
            }

            module->sizes[i] = rbuf[i][SM_LENGTH];
            if (module->sizes[i] || !module->noncontig) {
                module->bases[i] = ((char *) module->segment_base) + total;
                total += module->sizes[i];
                if (module->noncontig) {
                    total += OPAL_ALIGN_PAD_AMOUNT(total, pagesize);
                }
            } else {
                module->bases[i] = NULL;
            }
        }

        free(rbuf);
    }

    /* initialize my state shared */
    module->my_node_state = &module->node_states[ompi_comm_rank(module->comm)];
    memset (module->my_node_state, 0, sizeof(*module->my_node_state));

    *base = module->bases[ompi_comm_rank(module->comm)];

    opal_atomic_lock_init(&module->my_node_state->accumulate_lock, OPAL_ATOMIC_LOCK_UNLOCKED);

    /* share everyone's displacement units. */
    module->disp_units = malloc(sizeof(ptrdiff_t) * comm_size);
    ret = module->comm->c_coll->coll_allgather(&disp_unit, sizeof(ptrdiff_t), MPI_BYTE,
                                              module->disp_units, sizeof(ptrdiff_t), MPI_BYTE,
                                              module->comm,
                                              module->comm->c_coll->coll_allgather_module);
    if (OMPI_SUCCESS != ret) goto error;

    module->start_group = NULL;
    module->post_group = NULL;

    /* initialize synchronization code */
    module->my_sense = 1;

    module->outstanding_locks = calloc(comm_size, sizeof(enum ompi_osc_sm_locktype_t));
    if (NULL == module->outstanding_locks) {
        ret = OMPI_ERR_TEMP_OUT_OF_RESOURCE;
        goto error;
    }

    if (0 == ompi_comm_rank(module->comm)) {
#if HAVE_PTHREAD_CONDATTR_SETPSHARED && HAVE_PTHREAD_MUTEXATTR_SETPSHARED
        pthread_mutexattr_t mattr;
        pthread_condattr_t cattr;
        bool blocking_fence=false;
        int flag;

        if (OMPI_SUCCESS != opal_info_get_bool(info, "blocking_fence",
                                               &blocking_fence, &flag)) {
            goto error;
        }

        if (flag && blocking_fence) {
            ret = pthread_mutexattr_init(&mattr);
            ret = pthread_mutexattr_setpshared(&mattr, PTHREAD_PROCESS_SHARED);
            if (ret != 0) {
                module->global_state->use_barrier_for_fence = 1;
            } else {
                ret = pthread_mutex_init(&module->global_state->mtx, &mattr);
                if (ret != 0) {
                    module->global_state->use_barrier_for_fence = 1;
                } else {
                    pthread_condattr_init(&cattr);
                    pthread_condattr_setpshared(&cattr, PTHREAD_PROCESS_SHARED);
                    ret = pthread_cond_init(&module->global_state->cond, &cattr);
                    if (ret != 0) return OMPI_ERROR;
                    pthread_condattr_destroy(&cattr);
                }
            }
            module->global_state->use_barrier_for_fence = 0;
            module->global_state->sense = module->my_sense;
            module->global_state->count = comm_size;
            pthread_mutexattr_destroy(&mattr);
        } else {
            module->global_state->use_barrier_for_fence = 1;
        }
#else
        module->global_state->use_barrier_for_fence = 1;
#endif
    }

    ret = module->comm->c_coll->coll_barrier(module->comm,
                                            module->comm->c_coll->coll_barrier_module);
    if (OMPI_SUCCESS != ret) goto error;

    *model = MPI_WIN_UNIFIED;

    return OMPI_SUCCESS;

 error:

    if (0 == ompi_comm_rank (module->comm) && unlink_needed) {
        opal_shmem_unlink (&module->seg_ds);
    }

    ompi_osc_sm_free (win);

    return ret;
}


int
ompi_osc_sm_shared_query(struct ompi_win_t *win, int rank, size_t *size, ptrdiff_t *disp_unit, void *baseptr)
{
    ompi_osc_sm_module_t *module =
        (ompi_osc_sm_module_t*) win->w_osc_module;

    if (MPI_PROC_NULL != rank) {
        *size = module->sizes[rank];
        *((void**) baseptr) = module->bases[rank];
        *disp_unit = module->disp_units[rank];
    } else {
        int i = 0;

        *size = 0;
        *((void**) baseptr) = NULL;
        *disp_unit = 0;
        for (i = 0 ; i < ompi_comm_size(module->comm) ; ++i) {
            if (0 != module->sizes[i]) {
                *size = module->sizes[i];
                *((void**) baseptr) = module->bases[i];
                *disp_unit = module->disp_units[i];
                break;
            }
        }
    }

    return OMPI_SUCCESS;
}


int
ompi_osc_sm_attach(struct ompi_win_t *win, void *base, size_t len)
{
    ompi_osc_sm_module_t *module =
        (ompi_osc_sm_module_t*) win->w_osc_module;

    if (module->flavor != MPI_WIN_FLAVOR_DYNAMIC) {
        return MPI_ERR_RMA_ATTACH;
    }
    return OMPI_SUCCESS;
}


int
ompi_osc_sm_detach(struct ompi_win_t *win, const void *base)
{
    ompi_osc_sm_module_t *module =
        (ompi_osc_sm_module_t*) win->w_osc_module;

    if (module->flavor != MPI_WIN_FLAVOR_DYNAMIC) {
        return MPI_ERR_RMA_ATTACH;
    }
    return OMPI_SUCCESS;
}


int
ompi_osc_sm_free(struct ompi_win_t *win)
{
    ompi_osc_sm_module_t *module =
        (ompi_osc_sm_module_t*) win->w_osc_module;

    /* free memory */
    if (NULL != module->segment_base) {
        /* synchronize */
        module->comm->c_coll->coll_barrier(module->comm,
                                          module->comm->c_coll->coll_barrier_module);

        opal_shmem_segment_detach (&module->seg_ds);
    } else {
        free(module->node_states);
        free(module->global_state);
        if (NULL != module->bases) {
            mca_mpool_base_default_module->mpool_free(mca_mpool_base_default_module,
                                                      module->bases[0]);
        }
    }
    free(module->disp_units);
    free(module->outstanding_locks);
    free(module->sizes);
    free(module->bases);

    free (module->posts);

    /* cleanup */
    ompi_comm_free(&module->comm);

    OBJ_DESTRUCT(&module->lock);

    free(module);

    return OMPI_SUCCESS;
}


int
ompi_osc_sm_set_info(struct ompi_win_t *win, struct opal_info_t *info)
{
    ompi_osc_sm_module_t *module =
        (ompi_osc_sm_module_t*) win->w_osc_module;

    /* enforce collectiveness... */
    return module->comm->c_coll->coll_barrier(module->comm,
                                             module->comm->c_coll->coll_barrier_module);
}


int
ompi_osc_sm_get_info(struct ompi_win_t *win, struct opal_info_t **info_used)
{
    ompi_osc_sm_module_t *module =
        (ompi_osc_sm_module_t*) win->w_osc_module;

    opal_info_t *info = OBJ_NEW(opal_info_t);
    if (NULL == info) return OMPI_ERR_TEMP_OUT_OF_RESOURCE;

    if (module->flavor == MPI_WIN_FLAVOR_SHARED) {
        opal_info_set(info, "blocking_fence",
                      (1 == module->global_state->use_barrier_for_fence) ? "true" : "false");
        opal_info_set(info, "alloc_shared_noncontig",
                      (module->noncontig) ? "true" : "false");
    }

    *info_used = info;

    return OMPI_SUCCESS;
}
