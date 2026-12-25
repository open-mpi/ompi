/* -*- Mode: C; c-basic-offset:4 ; indent-tabs-mode:nil -*- */
/*
 * Copyright (c) 2024 - 2026 Advanced Micro Devices, Inc. All rights reserved.
 * Copyright (c) 2026        NVIDIA Corporation.  All rights reserved.
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 * SPDX-License-Identifier: BSD-3-Clause-Open-MPI
 */

#ifndef MCA_COLL_ACOLL_EXPORT_H
#define MCA_COLL_ACOLL_EXPORT_H

#include "ompi_config.h"

#include "mpi.h"
#include "ompi/communicator/communicator.h"
#include "ompi/mca/coll/base/coll_base_functions.h"
#include "ompi/mca/coll/coll.h"
#include "ompi/mca/mca.h"
#include "ompi/request/request.h"

#include "opal/mca/accelerator/accelerator.h"
#include "opal/mca/shmem/base/base.h"
#include "opal/mca/shmem/shmem.h"

// For smsc
#include "opal/mca/smsc/smsc.h"

BEGIN_C_DECLS

/* Globally exported variables */
OMPI_DECLSPEC extern const mca_coll_base_component_3_0_0_t mca_coll_acoll_component;
extern int mca_coll_acoll_priority;
extern int mca_coll_acoll_max_comms;
extern int mca_coll_acoll_comm_size_thresh;
extern int mca_coll_acoll_sg_size;
extern int mca_coll_acoll_sg_scale;
extern int mca_coll_acoll_node_size;
extern int mca_coll_acoll_force_numa;
extern int mca_coll_acoll_use_dynamic_rules;
extern int mca_coll_acoll_disable_shmbcast;
extern int mca_coll_acoll_mnode_enable;
extern int mca_coll_acoll_bcast_lin0;
extern int mca_coll_acoll_bcast_lin1;
extern int mca_coll_acoll_bcast_lin2;
extern int mca_coll_acoll_bcast_nonsg;
extern int mca_coll_acoll_bcast_socket;
extern int mca_coll_acoll_allgather_lin;
extern int mca_coll_acoll_allgather_ring_1;

/* API functions */
int mca_coll_acoll_init_query(bool enable_progress_threads, bool enable_mpi_threads);
mca_coll_base_module_t *mca_coll_acoll_comm_query(struct ompi_communicator_t *comm, int *priority);

int mca_coll_acoll_module_enable(mca_coll_base_module_t *module, struct ompi_communicator_t *comm);

int mca_coll_acoll_allgather(const void *sbuf, size_t scount, struct ompi_datatype_t *sdtype,
                             void *rbuf, size_t rcount, struct ompi_datatype_t *rdtype,
                             struct ompi_communicator_t *comm, mca_coll_base_module_t *module);

int mca_coll_acoll_bcast(void *buff, size_t count, struct ompi_datatype_t *datatype, int root,
                         struct ompi_communicator_t *comm, mca_coll_base_module_t *module);

int mca_coll_acoll_gather_intra(const void *sbuf, size_t scount, struct ompi_datatype_t *sdtype,
                                void *rbuf, size_t rcount, struct ompi_datatype_t *rdtype, int root,
                                struct ompi_communicator_t *comm, mca_coll_base_module_t *module);

int mca_coll_acoll_alltoall(const void *sbuf, size_t scount,
                            struct ompi_datatype_t *sdtype,
                            void* rbuf, size_t rcount,
                            struct ompi_datatype_t *rdtype,
                            struct ompi_communicator_t *comm,
                            mca_coll_base_module_t *module);

int mca_coll_acoll_reduce_intra(const void *sbuf, void *rbuf, size_t count,
                                struct ompi_datatype_t *dtype, struct ompi_op_t *op, int root,
                                struct ompi_communicator_t *comm, mca_coll_base_module_t *module);

int mca_coll_acoll_allreduce_intra(const void *sbuf, void *rbuf, size_t count,
                                   struct ompi_datatype_t *dtype, struct ompi_op_t *op,
                                   struct ompi_communicator_t *comm,
                                   mca_coll_base_module_t *module);

int mca_coll_acoll_barrier_intra(struct ompi_communicator_t *comm, mca_coll_base_module_t *module);

END_C_DECLS

#define MCA_COLL_ACOLL_ROOT_CHANGE_THRESH 10
#define MCA_COLL_ACOLL_SPLIT_FACTOR_LIST_LEN 6
#define MCA_COLL_ACOLL_SPLIT_FACTOR_LIST {2, 4, 8, 16, 32, 64}
#define MCA_COLL_ACOLL_PROGRESS_COUNT 10000

/* Hybrid backoff spin-wait thresholds for intra-node synchronization */
#define MCA_COLL_ACOLL_SPIN_FAST_PATH_ITERS 200    /* Pure spinning iterations */
#define MCA_COLL_ACOLL_SPIN_MEDIUM_PATH_ITERS 300  /* Moderate progress iterations */
#define MCA_COLL_ACOLL_SPIN_MEDIUM_PATH_FREQ 20    /* Progress call frequency in medium path */
#define MCA_COLL_ACOLL_SPIN_SLOW_PATH_MAX_FREQ 3   /* Max progress call frequency in slow path */

typedef enum MCA_COLL_ACOLL_SG_SIZES {
    MCA_COLL_ACOLL_SG_SIZE_1 = 8,
    MCA_COLL_ACOLL_SG_SIZE_2 = 16
} MCA_COLL_ACOLL_SG_SIZES;

typedef enum MCA_COLL_ACOLL_SG_SCALES {
    MCA_COLL_ACOLL_SG_SCALE_1 = 1,
    MCA_COLL_ACOLL_SG_SCALE_2 = 2,
    MCA_COLL_ACOLL_SG_SCALE_3 = 4,
    MCA_COLL_ACOLL_SG_SCALE_4 = 8,
    MCA_COLL_ACOLL_SG_SCALE_5 = 16
} MCA_COLL_ACOLL_SG_SCALES;

typedef enum MCA_COLL_ACOLL_SUBCOMMS {
    MCA_COLL_ACOLL_NODE_L = 0,
    MCA_COLL_ACOLL_INTRA,
    MCA_COLL_ACOLL_SOCK_L,
    MCA_COLL_ACOLL_NUMA_L,
    MCA_COLL_ACOLL_L3_L,
    MCA_COLL_ACOLL_LEAF,
    MCA_COLL_ACOLL_NUM_SC
} MCA_COLL_ACOLL_SUBCOMMS;

typedef enum MCA_COLL_ACOLL_LAYERS {
    MCA_COLL_ACOLL_LYR_NODE = 0,
    MCA_COLL_ACOLL_LYR_SOCKET,
    MCA_COLL_ACOLL_NUM_LAYERS
} MCA_COLL_ACOLL_LAYERS;

typedef enum MCA_COLL_ACOLL_BASE_LYRS {
    MCA_COLL_ACOLL_L3CACHE = 0,
    MCA_COLL_ACOLL_NUMA,
    MCA_COLL_ACOLL_NUM_BASE_LYRS
} MCA_COLL_ACOLL_BASE_LYRS;

typedef struct coll_acoll_smsc_info {
    mca_smsc_endpoint_t **ep;
    void **rreg;
    void **sreg;
} coll_acoll_smsc_info_t;

typedef struct coll_acoll_data {
    void **allshm_sbuf;
    void **allshm_rbuf;
    void *scratch;
    void **smsc_saddr;
    void **smsc_raddr;

    opal_shmem_ds_t *allshmseg_id;
    void **allshmmmap_sbuf;
    bool *allshm_attached;
    coll_acoll_smsc_info_t smsc_info;

    int comm_size;
    int l1_local_rank;
    int l2_local_rank;
    int l1_gp_size;
    int *l1_gp;
    int *l2_gp;
    int l2_gp_size;
    int offset[4];
    int sync[2];
} coll_acoll_data_t;

/* The enum literals are used as indices into arrays and values are
 * assigned to the enum literals so as to ensure it is valid irrespective
 * of what the compiler assigns. */
typedef enum MCA_COLL_ACOLL_R2R_DIST {
    DIST_CORE = 0,
    DIST_L3CACHE,
    DIST_NUMA,
    DIST_SOCKET,
    DIST_NODE,
    DIST_END
} MCA_COLL_ACOLL_R2R_DIST_T;

typedef struct coll_acoll_subcomms {
    ompi_communicator_t *local_comm;
    ompi_communicator_t *local_r_comm;
    ompi_communicator_t *leader_comm;
    ompi_communicator_t *subgrp_comm;
    ompi_communicator_t *numa_comm;
    ompi_communicator_t *base_comm[MCA_COLL_ACOLL_NUM_BASE_LYRS][MCA_COLL_ACOLL_NUM_LAYERS];
    ompi_communicator_t *orig_comm;
    ompi_communicator_t *socket_comm;
    ompi_communicator_t *socket_ldr_comm;
    ompi_communicator_t *split_comm[MCA_COLL_ACOLL_SPLIT_FACTOR_LIST_LEN]; // AllToAll odd even split comm
    int num_nodes;
    int derived_node_size;
    int is_root_node;
    int is_root_sg;
    int is_root_numa;
    int is_root_socket;
    int local_root[MCA_COLL_ACOLL_NUM_LAYERS];
    int outer_grp_root;
    int subgrp_root;
    int numa_root;
    int socket_ldr_root;
    int base_root[MCA_COLL_ACOLL_NUM_BASE_LYRS][MCA_COLL_ACOLL_NUM_LAYERS];
    int base_rank[MCA_COLL_ACOLL_NUM_BASE_LYRS][MCA_COLL_ACOLL_NUM_LAYERS];
    int socket_rank;
    int subgrp_size;
    int initialized;
    int prev_init_root;
    int num_root_change;
    MCA_COLL_ACOLL_R2R_DIST_T r2r_dist;

    ompi_communicator_t *numa_comm_ldrs;
    ompi_communicator_t *node_comm;
    ompi_communicator_t *inter_comm;
    int cid;
    coll_acoll_data_t *data;
    bool initialized_data;
    bool shm_init_failed;
    int barrier_algo;
    uint64_t smsc_buf_size;
    int without_smsc;
    int smsc_use_sr_buf;

} coll_acoll_subcomms_t;

typedef struct coll_acoll_reserve_mem {
    void *reserve_mem;
    uint64_t reserve_mem_size;
    bool reserve_mem_allocate;
    bool reserve_mem_in_use;
} coll_acoll_reserve_mem_t;

typedef struct {
    int split_factor;
    size_t psplit_msg_thresh;
} coll_acoll_alltoall_attr_t;

struct mca_coll_acoll_module_t {
    mca_coll_base_module_t super;
    MCA_COLL_ACOLL_SG_SIZES sg_size;
    MCA_COLL_ACOLL_SG_SCALES sg_scale;
    int sg_cnt;
    // Todo: Remove log2 variables
    int log2_sg_cnt;
    int node_cnt;
    int log2_node_cnt;
    int force_numa;
    int use_dyn_rules;
    int disable_shmbcast;
    int disable_fallback;
    int red_algo;
    // Todo: Use substructure for every API related ones
    int use_mnode;
    int use_lin0;
    int use_lin1;
    int use_lin2;
    int use_socket;
    int mnode_sg_size;
    int mnode_log2_sg_size;
    int allg_lin;
    int allg_ring;
    int max_comms;
    coll_acoll_subcomms_t **subc;
    coll_acoll_reserve_mem_t reserve_mem_s;
    int num_subc;
    coll_acoll_alltoall_attr_t alltoall_attr;
    // 1 if SMSC, in particular xpmem is available, 0 otherwise
    int has_smsc;
};

typedef struct mca_coll_acoll_module_t mca_coll_acoll_module_t;
OMPI_DECLSPEC OBJ_CLASS_DECLARATION(mca_coll_acoll_module_t);

static inline void coll_acoll_subc_forget_comm(mca_coll_acoll_module_t *module,
                                               ompi_communicator_t *comm);

/**
 * Free a sub-communicator that was OBJ_RETAIN'd by the module.
 * Releases the ownership reference safely: ompi_comm_free handles
 * attribute cleanup + one OBJ_RELEASE; if the sub-comm survives
 * (ownership ref still held), ompi_comm_lookup finds it and
 * OBJ_RELEASE drops it to zero.
 */
static inline void coll_acoll_subcomm_free(mca_coll_acoll_module_t *module,
                                           ompi_communicator_t **comm)
{
    if ((NULL != *comm) && (MPI_COMM_NULL != *comm)) {
        int cid = (*comm)->c_index;
        coll_acoll_subc_forget_comm(module, *comm);
        ompi_comm_free(comm);
        ompi_communicator_t *tmp = ompi_comm_lookup(cid);
        if (NULL != tmp) {
            OBJ_RELEASE(tmp);
        }
    }
    *comm = NULL;
}

/* Free all sub-communicators derived by comm_split_init */
static inline void coll_acoll_subc_free_comms(mca_coll_acoll_module_t *module,
                                              coll_acoll_subcomms_t *subc)
{
    coll_acoll_subcomm_free(module, &(subc->local_comm));
    coll_acoll_subcomm_free(module, &(subc->local_r_comm));
    coll_acoll_subcomm_free(module, &(subc->leader_comm));
    coll_acoll_subcomm_free(module, &(subc->subgrp_comm));
    coll_acoll_subcomm_free(module, &(subc->socket_comm));
    coll_acoll_subcomm_free(module, &(subc->socket_ldr_comm));
    coll_acoll_subcomm_free(module, &(subc->numa_comm));
    coll_acoll_subcomm_free(module, &(subc->numa_comm_ldrs));
    for (int k = 0; k < MCA_COLL_ACOLL_NUM_BASE_LYRS; k++) {
        for (int j = 0; j < MCA_COLL_ACOLL_NUM_LAYERS; j++) {
            coll_acoll_subcomm_free(module, &(subc->base_comm[k][j]));
        }
    }

    for (int k = 0; k < MCA_COLL_ACOLL_SPLIT_FACTOR_LIST_LEN; ++k) {
        coll_acoll_subcomm_free(module, &(subc->split_comm[k]));
    }
    subc->initialized = 0;
}

static inline void coll_acoll_subc_destroy(mca_coll_acoll_module_t *module,
                                           coll_acoll_subcomms_t *subc)
{
    for (int i = 0; i < module->num_subc; i++) {
        if (subc == module->subc[i]) {
            module->subc[i] = module->subc[module->num_subc - 1];
            module->subc[module->num_subc - 1] = NULL;
            module->num_subc--;
            break;
        }
    }

    if (subc->initialized_data) {
        coll_acoll_data_t *data = subc->data;
        if (NULL != data) {
            /* Segments are unlinked in coll_acoll_init; only unmap here.
             * subc->orig_comm may already be freed. */
            if ((NULL != data->allshm_attached) && (NULL != data->allshmseg_id)) {
                for (int j = 0; j < data->comm_size; j++) {
                    if (data->allshm_attached[j]) {
                        opal_shmem_segment_detach(&data->allshmseg_id[j]);
                    }
                }
            }
            free(data->allshm_attached);
            data->allshm_attached = NULL;
            free(data->smsc_info.sreg);
            data->smsc_info.sreg = NULL;
            free(data->smsc_info.rreg);
            data->smsc_info.rreg = NULL;
            free(data->smsc_saddr);
            data->smsc_saddr = NULL;
            free(data->smsc_raddr);
            data->smsc_raddr = NULL;
            free(data->allshm_sbuf);
            data->allshm_sbuf = NULL;
            free(data->allshm_rbuf);
            data->allshm_rbuf = NULL;
            free(data->scratch);
            data->scratch = NULL;
            free(data->allshmseg_id);
            data->allshmseg_id = NULL;
            free(data->allshmmmap_sbuf);
            data->allshmmmap_sbuf = NULL;
            free(data->l1_gp);
            data->l1_gp = NULL;
            free(data->l2_gp);
            data->l2_gp = NULL;
            free(data);
            data = NULL;
        }
    }

    coll_acoll_subc_free_comms(module, subc);
    free(subc);
}

/* Drop the subc of a comm acoll is about to free */
static inline void coll_acoll_subc_forget_comm(mca_coll_acoll_module_t *module,
                                               ompi_communicator_t *comm)
{
    if (NULL == comm) {
        return;
    }


    for (int i = 0; i < module->num_subc;) {
        if (comm == module->subc[i]->orig_comm) {
            coll_acoll_subc_destroy(module, module->subc[i]);
            i = 0;
        } else {
            i++;
        }
    }
}

#endif /* MCA_COLL_ACOLL_EXPORT_H */
