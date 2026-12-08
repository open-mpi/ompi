/* -*- Mode: C; c-basic-offset:4 ; indent-tabs-mode:nil -*- */
/*
 * Copyright (c) 2004-2006 The Trustees of Indiana University and Indiana
 *                         University Research and Technology
 *                         Corporation.  All rights reserved.
 * Copyright (c) 2004-2016 The University of Tennessee and The University
 *                         of Tennessee Research Foundation.  All rights
 *                         reserved.
 * Copyright (c) 2004-2006 High Performance Computing Center Stuttgart,
 *                         University of Stuttgart.  All rights reserved.
 * Copyright (c) 2004-2006 The Regents of the University of California.
 *                         All rights reserved.
 * Copyright (c) 2006-2015 Cisco Systems, Inc.  All rights reserved.
 * Copyright (c) 2010-2012 Oak Ridge National Labs.  All rights reserved.
 * Copyright (c) 2012-2015 Los Alamos National Security, LLC.  All rights
 *                         reserved.
 * Copyright (c) 2013-2020 Intel, Inc.  All rights reserved.
 * Copyright (c) 2014-2017 Research Organization for Information Science
 *                         and Technology (RIST). All rights reserved.
 * Copyright (c) 2015-2017 Mellanox Technologies. All rights reserved.
 *
 * Copyright (c) 2021      Nanook Consulting.  All rights reserved.
 * Copyright (c) 2026      NVIDIA Corporation.  All rights reserved.
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 * SPDX-License-Identifier: BSD-3-Clause-Open-MPI
 */

#include "ompi_config.h"

#include <string.h>
#include <strings.h>

#include "ompi/constants.h"
#include "opal/datatype/opal_convertor.h"
#include "opal/mca/threads/mutex.h"
#include "opal/util/arch.h"
#include "opal/util/show_help.h"
#include "opal/mca/hwloc/base/base.h"
#include "opal/mca/pmix/pmix-internal.h"
#include "opal/util/argv.h"

#include "ompi/proc/proc.h"
#include "ompi/communicator/communicator.h"
#include "ompi/datatype/ompi_datatype.h"
#include "ompi/runtime/mpiruntime.h"
#include "ompi/runtime/ompi_modex.h"
#include "ompi/runtime/params.h"
#include "ompi/mca/pml/pml.h"

#define OPAL_JOBID_CONTINUOUS 0

opal_list_t  ompi_proc_list = {{0}};
static opal_mutex_t ompi_proc_lock;
static opal_hash_table_t ompi_proc_hash;
#if OPAL_ENABLE_HETEROGENEOUS_SUPPORT
/* Serializes architecture (and convertor) seeding, reachable from any
 * thread that first talks to a peer. Not ompi_proc_lock: that one is
 * held across complete_init_single. */
static opal_mutex_t ompi_proc_arch_lock = OPAL_MUTEX_STATIC_INIT;
#endif

ompi_proc_t* ompi_proc_local_proc = NULL;

/* The jobs we have been introduced to, and so the only jobs a name we
 * are handed can legitimately belong to: our own, plus every job the
 * runtime has told us about through ompi_proc_find_and_add(). Entries
 * are never removed -- a job that has departed is still a job whose
 * names were once valid, and keeping it only means we get one step
 * further before failing to reach it, which is today's behaviour
 * anyway. One entry per job, so linear search is the right shape.
 * Guarded by ompi_proc_lock. */
static ompi_jobid_t *ompi_proc_jobids = NULL;
static size_t ompi_proc_num_jobids = 0;
static size_t ompi_proc_max_jobids = 0;

static void ompi_proc_construct(ompi_proc_t* proc);
static void ompi_proc_destruct(ompi_proc_t* proc);
static ompi_proc_t *ompi_proc_for_name_nolock (const opal_process_name_t proc_name);

/* Both require ompi_proc_lock, except during init and finalize where
 * there is by definition nobody to race. */
static bool ompi_proc_jobid_known_nolock (ompi_jobid_t jobid)
{
    for (size_t i = 0 ; i < ompi_proc_num_jobids ; ++i) {
        if (jobid == ompi_proc_jobids[i]) {
            return true;
        }
    }

    return false;
}

static void ompi_proc_jobid_learn_nolock (ompi_jobid_t jobid)
{
    if (ompi_proc_jobid_known_nolock (jobid)) {
        return;
    }

    if (ompi_proc_num_jobids == ompi_proc_max_jobids) {
        size_t grown = (0 == ompi_proc_max_jobids) ? 4 : 2 * ompi_proc_max_jobids;
        ompi_jobid_t *jobids = (ompi_jobid_t *) realloc (ompi_proc_jobids,
                                                         grown * sizeof (*jobids));
        if (NULL == jobids) {
            /* Nothing useful to do about it here, and failing closed would
             * refuse a peer we are legitimately talking to. Leave the set
             * as it is; the worst case is the unbounded lookup we used to
             * do unconditionally. */
            return;
        }
        ompi_proc_jobids = jobids;
        ompi_proc_max_jobids = grown;
    }

    ompi_proc_jobids[ompi_proc_num_jobids++] = jobid;
}

/* DPP: processes of our own job can be added after launch (PSet operations such
 * as GROW). ompi_proc_complete_init() only learned the locality of the processes
 * that existed at launch, and the job-level data cached by our PMIx client
 * predates the new ones. Without help, node-local newcomers are treated as remote
 * here while they treat us as local - btl/sm and locality-aware collectives
 * (e.g. coll/han) then disagree. These track the current set of local peers. */
static char **ompi_proc_dyn_local_peers = NULL;
static uint32_t ompi_proc_dyn_job_size = 0;
/* protects the two above. Lock order: ompi_proc_lock before ompi_proc_dyn_lock */
static opal_mutex_t ompi_proc_dyn_lock = OPAL_MUTEX_STATIC_INIT;

OBJ_CLASS_INSTANCE(
    ompi_proc_t,
    opal_proc_t,
    ompi_proc_construct,
    ompi_proc_destruct
);


void ompi_proc_construct(ompi_proc_t* proc)
{
#if OPAL_ENABLE_FT_MPI
    proc->proc_active = true;
#endif
    bzero(proc->proc_endpoints, sizeof(proc->proc_endpoints));

    /* By default all processors are supposedly having the same architecture as me. Thus,
     * by default we run in a homogeneous environment. Later, when the RTE can tell us
     * the arch of the remote nodes, we will have to set the convertors to the correct
     * architecture.
     */
    OBJ_RETAIN( ompi_mpi_local_convertor );
    proc->super.proc_convertor = ompi_mpi_local_convertor;
}


void ompi_proc_destruct(ompi_proc_t* proc)
{
    /* As all the convertors are created with OBJ_NEW we can just call OBJ_RELEASE. All, except
     * the local convertor, will get destroyed at some point here. If the reference count is correct
     * the local convertor (who has the reference count increased in the datatype) will not get
     * destroyed here. It will be destroyed later when the ompi_datatype_finalize is called.
     */
    OBJ_RELEASE( proc->super.proc_convertor );
    opal_mutex_lock (&ompi_proc_lock);
    opal_list_remove_item(&ompi_proc_list, (opal_list_item_t*)proc);
    opal_hash_table_remove_value_ptr (&ompi_proc_hash, &proc->super.proc_name, sizeof (proc->super.proc_name));
    opal_mutex_unlock (&ompi_proc_lock);
}

static pmix_status_t ompi_proc_dyn_get_job_value (const char *key, pmix_value_t **val)
{
    pmix_proc_t wildcard;
    pmix_info_t info;
    pmix_status_t rc;

    PMIX_LOAD_PROCID(&wildcard, opal_process_info.myprocid.nspace, PMIX_RANK_WILDCARD);
    PMIX_INFO_LOAD(&info, PMIX_GET_REFRESH_CACHE, NULL, PMIX_BOOL);
    rc = PMIx_Get(&wildcard, key, &info, 1, val);
    PMIX_INFO_DESTRUCT(&info);

    return rc;
}

static void ompi_proc_dyn_refresh_local_peers (void)
{
    pmix_value_t *val = NULL;
    pmix_status_t rc;

    /* DPP: PRRTE re-registers the job after a PSet operation, but our PMIx client
     * keeps the job info it got at connect time: PMIX_GET_REFRESH_CACHE only
     * re-fetches modex data, not the per-process info of the registration
     * (PMIX_LOCAL_RANK, PMIX_NODE_RANK, PMIX_LOCALITY_STRING, PMIX_HOSTNAME, ...),
     * so for processes added later those keys were NOT_FOUND. Re-fetch the
     * current job info from the server. */
    rc = PMIx_Get_job_data ();
    if (PMIX_SUCCESS != rc) {
        opal_output_verbose (5, ompi_comm_output,
                             "proc: could not re-fetch job info: %s", PMIx_Error_string (rc));
    }

    rc = ompi_proc_dyn_get_job_value (PMIX_LOCAL_PEERS, &val);
    if (PMIX_SUCCESS == rc && NULL != val && PMIX_STRING == val->type) {
        opal_argv_free (ompi_proc_dyn_local_peers);
        ompi_proc_dyn_local_peers = opal_argv_split (val->data.string, ',');
        /* keep the number of local peers (excluding myself) in sync */
        opal_process_info.num_local_peers = opal_argv_count (ompi_proc_dyn_local_peers) - 1;
    }
    if (NULL != val) {
        PMIX_VALUE_RELEASE(val);
        val = NULL;
    }

    rc = ompi_proc_dyn_get_job_value (PMIX_JOB_SIZE, &val);
    if (PMIX_SUCCESS == rc && NULL != val) {
        PMIX_VALUE_GET_NUMBER(rc, val, ompi_proc_dyn_job_size, uint32_t);
    }
    if (NULL != val) {
        PMIX_VALUE_RELEASE(val);
    }
}

/* call with ompi_proc_dyn_lock held */
static bool ompi_proc_dyn_is_local_peer (ompi_vpid_t vpid)
{
    for (int i = 0 ; NULL != ompi_proc_dyn_local_peers && NULL != ompi_proc_dyn_local_peers[i] ; ++i) {
        if (vpid == strtoul (ompi_proc_dyn_local_peers[i], NULL, 10)) {
            return true;
        }
    }

    return false;
}

static inline bool ompi_proc_dyn_is_late (const opal_process_name_t *name)
{
    return name->jobid == OMPI_PROC_MY_NAME->jobid && name->vpid >= opal_process_info.num_procs;
}

/* call with ompi_proc_dyn_lock held */
static inline bool ompi_proc_dyn_view_is_stale (ompi_vpid_t vpid)
{
    /* only go to the PMIx server if our cached view predates this process */
    return !ompi_proc_dyn_is_local_peer (vpid) && vpid >= ompi_proc_dyn_job_size;
}

/**
 * Refresh the view of the local peers for a process of my job that was added
 * after launch, if needed. Call this without ompi_proc_lock held, so the round
 * trip to the PMIx server does not block other threads looking up processes.
 */
static void ompi_proc_dyn_prepare (const opal_process_name_t *name)
{
    if (!ompi_proc_dyn_is_late (name)) {
        return;
    }

    opal_mutex_lock (&ompi_proc_dyn_lock);
    if (ompi_proc_dyn_view_is_stale (name->vpid)) {
        ompi_proc_dyn_refresh_local_peers ();
    }
    opal_mutex_unlock (&ompi_proc_dyn_lock);
}

/**
 * Set the locality of a process of my job that was added after I was launched
 *
 * @param[in] proc ompi process structure (flags default to OPAL_PROC_NON_LOCAL)
 *
 * Processes that existed at launch are handled by ompi_proc_complete_init().
 * Normally ompi_proc_dyn_prepare() already refreshed the view; callers that
 * could not (ompi_proc_for_name_nolock() with the lock held) refresh here.
 */
static void ompi_proc_dyn_set_locality (ompi_proc_t *proc)
{
    ompi_vpid_t vpid = OMPI_CAST_RTE_NAME(&proc->super.proc_name)->vpid;
    uint16_t u16, *u16ptr = &u16;
    char *val = NULL;
    bool local;
    int ret;

    if (!ompi_proc_dyn_is_late (&proc->super.proc_name)) {
        return;
    }

    opal_mutex_lock (&ompi_proc_dyn_lock);
    if (ompi_proc_dyn_view_is_stale (vpid)) {
        ompi_proc_dyn_refresh_local_peers ();
    }
    local = ompi_proc_dyn_is_local_peer (vpid);
    opal_mutex_unlock (&ompi_proc_dyn_lock);

    if (!local) {
        return;
    }

    /* best: the relative locality computed by PMIx; next: compute it from the
     * peer's locality string like ompi_rte_init() does for the processes known at
     * launch; otherwise all we know is that the process shares our node */
    OPAL_MODEX_RECV_VALUE_OPTIONAL(ret, PMIX_LOCALITY, &proc->super.proc_name, &u16ptr, PMIX_UINT16);
    if (OPAL_SUCCESS == ret && OPAL_PROC_ON_LOCAL_NODE(u16)) {
        proc->super.proc_flags = u16;
        return;
    }

    u16 = OPAL_PROC_ON_CLUSTER | OPAL_PROC_ON_CU | OPAL_PROC_ON_NODE;
    if (NULL != opal_process_info.locality) {
        OPAL_MODEX_RECV_VALUE_OPTIONAL(ret, PMIX_LOCALITY_STRING, &proc->super.proc_name,
                                       &val, PMIX_STRING);
        if (OPAL_SUCCESS == ret && NULL != val) {
            uint16_t rel = opal_hwloc_compute_relative_locality (opal_process_info.locality, val);
            if (OPAL_PROC_ON_LOCAL_NODE(rel)) {
                u16 = rel;
            }
            free (val);
        }
    }
    proc->super.proc_flags = u16;

    /* store it like ompi_rte_init() does, so other users of PMIX_LOCALITY agree */
    {
        pmix_value_t pval;
        pmix_proc_t rproc;

        pval.type = PMIX_UINT16;
        pval.data.uint16 = u16;
        OPAL_PMIX_CONVERT_NAME(&rproc, &proc->super.proc_name);
        (void) PMIx_Store_internal (&rproc, PMIX_LOCALITY, &pval);
    }
}

/**
 * Allocate a new ompi_proc_T for the given jobid/vpid
 *
 * @param[in]  jobid Job identifier
 * @param[in]  vpid  Process identifier
 * @param[out] procp New ompi_proc_t structure
 *
 * This function allocates a new ompi_proc_t and inserts it into
 * the process list and hash table.
 */
static int ompi_proc_allocate (ompi_jobid_t jobid, ompi_vpid_t vpid, ompi_proc_t **procp) {
    ompi_proc_t *proc = OBJ_NEW(ompi_proc_t);

    opal_list_append(&ompi_proc_list, (opal_list_item_t*)proc);

    OMPI_CAST_RTE_NAME(&proc->super.proc_name)->jobid = jobid;
    OMPI_CAST_RTE_NAME(&proc->super.proc_name)->vpid = vpid;

    opal_hash_table_set_value_ptr (&ompi_proc_hash, &proc->super.proc_name, sizeof (proc->super.proc_name),
                                   proc);

    /* by default we consider process to be remote */
    proc->super.proc_flags = OPAL_PROC_NON_LOCAL;

    /* Built after the exchange delivered, so this peer's data is local */
    if (ompi_modex_all_ready()) {
        opal_proc_learned(&proc->super, OPAL_PROC_FLAG_AVAILABLE);
    }

    *procp = proc;

    return OMPI_SUCCESS;
}

#if OPAL_ENABLE_HETEROGENEOUS_SUPPORT
/**
 * Give the proc the peer's architecture, and a matching convertor if it
 * differs from ours. Must hold ompi_proc_arch_lock: seeding twice leaks
 * a convertor and drops a reference we no longer own.
 */
static int ompi_proc_seed_arch (ompi_proc_t *proc)
{
    /* if the proc is local, then no need to fetch it */
    if (OPAL_PROC_ON_LOCAL_NODE(proc->super.proc_flags)) {
        proc->super.proc_arch = opal_local_arch;
    } else {
        uint32_t *ui32ptr = &(proc->super.proc_arch);
        int ret;

        OPAL_MODEX_RECV_VALUE_OPTIONAL(ret, "OMPI_ARCH", &proc->super.proc_name,
                                       (void**)&ui32ptr, PMIX_UINT32);
        if (OPAL_SUCCESS == ret) {
            /* if arch is different than mine, create a new convertor for this proc */
            if (proc->super.proc_arch != opal_local_arch) {
                opal_convertor_t *convertor = opal_convertor_create(proc->super.proc_arch, 0);

                /* Built before the local one is let go, so that failing
                 * here leaves the proc with the convertor it had and
                 * unannounced, rather than with none and announced. */
                if (NULL == convertor) {
                    return OMPI_ERR_OUT_OF_RESOURCE;
                }
                OBJ_RELEASE(proc->super.proc_convertor);
                proc->super.proc_convertor = convertor;
            }
        } else if (OMPI_ERR_NOT_IMPLEMENTED == ret || ompi_modex_proc_ready(proc)) {
            /* Either the runtime lacks that key, or the peer's local
             * data holds no architecture: built without heterogeneous
             * support, so it can only be running ours. */
            proc->super.proc_arch = opal_local_arch;
        } else {
            /* Not published yet: proc_convertor is still the local one,
             * which would silently mistranslate, so the caller retries. */
            return OMPI_ERR_NOT_READY;
        }
    }

    /* The convertor has to be in place before the flag that announces
     * it: readers test the flag without the lock. */
    opal_atomic_wmb();
    opal_proc_learned(&proc->super, OPAL_PROC_FLAG_INITIALIZED);

    return OMPI_SUCCESS;
}
#endif  /* OPAL_ENABLE_HETEROGENEOUS_SUPPORT */

/**
 * Finish setting up an ompi_proc_t
 *
 * @param[in] proc ompi process structure
 *
 * This function contains the core code of ompi_proc_complete_init() and
 * ompi_proc_refresh(). The tasks performed by this function include
 * retrieving the hostname (if below the modex cutoff), determining the
 * remote architecture, and calculating the locality of the process.
 */
int ompi_proc_complete_init_single (ompi_proc_t *proc)
{
    if ((OMPI_CAST_RTE_NAME(&proc->super.proc_name)->jobid == OMPI_PROC_MY_NAME->jobid) &&
        (OMPI_CAST_RTE_NAME(&proc->super.proc_name)->vpid  == OMPI_PROC_MY_NAME->vpid)) {
        /* nothing else to do; our own architecture and data are here */
        opal_proc_learned(&proc->super,
                          OPAL_PROC_FLAG_AVAILABLE | OPAL_PROC_FLAG_INITIALIZED);
        return OMPI_SUCCESS;
    }

    if (OPAL_PROC_NON_LOCAL == proc->super.proc_flags ||
        0 == proc->super.proc_flags) {
        uint16_t u16, *u16ptr = &u16;
        int loc_ret;
        OPAL_MODEX_RECV_VALUE_OPTIONAL(loc_ret, PMIX_LOCALITY, &proc->super.proc_name,
                                       &u16ptr, PMIX_UINT16);
        if (OPAL_SUCCESS == loc_ret) {
            proc->super.proc_flags = u16;
        }
        /* A miss is final: ompi_rte_init() computes locality for every
         * PMIX_LOCAL_PEERS name before any proc exists, so absence only
         * means not node-local -- the OPAL_PROC_NON_LOCAL default. This
         * macro returns the raw PMIx code anyway, where a miss is
         * PMIX_ERR_NOT_FOUND == -46 == OPAL_ERR_TAKE_NEXT_OPTION. */
    }

#if OPAL_ENABLE_HETEROGENEOUS_SUPPORT
    /* Get the remote architecture; it selects the convertor used for
     * that peer, so it is read once and only once. */
    if (!opal_proc_known(&proc->super, OPAL_PROC_FLAG_INITIALIZED)) {
        int ret = OMPI_SUCCESS;

        opal_mutex_lock (&ompi_proc_arch_lock);
        if (!opal_proc_known(&proc->super, OPAL_PROC_FLAG_INITIALIZED)) {
            ret = ompi_proc_seed_arch (proc);
        }
        opal_mutex_unlock (&ompi_proc_arch_lock);

        if (OMPI_SUCCESS != ret) {
            return ret;
        }
    }
#else
    /* must be same arch as my own */
    proc->super.proc_arch = opal_local_arch;
    opal_proc_learned(&proc->super, OPAL_PROC_FLAG_INITIALIZED);
#endif

    return OMPI_SUCCESS;
}

opal_proc_t *ompi_proc_lookup (const opal_process_name_t proc_name)
{
    ompi_proc_t *proc = NULL;
    int ret;

    /* try to lookup the value in the hash table */
    ret = opal_hash_table_get_value_ptr (&ompi_proc_hash, &proc_name, sizeof (proc_name), (void **) &proc);

    if (OPAL_SUCCESS == ret) {
        return &proc->super;
    }

    return NULL;
}

static ompi_proc_t *ompi_proc_for_name_nolock (const opal_process_name_t proc_name)
{
    ompi_proc_t *proc = NULL;
    int ret;

    /* double-check that another competing thread has not added this proc */
    ret = opal_hash_table_get_value_ptr (&ompi_proc_hash, &proc_name, sizeof (proc_name), (void **) &proc);
    if (OPAL_SUCCESS == ret) {
        goto exit;
    }

    /* allocate a new ompi_proc_t object for the process and insert it into the process table */
    ret = ompi_proc_allocate (proc_name.jobid, proc_name.vpid, &proc);
    if (OPAL_UNLIKELY(OMPI_SUCCESS != ret)) {
        /* allocation fail */
        goto exit;
    }

    /* Leave the proc a skeleton; locality and the peer's architecture
     * are filled in when the PML builds the BML endpoint. */
    /* DPP: a process of my job added after launch needs its locality looked up */
    ompi_proc_dyn_set_locality (proc);
exit:
    return proc;
}

opal_proc_t *ompi_proc_for_name (const opal_process_name_t proc_name)
{
    ompi_proc_t *proc = NULL;
    int ret;

    /* try to lookup the value in the hash table */
    ret = opal_hash_table_get_value_ptr (&ompi_proc_hash, &proc_name, sizeof (proc_name), (void **) &proc);
    if (OPAL_SUCCESS == ret) {
        return &proc->super;
    }

    ompi_proc_dyn_prepare (&proc_name);

    opal_mutex_lock (&ompi_proc_lock);

    /* Some callers reach here with a name they were handed by a peer
     * rather than by the runtime -- the tcp and uct btls resolve the
     * guid out of a connection handshake, and an unreachable machine
     * can put any name it likes in one. Building a proc for a job
     * nobody has introduced us to is how such a name ends up costing a
     * modex lookup for a process that cannot exist, so refuse it here
     * instead, before anything is allocated. This bounds a mistake or
     * a stale connection; it is not authentication, since our own
     * jobid is not a secret. Note that sentinels resolve through
     * ompi_proc_for_name_nolock() directly and are unaffected: they
     * can only ever encode our own jobid. */
    if (!ompi_proc_jobid_known_nolock (proc_name.jobid)) {
        opal_mutex_unlock (&ompi_proc_lock);
        return NULL;
    }

    proc = ompi_proc_for_name_nolock (proc_name);
    opal_mutex_unlock (&ompi_proc_lock);

    return (opal_proc_t *) proc;
}

int ompi_proc_init(void)
{
    int opal_proc_hash_init_size = (ompi_process_info.num_procs < ompi_add_procs_cutoff) ? ompi_process_info.num_procs :
        1024;
    ompi_proc_t *proc;
    int ret;

    OBJ_CONSTRUCT(&ompi_proc_list, opal_list_t);
    OBJ_CONSTRUCT(&ompi_proc_lock, opal_mutex_t);
    OBJ_CONSTRUCT(&ompi_proc_hash, opal_hash_table_t);

    ret = opal_hash_table_init (&ompi_proc_hash, opal_proc_hash_init_size);
    if (OPAL_SUCCESS != ret) {
        return ret;
    }

    /* our own job is the one job we never have to be told about */
    ompi_proc_jobid_learn_nolock (OMPI_PROC_MY_NAME->jobid);

    /* create a proc for the local process */
    ret = ompi_proc_allocate (OMPI_PROC_MY_NAME->jobid, OMPI_PROC_MY_NAME->vpid, &proc);
    if (OMPI_SUCCESS != ret) {
        return OMPI_ERR_OUT_OF_RESOURCE;
    }

    /* set local process data */
    ompi_proc_local_proc = proc;
    proc->super.proc_flags = OPAL_PROC_ALL_LOCAL;
    proc->super.proc_arch = opal_local_arch;
    opal_proc_learned(&proc->super,
                      OPAL_PROC_FLAG_AVAILABLE | OPAL_PROC_FLAG_INITIALIZED);
    /* Register the local proc with OPAL */
    opal_proc_local_set(&proc->super);
#if OPAL_ENABLE_HETEROGENEOUS_SUPPORT
    /* add our arch to the modex */
    OPAL_MODEX_SEND_VALUE(ret, PMIX_GLOBAL,
                          "OMPI_ARCH", &opal_local_arch, PMIX_UINT32);
    if (OPAL_SUCCESS != ret) {
        return ret;
    }
#endif

    return OMPI_SUCCESS;
}

static int ompi_proc_compare_vid (opal_list_item_t **a, opal_list_item_t **b)
{
    ompi_proc_t *proca = (ompi_proc_t *) *a;
    ompi_proc_t *procb = (ompi_proc_t *) *b;

    if (proca->super.proc_name.vpid > procb->super.proc_name.vpid) {
        return 1;
    } else {
        return -1;
    }

    /* they should never be equal */
}

/**
 * The process creation is split into two steps. The second step
 * is the important one, it sets the properties of the remote
 * process, such as architecture, node name and locality flags.
 *
 * This function is to be called __only__ after the modex exchange
 * has been performed, in order to allow the modex to carry the data
 * instead of requiring the runtime to provide it.
 */
int ompi_proc_complete_init(void)
{
    opal_process_name_t wildcard_rank;
    opal_process_name_t opal_proc;
    ompi_proc_t *proc;
    int ret, errcode = OMPI_SUCCESS;
    char *val = NULL;
    char **peers;

    opal_mutex_lock (&ompi_proc_lock);

    opal_proc.jobid = OMPI_PROC_MY_NAME->jobid;

    /* Add all local peers first */
    wildcard_rank.jobid = OMPI_PROC_MY_NAME->jobid;
    wildcard_rank.vpid = OMPI_NAME_WILDCARD->vpid;
    /* retrieve the local peers */
    OPAL_MODEX_RECV_VALUE_OPTIONAL(ret, PMIX_LOCAL_PEERS,
                          &wildcard_rank, &val, PMIX_STRING);
    if (OPAL_SUCCESS == ret && NULL != val) {
        peers = opal_argv_split(val, ',');
        int i;
        free(val);
        for (i=0; NULL != peers[i]; i++) {
            ompi_vpid_t local_rank = strtoul(peers[i], NULL, 10);
            uint16_t u16, *u16ptr = &u16;
            if (OMPI_PROC_MY_NAME->vpid == local_rank) {
                continue;
            }
            opal_proc.vpid=local_rank;
            if( NULL != ompi_proc_lookup(opal_proc)){
                continue;
            }
            ret = ompi_proc_allocate (OMPI_PROC_MY_NAME->jobid, local_rank, &proc);
            if (OMPI_SUCCESS != ret) {
                return ret;
            }
            /* get the locality information - all RTEs are required
             * to provide this information at startup */
            OPAL_MODEX_RECV_VALUE_OPTIONAL(ret, PMIX_LOCALITY, &proc->super.proc_name, &u16ptr, PMIX_UINT16);
            if (OPAL_SUCCESS == ret) {
                proc->super.proc_flags = u16;
            }
        }
        opal_argv_free(peers);
    }

    /* Complete initialization of node-local procs */
    OPAL_LIST_FOREACH(proc, &ompi_proc_list, ompi_proc_t) {
        ret = ompi_proc_complete_init_single (proc);
        if (OPAL_UNLIKELY(OMPI_SUCCESS != ret)) {
            errcode = ret;
            break;
        }
    }

    /* Do not force-create every remote rank. Groups keep sentinels;
     * the PML materializes a skeleton on first use. */

    opal_list_sort (&ompi_proc_list, ompi_proc_compare_vid);    

    opal_mutex_unlock (&ompi_proc_lock);

    return errcode;
}

int ompi_proc_list_sort(){
    int ret;

    opal_mutex_lock (&ompi_proc_lock);
    ret=opal_list_sort (&ompi_proc_list, ompi_proc_compare_vid);
    opal_mutex_unlock (&ompi_proc_lock);

    return ret;
}

int ompi_proc_finalize (void)
{
    ompi_proc_t *proc;

    /* Unregister the local proc from OPAL */
    opal_proc_local_set(NULL);

    /* remove all items from list and destroy them. Since we cannot know
     * the reference count of the procs for certain, it is possible that
     * a single OBJ_RELEASE won't drive the count to zero, and hence will
     * not release the memory. Accordingly, we cycle through the list here,
     * calling release on each item.
     *
     * This will cycle until it forces the reference count of each item
     * to zero, thus causing the destructor to run - which will remove
     * the item from the list!
     *
     * We cannot do this under the thread lock as the destructor will
     * call it when removing the item from the list. However, this function
     * is ONLY called from MPI_Finalize, and all threads are prohibited from
     * calling an MPI function once ANY thread has called MPI_Finalize. Of
     * course, multiple threads are allowed to call MPI_Finalize, so this
     * function may get called multiple times by various threads. We believe
     * it is thread safe to do so...though it may not -appear- to be so
     * without walking through the entire list/destructor sequence.
     */
    while ((ompi_proc_t *)opal_list_get_end(&ompi_proc_list) != (proc = (ompi_proc_t *)opal_list_get_first(&ompi_proc_list))) {
        OBJ_RELEASE(proc);
    }
    /* now destruct the list and thread lock */
    OBJ_DESTRUCT(&ompi_proc_list);
    OBJ_DESTRUCT(&ompi_proc_lock);
    OBJ_DESTRUCT(&ompi_proc_hash);

    opal_mutex_lock (&ompi_proc_dyn_lock);
    opal_argv_free (ompi_proc_dyn_local_peers);
    ompi_proc_dyn_local_peers = NULL;
    ompi_proc_dyn_job_size = 0;
    opal_mutex_unlock (&ompi_proc_dyn_lock);

    return OMPI_SUCCESS;
}

int ompi_proc_world_size (void)
{
    return ompi_process_info.num_procs;
}

ompi_proc_t **ompi_proc_get_allocated (size_t *size)
{
    ompi_proc_t **procs;
    ompi_proc_t *proc;
    size_t count = 0;
    ompi_rte_cmp_bitmask_t mask;
    ompi_process_name_t my_name;

    /* check bozo case */
    if (NULL == ompi_proc_local_proc) {
        return NULL;
    }
    mask = OMPI_RTE_CMP_JOBID;
    my_name = *OMPI_CAST_RTE_NAME(&ompi_proc_local_proc->super.proc_name);

    /* First count how many match this jobid */
    opal_mutex_lock (&ompi_proc_lock);
    OPAL_LIST_FOREACH(proc, &ompi_proc_list, ompi_proc_t) {
        if (OPAL_EQUAL == ompi_rte_compare_name_fields(mask, OMPI_CAST_RTE_NAME(&proc->super.proc_name), &my_name)) {
            ++count;
        }
    }

    /* allocate an array */
    procs = (ompi_proc_t**) malloc(count * sizeof(ompi_proc_t*));
    if (NULL == procs) {
        opal_mutex_unlock (&ompi_proc_lock);
        return NULL;
    }

    /* now save only the procs that match this jobid */
    count = 0;
    OPAL_LIST_FOREACH(proc, &ompi_proc_list, ompi_proc_t) {
        if (OPAL_EQUAL == ompi_rte_compare_name_fields(mask, &proc->super.proc_name, &my_name)) {
            /* DO NOT RETAIN THIS OBJECT - the reference count on this
             * object will be adjusted by external callers. The intent
             * here is to allow the reference count to drop to zero if
             * the app no longer desires to communicate with this proc.
             * For example, the proc may call comm_disconnect on all
             * communicators involving this proc. In such cases, we want
             * the proc object to be removed from the list. By not incrementing
             * the reference count here, we allow this to occur.
             *
             * We don't implement that yet, but we are still safe for now as
             * the OBJ_NEW in ompi_proc_init owns the initial reference
             * count which cannot be released until ompi_proc_finalize is
             * called.
             */
            procs[count++] = proc;
        }
    }
    opal_mutex_unlock (&ompi_proc_lock);

    *size = count;
    return procs;
}

ompi_proc_t **ompi_proc_world (size_t *size)
{
    ompi_proc_t **procs;
    size_t count = 0;

    /* check bozo case */
    if (NULL == ompi_proc_local_proc) {
        return NULL;
    }

    /* First count how many match this jobid (we already know this from our process info) */
    count = ompi_process_info.num_procs;

    /* allocate an array */
    procs = (ompi_proc_t **) malloc (count * sizeof(ompi_proc_t*));
    if (NULL == procs) {
        return NULL;
    }

    /* now get/allocate all the procs in this jobid */
    for (size_t i = 0 ; i < count ; ++i) {
        opal_process_name_t name = {.jobid = OMPI_CAST_RTE_NAME(&ompi_proc_local_proc->super.proc_name)->jobid,
                                    .vpid = i};

        /* DO NOT RETAIN THIS OBJECT - the reference count on this
         * object will be adjusted by external callers. The intent
         * here is to allow the reference count to drop to zero if
         * the app no longer desires to communicate with this proc.
         * For example, the proc may call comm_disconnect on all
         * communicators involving this proc. In such cases, we want
         * the proc object to be removed from the list. By not incrementing
         * the reference count here, we allow this to occur.
         *
         * We don't implement that yet, but we are still safe for now as
         * the OBJ_NEW in ompi_proc_init owns the initial reference
         * count which cannot be released until ompi_proc_finalize is
         * called.
         */
        procs[i] = (ompi_proc_t*)ompi_proc_for_name (name);
    }

    *size = count;

    return procs;
}


ompi_proc_t** ompi_proc_all(size_t* size)
{
    ompi_proc_t **procs;
    ompi_proc_t *proc;
    size_t count = 0;

    /* size the array under the lock that the walk below holds, so a proc
     * added in between cannot take the walk past its end */
    opal_mutex_lock (&ompi_proc_lock);
    procs = (ompi_proc_t**) malloc(opal_list_get_size(&ompi_proc_list) * sizeof(ompi_proc_t*));
    if (NULL == procs) {
        opal_mutex_unlock (&ompi_proc_lock);
        return NULL;
    }
    OPAL_LIST_FOREACH(proc, &ompi_proc_list, ompi_proc_t) {
        /* We know this isn't consistent with the behavior in ompi_proc_world,
         * but we are leaving the RETAIN for now because the code using this function
         * assumes that the results need to be released when done. It will
         * be cleaned up later as the "fix" will impact other places in
         * the code
         */
        OBJ_RETAIN(proc);
        procs[count++] = proc;
    }
    opal_mutex_unlock (&ompi_proc_lock);
    *size = count;
    return procs;
}


ompi_proc_t** ompi_proc_self(size_t* size)
{
    ompi_proc_t **procs = (ompi_proc_t**) malloc(sizeof(ompi_proc_t*));
    if (NULL == procs) {
        return NULL;
    }
    /* We know this isn't consistent with the behavior in ompi_proc_world,
     * but we are leaving the RETAIN for now because the code using this function
     * assumes that the results need to be released when done. It will
     * be cleaned up later as the "fix" will impact other places in
     * the code
     */
    OBJ_RETAIN(ompi_proc_local_proc);
    *procs = ompi_proc_local_proc;
    *size = 1;
    return procs;
}

ompi_proc_t * ompi_proc_find ( const ompi_process_name_t * name )
{
    ompi_proc_t *proc, *rproc=NULL;
    ompi_rte_cmp_bitmask_t mask;

    /* return the proc-struct which matches this jobid+process id */
    mask = OMPI_RTE_CMP_JOBID | OMPI_RTE_CMP_VPID;
    ompi_proc_dyn_prepare (name);
    opal_mutex_lock (&ompi_proc_lock);
    OPAL_LIST_FOREACH(proc, &ompi_proc_list, ompi_proc_t) {
        if (OPAL_EQUAL == ompi_rte_compare_name_fields(mask, &proc->super.proc_name, name)) {
            rproc = proc;
            break;
        }
    }
    opal_mutex_unlock (&ompi_proc_lock);

    return rproc;
}


int ompi_proc_refresh(void)
{
    ompi_proc_t *proc = NULL;
    ompi_vpid_t i = 0;
    int ret=OMPI_SUCCESS;

    opal_mutex_lock (&ompi_proc_lock);

    OPAL_LIST_FOREACH(proc, &ompi_proc_list, ompi_proc_t) {
        /* Does not change: proc->super.proc_name.vpid */
        OMPI_CAST_RTE_NAME(&proc->super.proc_name)->jobid = OMPI_PROC_MY_NAME->jobid;

        /* Make sure to clear the local flag before we set it below */
        proc->super.proc_flags = 0;

        if (i == OMPI_PROC_MY_NAME->vpid) {
            ompi_proc_local_proc = proc;
            proc->super.proc_flags = OPAL_PROC_ALL_LOCAL;
            proc->super.proc_arch = opal_local_arch;
            opal_proc_learned(&proc->super,
                              OPAL_PROC_FLAG_AVAILABLE | OPAL_PROC_FLAG_INITIALIZED);
            opal_proc_local_set(&proc->super);
        } else {
            /* The name just changed, so everything known was known about
             * somebody else. A full reset rather than named flags is safe
             * here: a restart walk, with nothing else running. */
            opal_proc_forget_all(&proc->super);
            ret = ompi_proc_complete_init_single (proc);
            if (OPAL_UNLIKELY(OMPI_SUCCESS != ret)) {
                break;
            }
        }
    }

    opal_mutex_unlock (&ompi_proc_lock);

    return ret;
}

int
ompi_proc_pack(ompi_proc_t **proclist, int proclistsize,
               pmix_data_buffer_t* buf)
{
    int rc;
    char *nspace;

    opal_mutex_lock (&ompi_proc_lock);

    /* cycle through the provided array, packing the OMPI level
     * data for each proc. This data may or may not be included
     * in any subsequent modex operation, so we include it here
     * to ensure completion of a connect/accept handshake. See
     * the ompi/mca/dpm framework for an example of where and how
     * this info is used.
     *
     * Eventually, we will review the procedures that call this
     * function to see if duplication of communication can be
     * reduced. For now, just go ahead and pack the info so it
     * can be sent.
     */
    for (int i = 0 ; i < proclistsize ; ++i) {
        ompi_proc_t *proc = proclist[i];
        pmix_proc_t prc;

        if (ompi_proc_is_sentinel (proc)) {
            proc = ompi_proc_for_name_nolock (ompi_proc_sentinel_to_name ((uintptr_t) proc));
        }

        /* send proc name */
        OPAL_PMIX_CONVERT_NAME(&prc, &(proc->super.proc_name));
        rc = PMIx_Data_pack(NULL, buf, &prc, 1, PMIX_PROC);
        if (PMIX_SUCCESS != rc) {
            PMIX_ERROR_LOG(rc);
            opal_mutex_unlock (&ompi_proc_lock);
            return opal_pmix_convert_status(rc);
        }
        /* retrieve and send the corresponding nspace for this job
         * as the remote side may not know the translation */
        nspace = opal_jobid_print(proc->super.proc_name.jobid);
        rc = PMIx_Data_pack(NULL, buf, &nspace, 1, PMIX_STRING);
        if (PMIX_SUCCESS != rc) {
            PMIX_ERROR_LOG(rc);
            opal_mutex_unlock (&ompi_proc_lock);
            return opal_pmix_convert_status(rc);
        }
        /* pack architecture flag */
        rc = PMIx_Data_pack(NULL, buf, &(proc->super.proc_arch), 1, PMIX_UINT32);
        if (PMIX_SUCCESS != rc) {
            PMIX_ERROR_LOG(rc);
            opal_mutex_unlock (&ompi_proc_lock);
            return opal_pmix_convert_status(rc);
        }
    }
    opal_mutex_unlock (&ompi_proc_lock);
    return OMPI_SUCCESS;
}

ompi_proc_t *
ompi_proc_find_and_add(const ompi_process_name_t * name, bool* isnew)
{
    ompi_proc_t *proc, *rproc = NULL;
    ompi_rte_cmp_bitmask_t mask;

    /* return the proc-struct which matches this jobid+process id */
    mask = OMPI_RTE_CMP_JOBID | OMPI_RTE_CMP_VPID;
    ompi_proc_dyn_prepare (name);
    opal_mutex_lock (&ompi_proc_lock);

    /* This is the runtime introducing a proc to us -- through
     * connect/accept, through spawn, or as part of our own instance --
     * so it is also the moment that job becomes one whose names we will
     * honour. Recorded before the proc is built, and dpm calls this
     * before PMIx_Connect(), let alone add_procs(), so no peer of that
     * job can arrive ahead of its own introduction. */
    ompi_proc_jobid_learn_nolock (name->jobid);

    OPAL_LIST_FOREACH(proc, &ompi_proc_list, ompi_proc_t) {
        if (OPAL_EQUAL == ompi_rte_compare_name_fields(mask, &proc->super.proc_name, name)) {
            rproc = proc;
            *isnew = false;
            break;
        }
    }

    /* if we didn't find this proc in the list, create a new
     * proc_t and append it to the list
     */
    if (NULL == rproc) {
        *isnew = true;
        if (OMPI_SUCCESS == ompi_proc_allocate (name->jobid, name->vpid, &rproc)) {
            /* processes of my job that were added after launch (e.g. received from
             * the remote side in Intercomm_create_from_groups) */
            ompi_proc_dyn_set_locality (rproc);
        }
    }

    opal_mutex_unlock (&ompi_proc_lock);

    return rproc;
}


int
ompi_proc_unpack(pmix_data_buffer_t* buf,
                 int proclistsize, ompi_proc_t ***proclist,
                 int *newproclistsize, ompi_proc_t ***newproclist)
{
    size_t newprocs_len = 0;
    ompi_proc_t **plist=NULL, **newprocs = NULL;

    /* do not free plist *ever*, since it is used in the remote group
       structure of a communicator */
    plist = (ompi_proc_t **) calloc (proclistsize, sizeof (ompi_proc_t *));
    if ( NULL == plist ) {
        return OMPI_ERR_OUT_OF_RESOURCE;
    }
    /* free this on the way out */
    newprocs = (ompi_proc_t **) calloc (proclistsize, sizeof (ompi_proc_t *));
    if (NULL == newprocs) {
        free(plist);
        return OMPI_ERR_OUT_OF_RESOURCE;
    }

    /* cycle through the array of provided procs and unpack
     * their info - as packed by ompi_proc_pack
     */
    for (int i = 0; i < proclistsize ; ++i){
        int32_t count=1;
        ompi_process_name_t new_name;
        pmix_proc_t prc;
        uint32_t new_arch;
        bool isnew = false;
        int rc;
        char *nspace;
        uint16_t u16, *u16ptr;

        rc = PMIx_Data_unpack(NULL, buf, &prc, &count, PMIX_PROC);
        if (PMIX_SUCCESS != rc) {
            PMIX_ERROR_LOG(rc);
            free(plist);
            free(newprocs);
            return opal_pmix_convert_status(rc);
        }
        OPAL_PMIX_CONVERT_PROCT(rc, &new_name, &prc);
        rc = PMIx_Data_unpack(NULL, buf, &nspace, &count, PMIX_STRING);
        if (PMIX_SUCCESS != rc) {
            PMIX_ERROR_LOG(rc);
            free(plist);
            free(newprocs);
            return opal_pmix_convert_status(rc);
        }
        free(nspace);
        rc = PMIx_Data_unpack(NULL, buf, &new_arch, &count, PMIX_UINT32);
        if (PMIX_SUCCESS != rc) {
            PMIX_ERROR_LOG(rc);
            free(plist);
            free(newprocs);
            return opal_pmix_convert_status(rc);
        }
        /* see if this proc is already on our ompi_proc_list */
        plist[i] = ompi_proc_find_and_add(&new_name, &isnew);
        if (isnew) {
            /* if not, then it was added, so update the values
             * in the proc_t struct with the info that was passed
             * to us
             */
            newprocs[newprocs_len++] = plist[i];
        }

        /* A proc we already know can still be an unseeded skeleton, and
         * it will not find these values in a modex never sent to us. */
        if (!opal_proc_known(&plist[i]->super, OPAL_PROC_FLAG_INITIALIZED)) {
            /* update all the values from the packed proc, not the modex */
            plist[i]->super.proc_arch = new_arch;
            /* if arch is different than mine, create a new convertor for this proc */
            if (plist[i]->super.proc_arch != opal_local_arch) {
#if OPAL_ENABLE_HETEROGENEOUS_SUPPORT
                opal_convertor_t *convertor = opal_convertor_create(plist[i]->super.proc_arch, 0);

                /* As above: the local convertor is kept until there is
                 * one to put in its place. */
                if (NULL == convertor) {
                    free(plist);
                    free(newprocs);
                    return OMPI_ERR_OUT_OF_RESOURCE;
                }
                OBJ_RELEASE(plist[i]->super.proc_convertor);
                plist[i]->super.proc_convertor = convertor;
#else
                char *errhost = opal_get_proc_hostname(&plist[i]->super);
                opal_show_help("help-mpi-runtime.txt",
                               "heterogeneous-support-unavailable",
                               true, ompi_process_info.nodename,
                               errhost);
                free(plist);
                free(newprocs);
                free(errhost);
                return OMPI_ERR_NOT_SUPPORTED;
#endif
            }

            /* Announce the convertor only once it is the peer's. */
            opal_atomic_wmb();
            opal_proc_learned(&plist[i]->super, OPAL_PROC_FLAG_INITIALIZED);

            /* get the locality information - all RTEs are required
             * to provide this information at startup */
            u16ptr = &u16;
            OPAL_MODEX_RECV_VALUE_OPTIONAL(rc, PMIX_LOCALITY, &plist[i]->super.proc_name, &u16ptr, PMIX_UINT16);
            if (OPAL_SUCCESS == rc) {
                plist[i]->super.proc_flags = u16;
            }
        }
    }

    if (NULL != newproclistsize) *newproclistsize = newprocs_len;
    if (NULL != newproclist) {
        *newproclist = newprocs;
    } else if (newprocs != NULL) {
        free(newprocs);
    }

    *proclist = plist;
    return OMPI_SUCCESS;
}
