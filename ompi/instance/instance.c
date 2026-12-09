/* -*- Mode: C; c-basic-offset:4 ; indent-tabs-mode:nil -*- */
/*
 * Copyright (c) 2018-2026 Triad National Security, LLC. All rights
 *                         reserved.
 * Copyright (c) 2022      Cisco Systems, Inc.  All rights reserved.
 * Copyright (c) 2022      The University of Tennessee and The University
 *                         of Tennessee Research Foundation.  All rights
 *                         reserved.
 * Copyright (c) 2023-2026 Jeffrey M. Squyres.  All rights reserved.
 * Copyright (c) 2024-2026 NVIDIA Corporation.  All rights reserved.
 * Copyright (c) 2026      Nanook Consulting  All rights reserved.
 * Copyright (c) 2026      BULL S.A.S.  All rights reserved.
 * Copyright (c) 2026      Jeffrey M. Squyres.  All rights reserved.
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 * SPDX-License-Identifier: BSD-3-Clause-Open-MPI
 */

#include "ompi_config.h"
#include "instance.h"

#include <assert.h>

#include "opal/util/arch.h"

#include "opal/util/show_help.h"
#include "opal/util/argv.h"
#include "opal/runtime/opal_params.h"
#include "opal/mca/base/mca_base_var.h"
#include "opal/mca/threads/thread_usage.h"

#include "ompi/mca/pml/pml.h"
#include "ompi/runtime/params.h"
#include "ompi/runtime/ompi_mpit_events.h"
#include "ompi/runtime/ompi_modex.h"
#include "ompi/runtime/mpiruntime.h"

#include "ompi/interlib/interlib.h"
#include "ompi/communicator/communicator.h"
#include "ompi/errhandler/errhandler.h"
#include "ompi/errhandler/errcode.h"
#include "ompi/message/message.h"
#include "ompi/info/info.h"
#include "ompi/info/info_memkind.h"
#include "ompi/attribute/attribute.h"
#include "ompi/op/op.h"
#include "ompi/dpm/dpm.h"
#include "ompi/proc/proc.h"
#include "ompi/file/file.h"
#include "ompi/mpiext/mpiext.h"

#include "ompi/mca/hook/base/base.h"
#include "ompi/mca/op/base/base.h"
#include "opal/mca/allocator/base/base.h"
#include "opal/mca/rcache/base/base.h"
#include "opal/mca/mpool/base/base.h"
#include "opal/mca/smsc/base/base.h"
#include "ompi/mca/bml/base/base.h"
#include "ompi/mca/pml/base/base.h"
#include "ompi/mca/coll/base/base.h"
#include "ompi/mca/osc/base/base.h"
#include "ompi/mca/part/base/base.h"
#include "ompi/mca/io/base/base.h"
#include "ompi/mca/topo/base/base.h"
#include "opal/mca/pmix/base/base.h"

#include "ompi/mca/pml/base/pml_base_bsend.h"
#include "ompi/util/timings.h"
#include "opal/mca/mpool/base/mpool_base_tree.h"
#include "opal/mca/pmix/pmix-internal.h"
#include "opal/util/clock_gettime.h"


#define MPI_SETOP_REQUEST PMIX_ALLOC_SETOP

ompi_predefined_instance_t ompi_mpi_instance_null = {{{{0}}}};
ompi_predefined_rc_op_handle_t ompi_mpi_rc_op_handle_null = {0};
ompi_instance_rc_op_handle_t * ompi_mpi_rc_op_handle_null_ptr = (ompi_instance_rc_op_handle_t *) &ompi_mpi_rc_op_handle_null;

#if defined(OPAL_RECURSIVE_MUTEX_STATIC_INIT)
static opal_recursive_mutex_t instance_lock = OPAL_RECURSIVE_MUTEX_STATIC_INIT;
static opal_recursive_mutex_t tracking_structures_lock;



#elif defined(OPAL_HAVE_ATTRIBUTE_CONSTRUCTOR)
static opal_recursive_mutex_t instance_lock;
__opal_attribute_constructor__ static void instance_lock_init(void) {
    OBJ_CONSTRUCT(&instance_lock, opal_recursive_mutex_t);
}
#else
#error "No support for recursive mutexes available on this platform."
#endif  /* defined(OPAL_RECURSIVE_MUTEX_STATIC_INIT) */

#if OPAL_ENABLE_DEBUG
/* How many times the calling thread currently holds instance_lock. */
static opal_thread_local int instance_lock_depth = 0;
#endif

/* MPI_T_init_thread()/MPI_T_finalize() serialize themselves with the same
   lock that serializes instance (world and session) initialization and
   teardown.  The two families share unlocked under-layers -- the
   opal_init_util()/opal_init() reference counters, the shared event base
   reference count, MCA variable registration, and every framework's
   refcnt -- so a first MPI_T initialization racing a session (or world)
   initialization on another thread would corrupt that state.

   Lock ordering: instance_lock comes BEFORE the MPI_T lock
   (mca_base_tool_lock()).  Instance initialization and teardown open and
   close components, and closing a component takes the MPI_T lock to
   invalidate the component's MCA variables, so a thread may take the
   MPI_T lock while holding this one -- never the other way around.  A
   debug build asserts that no thread takes this lock for the first time
   while it holds the MPI_T lock. */
void ompi_mpi_instance_lock (void)
{
#if OPAL_ENABLE_DEBUG
    assert (0 < instance_lock_depth || !mca_base_tool_lock_held ());
#endif
    opal_mutex_lock (&instance_lock);
#if OPAL_ENABLE_DEBUG
    ++instance_lock_depth;
#endif
}

void ompi_mpi_instance_unlock (void)
{
#if OPAL_ENABLE_DEBUG
    assert (0 < instance_lock_depth);
    --instance_lock_depth;
#endif
    opal_mutex_unlock (&instance_lock);
}

/** MPI_Init instance */
ompi_instance_t *ompi_mpi_instance_default = NULL;

/**
 * @brief: Base timer initialization. All timers returned to the user via MPI_Wtime
 *         are relative to this timer. Setting it early in during the common
 *         initialization (world or session model) allows for measuring the cost of
 *         the MPI initialization.
 */
struct timespec ompi_wtime_time_origin = {.tv_sec = 0};

double ompi_wtime(void)
{
    double wtime;

    // We intentionally don't use the OPAL timer framework here.  See
    // https://github.com/open-mpi/ompi/issues/3003 for more details.
    struct timespec tp;
    (void) opal_clock_gettime(&tp);
    wtime  = (double)(tp.tv_nsec - ompi_wtime_time_origin.tv_nsec)/1.0e+9;
    wtime += (tp.tv_sec - ompi_wtime_time_origin.tv_sec);

    return wtime;
}

enum {
    OMPI_INSTANCE_INITIALIZING = -1,
    OMPI_INSTANCE_FINALIZING   = -2,
};

opal_atomic_int32_t ompi_instance_count = 0;

/* Set when a first instance's common initialization failed partway;
   the partial state cannot be safely unwound or re-entered, so all
   later instance creation is refused (see ompi_mpi_instance_init()). */
static bool instance_init_failed = false;

static const char *ompi_instance_builtin_psets[] = {
    "mpi://WORLD",
    "mpi://SELF",
    "mpix://SHARED",
};

static const int32_t ompi_instance_builtin_count = 3;

/** finalization functions that need to be called on teardown */
static opal_finalize_domain_t ompi_instance_basic_domain;
static opal_finalize_domain_t ompi_instance_common_domain;

static void ompi_instance_construct (ompi_instance_t *instance)
{
    instance->i_f_to_c_index = opal_pointer_array_add (&ompi_instance_f_to_c_table, instance);
    instance->i_name = (char*) malloc (MPI_MAX_OBJECT_NAME);
    instance->i_name[0] = '\0';
    instance->i_flags   = 0;
    instance->i_keyhash = NULL;
    OBJ_CONSTRUCT(&instance->s_lock, opal_mutex_t);
    instance->errhandler_type = OMPI_ERRHANDLER_TYPE_INSTANCE;
    instance->bsend_buffer = NULL;
}

static void ompi_instance_destruct(ompi_instance_t *instance)
{
    free(instance->i_name);
    instance->i_name = NULL;
    OBJ_DESTRUCT(&instance->s_lock);
}

OBJ_CLASS_INSTANCE(ompi_instance_t, opal_infosubscriber_t, ompi_instance_construct, ompi_instance_destruct);

/* NTH: frameworks needed by MPI */
static mca_base_framework_t *ompi_framework_dependencies[] = {
    &ompi_hook_base_framework, &ompi_op_base_framework,
    &opal_allocator_base_framework, &opal_rcache_base_framework, &opal_mpool_base_framework, &opal_smsc_base_framework,
    &ompi_bml_base_framework, &ompi_pml_base_framework, &ompi_coll_base_framework,
    &ompi_osc_base_framework, &ompi_part_base_framework, NULL,
};

static mca_base_framework_t *ompi_lazy_frameworks[] = {
    &ompi_io_base_framework, &ompi_topo_base_framework, NULL,
};



/* DPP: PMIx_Notify_event with a NULL callback is a blocking call, which the
 * PMIx library refuses on its progress thread - where the non-blocking
 * psetop paths run.  Notify asynchronously and free the info array once the
 * library is done with it. */
static void dpp_notify_release(pmix_status_t status, void *cbdata)
{
    pmix_info_t *info = (pmix_info_t *) cbdata;
    (void) status;
    PMIX_INFO_FREE(info, 2);
}

static int ompi_mpi_instance_finalize_common (void);

/*
 * Hash tables for MPI_Type_create_f90* functions
 */
opal_hash_table_t ompi_mpi_f90_integer_hashtable = {{0}};
opal_hash_table_t ompi_mpi_f90_real_hashtable = {{0}};
opal_hash_table_t ompi_mpi_f90_complex_hashtable = {{0}};

/*
 * Per MPI-2:9.5.3, MPI_REGISTER_DATAREP is a memory leak.  There is
 * no way to *de*register datareps once they've been registered.  So
 * we have to track all registrations here so that they can be
 * de-registered during MPI_FINALIZE so that memory-tracking debuggers
 * don't show Open MPI as leaking memory.
 */
opal_list_t ompi_registered_datareps = {{0}};

opal_pointer_array_t ompi_instance_f_to_c_table = {{0}};

/*
 * PMIx event handlers
 */

/* PMIx hands out event handler reference ids starting at zero, so zero
 * cannot double as "no handler registered" -- use SIZE_MAX instead, as
 * ompi/errhandler/errhandler.c already does. */
static size_t ompi_default_pmix_err_handler = SIZE_MAX;
static size_t ompi_ulfm_pmix_err_handler = SIZE_MAX;

/*
 * MPI extensions initialization function pointer
 * This is registered by libmpi to avoid circular dependency
 */
static ompi_mpiext_init_fn_t ompi_registered_mpiext_init_fn = NULL;

void ompi_mpi_instance_register_mpiext_init(ompi_mpiext_init_fn_t init_fn)
{
    ompi_registered_mpiext_init_fn = init_fn;
}

static int ompi_instance_print_error (const char *error, int ret)
{
    /* Only print a message if one was not already printed */
    if (NULL != error && OMPI_ERR_SILENT != ret) {
        const char *err_msg = opal_strerror(ret);
        opal_show_help("help-mpi-runtime.txt",
                       "mpi_init:startup:internal-failure", true,
                       "MPI_INIT", "MPI_INIT", error, err_msg, ret);
    }

    return ret;
}

static int ompi_mpi_instance_cleanup_pml (void)
{
    /* call del_procs on all allocated procs even though some may not be known
     * to the pml layer. the pml layer is expected to be resilient and ignore
     * any unknown procs. */
    size_t nprocs = 0;
    ompi_proc_t **procs;

    procs = ompi_proc_get_allocated (&nprocs);
    MCA_PML_CALL(del_procs(procs, nprocs));
    free(procs);

    return OMPI_SUCCESS;
}

pmix_proc_t ompi_intance_get_pmixid(){
    return opal_process_info.myprocid;
}

/**
 * Static functions used to configure the interactions between the OPAL and
 * the runtime.
 */
static char *_process_name_print_for_opal (const opal_process_name_t procname)
{
    ompi_process_name_t *rte_name = (ompi_process_name_t*)&procname;
    return OMPI_NAME_PRINT(rte_name);
}

static int _process_name_compare (const opal_process_name_t p1, const opal_process_name_t p2)
{
    ompi_process_name_t *o1 = (ompi_process_name_t *) &p1;
    ompi_process_name_t *o2 = (ompi_process_name_t *) &p2;
    return ompi_rte_compare_name_fields(OMPI_RTE_CMP_ALL, o1, o2);
}

static int _convert_string_to_process_name (opal_process_name_t *name, const char* name_string)
{
    return ompi_rte_convert_string_to_process_name(name, name_string);
}

static int _convert_process_name_to_string (char **name_string, const opal_process_name_t *name)
{
    return ompi_rte_convert_process_name_to_string(name_string, name);
}

static int32_t ompi_mpi_instance_init_basic_count;
static bool ompi_instance_basic_init;

void ompi_mpi_instance_release (void)
{
    ompi_mpi_instance_lock ();

    if (0 != --ompi_mpi_instance_init_basic_count) {
        ompi_mpi_instance_unlock ();
        return;
    }

    OBJ_DESTRUCT(&ompi_mpi_instance_null);

    opal_finalize_cleanup_domain (&ompi_instance_basic_domain);
    OBJ_DESTRUCT(&ompi_instance_basic_domain);

    opal_finalize_util ();

    ompi_mpi_instance_unlock ();
}

int ompi_mpi_instance_retain (void)
{
    int ret;

    ompi_mpi_instance_lock ();

    if (0 < ompi_mpi_instance_init_basic_count++) {
        ompi_mpi_instance_unlock ();
        return OMPI_SUCCESS;
    }

    /* Setup enough to check get/set MCA params */
    if (OPAL_SUCCESS != (ret = opal_init_util (NULL, NULL))) {
        ompi_mpi_instance_unlock ();
        return ompi_instance_print_error ("ompi_mpi_instance_init: opal_init_util failed", ret);
    }

    ompi_instance_basic_init = true;

    OBJ_CONSTRUCT(&ompi_instance_basic_domain, opal_finalize_domain_t);
    opal_finalize_domain_init (&ompi_instance_basic_domain, "ompi_mpi_instance_retain");
    opal_finalize_set_domain (&ompi_instance_basic_domain);

    /* Setup f to c table */
    OBJ_CONSTRUCT(&ompi_instance_f_to_c_table, opal_pointer_array_t);
    if (OPAL_SUCCESS != opal_pointer_array_init (&ompi_instance_f_to_c_table, 8,
                                                 OMPI_FORTRAN_HANDLE_MAX, 32)) {
        ompi_mpi_instance_unlock ();
        return OMPI_ERROR;
    }

    /* setup the default error handler on instance_null */
    OBJ_CONSTRUCT(&ompi_mpi_instance_null, ompi_instance_t);
    ompi_mpi_instance_null.instance.error_handler = &ompi_mpi_errors_return.eh;

    /* Convince OPAL to use our naming scheme */
    opal_process_name_print = _process_name_print_for_opal;
    opal_compare_proc = _process_name_compare;
    opal_convert_string_to_process_name = _convert_string_to_process_name;
    opal_convert_process_name_to_string = _convert_process_name_to_string;
    opal_proc_for_name = ompi_proc_for_name;

    /* Register MCA variables */
    if (OPAL_SUCCESS != (ret = ompi_mpi_register_params ())) {
        ompi_mpi_instance_unlock ();
        return ompi_instance_print_error ("ompi_mpi_init: ompi_register_mca_variables failed", ret);
    }

    /* initialize error handlers */
    if (OMPI_SUCCESS != (ret = ompi_errhandler_init ())) {
        ompi_mpi_instance_unlock ();
        return ompi_instance_print_error ("ompi_errhandler_init() failed", ret);
    }

    /* initialize error codes */
    if (OMPI_SUCCESS != (ret = ompi_mpi_errcode_init ())) {
        ompi_mpi_instance_unlock ();
        return ompi_instance_print_error ("ompi_mpi_errcode_init() failed", ret);
    }

    /* initialize internal error codes */
    if (OMPI_SUCCESS != (ret = ompi_errcode_intern_init ())) {
        ompi_mpi_instance_unlock ();
        return ompi_instance_print_error ("ompi_errcode_intern_init() failed", ret);
    }

    /* initialize info */
    if (OMPI_SUCCESS != (ret = ompi_mpiinfo_init ())) {
        ompi_mpi_instance_unlock ();
        return ompi_instance_print_error ("ompi_info_init() failed", ret);
    }

    ompi_instance_basic_init = false;

    ompi_mpi_instance_unlock ();

    return OMPI_SUCCESS;
}

static void fence_release(pmix_status_t status, void *cbdata)
{
    volatile bool *active = (volatile bool*)cbdata;
    OPAL_ACQUIRE_OBJECT(active);
    *active = false;
    OPAL_POST_OBJECT(active);
}

static void evhandler_reg_callbk(pmix_status_t status,
                                 size_t evhandler_ref,
                                 void *cbdata)
{
    opal_pmix_lock_t *lock = (opal_pmix_lock_t*)cbdata;

    lock->status = status;
    lock->errhandler_ref = evhandler_ref;

    OPAL_PMIX_WAKEUP_THREAD(lock);
}

static void evhandler_dereg_callbk(pmix_status_t status,
                                 void *cbdata)
{
    opal_pmix_lock_t *lock = (opal_pmix_lock_t*)cbdata;
    
    lock->status = status;

    OPAL_PMIX_WAKEUP_THREAD(lock);
}

/* Each registration gets its own lock: re-constructing a lock that the PMIx
 * progress thread has already signaled resets "active" outside the mutex,
 * which races with that thread's last access to it. */
static pmix_status_t register_evhandler_cb(pmix_status_t codes[], size_t ncodes,
                                           pmix_info_t info[], size_t ninfo,
                                           pmix_notification_fn_t evhdlr,
                                           size_t *evhandler_ref)
{
    opal_pmix_lock_t lock;
    pmix_status_t rc;

    *evhandler_ref = SIZE_MAX;

    OPAL_PMIX_CONSTRUCT_LOCK(&lock);
    rc = PMIx_Register_event_handler(codes, ncodes, info, ninfo, evhdlr,
                                     evhandler_reg_callbk, (void*)&lock);
    /* on an immediate error PMIx does not invoke the callback */
    if (PMIX_SUCCESS == rc) {
        OPAL_PMIX_WAIT_THREAD(&lock);
        rc = lock.status;
        if (PMIX_SUCCESS == rc) {
            *evhandler_ref = lock.errhandler_ref;
        }
    }
    OPAL_PMIX_DESTRUCT_LOCK(&lock);

    return rc;
}

static pmix_status_t register_evhandler(pmix_status_t codes[], size_t ncodes,
                                        pmix_info_t info[], size_t ninfo,
                                        size_t *evhandler_ref)
{
    return register_evhandler_cb(codes, ncodes, info, ninfo, ompi_errhandler_callback,
                                 evhandler_ref);
}

static void deregister_evhandler(size_t *evhandler_ref)
{
    opal_pmix_lock_t lock;

    if (SIZE_MAX == *evhandler_ref) {
        return;
    }

    OPAL_PMIX_CONSTRUCT_LOCK(&lock);
    if (PMIX_SUCCESS == PMIx_Deregister_event_handler(*evhandler_ref, evhandler_dereg_callbk,
                                                      (void*)&lock)) {
        OPAL_PMIX_WAIT_THREAD(&lock);
    }
    OPAL_PMIX_DESTRUCT_LOCK(&lock);

    *evhandler_ref = SIZE_MAX;
}

/**
 * @brief Function that starts up the common components needed by all instances
 */
static int ompi_mpi_instance_init_common (int argc, char **argv)
{
    int ret;
    bool requires_world;
    ompi_proc_t **procs;
    size_t nprocs;
    volatile bool active;
    bool eager_add_procs;
    pmix_info_t info[2];
    pmix_status_t rc;
    OMPI_TIMING_INIT(64);

    // We intentionally don't use the OPAL timer framework here.  See
    // https://github.com/open-mpi/ompi/issues/3003 for more details.
    (void) opal_clock_gettime(&ompi_wtime_time_origin);
    OBJ_CONSTRUCT(&tracking_structures_lock, opal_recursive_mutex_t);

    ret = ompi_mpi_instance_retain ();
    if (OPAL_UNLIKELY(OMPI_SUCCESS != ret)) {
        return ret;
    }

    OBJ_CONSTRUCT(&ompi_instance_common_domain, opal_finalize_domain_t);
    opal_finalize_domain_init (&ompi_instance_common_domain, "ompi_mpi_instance_init_common");
    opal_finalize_set_domain (&ompi_instance_common_domain);

    if (OPAL_SUCCESS != (ret = opal_arch_set_fortran_logical_size(sizeof(ompi_fortran_logical_t)))) {
        return ompi_instance_print_error ("ompi_mpi_init: opal_arch_set_fortran_logical_size failed", ret);
    }

    OMPI_TIMING_NEXT("initialization");

    /* Setup RTE */
    if (OMPI_SUCCESS != (ret = ompi_rte_init (&argc, &argv))) {
        return ompi_instance_print_error ("ompi_mpi_init: ompi_rte_init failed", ret);
    }

    /* ompi_rte_init() called opal_init(), which set the current finalize
     * domain to its own.  Restore ours, or every cleanup we register from here
     * on lands in OPAL's domain and runs from inside opal_finalize() -- after
     * we have already torn the RTE down, and before we close the frameworks
     * whose components those cleanups touch.
     */
    opal_finalize_set_domain (&ompi_instance_common_domain);

    /* open the ompi hook framework */
    for (int i = 0 ; ompi_framework_dependencies[i] ; ++i) {
        ret = mca_base_framework_open (ompi_framework_dependencies[i], 0);
        if (OPAL_UNLIKELY(OPAL_SUCCESS != ret)) {
            char error_msg[256];
            snprintf (error_msg, sizeof(error_msg), "mca_base_framework_open on %s_%s failed",
                      ompi_framework_dependencies[i]->framework_project,
                      ompi_framework_dependencies[i]->framework_name);
            return ompi_instance_print_error (error_msg, ret);
        }
    }

    OMPI_TIMING_NEXT("rte_init");
    OMPI_TIMING_IMPORT_OPAL("orte_ess_base_app_setup");
    OMPI_TIMING_IMPORT_OPAL("rte_init");

    ompi_rte_initialized = true;
    /* if we are oversubscribed, then set yield_when_idle
     * accordingly */
    if (ompi_mpi_oversubscribed) {
        ompi_mpi_yield_when_idle = true;
    }

    struct timespec ts;
    ts.tv_sec = 0;
    ts.tv_nsec = 10000;

    /* initialize the psets subsystem */
    if (OMPI_SUCCESS != (ret = ompi_instance_psets_init())){
        return ret;
    }

    /* Get our launch PSet. 
     * FIXME:   There is a sligt race-condition, where the INITIAL launch PSet is not yet defined,
     *          as PRRTE is defining it after the Spawn command. The Spawn needs to be adjusted
     *          some day, but for now we just try again until it is defined
     */
    char **ompi_instance_builtin_psets_aliases = (char **) calloc(ompi_instance_builtin_count, sizeof(char *));
    while (OMPI_SUCCESS != (ret = ompi_instance_get_launch_pset(&ompi_instance_builtin_psets_aliases[0], &opal_process_info.myprocid))){
        nanosleep(&ts, NULL);
    }
    /* initialize the builtin PSets */
    if (OMPI_SUCCESS != (ret = ompi_instance_builtin_psets_init(ompi_instance_builtin_count, (char **) ompi_instance_builtin_psets, NULL, NULL, ompi_instance_builtin_psets_aliases))){
        return ret;
    }

    if(OMPI_SUCCESS != (ret = pset_init_flags("mpi://WORLD"))){
        return ret;
    }

    /* Init the PSet flags*/
    ompi_mpi_instance_pset_t *mpi_self_pset = get_pset_by_name("mpi://SELF");
    ompi_mpi_instance_pset_t *mpi_world_pset = get_pset_by_name("mpi://WORLD");
    
    OMPI_PSET_FLAG_SET(mpi_self_pset, OMPI_PSET_FLAG_INIT);
    OMPI_PSET_FLAG_SET(mpi_self_pset, OMPI_PSET_FLAG_PRIMARY);
    OMPI_PSET_FLAG_SET(mpi_self_pset, OMPI_PSET_FLAG_INCLUDED);
    if(OMPI_PSET_FLAG_TEST(mpi_world_pset, OMPI_PSET_FLAG_DYN)){
        OMPI_PSET_FLAG_SET(mpi_self_pset, OMPI_PSET_FLAG_DYN);
    }

    mpi_self_pset->members = (opal_process_name_t *) malloc(sizeof(opal_process_name_t));
    mpi_self_pset->size = 1;
    mpi_self_pset->members[0] = opal_process_info.my_name;

    for(int i = 0; i < ompi_instance_builtin_count; i++){
        free(ompi_instance_builtin_psets_aliases[i]);
    }
    free(ompi_instance_builtin_psets_aliases);

    /* initialize the resource change subsystem */
    if (OMPI_SUCCESS != (ret = ompi_instance_res_changes_init())){
        return ret;
    }

    /* initialize the PSet collectives subsystem */
    if (OMPI_SUCCESS != (ret = ompi_instance_collectives_init())){
        return ret;
    }


    /* Register the default errhandler callback  */
    /* give it a name so we can distinguish it */
    PMIX_INFO_LOAD(&info[0], PMIX_EVENT_HDLR_NAME, "MPI-Default", PMIX_STRING);
    rc = register_evhandler(NULL, 0, info, 1, &ompi_default_pmix_err_handler);
    PMIX_INFO_DESTRUCT(&info[0]);
    if (PMIX_SUCCESS != rc) {
        ret = opal_pmix_convert_status(rc);
        return ret;
    }

    /* register event handler to track the runtimes actions related to psets */
    pmix_status_t code;
    size_t dpp_evhdlr_ref;
    code = PMIX_PROCESS_SET_DEFINE;
    rc = register_evhandler_cb(&code, 1, NULL, 0, pset_define_handler, &dpp_evhdlr_ref);
    if (PMIX_SUCCESS != rc) {
        ompi_default_pmix_err_handler = SIZE_MAX;
        ret = opal_pmix_convert_status(rc);
        return ret;
    }

    code = PMIX_PROCESS_SET_DELETE;
    rc = register_evhandler_cb(&code, 1, NULL, 0, pset_delete_handler, &dpp_evhdlr_ref);
    if (PMIX_SUCCESS != rc) {
        ret = opal_pmix_convert_status(rc);
        return ret;
    }

    /* register event handler to track the runtimes actions related to resource changes */
    code = PMIX_PSETOP_FINALIZED ;
    rc = register_evhandler_cb(&code, 1, NULL, 0, rc_finalize_handler, &dpp_evhdlr_ref);
    if (PMIX_SUCCESS != rc) {
        ret = opal_pmix_convert_status(rc);
        return ret;
    }

    /* Register the ULFM errhandler callback  */
    /* we want to go first */
    PMIX_INFO_LOAD(&info[0], PMIX_EVENT_HDLR_PREPEND, NULL, PMIX_BOOL);
    /* give it a name so we can distinguish it */
    PMIX_INFO_LOAD(&info[1], PMIX_EVENT_HDLR_NAME, "ULFM-Event-handler", PMIX_STRING);
    pmix_status_t codes[5] = {
        PMIX_ERR_PROC_TERM_WO_SYNC,
        PMIX_ERR_PROC_ABORTED_BY_SIG,
        PMIX_ERR_PROC_ABORTED,
        PMIX_ERR_EXIT_NONZERO_TERM,
        /* FT psetops kill the procs on the node of a failed proc */
        PMIX_ERR_PROC_KILLED_BY_CMD
    };
    rc = register_evhandler(codes, 5, info, 2, &ompi_ulfm_pmix_err_handler);
    PMIX_INFO_DESTRUCT(&info[0]);
    PMIX_INFO_DESTRUCT(&info[1]);
    if (PMIX_SUCCESS != rc) {
        ret = opal_pmix_convert_status(rc);
        return ret;
    }

    /* initialize MPI_INFO_ENV */
    if (OMPI_SUCCESS != (ret = ompi_mpiinfo_init_env(0, NULL, &ompi_mpi_info_env.info))) {
        return ompi_instance_print_error ("ompi_info_init_env() failed", ret);
    }

    /* declare our presence for interlib coordination, and
     * register for callbacks when other libs declare. XXXXXX -- TODO -- figure out how
     * to specify the thread level when different instances may request different levels. */
    if (OMPI_SUCCESS != (ret = ompi_interlib_declare(MPI_THREAD_MULTIPLE, OMPI_IDENT_STRING))) {
        return ompi_instance_print_error ("ompi_interlib_declare", ret);
    }

    /* initialize datatypes. This step should be done early as it will
     * create the local convertor and local arch used in the proc
     * init.
     */
    if (OMPI_SUCCESS != (ret = ompi_datatype_init())) {
        return ompi_instance_print_error ("ompi_datatype_init() failed", ret);
    }

    /* Initialize OMPI procs */
    if (OMPI_SUCCESS != (ret = ompi_proc_init())) {
        return ompi_instance_print_error ("mca_proc_init() failed", ret);
    }

    /* Initialize the op framework. This has to be done *after*
       ddt_init, but before mca_coll_base_open, since some collective
       modules (e.g., the hierarchical coll component) may need ops in
       their query function. */
    if (OMPI_SUCCESS != (ret = ompi_op_base_find_available (OPAL_ENABLE_PROGRESS_THREADS, ompi_mpi_thread_multiple))) {
        return ompi_instance_print_error ("ompi_op_base_find_available() failed", ret);
    }

    if (OMPI_SUCCESS != (ret = ompi_op_init())) {
        return ompi_instance_print_error ("ompi_op_init() failed", ret);
    }

    /* In order to reduce the common case for MPI apps (where they
       don't use MPI-2 IO or MPI-1/3 topology functions), the io and
       topo frameworks are initialized lazily, at the first use of
       relevant functions (e.g., MPI_FILE_*, MPI_CART_*, MPI_GRAPH_*),
       so they are not opened here. */

    /* Select which MPI components to use */

    if (OPAL_SUCCESS != (ret = mca_smsc_base_select())) {
        return ompi_instance_print_error ("mca_smsc_base_select() failed", ret);
    }

    if (OMPI_SUCCESS != (ret = mca_pml_base_select (OPAL_ENABLE_PROGRESS_THREADS, ompi_mpi_thread_multiple))) {
        return ompi_instance_print_error ("mca_pml_base_select() failed", ret);
    }

    if (OMPI_SUCCESS != (ret = ompi_osc_base_find_available (OPAL_ENABLE_PROGRESS_THREADS, ompi_mpi_thread_multiple))) {
        return ompi_instance_print_error ("ompi_osc_base_find_available() failed", ret);
    }

    OMPI_TIMING_IMPORT_OPAL("orte_init");
    OMPI_TIMING_NEXT("rte_init-commit");

    /* exchange connection info - this function may also act as a barrier
     * if data exchange is required. The modex occurs solely across procs
     * in our job. If a barrier is required, the "modex" function will
     * perform it internally */
    rc = PMIx_Commit();
    if (PMIX_SUCCESS != rc) {
        ret = opal_pmix_convert_status(rc);
        return ret;  /* TODO: need to fix this */
    }

   OMPI_TIMING_NEXT("commit");
#if (OPAL_ENABLE_TIMING)
    if (OMPI_TIMING_ENABLED && !opal_pmix_base_async_modex &&
            opal_pmix_collect_all_data && !opal_process_info.is_singleton) {
        if (PMIX_SUCCESS != (rc = PMIx_Fence(NULL, 0, NULL, 0))) {
            ret = opal_pmix_convert_status(rc);
            return ompi_instance_print_error ("timing: pmix-barrier-1 failed", ret);
        }
        OMPI_TIMING_NEXT("pmix-barrier-1");
        if (PMIX_SUCCESS != (rc = PMIx_Fence(NULL, 0, NULL, 0))) {
            return ompi_instance_print_error ("timing: pmix-barrier-2 failed", ret);
        }
        OMPI_TIMING_NEXT("pmix-barrier-2");
    }
#endif

    /* A BTL that wants every proc in one add_procs call has nowhere to park
     * the peers it could not resolve, so that call cannot be allowed to find
     * any of them missing: collect for the whole job, whatever the mode would
     * have been. Known here because the PML is already selected, and still
     * allowed because the exchange has not started. */
    eager_add_procs = mca_pml_base_requires_sync_init() ||
                      mca_pml_base_requires_world();
    if (eager_add_procs) {
        ompi_modex_require_all();
    }

    /* If we use malleable MPI dynamic processes cannot fence across all processes in the namespace 
     * Instead they need to fence across their launch PSet
    */
#define MPI_MALLEABLE 1
    pmix_proc_t *fence_procs = NULL;
    size_t fence_nprocs = 0;

#if MPI_MALLEABLE

    ompi_mpi_instance_pset_t *launch_pset = get_pset_by_name("mpi://WORLD");
    if(OMPI_PSET_FLAG_TEST(launch_pset, OMPI_PSET_FLAG_DYN)){

        opal_process_name_t *pset_procs;

        size_t pset_nprocs;
        if(PMIX_SUCCESS!= (rc = get_pset_membership("mpi://WORLD", &pset_procs, &pset_nprocs))){
            ret = opal_pmix_convert_status(rc);
            return ret;  /* TODO: need to fix this */
        }
        
        if(opal_is_pset_member(pset_procs, pset_nprocs, opal_process_info.my_name)){
            fence_nprocs = pset_nprocs;
            opal_pmix_proc_array_conv(pset_procs, &fence_procs, fence_nprocs);
        }
    }

#endif

    /* All of this rank's publishes must be committed before this. */
    ret = ompi_modex_start_exchange(fence_procs, fence_nprocs);
    if (OMPI_SUCCESS != ret) {
        return ompi_instance_print_error ("ompi_modex_start_exchange() failed", ret);
    }

    /* Verify that this job agrees on the PML. Reads what a peer published,
     * so the exchange must have started, but does not wait for it; kept
     * separate from the eager add_procs, which no longer always runs. */
    ret = mca_pml_base_pml_check_start();
    if (OMPI_SUCCESS != ret) {
        return ompi_instance_print_error ("mca_pml_base_pml_check_start() failed", ret);
    }

    OMPI_TIMING_NEXT("modex");

    /* select buffered send allocator component to be used */
    if (OMPI_SUCCESS != (ret = mca_pml_base_bsend_init ())) {
        return ompi_instance_print_error ("mca_pml_base_bsend_init() failed", ret);
    }

    if (OMPI_SUCCESS != (ret = mca_coll_base_find_available (OPAL_ENABLE_PROGRESS_THREADS, ompi_mpi_thread_multiple))) {
        return ompi_instance_print_error ("mca_coll_base_find_available() failed", ret);
    }

    /* io and topo components are not selected here -- see comment
       above about the io and topo frameworks being loaded lazily */

    /* Initialize each MPI handle subsystem */
    /* initialize requests */
    if (OMPI_SUCCESS != (ret = ompi_request_init ())) {
        return ompi_instance_print_error ("ompi_request_init() failed", ret);
    }

    if (OMPI_SUCCESS != (ret = ompi_message_init ())) {
        return ompi_instance_print_error ("ompi_message_init() failed", ret);
    }

    /* initialize groups  */
    if (OMPI_SUCCESS != (ret = ompi_group_init ())) {
        return ompi_instance_print_error ("ompi_group_init() failed", ret);
    }

    ompi_mpi_instance_append_finalize (ompi_mpi_instance_cleanup_pml);

    /* initialize communicator subsystem */
    if (OMPI_SUCCESS != (ret = ompi_comm_init ())) {
        return ompi_instance_print_error ("ompi_comm_init() failed", ret);
    }

    /* Construct predefined keyvals */

    if (OMPI_SUCCESS != (ret = ompi_attr_create_predefined_keyvals())) {
        return ompi_instance_print_error ("ompi_attr_create_predefined_keyvals() failed", ret);
    }

    /* The predefined MPI-3 communicators are not built here.  They belong
     * to the World Model, which builds them once after this function has
     * returned, and cannot do it any earlier: MPI_COMM_WORLD records the
     * instance it lives in, and this instance is not published until
     * ompi_mpi_instance_init() is done with it.  Building them here as
     * well can cost a message, because the second construction runs over
     * the first -- it hands the PML a new and empty communicator and
     * orphans everything the PML had already matched against the old one,
     * with the sender none the wiser.  Waiting loses nothing: the PML
     * parks a fragment it cannot place on its non-existing communicator
     * queue, and add_comm() drains that queue.
     *
     * The world requirement itself still matters, but it is about procs
     * rather than communicators: it comes from a BTL that wants every
     * proc in the job in a single add_procs() call, so below it only
     * chooses how the procs are collected. */
    requires_world = mca_pml_base_requires_world() || mca_osc_base_requires_world();

    /* initialize file handles */
    if (OMPI_SUCCESS != (ret = ompi_file_init ())) {
        return ompi_instance_print_error ("ompi_file_init() failed", ret);
    }

    /* initialize windows */
    if (OMPI_SUCCESS != (ret = ompi_win_init ())) {
        return ompi_instance_print_error ("ompi_win_init() failed", ret);
    }

    /* select part component to use */
    if (OMPI_SUCCESS != (ret = mca_part_base_select (true, true))) {
        return ompi_instance_print_error ("mca_part_base_select() failed", ret);
    }

    /* Setup the dynamic process management (DPM) subsystem */
    if (OMPI_SUCCESS != (ret = ompi_dpm_init ())) {
        return ompi_instance_print_error ("ompi_dpm_init() failed", ret);
    }


    /* identify the architectures of remote procs and setup
     * their datatype convertors, if required. Remote procs stay
     * skeletons until first use unless we take the eager path.
     */
    if (OMPI_SUCCESS != (ret = ompi_proc_complete_init())) {
        return ompi_instance_print_error ("ompi_proc_complete_init failed", ret);
    }

    /* start PML/BTL's (listen sockets / progress). Does not add_procs. */
    ret = MCA_PML_CALL(enable(true));
    if( OMPI_SUCCESS != ret ) {
        return ompi_instance_print_error ("PML control failed", ret);
    }

    if (eager_add_procs) {
        /* some btls/mtls require we call add_procs with all procs in the job.
         * since the btls/mtls have no visibility here it is up to the pml to
         * convey this requirement */
        ret = ompi_modex_wait_if_needed();
        if (OMPI_SUCCESS != ret) {
            return ompi_instance_print_error ("ompi_modex_wait_if_needed() failed", ret);
        }

        if (requires_world) {
            if (NULL == (procs = ompi_proc_world (&nprocs))) {
                return ompi_instance_print_error ("ompi_proc_get_allocated () failed", ret);
            }
        } else {
            /* add all allocated ompi_proc_t's to PML (below the add_procs limit this
             * behaves identically to ompi_proc_world ()) */
            if (NULL == (procs = ompi_proc_get_allocated (&nprocs))) {
                return ompi_instance_print_error ("ompi_proc_get_allocated () failed", ret);
            }
        }

        for (size_t i = 0; i < nprocs; ++i) {
            ret = ompi_proc_complete_init_single(procs[i]);
            if (OMPI_SUCCESS != ret) {
                free(procs);
                return ompi_instance_print_error ("ompi_proc_complete_init_single failed", ret);
            }
        }

#if OPAL_ENABLE_FT_MPI
        /* Do not wire up procs that are already known to be dead. PMIx replays
         * cached failure events to the handlers registered above, and the ULFM
         * handler allocates a proc for the affected identity. For a proc launched
         * by an FT psetop (e.g. a REPLACE newcomer), that identity has already
         * been removed from the job, so there is no modex data to connect to and
         * add_procs would fail with OMPI_ERR_UNREACH. */
        size_t nactive = 0;
        for (size_t i = 0; i < nprocs; ++i) {
            if (ompi_proc_is_active(procs[i])) {
                procs[nactive++] = procs[i];
            }
        }
        nprocs = nactive;
#endif

        ret = MCA_PML_CALL(add_procs(procs, nprocs));
        free(procs);
        /* If we got "unreachable", then print a specific error message.
           Otherwise, if we got some other failure, fall through to print
           a generic message. */
        if (OMPI_ERR_UNREACH == ret) {
            opal_show_help("help-mpi-runtime.txt",
                           "mpi_init:startup:pml-add-procs-fail", true);
            return ret;
        } else if (OMPI_SUCCESS != ret) {
            return ompi_instance_print_error ("PML add procs failed", ret);
        }
    }

    /* Determine the overall threadlevel support of all processes
       in MPI_COMM_WORLD. This has to be done before calling
       coll_base_comm_select, since some of the collective components
       e.g. hierarch, might create subcommunicators. The threadlevel
       requested by all processes is required in order to know
       which cid allocation algorithm can be used. */
    if (OMPI_SUCCESS != ( ret = ompi_comm_cid_init ())) {
        return ompi_instance_print_error ("ompi_mpi_init: ompi_comm_cid_init failed", ret);
    }

    /* Do we need to wait for a debugger? */
    ompi_rte_wait_for_debugger();

    /* Next timing measurement */
    OMPI_TIMING_NEXT("modex-barrier");

    /* The exchange fence may still be in flight over these same procs, and
     * PMIx names a collective by its participants: the barrier below would
     * join it rather than start its own, and since the two disagree about
     * collecting data the server fails both while reporting success to
     * each. This is also the last place that can wait for it; past here
     * the fence outlives init and meets whatever fence comes next. */
    ret = ompi_modex_wait_if_needed();
    if (OMPI_SUCCESS != ret) {
        return ompi_instance_print_error ("ompi_modex_wait_if_needed() failed", ret);
    }

    if (!opal_process_info.is_singleton) {
        if (!ompi_async_mpi_init) {
            /* wait for everyone to reach this point - this is a hard
             * barrier requirement at this time, though we hope to relax
             * it at a later point */
            bool flag = false;
            active = true;
            OPAL_POST_OBJECT(&active);
            PMIX_INFO_LOAD(&info[0], PMIX_COLLECT_DATA, &flag, PMIX_BOOL);
            rc = PMIx_Fence_nb(fence_procs, fence_nprocs, info, 1, fence_release, (void*)&active);
            if (PMIX_SUCCESS != rc) {
                active = false;
                if (PMIX_OPERATION_SUCCEEDED == rc) {
                    // can return operation_succeeded if atomically completed
                    ret = MPI_SUCCESS;
                } else {
                    ret = opal_pmix_convert_status(rc);
                    return ompi_instance_print_error ("PMIx_Fence() failed", ret);
                }
            } else {
                OMPI_LAZY_WAIT_FOR_COMPLETION(active);
            }
        }
    }

    if(NULL != fence_procs){
        free(fence_procs);
    }

    /* check for timing request - get stop time and report elapsed
       time if so, then start the clock again */
    OMPI_TIMING_NEXT("barrier");

#if OPAL_ENABLE_PROGRESS_THREADS == 0
    /* Start setting up the event engine for MPI operations.  Don't
       block in the event library, so that communications don't take
       forever between procs in the dynamic code.  This will increase
       CPU utilization for the remainder of MPI_INIT when we are
       blocking on RTE-level events, but may greatly reduce non-TCP
       latency. */
    opal_progress_set_event_flag(OPAL_EVLOOP_NONBLOCK);
#endif

    /* Undo OPAL calling opal_progress_event_users_increment() during
       opal_init, to get better latency when not using TCP.  Do
       this *after* dyn_init, as dyn init uses lots of RTE
       communication and we don't want to hinder the performance of
       that code. */
    opal_progress_event_users_decrement();

    /* see if yield_when_idle was specified - if so, use it */
    opal_progress_set_yield_when_idle (ompi_mpi_yield_when_idle);

    /* negative value means use default - just don't do anything */
    if (ompi_mpi_event_tick_rate >= 0) {
        opal_progress_set_event_poll_rate(ompi_mpi_event_tick_rate);
    }

    /* At this point, we are fully configured and in MPI mode.  Any
       communication calls here will work exactly like they would in
       the user's code.  Setup the connections between procs and warm
       them up with simple sends, if requested */

    /* Call the registered mpiext init function if available.
     * MPI extensions are only supported in the OMPI ABI, not the MPI Forum ABI.
     * The function is registered by libmpi at load time via a library constructor. */
    if (ompi_registered_mpiext_init_fn != NULL) {
        if (OMPI_SUCCESS != (ret = ompi_registered_mpiext_init_fn())) {
            return ompi_instance_print_error ("ompi_mpiext_init", ret);
        }
    }

    /* Initialize the registered datarep list to be empty */
    OBJ_CONSTRUCT(&ompi_registered_datareps, opal_list_t);

    /* Initialize the arrays used to store the F90 types returned by the
     *  MPI_Type_create_f90_XXX functions.
     */
    OBJ_CONSTRUCT( &ompi_mpi_f90_integer_hashtable, opal_hash_table_t);
    opal_hash_table_init(&ompi_mpi_f90_integer_hashtable, 16 /* why not? */);

    OBJ_CONSTRUCT( &ompi_mpi_f90_real_hashtable, opal_hash_table_t);
    opal_hash_table_init(&ompi_mpi_f90_real_hashtable, FLT_MAX_10_EXP);

    OBJ_CONSTRUCT( &ompi_mpi_f90_complex_hashtable, opal_hash_table_t);
    opal_hash_table_init(&ompi_mpi_f90_complex_hashtable, FLT_MAX_10_EXP);

    return OMPI_SUCCESS;
}

/* MPI-5.0 sec 11.3.1: the Session's actually-provided thread level is fixed
 * for the Session's lifetime, so always re-assert it regardless of later
 * info changes. The returned strings are string literals (static storage),
 * which opal_info_set() copies, so no allocation/lifetime management is
 * needed. The callback signature matches opal_key_interest_callback_t. */
static const char *ompi_info_thread_level_cb (opal_infosubscriber_t *obj,
                                               const char *key, const char *value)
{
    ompi_instance_t *instance = (ompi_instance_t *) obj;
    switch (instance->i_thread_level) {
    case MPI_THREAD_FUNNELED:   return "MPI_THREAD_FUNNELED";
    case MPI_THREAD_SERIALIZED: return "MPI_THREAD_SERIALIZED";
    case MPI_THREAD_MULTIPLE:   return "MPI_THREAD_MULTIPLE";
    case MPI_THREAD_SINGLE:
    default:                    return "MPI_THREAD_SINGLE";
    }
}

int ompi_mpi_instance_init (int ts_level,  opal_info_t *info, ompi_errhandler_t *errhandler, ompi_instance_t **instance, int argc, char **argv)
{
    ompi_instance_t *new_instance;
    int ret;

    *instance = &ompi_mpi_instance_null.instance;

    ompi_mpi_instance_lock ();

    if (OPAL_UNLIKELY(instance_init_failed)) {
        ompi_mpi_instance_unlock ();
        return OMPI_ERROR;
    }

    /* The process-wide thread flags are monotonic: they only ever ratchet
     * upward, because other scopes (the World Model, other sessions,
     * MPI_T) with stronger promises may already be active, and the levels
     * they have reported are pinned (MPI 5.0 secs. 11.3.1, 11.6.2,
     * 15.3.4).  In particular, do NOT assign opal_single_threaded from
     * this instance's level: a THREAD_SINGLE session created while a
     * THREAD_MULTIPLE scope is live must not flip the process back to
     * single-threaded behavior.
     *
     * Ratchet only at a quiescent point: when this is the first instance
     * (the instance lock we hold pins ompi_instance_count, and with no
     * active instance a conforming program has no thread inside MPI's
     * hot paths, which read these plain flags without locks).  When an
     * instance is already active, writing the flags would (a) race those
     * unlocked hot-path reads and (b) lie: components already selected
     * and configured by the first instance (e.g. a UCX worker's thread
     * mode, ob1's request paths) were frozen at the lower level and are
     * not reconfigured here.  Instead, exercise the latitude MPI 5.0
     * sec. 11.6.2 grants ("the requested and provided level of thread
     * support when creating a Session may influence the granted level of
     * thread support in a subsequent invocation of MPI_SESSION_INIT"):
     * grant this later scope MPI_THREAD_SERIALIZED, which the
     * already-running configuration genuinely supports, and report that
     * through the session's "thread_level" info key.
     *
     * An MPI_T epoch does NOT usually block the flip: the standard tool
     * pattern initializes MPI_T (from a PMPI wrapper) before the
     * application's MPI_Init_thread(MPI_THREAD_MULTIPLE), and that
     * application must still be granted MULTIPLE.  A tool epoch at
     * MPI_THREAD_SINGLE promises a single-threaded process (no
     * concurrent readers to race), and a tool epoch above SINGLE flipped
     * the OPAL flags itself at its own (quiescent) init -- making the
     * conditional writes below no-ops, hence race-free.  The one unsafe
     * case is a tool epoch above SINGLE whose own init could NOT flip
     * the flags (it started while instances were active): its threads
     * may be inside unlocked MPI_T query routines, so the flags must not
     * change under them. */
    bool mpit_blocks_flip = (0 != ompi_mpit_init_count
                             && MPI_THREAD_SINGLE != ompi_mpit_thread_level
                             && !opal_using_threads());

    if (0 == ompi_instance_count && !mpit_blocks_flip) {
        /* Write only on transition: flags may already be set by an
           earlier (finalized) scope, and redundant writes would race any
           unlocked reader. */
        if (ts_level == MPI_THREAD_MULTIPLE) {
            if (!opal_using_threads()) {
                opal_set_using_threads(true);
            }
            /* The MPI layer's threaded code paths (e.g. ob1's request
             * handling) key off this flag; a THREAD_MULTIPLE session must
             * engage them even when the World Model was initialized at a
             * lower level -- or not at all, in which case nothing else
             * ever sets it. */
            if (!ompi_mpi_thread_multiple) {
                ompi_mpi_thread_multiple = true;
            }
        }
        if (MPI_THREAD_SINGLE != ts_level && opal_single_threaded) {
            opal_single_threaded = false;
        }
    } else if (MPI_THREAD_MULTIPLE == ts_level && !ompi_mpi_thread_multiple) {
        ts_level = MPI_THREAD_SERIALIZED;
    }

    if (0 == opal_atomic_fetch_add_32 (&ompi_instance_count, 1)) {
        ret = ompi_mpi_instance_init_common (argc, argv);
        if (OPAL_UNLIKELY(OPAL_SUCCESS != ret)) {
            /* Undo the increment: a stuck nonzero count would make every
               later thread-level decision treat a phantom instance as
               active.  A retry cannot be permitted either:
               init_common's partial state (RTE, frameworks, the common
               finalize domain) is not unwound here, and re-entering
               init_common over it would corrupt or leak.  Latch instead:
               all future instance creation in this process fails
               cleanly. */
            instance_init_failed = true;
            (void) opal_atomic_add_fetch_32 (&ompi_instance_count, -1);
            ompi_mpi_instance_unlock ();
            return ret;
        }
    }

    new_instance = OBJ_NEW(ompi_instance_t);
    if (OPAL_UNLIKELY(NULL == new_instance)) {
        if (0 == opal_atomic_add_fetch_32 (&ompi_instance_count, -1)) {
            // We can't do anything if an error occurs here because
            // we're already in an error path, so don't even bother to
            // look at the return value.
            (void) ompi_mpi_instance_finalize_common ();
        }
        ompi_mpi_instance_unlock ();
        return OMPI_ERR_OUT_OF_RESOURCE;
    }

    new_instance->error_handler = errhandler;
    OBJ_RETAIN(new_instance->error_handler);

    /* Store the actually-provided thread level so it can be published via
     * MPI_Session_get_info (MPI-5.0 sec 11.3.1 / sec 11.3.3). */
    new_instance->i_thread_level = ts_level;


    /* Ensure s_info is allocated before subscribing pre-defined keys. */
    if (NULL == new_instance->super.s_info) {
        new_instance->super.s_info = OBJ_NEW(opal_info_t);
    }

    /* Copy info if there is one. */
    if (OPAL_UNLIKELY(NULL != info)) {
        opal_info_dup(info, &new_instance->super.s_info);
    }

    /* MPI-5.0 sec 11.3.1 / sec 11.3.3: the actually-provided thread support
     * level must be retrievable via MPI_Session_get_info. Publish it into the
     * Session info so it round-trips through session_get_info(). */
    opal_infosubscribe_subscribe (&new_instance->super, "thread_level",
                                  ompi_info_thread_level_cb (&new_instance->super,
                                                             "thread_level", NULL),
                                  ompi_info_thread_level_cb);

    if (OPAL_UNLIKELY(NULL != info)) {
        opal_cstring_t *memkind_requested;
        ompi_info_memkind_assert_type type;
        int flag;

        opal_info_get(info, "mpi_memory_alloc_kinds", &memkind_requested, &flag);
        if (1 == flag) {
            char *memkind_provided;
            ompi_info_memkind_process (memkind_requested->string, &memkind_provided, &type);
            opal_infosubscribe_subscribe (&new_instance->super, "mpi_memory_alloc_kinds",
                                          memkind_provided, ompi_info_memkind_cb);
            free (memkind_provided);
            OBJ_RELEASE(memkind_requested);
        }
    }

    *instance = new_instance;
    ompi_mpi_instance_unlock ();

    /* Raise the MPI_T initialization event after dropping instance_lock (no-op
       when no tool is listening or the producer is disabled).  This common path
       serves BOTH MPI models; the world model (whose instance storage is the
       ompi_mpi_instance_default global) instead raises from ompi_mpi_init() once
       MPI_COMM_WORLD exists and world_rank/size are known, so raise here only
       for the session model.  A process has no rank in a session, so world_rank
       and world_size are reported as -1. */
    if (instance != &ompi_mpi_instance_default && NULL != ompi_event_initialization) {
        struct {
            int32_t  model;
            int32_t  thread_level;
            int32_t  world_rank;
            int32_t  world_size;
            uint64_t instance_id;
        } payload;
        payload.model = OMPI_T_MODEL_SESSION;
        payload.world_rank = -1;
        payload.world_size = -1;
        /* For the session model the instance is the MPI_Session, so instance_id
           is its handle.  XXX ABI: it must match the registering MPI_T tool's
           ABI (ompi_mpit_callback_abi).  The accessor loads atomically and
           issues the read barrier that synchronizes with the write barrier in
           the init path under MPI_THREAD_MULTIPLE. */
        ompi_mpit_abi_t abi = ompi_mpit_get_callback_abi();
        if (OMPI_MPIT_ABI_OMPI == abi) {
            /* Open MPI ABI: publish internal representations directly. */
            payload.thread_level = (int32_t) ts_level;
            payload.instance_id = (uint64_t) (uintptr_t) new_instance;
        } else {
            /* MPI Standard ABI: publish the integer MPI_Session handle and
               convert the thread_level to its Standard-ABI encoding. */
            payload.thread_level = ompi_mpit_abi_thread_level((int32_t) ts_level);
            payload.instance_id = ompi_mpit_abi_handle(new_instance,
                                                       MPI_T_BIND_MPI_SESSION);
        }
        mca_base_event_raise(ompi_event_initialization, NULL, &payload);
    }

    return OMPI_SUCCESS;
}

int opal_pmix_lookup(pmix_key_t key, pmix_value_t *value, pmix_info_t *lookup_info, size_t ninfo){

    int rc;
    pmix_pdata_t lookup_data;

    PMIX_PDATA_CONSTRUCT(&lookup_data);
    PMIX_LOAD_KEY(lookup_data.key, key);

    rc = PMIx_Lookup(&lookup_data, 1, lookup_info, ninfo);

    PMIX_VALUE_XFER(rc, value, &lookup_data.value);

    PMIX_PDATA_DESTRUCT(&lookup_data);

    return rc;
}

int opal_pmix_lookup_string_wait(char * key, char *val, int val_length){
    int rc;
    bool wait = true;
    pmix_key_t pmix_key;
    pmix_value_t pmix_value;
    pmix_info_t info;

    if(strlen(key) > PMIX_MAX_KEYLEN){
        return OMPI_ERR_BAD_PARAM;
    }
    strcpy(pmix_key, key);

    PMIX_INFO_CONSTRUCT(&info);
    PMIX_INFO_LOAD(&info, PMIX_WAIT, &wait, PMIX_BOOL);

    PMIX_VALUE_CONSTRUCT(&pmix_value);

    rc = opal_pmix_lookup(pmix_key, &pmix_value, &info, 1);

    
    if(PMIX_SUCCESS == rc){
        strncpy(val, pmix_value.data.string, strlen(pmix_value.data.string) < (size_t) val_length ? strlen(pmix_value.data.string) + 1 : (size_t) val_length);
    }

    PMIX_INFO_DESTRUCT(&info);
    PMIX_VALUE_DESTRUCT(&pmix_value);

    return rc;
}

int opal_pmix_lookup_string(char * key, char *val, int val_length){
    int rc;
    pmix_key_t pmix_key;
    pmix_value_t pmix_value;

    if(strlen(key) > PMIX_MAX_KEYLEN){
        return OMPI_ERR_BAD_PARAM;
    }

    strcpy(pmix_key, key);

    PMIX_VALUE_CONSTRUCT(&pmix_value);

    rc = opal_pmix_lookup(pmix_key, &pmix_value, NULL, 0);
    
    if(PMIX_SUCCESS == rc){
        strncpy(val, pmix_value.data.string, strlen(pmix_value.data.string) < (size_t) val_length ? strlen(pmix_value.data.string) + 1 : (size_t) val_length);
    }

    PMIX_VALUE_DESTRUCT(&pmix_value);

    return rc;
}

/* TODO: handle PMIX_PSET_INFO on higher level */
int opal_pmix_lookup_pset_info(char **keys, size_t nkeys, pmix_info_t *info, size_t ninfo, char *pset_name, pmix_info_t **results, size_t *nresults){

    int rc;
    size_t n, i = 0, k, info_size, darray_size;
    pmix_pdata_t *lookup_data;
    pmix_info_t *lookup_info;
    pmix_info_t *_results, *darray_info;
    pmix_value_t *result_value;

    *nresults = 0;
    info_size = ninfo + (pset_name == NULL ? 0 : 1);

    PMIX_PDATA_CREATE(lookup_data, nkeys);
    PMIX_INFO_CREATE(lookup_info, info_size);
    

    for(n = 0; n < nkeys; n++){
        PMIX_LOAD_KEY(lookup_data[n].key, keys[n]); 
    }

    for(n = 0; n < ninfo; n++){
        PMIX_INFO_XFER(&lookup_info[n], &info[n]);
    }

    if(NULL != pset_name){
        PMIX_INFO_LOAD(&lookup_info[ninfo], PMIX_PSET_NAME, (void *) pset_name, PMIX_STRING);
    }

    rc = PMIx_Lookup(lookup_data, nkeys, lookup_info, info_size);
    if(rc != PMIX_SUCCESS && rc != PMIX_ERR_PARTIAL_SUCCESS){
        return rc;
    }

    for(n = 0; n < nkeys; n++){
        if(PMIX_UNDEF != lookup_data[n].value.type){
            if(0 == strcmp(lookup_data[n].key, PMIX_PSET_INFO)){
                *nresults += lookup_data[n].value.data.darray->size;
            }else{
                 ++*nresults;
            }
        }
    }
    PMIX_INFO_CREATE(_results, *nresults);
    *results = _results;
    for(n = 0; n < *nresults; n++){
        if(PMIX_UNDEF == lookup_data[n].value.type){
            continue;
        }
        if(0 == strcmp(lookup_data[n].key, PMIX_PSET_INFO)){
            darray_info = (pmix_info_t *) lookup_data[n].value.data.darray->array;
            darray_size = lookup_data[n].value.data.darray->size;
            for(k = 0; k < darray_size; k++){
                PMIX_INFO_XFER(&_results[i], &darray_info[k]);
                i++;
            }
            continue;
        }

        PMIX_LOAD_KEY( _results[i].key, lookup_data[n].key);
        result_value = &_results[i].value;
        PMIX_VALUE_XFER(rc, result_value, &lookup_data[n].value);
        if(PMIX_SUCCESS != rc){
            PMIX_INFO_FREE(_results, *nresults);
            break;
        }
        ++i;
    }
    PMIX_PDATA_FREE(lookup_data, nkeys);
    PMIX_INFO_FREE(lookup_info, info_size);

    return rc;
}


int opal_pmix_publish(pmix_key_t key, pmix_value_t value){
    int rc;
    pmix_info_t publish_data;

    PMIX_INFO_CONSTRUCT(&publish_data);
    PMIX_LOAD_KEY(publish_data.key, key);
    PMIX_VALUE_XFER_DIRECT(rc, &publish_data.value, &value);

    rc = PMIx_Publish(&publish_data, 1);

    PMIX_INFO_DESTRUCT(&publish_data);

    return rc;
}


int opal_pmix_publish_string(char * key, char *val, int val_length){

    int rc;
    pmix_key_t pmix_key;
    pmix_value_t pmix_value;
    PMIX_VALUE_CONSTRUCT(&pmix_value);

    strncpy(pmix_key, key, strlen(key) < PMIX_MAX_KEYLEN ? strlen(key) + 1 : PMIX_MAX_KEYLEN);
    PMIX_VALUE_LOAD(&pmix_value, (void *) val, PMIX_STRING);

    rc = opal_pmix_publish(pmix_key, pmix_value);

    PMIX_VALUE_DESTRUCT(&pmix_value);

    return rc;

}

int opal_pmix_publish_pset_info(char **keys, pmix_value_t *values, int nkv, char *pset_name){
    int rc, n, length;
    pmix_info_t *publish_data;

    length = nkv + (pset_name == NULL ? 0 : 1);

    PMIX_INFO_CREATE(publish_data, length);

    for(n = 0; n < nkv; n++){
        PMIX_LOAD_KEY(publish_data[n].key, keys[n]);
        PMIX_VALUE_XFER_DIRECT(rc, &publish_data[n].value, &values[n]);
    }

    if(NULL != pset_name){
        PMIX_LOAD_KEY(publish_data[nkv].key, PMIX_PSET_NAME);
        PMIX_VALUE_LOAD(&publish_data[nkv].value, (void *) pset_name, PMIX_STRING);
    }

    rc = PMIx_Publish(publish_data, length);

    PMIX_INFO_FREE(publish_data, (size_t) length);
    return rc;
}


/* DPP: publish the key/value pairs of info for the given pset
 * (MPI_Session_set_pset_data) */
int ompi_instance_set_pset_info(ompi_instance_t *instance, char *pset_name, ompi_info_t *info){
    int n, nkeys, rc, val_len, flag;
    pmix_value_t *values;
    opal_cstring_t *key, *value;
    char **keys = NULL;
    ompi_mpi_instance_pset_t *pset_ptr;
    (void) instance;

    refresh_pmix_psets(PMIX_QUERY_PSET_NAMES);
    pset_ptr = get_pset_by_name(pset_name);

    if (OMPI_SUCCESS != (rc = ompi_info_get_nkeys(info, &nkeys)) || 1 > nkeys) {
        return rc;
    }

    PMIX_VALUE_CREATE(values, nkeys);
    keys = calloc(nkeys, sizeof(char *));
    for (n = 0; n < nkeys; n++) {
        if (OMPI_SUCCESS != (rc = ompi_info_get_nthkey(info, n, &key))) {
            goto CLEANUP;
        }
        keys[n] = strdup(key->string);
        OBJ_RELEASE(key);

        if (OMPI_SUCCESS != (rc = ompi_info_get_valuelen(info, keys[n], &val_len, &flag))) {
            goto CLEANUP;
        }
        if (!flag) {
            rc = OMPI_ERR_BAD_PARAM;
            goto CLEANUP;
        }
        if (OMPI_SUCCESS != (rc = ompi_info_get(info, keys[n], &value, &flag))) {
            goto CLEANUP;
        }
        if (!flag) {
            rc = OMPI_ERR_BAD_PARAM;
            goto CLEANUP;
        }
        PMIX_VALUE_LOAD(&values[n], value->string, PMIX_STRING);
        OBJ_RELEASE(value);
    }

    rc = opal_pmix_publish_pset_info(keys, values, nkeys, NULL != pset_ptr ? pset_ptr->name : pset_name);

CLEANUP:
    PMIX_VALUE_FREE(values, (size_t) nkeys);
    for (n = 0; n < nkeys; n++) {
        free(keys[n]);
    }
    free(keys);
    return rc;
}

static int ompi_mpi_instance_finalize_common (void)
{
    uint32_t key;
    ompi_datatype_t *datatype;
    int ret;
    ompi_mpi_instance_pset_t *mpi_self_pset;

    OBJ_DESTRUCT(&tracking_structures_lock);

    if(NULL != (mpi_self_pset = get_pset_by_name("mpi://SELF"))){
        free(mpi_self_pset->members);
    }
    

    if (OMPI_SUCCESS != (ret = ompi_instance_psets_finalize())){
        return ret;
    }
    if (OMPI_SUCCESS != (ret = ompi_instance_res_changes_finalize())){
        return ret;
    }
    if (OMPI_SUCCESS != (ret = ompi_instance_collectives_finalize())){
        return ret;
    }

    /* As finalize is the last legal MPI call, we are allowed to force the release
     * of the user buffer used for bsend, before going anywhere further.
     */
    (void) mca_pml_base_bsend_detach(BASE_BSEND_BUF, NULL, NULL, NULL);

    /* Shut down any bindings-specific issues: C++, F77, F90 */

    /* Remove all memory associated by MPI_REGISTER_DATAREP (per
       MPI-2:9.5.3, there is no way for an MPI application to
       *un*register datareps, but we don't want the OMPI layer causing
       memory leaks). */
    OPAL_LIST_DESTRUCT(&ompi_registered_datareps);

    /* Remove all F90 types from the hash tables */
    OPAL_HASH_TABLE_FOREACH(key, uint32, datatype, &ompi_mpi_f90_integer_hashtable)
        OBJ_RELEASE(datatype);
    OBJ_DESTRUCT(&ompi_mpi_f90_integer_hashtable);
    OPAL_HASH_TABLE_FOREACH(key, uint32, datatype, &ompi_mpi_f90_real_hashtable)
        OBJ_RELEASE(datatype);
    OBJ_DESTRUCT(&ompi_mpi_f90_real_hashtable);
    OPAL_HASH_TABLE_FOREACH(key, uint32, datatype, &ompi_mpi_f90_complex_hashtable)
        OBJ_RELEASE(datatype);
    OBJ_DESTRUCT(&ompi_mpi_f90_complex_hashtable);

    /* If requested, print out a list of memory allocated by ALLOC_MEM
       but not freed by FREE_MEM */
    if (0 != ompi_debug_show_mpi_alloc_mem_leaks) {
        mca_mpool_base_tree_print (ompi_debug_show_mpi_alloc_mem_leaks);
    }

    opal_finalize_cleanup_domain (&ompi_instance_common_domain);

    if (NULL != ompi_mpi_main_thread) {
        OBJ_RELEASE(ompi_mpi_main_thread);
        ompi_mpi_main_thread = NULL;
    }

    deregister_evhandler(&ompi_default_pmix_err_handler);
    deregister_evhandler(&ompi_ulfm_pmix_err_handler);

    /* Close our frameworks before leaving the RTE.  ompi_rte_finalize() calls
     * opal_finalize(), and the BML opens the *OPAL* BTL framework on our
     * behalf -- so leaving these open across ompi_rte_finalize() means
     * finalizing OPAL while an OPAL framework is still open, and its
     * components (e.g., the TCP BTL) still have events registered on
     * opal_sync_event_base.
     */
    for (int i = 0 ; ompi_lazy_frameworks[i] ; ++i) {
        if (0 < ompi_lazy_frameworks[i]->framework_refcnt) {
            /* May have been "opened" multiple times. We want it closed now! */
            ompi_lazy_frameworks[i]->framework_refcnt = 1;

            ret = mca_base_framework_close (ompi_lazy_frameworks[i]);
            if (OPAL_UNLIKELY(OPAL_SUCCESS != ret)) {
                return ret;
            }
        }
    }

    int last_framework = 0;
    for (int i = 0 ; ompi_framework_dependencies[i] ; ++i) {
        last_framework = i;
    }

    for (int j = last_framework ; j >= 0; --j) {
        ret = mca_base_framework_close (ompi_framework_dependencies[j]);
        if (OPAL_UNLIKELY(OPAL_SUCCESS != ret)) {
            return ret;
        }
    }

    ompi_modex_finalize();

    /* Leave the RTE */
    if (OMPI_SUCCESS != (ret = ompi_rte_finalize())) {
        return ret;
    }

    ompi_rte_initialized = false;

    ompi_proc_finalize();

    ompi_mpi_instance_release ();

    return OMPI_SUCCESS;
}

int ompi_mpi_instance_finalize (ompi_instance_t **instance)
{
    int ret = OMPI_SUCCESS;

    /* Raise the MPI_T finalization event before teardown (no-op when no tool is
       listening or the producer is disabled).  As with initialization, the world
       model raises from ompi_mpi_finalize() (where MPI_COMM_WORLD still exists),
       so raise here only for the session model; world_rank is -1 (no rank in a
       session). */
    if (instance != &ompi_mpi_instance_default && NULL != ompi_event_finalization) {
        struct {
            int32_t  model;
            int32_t  world_rank;
            uint64_t instance_id;
        } payload;
        payload.model = OMPI_T_MODEL_SESSION;
        payload.world_rank = -1;
        /* instance_id is the MPI_Session handle.  XXX ABI: it must match the
           registering MPI_T tool's ABI (ompi_mpit_callback_abi).  The accessor
           loads atomically and issues the read barrier that synchronizes with
           the write barrier in the init path under MPI_THREAD_MULTIPLE. */
        ompi_mpit_abi_t abi = ompi_mpit_get_callback_abi();
        if (OMPI_MPIT_ABI_OMPI == abi) {
            payload.instance_id = (uint64_t) (uintptr_t) *instance;
        } else {
            /* MPI Standard ABI: publish the integer MPI_Session handle. */
            payload.instance_id = ompi_mpit_abi_handle(*instance,
                                                       MPI_T_BIND_MPI_SESSION);
        }
        mca_base_event_raise(ompi_event_finalization, NULL, &payload);
    }

    OBJ_RELEASE(*instance);

    ompi_mpi_instance_lock ();
    if (0 == opal_atomic_add_fetch_32 (&ompi_instance_count, -1)) {
        ret = ompi_mpi_instance_finalize_common ();
    }
    ompi_mpi_instance_unlock ();

    *instance = &ompi_mpi_instance_null.instance;

    return ret;
}


int ompi_instance_dyn_v2a_query_psetop(ompi_instance_t *instance, char *coll_pset_name, char *input_name, ompi_psetop_type_t *type, char ***output_names, size_t *noutputs, bool get_by_delta_name){
    int rc, incl;
    size_t n_coll_procs;
    ompi_rc_status_t status;
    pmix_proc_t *coll_procs;
    opal_process_name_t *opal_coll_procs;
    ompi_mpi_instance_pset_t *pset_ptr;

    if(0 == strcmp(coll_pset_name, "mpi://SELF")){
        if(NULL == (pset_ptr = get_pset_by_name(input_name))){
            return OMPI_ERR_NOT_FOUND;
        }
        rc = get_res_change_info(pset_ptr->name, type, output_names, noutputs, &incl, &status, NULL, get_by_delta_name);
    }else{

        if(NULL == (pset_ptr = get_pset_by_name(coll_pset_name))){
            return OMPI_ERR_NOT_FOUND;
        }

        rc = get_pset_membership(pset_ptr->name, &opal_coll_procs, &n_coll_procs);
        if(rc != OMPI_SUCCESS){
            return rc;
        }
        
        PMIX_PROC_CREATE(coll_procs, n_coll_procs);
        opal_pmix_proc_array_conv(opal_coll_procs, &coll_procs, n_coll_procs);

        ompi_instance_free_pset_membership(coll_pset_name);

        if(NULL == (pset_ptr = get_pset_by_name(input_name))){
            free(coll_procs);
            return OMPI_ERR_NOT_FOUND;
        }
        
        rc = get_res_change_info_collective(coll_procs, n_coll_procs, pset_ptr->name, type, output_names, noutputs, &incl, &status, NULL, get_by_delta_name);

        free(coll_procs);
    }
    if(rc != OMPI_SUCCESS && rc != OMPI_ERR_NOT_FOUND){
        return rc;
    }
    return OMPI_SUCCESS;
}

int ompi_instance_dyn_v2a_query_psetop_nb(ompi_instance_t *instance, char *coll_pset_name, char *input_name, int *type, char ***output_names, int *noutputs, bool get_by_delta_name, ompi_request_t **request){
    int rc;
    size_t n_coll_procs;
    pmix_proc_t *coll_procs;
    opal_process_name_t *opal_coll_procs;
    ompi_mpi_instance_pset_t *pset_ptr;
    nb_chain_info *chain_info;

    if(NULL == (pset_ptr = get_pset_by_name(coll_pset_name))){
        return OMPI_ERR_NOT_FOUND;
    }
    rc = get_pset_membership(pset_ptr->name, &opal_coll_procs, &n_coll_procs);
    if(rc != OMPI_SUCCESS){
        return rc;
    }
    
    PMIX_PROC_CREATE(coll_procs, n_coll_procs);
    opal_pmix_proc_array_conv(opal_coll_procs, &coll_procs, n_coll_procs);
    ompi_instance_free_pset_membership(coll_pset_name);

    if(NULL == (pset_ptr = get_pset_by_name(input_name))){
        free(coll_procs);
        return OMPI_ERR_NOT_FOUND;
    }

    /* Construct the nb_chain handle */
    v2a_query_psetop_results *query_psetop_res = malloc(sizeof(v2a_query_psetop_results));
    ompi_instance_nb_req_create(request);
    chain_info = &query_psetop_res->chain_info;
    chain_info->func = V2A_QUERY_PSETOP;
    chain_info->nstages = 2;
    chain_info->cur_stage = 0;
    chain_info->stages = malloc(2 * sizeof(nb_chain_stage));
    chain_info->stages[0] = QUERY_PSETOP_STAGE;
    chain_info->stages[1] = LAST_STAGE;
    chain_info->req = *request;

    query_psetop_res->get_by_delta_name = get_by_delta_name;
    query_psetop_res->input_name = pset_ptr->name;
    query_psetop_res->output = output_names;
    query_psetop_res->noutput = noutputs;
    query_psetop_res->type = type;
    
    
    rc = get_res_change_info_collective_nb(coll_procs, n_coll_procs, pset_ptr->name, pmix_info_cb_nb, (void *) query_psetop_res);
    free(coll_procs);
    
    if(rc != OMPI_SUCCESS && rc != OMPI_ERR_NOT_FOUND){
        return rc;
    }

    return OMPI_SUCCESS;
}

/* The runtime needs the locally known failures for the FT op, which acts on
 * them, and for ops that fail if one of their input PSets contains failed procs */
static bool ompi_instance_psetop_reports_failures(int op, ompi_info_t *info)
{
    bool fail_on_dead = false;
    int flag = 0;

    if (MPI_PSETOP_FT == op) {
        return true;
    }
    if (NULL == info || MPI_INFO_NULL == info) {
        return false;
    }
    if (OMPI_SUCCESS != ompi_info_get_bool(info, MPI_KEY_PSETOP_FT_FAIL_ON_DEAD, &fail_on_dead, &flag)) {
        return false;
    }
    return flag && fail_on_dead;
}

int ompi_instance_dyn_v2a_pset_op(ompi_instance_t *session, int *op, char **input_sets, int ninput, char *** output_sets, int *noutput, ompi_info_t *info){
    pmix_status_t rc;
    pmix_info_t *results, *pmix_info;
    size_t nresults, noutput_names = 0, n, ninfo;
    int i;
    char **output_names = NULL;

    ompi_instance_rc_op_handle_t *rc_op_handle;
    rc_op_handle_create(&rc_op_handle);

    if(0 == *noutput){
        rc_op_handle_add_op(MPI_OMPI_CONV_PSET_OP(*op), input_sets, ninput, NULL, 0, info, rc_op_handle);
    }else{
        rc_op_handle_add_op(MPI_OMPI_CONV_PSET_OP(*op), input_sets, ninput, *output_sets, *noutput, info, rc_op_handle);
    }

    if(ompi_instance_psetop_reports_failures(*op, info)){
        ompi_instance_rc_op_handle_add_failed_procs(rc_op_handle);
    }

    rc_op_handle_serialize(rc_op_handle, &pmix_info, &ninfo);
    rc = PMIx_Allocation_request(MPI_SETOP_REQUEST, pmix_info, ninfo, &results, &nresults);
    rc_op_handle_free(&rc_op_handle);

    if(PMIX_SUCCESS == rc){
        /* Get the output names*/
        for(n = 0; n < nresults; n++){
            if(PMIX_CHECK_KEY(&results[n], PMIX_PSETOP_OUTPUT)){
                output_names = opal_argv_split_with_empty(results[n].value.data.string, ',');
                noutput_names = opal_argv_count(output_names);
                break;
            }
        }
        if((0 == noutput_names || NULL == output_names) && *op != MPI_PSETOP_CANCEL && *op != MPI_PSETOP_UPDATE){
            rc = OMPI_ERR_BAD_PARAM;
            goto CLEANUP;
        }

        /* Fill in the output for the "resource operation" */
        if(0 == *noutput){
            *output_sets = (char **) malloc(noutput_names * sizeof(char *));
        }else{
            for(i = 0; i < *noutput; i++){
                free((*output_sets)[i]);
            }            
        }
        for(n = 0; n < noutput_names; n++){
            (*output_sets)[n] = (char *) malloc(OPAL_MAX_PSET_NAME_LEN);
            strcpy((*output_sets)[n], output_names[n]);
        }
        *noutput = noutput_names;

    /* Indicate pending PSet operation or failue to aquire enough resources with noutput = 0 instead of an error code */
    }else if(PMIX_ERR_EXISTS == rc || PMIX_ERR_OUT_OF_RESOURCE == rc || PMIX_ERR_ALLOC_CANCELED == rc){
        *op = MPI_PSETOP_NULL;
        *noutput = 0;
        rc = OMPI_SUCCESS;
    }else if(PMIX_ERR_PSET_PROC_FAILED == rc){
        /* An input PSet contains failed procs */
        rc = MPI_ERR_PROC_FAILED;
    }

CLEANUP:
    PMIX_INFO_FREE(pmix_info, ninfo);
    if(0 < nresults){
        PMIX_INFO_FREE(results, nresults);
    }

    return rc;
}

int ompi_instance_dyn_v2a_pset_op_nb(ompi_instance_t *session, int *op, char **input_sets, int ninput, char *** output_sets, int *noutput, ompi_info_t *info, ompi_request_t **request){
    
    size_t ninfo;
    pmix_status_t rc;
    pmix_info_t *pmix_info;
    ompi_instance_rc_op_handle_t *rc_op_handle;
    v2a_psetop_results *req_rc_results = malloc(sizeof(v2a_psetop_results));

    ompi_instance_nb_req_create(request);
    nb_chain_info *chain_info = &req_rc_results->chain_info;

    chain_info->func = V2A_PSETOP;
    chain_info->nstages = 2;
    chain_info->cur_stage = 0;
    chain_info->stages = malloc(2 * sizeof(nb_chain_stage));
    chain_info->stages[0] = PSETOP_STAGE;
    chain_info->stages[1] = LAST_STAGE;
    chain_info->req = *request;

    req_rc_results->output = output_sets;
    req_rc_results->noutput = noutput;
    req_rc_results->psetop = op;
;
    rc_op_handle_create(&rc_op_handle);
    if(0 == *noutput){
        rc_op_handle_add_op(MPI_OMPI_CONV_PSET_OP(*op), input_sets, ninput, NULL, 0, info, rc_op_handle);
    }else{
        rc_op_handle_add_op(MPI_OMPI_CONV_PSET_OP(*op), input_sets, ninput, *output_sets, *noutput, info, rc_op_handle);
    }
    if(ompi_instance_psetop_reports_failures(*op, info)){
        ompi_instance_rc_op_handle_add_failed_procs(rc_op_handle);
    }
    
    rc_op_handle_serialize(rc_op_handle, &pmix_info, &ninfo);

    rc = PMIx_Allocation_request_nb(MPI_SETOP_REQUEST, pmix_info, ninfo, pmix_info_cb_nb, (void *) req_rc_results);
    rc_op_handle_free(&rc_op_handle);
    PMIX_INFO_FREE(pmix_info, ninfo);

    return rc;    
}

int ompi_instance_dyn_v2b_rc_op_handle_create(ompi_instance_t *instance, ompi_instance_rc_op_handle_t **rc_op_handle){
    int rc;

    rc = rc_op_handle_create(rc_op_handle);

    return rc;
}

int ompi_instance_dyn_v2b_rc_op_handle_add_op(ompi_instance_t *instance, ompi_psetop_type_t rc_type, char **input_names, size_t n_input_names, char **output_names, size_t n_output_names, ompi_info_t *info, ompi_instance_rc_op_handle_t *rc_op_handle){
    int rc;
    rc = rc_op_handle_add_op(rc_type, input_names, n_input_names, output_names, n_output_names, info, rc_op_handle);

    return rc;
}

int ompi_instance_dyn_v2b_rc_op_handle_add_pset_info(ompi_instance_t *instance, ompi_instance_rc_op_handle_t * rc_op_handle, char *pset_name, ompi_info_t * info){
    int n, nkeys, rc, val_len, flag;
    pmix_info_t *infos;
    opal_cstring_t *key, *value;

    if(OMPI_SUCCESS != (rc = ompi_info_get_nkeys(info, &nkeys)) || 1 > nkeys ){
        printf("get nkeys failed with %d\n", rc);
        return rc;
    }

    PMIX_INFO_CREATE(infos, nkeys);

    for(n = 0; n < nkeys; n++){
        if(OMPI_SUCCESS != (rc = ompi_info_get_nthkey(info, n, &key))){
            printf("get nthkey failed with %d\n", rc);
            PMIX_INFO_FREE(infos, (size_t) nkeys);
            return rc;
        }

        if(OMPI_SUCCESS != (rc = ompi_info_get_valuelen(info, key->string, &val_len, &flag))){
            printf("get val len failed with %d\n", rc);
            OBJ_RELEASE(key);
            PMIX_INFO_FREE(infos, (size_t) nkeys);
            return rc;
        }

        if(!flag){
            printf("key not found\n");
            OBJ_RELEASE(key);
            PMIX_INFO_FREE(infos, (size_t) nkeys);
            return OMPI_ERR_BAD_PARAM;
        }

        if(OMPI_SUCCESS != (rc = ompi_info_get(info, key->string, &value, &flag))){
            printf("info get failed with %d\n", rc);
            OBJ_RELEASE(key);
            PMIX_INFO_FREE(infos, (size_t) nkeys);
            return rc;
        }

        if(!flag){
            printf("value not found for key '%s'\n", key->string);
            OBJ_RELEASE(key);
            PMIX_INFO_FREE(infos, (size_t) nkeys);
            return OMPI_ERR_BAD_PARAM;
        }

        PMIX_INFO_LOAD(&infos[n], key->string, value->string, PMIX_STRING);

    }

    rc = rc_op_handle_add_pset_infos(rc_op_handle, pset_name, infos, nkeys);

    PMIX_INFO_FREE(infos, (size_t) nkeys);

    return rc;

}

int ompi_instance_dyn_v2b_rc_op_handle_free(ompi_instance_t * instance, ompi_instance_rc_op_handle_t ** rc_op_handle){
    int rc;

    rc = rc_op_handle_free(rc_op_handle);

    return rc;
}

int ompi_instance_dyn_v2b_rc_op_handle_get_op_type(ompi_instance_t * instance, ompi_instance_rc_op_handle_t * rc_op_handle, int op_index, int *op_type){
    int rc;
    ompi_psetop_type_t op;

    if(0 > op_index){
        return OMPI_ERR_BAD_PARAM;
    }
    
    if(OMPI_SUCCESS != (rc = rc_op_handle_get_get_op_type(rc_op_handle, (size_t) op_index, &op))){
        return rc;
    }

    *op_type = MPI_OMPI_CONVT_PSET_OP(op);

    return OMPI_SUCCESS;
}

int ompi_instance_dyn_v2b_rc_op_handle_get_num_ops(ompi_instance_t * instance, ompi_instance_rc_op_handle_t * rc_op_handle, size_t *num_ops){

    *num_ops = rc_op_handle_get_num_ops(rc_op_handle);

    return OMPI_SUCCESS;
}

int ompi_instance_dyn_v2b_rc_op_handle_get_num_output(ompi_instance_t * instance, ompi_instance_rc_op_handle_t * rc_op_handle, size_t op_index, size_t *num_output){
    int rc;

    rc = rc_op_handle_get_num_output(rc_op_handle, op_index, num_output);

    return rc;
}

int ompi_instance_dyn_v2b_rc_op_handle_get_ouput_name(ompi_instance_t * instance, ompi_instance_rc_op_handle_t *rc_op_handle, size_t op_index, size_t name_index, int *pset_len, char *pset_name){
    int rc;

    rc = rc_op_handle_get_ouput_name(rc_op_handle, op_index, name_index, pset_len, pset_name);

    return rc;
}

/* setops */
int ompi_instance_dyn_v2b_query_psetop(ompi_instance_t * instance, char *coll_pset_name, char *input_name, ompi_instance_rc_op_handle_t **rc_op_handle){
    int rc, incl;
    size_t n, n_coll_procs, ninput = 0, noutput = 0;
    char **input_names = NULL, **output_names = NULL;
    pmix_proc_t *coll_procs;
    opal_process_name_t *opal_coll_procs;
    ompi_mpi_instance_pset_t *pset_ptr;
    ompi_psetop_type_t type;
    ompi_rc_status_t status;


    if(NULL == (pset_ptr = get_pset_by_name(coll_pset_name))){
        return OMPI_ERR_NOT_FOUND;
    }

    rc = get_pset_membership(pset_ptr->name, &opal_coll_procs, &n_coll_procs);
    if(rc != OMPI_SUCCESS){
        return rc;
    }
    
    PMIX_PROC_CREATE(coll_procs, n_coll_procs);
    opal_pmix_proc_array_conv(opal_coll_procs, &coll_procs, n_coll_procs);
    ompi_instance_free_pset_membership(coll_pset_name);
    
    if(NULL == (pset_ptr = get_pset_by_name(input_name))){
        free(coll_procs);
        return OMPI_ERR_NOT_FOUND;
    }

    if(OMPI_SUCCESS != (rc = rc_op_handle_create(rc_op_handle))){
        *rc_op_handle = MPI_RC_HANDLE_NULL;
        return rc;
    }
    
    rc = get_res_change_info_collective(coll_procs, n_coll_procs, pset_ptr->name, &type, &output_names, &noutput, &incl, &status, NULL, false);
    if(rc != OMPI_SUCCESS){
        rc_op_handle_free(rc_op_handle);
        *rc_op_handle = MPI_RC_HANDLE_NULL;
        if(rc == OPAL_ERR_NOT_FOUND){
            return OMPI_SUCCESS;
        }
        return rc;
    }

    rc = get_res_change_info_collective(coll_procs, n_coll_procs, pset_ptr->name, &type, &input_names, &ninput, &incl, &status, NULL, true);
    if(rc != OMPI_SUCCESS){
        rc_op_handle_free(rc_op_handle);
        *rc_op_handle = MPI_RC_HANDLE_NULL;
        if(rc == OPAL_ERR_NOT_FOUND){
            return OMPI_SUCCESS;
        }
        return rc;
    }

    if(OMPI_SUCCESS != (rc = rc_op_handle_add_op(type, input_names, ninput, output_names, noutput, NULL, *rc_op_handle))){
        rc_op_handle_free(rc_op_handle);
        *rc_op_handle = MPI_RC_HANDLE_NULL;
        return rc;
    }
    free(coll_procs);

    for(n = 0; n < ninput; n++){
        free(input_names[n]);
    }
    free(input_names);

    for(n = 0; n < noutput; n++){
        free(output_names[n]);
    }
    free(output_names);

    
    return OMPI_SUCCESS;
}

int ompi_instance_dyn_v2b_query_psetop_nb(ompi_instance_t * instance, char *coll_pset_name, char *input_name, ompi_instance_rc_op_handle_t **rc_op_handle, ompi_request_t **request){
    int rc;
    size_t n_coll_procs;
    pmix_proc_t *coll_procs;
    opal_process_name_t *opal_coll_procs;
    ompi_mpi_instance_pset_t *pset_ptr;
    nb_chain_info *chain_info;

    if(NULL == (pset_ptr = get_pset_by_name(coll_pset_name))){
        return OMPI_ERR_NOT_FOUND;
    }
    rc = get_pset_membership(pset_ptr->name, &opal_coll_procs, &n_coll_procs);
    if(rc != OMPI_SUCCESS){
        return rc;
    }
    
    PMIX_PROC_CREATE(coll_procs, n_coll_procs);
    opal_pmix_proc_array_conv(opal_coll_procs, &coll_procs, n_coll_procs);
    ompi_instance_free_pset_membership(coll_pset_name);

    if(NULL == (pset_ptr = get_pset_by_name(input_name))){
        free(coll_procs);
        return OMPI_ERR_NOT_FOUND;
    }

    /* Construct the nb_chain handle */
    v2b_query_psetop_results *query_psetop_res = malloc(sizeof(v2b_query_psetop_results));
    ompi_instance_nb_req_create(request);
    chain_info = &query_psetop_res->chain_info;
    chain_info->func = V2B_QUERY_PSETOP;
    chain_info->nstages = 2;
    chain_info->cur_stage = 0;
    chain_info->stages = malloc(2 * sizeof(nb_chain_stage));
    chain_info->stages[0] = QUERY_PSETOP_STAGE;
    chain_info->stages[1] = LAST_STAGE;
    chain_info->req = *request;

    query_psetop_res->input_name = pset_ptr->name;
    query_psetop_res->rc_op_handle = rc_op_handle;
    
    
    rc = get_res_change_info_collective_nb(coll_procs, n_coll_procs, pset_ptr->name, pmix_info_cb_nb, (void *) query_psetop_res);
    free(coll_procs);
    
    if(rc != OMPI_SUCCESS && rc != OMPI_ERR_NOT_FOUND){
        return rc;
    }

    return OMPI_SUCCESS;
}

int ompi_instance_dyn_v2b_psetop(ompi_instance_t * instance, ompi_instance_rc_op_handle_t * rc_op_handle){

    pmix_status_t rc;
    pmix_info_t *info, *results;
    char **output_names = NULL;
    ompi_instance_set_op_handle_t *setop;
    size_t nresults, n, k = 0;
    size_t ninfo;

    rc_op_handle_serialize(rc_op_handle, &info, &ninfo);

    rc = PMIx_Allocation_request(MPI_SETOP_REQUEST, info, ninfo, &results, &nresults);

    if(PMIX_SUCCESS == rc){
        
        /* Get the array of pmix_value_t containing the output names*/
        for(n = 0; n < nresults; n++){
            if(PMIX_CHECK_KEY(&results[n], PMIX_PSETOP_OUTPUT)){
                output_names = opal_argv_split_with_empty(results[n].value.data.string, ',');
                break;
            }
        }

        if(NULL == output_names && rc_op_handle->rc_type != MPI_PSETOP_CANCEL && rc_op_handle->rc_type != MPI_PSETOP_UPDATE){
            rc = OMPI_ERR_BAD_PARAM;
            goto CLEANUP;
        }

        /* Fill in the output for the "resource operation" */
        if(0 == rc_op_handle->rc_op_info.n_output_names){
            rc_op_handle_init_output(rc_op_handle->rc_type, &rc_op_handle->rc_op_info.output_names, &rc_op_handle->rc_op_info.n_output_names);
        }
        for(n = 0; n < rc_op_handle->rc_op_info.n_output_names; n++){
            free(rc_op_handle->rc_op_info.output_names[n]);
            rc_op_handle->rc_op_info.output_names[n] = strdup(output_names[n]);
        }

        /* Fill in the output names for the "set operations" */
        OPAL_LIST_FOREACH(setop, &rc_op_handle->set_ops, ompi_instance_set_op_handle_t){
            if(0 == setop->set_op_info.n_output_names){
                rc_op_handle_init_output(setop->psetop, &setop->set_op_info.output_names, &setop->set_op_info.n_output_names);
            }
            for(k = 0; k < setop->set_op_info.n_output_names; k++){
                free(setop->set_op_info.output_names[k]);
                
                setop->set_op_info.output_names[k] = (char *) malloc(OPAL_MAX_PSET_NAME_LEN);
                strcpy(setop->set_op_info.output_names[k], output_names[n]);
                //setop->set_op_info.output_names[k] = strdup(out_name_vals[n++].data.string);
            }
        }
    }else{
        if(PMIX_ERR_EXISTS == rc || PMIX_ERR_OUT_OF_RESOURCE == rc || PMIX_ERR_ALLOC_CANCELED == rc){
            rc = OMPI_SUCCESS;
            rc_op_handle->rc_type = MPI_PSETOP_NULL;
            rc_op_handle->rc_op_info.n_output_names = 0;
            OPAL_LIST_FOREACH(setop, &rc_op_handle->set_ops, ompi_instance_set_op_handle_t){
                setop->psetop = MPI_PSETOP_NULL;
                setop->set_op_info.n_output_names = 0;
            }
        }else if(PMIX_ERR_PSET_PROC_FAILED == rc){
            rc = MPI_ERR_PROC_FAILED;
        }
    }

CLEANUP:
    PMIX_INFO_FREE(info, ninfo);
    if(0 < nresults){
        PMIX_INFO_FREE(results, nresults);
    }

    return rc;
}

int ompi_instance_dyn_v2b_psetop_nb(ompi_instance_t * instance, ompi_instance_rc_op_handle_t * rc_op_handle, ompi_request_t **request){

    pmix_status_t rc;
    pmix_info_t *info;
    size_t ninfo;

    v2b_psetop_results *req_rc_results = malloc(sizeof(v2b_psetop_results));

    ompi_instance_nb_req_create(request);
    nb_chain_info *chain_info = &req_rc_results->chain_info;

    chain_info->func = V2B_PSETOP;
    chain_info->nstages = 2;
    chain_info->cur_stage = 0;
    chain_info->stages = malloc(2 * sizeof(nb_chain_stage));
    chain_info->stages[0] = PSETOP_STAGE;
    chain_info->stages[1] = LAST_STAGE;
    chain_info->req = *request;

    req_rc_results->rc_op_handle = rc_op_handle;

    rc_op_handle_serialize(rc_op_handle, &info, &ninfo);

    rc = PMIx_Allocation_request_nb(MPI_SETOP_REQUEST, info, ninfo, pmix_info_cb_nb, (void *) req_rc_results);

    PMIX_INFO_FREE(info, ninfo);

    return rc;
}

int ompi_instance_dyn_finalize_psetop(ompi_instance_t *instance, char *pset_name){
    ompi_mpi_instance_pset_t *pset;
    int rc;

    if(NULL == (pset = get_pset_by_name(pset_name))){
        if(OMPI_SUCCESS != (rc = refresh_pmix_psets(PMIX_QUERY_PSET_NAMES))){
            return rc;
        }

        if(NULL == (pset = get_pset_by_name(pset_name))){
            return OMPI_ERR_NOT_FOUND;
        }
    }
        
    bool non_default = true;
    pmix_info_t *event_info;
    PMIX_INFO_CREATE(event_info, 2);
    (void)snprintf(event_info[0].key, PMIX_MAX_KEYLEN, "%s", PMIX_EVENT_NON_DEFAULT);
    PMIX_VALUE_LOAD(&event_info[0].value, &non_default, PMIX_BOOL);
    (void)snprintf(event_info[1].key, PMIX_MAX_KEYLEN, "%s", PMIX_PSET_NAME);
    PMIX_VALUE_LOAD(&event_info[1].value, pset->name, PMIX_STRING);
    { pmix_status_t nrc = PMIx_Notify_event(PMIX_PSETOP_FINALIZED, NULL, PMIX_RANGE_RM, event_info, 2, dpp_notify_release, event_info);
        if (PMIX_SUCCESS != nrc) { PMIX_INFO_FREE(event_info, 2); }
        (void) nrc; }


    //ompi_instance_clear_rc_cache(pset->name);

    return OMPI_SUCCESS;
}


int ompi_instance_set_pset_data(ompi_instance_t *instance, char *pset_name, ompi_info_t *info){
    
    int n, nkeys, rc, val_len, flag;
    pmix_value_t *values;
    opal_cstring_t *key, *value;
    char **keys = NULL;
    ompi_mpi_instance_pset_t *pset_ptr;

    refresh_pmix_psets(PMIX_QUERY_PSET_NAMES);
    pset_ptr = get_pset_by_name(pset_name);

    if(OMPI_SUCCESS != (rc = ompi_info_get_nkeys(info, &nkeys)) || 1 > nkeys ){
        return rc;
    }

    PMIX_VALUE_CREATE(values, nkeys);
    keys = malloc( nkeys * sizeof(char *) );
    for(n = 0; n < nkeys; n++){
        if(OMPI_SUCCESS != (rc = ompi_info_get_nthkey(info, n, &key))){
            goto CLEANUP;
        }

        keys[n] = strdup(key->string);
        OBJ_RELEASE(key);

        if(OMPI_SUCCESS != (rc = ompi_info_get_valuelen(info, key->string, &val_len, &flag))){
            goto CLEANUP;
        }

        if(!flag){
            rc = OMPI_ERR_BAD_PARAM;
            goto CLEANUP;
        }

        if(OMPI_SUCCESS != (rc = ompi_info_get(info, key->string, &value, &flag))){
            goto CLEANUP;
        }

        if(!flag){
            rc = OMPI_ERR_BAD_PARAM;
            goto CLEANUP;
        }

        PMIX_VALUE_LOAD(&values[n], value->string, PMIX_STRING);
        OBJ_RELEASE(value);

    }

    rc = opal_pmix_publish_pset_info(keys, values, nkeys, NULL != pset_ptr ? pset_ptr->name : pset_name);

CLEANUP:
    PMIX_VALUE_FREE(values, (size_t) nkeys);
    if(NULL != keys){
        for(n = 0; n < nkeys; n++){
            if(NULL != keys[n]){
                free(keys[n]);
            }
        }
        free(keys);
    }
    return rc;    
}

int ompi_instance_pset_barrier(char **pset_names, int num_psets, ompi_info_t *info){
    return ompi_instance_pset_fence_multiple(pset_names, num_psets, info);
}

int ompi_instance_pset_barrier_nb(char ** pset_names, int num_psets, ompi_info_t *info, ompi_request_t **request){
    fence_results *f_results = malloc(sizeof(v2b_psetop_results));

    ompi_instance_nb_req_create(request);
    nb_chain_info *chain_info = &f_results->chain_info;

    chain_info->func = PSET_FENCE;
    chain_info->nstages = 2;
    chain_info->cur_stage = 0;
    chain_info->stages = malloc(5 * sizeof(nb_chain_stage));
    chain_info->stages[0] = FENCE_STAGE;
    chain_info->stages[1] = LAST_STAGE;
    chain_info->req = *request;

    return pset_fence_multiple_nb(pset_names, num_psets, info, pmix_op_cb_nb, f_results);
}


int ompi_instance_get_num_psets (ompi_instance_t *instance, int *npset_names)
{
    int rc;
    if(OMPI_SUCCESS != ( rc = refresh_pmix_psets (PMIX_QUERY_PSET_NAMES))){
        return rc;
    }
    *npset_names = get_num_builtin_psets() + get_num_pmix_psets();

    return OMPI_SUCCESS;
}

/* TODO: Search in list*/
int ompi_instance_get_nth_pset (ompi_instance_t *instance, int n, int *len, char *pset_name)
{
    int rc;
    if (n >= (int) (get_num_builtin_psets() + get_num_pmix_psets())) {
        if(OMPI_SUCCESS != ( rc = refresh_pmix_psets (PMIX_QUERY_PSET_NAMES))){
            return rc;
        }
    }

    if ((size_t) n >= (get_num_builtin_psets() + get_num_pmix_psets()) || n < 0) {
        return OMPI_ERR_BAD_PARAM;
    }


    if (0 == *len) {
        *len = get_nth_pset_name_length(n);
        return OMPI_SUCCESS;
    }

    get_nth_pset_name(n, pset_name, *len);

    return OMPI_SUCCESS;
}

static int ompi_instance_group_pmix_pset (ompi_instance_t *instance, const char *pset_name, ompi_group_t **group_out)
{
    pmix_status_t rc = OPAL_ERR_NOT_FOUND;
    ompi_group_t *group;
    size_t size = 0;
    opal_process_name_t *pset_members = NULL;
    size_t pset_nmembers = 0;

    struct timespec ts;
    ts.tv_sec = 0;
    ts.tv_nsec = 100000000;

    if(0 == strcmp(pset_name, "")){
        *group_out = &ompi_mpi_group_empty.group;
        return OMPI_SUCCESS;
    }

    if(OMPI_SUCCESS != (rc = refresh_pmix_psets(PMIX_QUERY_PSET_NAMES))){
        return rc;
    }

    while (pset_members == NULL){
        if(OPAL_SUCCESS != (rc = get_pset_membership((char *) pset_name, &pset_members, &pset_nmembers))){
            return OPAL_ERR_BAD_PARAM;
        }
        if(pset_members == NULL){
            printf("Pset membership not yet defined. Need to sleep.");
            nanosleep(&ts, NULL);
        }
    }
    
    opal_mutex_lock (&tracking_structures_lock);
    if(PMIX_SUCCESS != rc){
        opal_mutex_unlock (&tracking_structures_lock);
        if(PMIX_ERR_NOT_FOUND == rc){
            return MPI_ERR_ARG;
        }
        return MPI_ERR_INTERN;
    }
    if(0 < pset_nmembers){
        group = ompi_group_allocate (NULL, pset_nmembers);
        if (OPAL_UNLIKELY(NULL == group)) {
             opal_mutex_unlock (&tracking_structures_lock);
            return OMPI_ERR_OUT_OF_RESOURCE;
        }

        for (size_t i = 0 ; i < pset_nmembers ; ++i) {
            opal_process_name_t name = pset_members[i];

            /* look for existing ompi_proc_t that matches this name */
            group->grp_proc_pointers[size] = (ompi_proc_t *) ompi_proc_lookup (name);
            if (NULL == group->grp_proc_pointers[size]) {
                /* set sentinel value */
                group->grp_proc_pointers[size] = (ompi_proc_t *) ompi_proc_name_to_sentinel (name);
            } else {
                OBJ_RETAIN (group->grp_proc_pointers[size]);
            }  
            ++size;
        }


        ompi_set_group_rank (group, ompi_proc_local());

        group->grp_instance = instance;
    }else{
        group = &ompi_mpi_group_empty.group;
    }
    *group_out = group;
    ompi_instance_free_pset_membership((char *) pset_name);
    opal_mutex_unlock (&tracking_structures_lock);
    return OMPI_SUCCESS;
}

static int ompi_instance_group_world (ompi_instance_t *instance, ompi_group_t **group_out)
{
    pmix_status_t rc;
    ompi_mpi_instance_pset_t *pset_ptr;
    char *pmix_pset;

    /* Get the locally stored alias PSET for mpi://WORLD */
    pset_ptr = get_pset_by_name("mpi://WORLD");

    /* If alias is not stored locally, try to get the launch Pset from the RTE. This should not happen but we nethertheless provide this fallback */
    if(NULL != pset_ptr){
        pmix_pset = strdup(pset_ptr->name);       
    }else{
        rc = ompi_instance_get_launch_pset(&pmix_pset, &opal_process_info.myprocid);
        if(PMIX_SUCCESS != rc){
            return rc;
        }
    }

    rc = ompi_instance_group_pmix_pset(instance, pmix_pset, group_out);
    free(pmix_pset);

    return rc;
}


static int ompi_instance_group_shared (ompi_instance_t *instance, ompi_group_t **group_out)
{
    ompi_group_t *group;
    opal_process_name_t wildcard_rank;
    int ret;
    size_t size;
    char **peers;
    char *val;

    /* Find out which processes are local */
    wildcard_rank.jobid = OMPI_PROC_MY_NAME->jobid;
    wildcard_rank.vpid = OMPI_NAME_WILDCARD->vpid;

    OPAL_MODEX_RECV_VALUE(ret, PMIX_LOCAL_PEERS, &wildcard_rank, &val, PMIX_STRING);
    if (OPAL_SUCCESS != ret || NULL == val) {
        return OMPI_ERROR;
    }

    peers = opal_argv_split(val, ',');
    free (val);
    if (OPAL_UNLIKELY(NULL == peers)) {
        return OMPI_ERR_OUT_OF_RESOURCE;
    }

    size = opal_argv_count (peers);

    group = ompi_group_allocate (NULL,size);
    if (OPAL_UNLIKELY(NULL == group)) {
        opal_argv_free (peers);
        return OMPI_ERR_OUT_OF_RESOURCE;
    }

    for (size_t i = 0 ; NULL != peers[i] ; ++i) {
        opal_process_name_t name = {.vpid = strtoul(peers[i], NULL, 10), .jobid = OMPI_PROC_MY_NAME->jobid};
        /* look for existing ompi_proc_t that matches this name */
        group->grp_proc_pointers[i] = (ompi_proc_t *) ompi_proc_lookup (name);
        if (NULL == group->grp_proc_pointers[i]) {
            /* set sentinel value */
            group->grp_proc_pointers[i] = (ompi_proc_t *) ompi_proc_name_to_sentinel (name);
        } else {
            OBJ_RETAIN (group->grp_proc_pointers[i]);
        }
    }

    opal_argv_free (peers);

    /* group is dense */
    ompi_set_group_rank (group, ompi_proc_local());

    group->grp_instance = instance;

    *group_out = group;
    return OMPI_SUCCESS;
}

static int ompi_instance_group_self (ompi_instance_t *instance, ompi_group_t **group_out)
{
    ompi_group_t *group;
    size_t size;

    group = OBJ_NEW(ompi_group_t);
    if (OPAL_UNLIKELY(NULL == group)) {
        return OMPI_ERR_OUT_OF_RESOURCE;
    }

    group->grp_proc_pointers = ompi_proc_self(&size);
    group->grp_my_rank       = 0;
    group->grp_proc_count   = size;

    /* group is dense */
    OMPI_GROUP_SET_DENSE (group);

    group->grp_instance = instance;

    *group_out = group;
    return OMPI_SUCCESS;
}

/* TODO: Need to introduce aliasing */
int ompi_group_from_pset (ompi_instance_t *instance, const char *pset_name, ompi_group_t **group_out)
{
    if (NULL == group_out) {
        return OMPI_ERR_BAD_PARAM;
    }

    if (0 == strncmp (pset_name, "mpi://", 6)) {
        pset_name += 6;
        if (0 == strcasecmp (pset_name, "WORLD")) {
            return ompi_instance_group_world (instance, group_out);
        }
        if (0 == strcasecmp (pset_name, "SELF")) {
            return ompi_instance_group_self (instance, group_out);
        }
    }

    if (0 == strncmp (pset_name, "mpix://", 7)) {
        pset_name += 7;
        if (0 == strcasecmp (pset_name, "SHARED")) {
            return ompi_instance_group_shared (instance, group_out);
        }
    }

    return ompi_instance_group_pmix_pset (instance, pset_name, group_out);
}

int ompi_instance_pset_from_group(char * pset_name, MPI_Group group){
    ompi_group_t * ompi_group = (ompi_group_t *) group;
    pmix_status_t rc;
    pmix_info_t *results, *pmix_info, *setop_info;
    pmix_data_array_t darray;
    size_t nresults;
    pmix_proc_t *proc_array;
    int k;
    size_t ninfo;

    PMIX_DATA_ARRAY_CONSTRUCT(&darray, (size_t) ompi_group->grp_proc_count, PMIX_PROC);
    proc_array = (pmix_proc_t *) darray.array;
    for(k = 0; k < ompi_group->grp_proc_count; k++){
        OPAL_PMIX_CONVERT_NAME((pmix_proc_t*) &proc_array[k], &ompi_group->grp_proc_pointers[k]->super.proc_name);
    }


    PMIX_INFO_CREATE(setop_info, 1);
    PMIX_INFO_LOAD(&setop_info[0], PMIX_PSET_MEMBERS, &darray, PMIX_DATA_ARRAY);


    ompi_instance_rc_op_handle_t *rc_op_handle;
    rc_op_handle_create(&rc_op_handle);


    rc_op_handle_add_op(OMPI_PSETOP_DEFINE, NULL, 0, &pset_name, 1, MPI_INFO_NULL, rc_op_handle);
    rc_op_handle_add_op_infos(rc_op_handle, setop_info, 1);
    PMIX_INFO_FREE(setop_info, 1);

    rc_op_handle_serialize(rc_op_handle, &pmix_info, &ninfo);

    rc = PMIx_Allocation_request(MPI_SETOP_REQUEST, pmix_info, ninfo, &results, &nresults);

    rc_op_handle_free(&rc_op_handle);

    PMIX_INFO_FREE(pmix_info, ninfo);
    if(0 < nresults){
        PMIX_INFO_FREE(results, nresults);
    }

    return rc;

}


typedef struct _lookup_results{
    pmix_status_t status;
    pmix_info_t *results;
    size_t nresults;
}lookup_results_t;

void coll_lookup_cb( pmix_status_t status, pmix_info_t *info, size_t ninfo, void *cbdata, pmix_release_cbfunc_t release_fn, void *release_cbdata){
    size_t n;
    lookup_results_t *lookup_results = (lookup_results_t *) cbdata;
    
    lookup_results->status = status;
    lookup_results->nresults = ninfo;

    if(0 < ninfo){
        PMIX_INFO_CREATE(lookup_results->results, ninfo);
        for(n = 0; n < ninfo; n++){
            PMIX_INFO_XFER(&lookup_results->results[n], &info[n]);
        }
    }

    if(NULL != release_fn){
        release_fn(cbdata);
    }
    
}

int ompi_instance_get_pset_data (ompi_instance_t *instance, char *coll_pset, char *pset_name, char **keys, int nkeys, int wait, opal_info_t **info_used){
    
    ompi_info_t *info = NULL;
    ompi_mpi_instance_pset_t *pset_ptr, *coll_pset_ptr;
    pmix_info_t *pmix_info = NULL, *results = NULL;
    pmix_proc_t *pset_members = NULL;
    pmix_pdata_t *pdata;
    lookup_results_t lookup_results;
    size_t ninfo = 0, nresults = 0, n, pset_size = 0;
    int rc = OMPI_SUCCESS;

    bool b_wait = (1 == wait);
    
    refresh_pmix_psets(PMIX_QUERY_PSET_NAMES);
    pset_ptr = get_pset_by_name(pset_name);


    *info_used = (opal_info_t *) MPI_INFO_NULL;

    if(nkeys < 0){
        return OMPI_ERR_BAD_PARAM;
    }

    info = ompi_info_allocate ();

    if(0 < nkeys){

        if(NULL == (coll_pset_ptr = get_pset_by_name(coll_pset))){
            ompi_info_free(&info);
            goto CLEANUP;
            rc = OMPI_ERR_NOT_FOUND;
        }

        if(!OMPI_PSET_FLAG_TEST(coll_pset_ptr, OMPI_PSET_FLAG_INIT)){
            if(OMPI_SUCCESS != (rc = pset_init_flags(coll_pset_ptr->name))){
                ompi_info_free(&info);
                goto CLEANUP;
            }
        }
        ninfo = 1 + wait;
        PMIX_INFO_CREATE(pmix_info, ninfo);
        if(NULL != pset_ptr){
            PMIX_INFO_LOAD(&pmix_info[0], PMIX_PSET_NAME, pset_ptr->name, PMIX_STRING);
        }else{
            PMIX_INFO_LOAD(&pmix_info[0], PMIX_PSET_NAME, pset_name, PMIX_STRING);
        }
        if(wait){
            PMIX_INFO_LOAD(&pmix_info[1], PMIX_WAIT, &b_wait, PMIX_BOOL);
        }
        PMIX_PDATA_CREATE(pdata, nkeys);
        for(int i = 0; i < nkeys; i++){
            PMIX_LOAD_KEY(pdata[i].key, keys[i]);
        }

        if(OMPI_PSET_FLAG_TEST(coll_pset_ptr, OMPI_PSET_FLAG_PRIMARY)){
            rc = opal_pmix_lookup_pset_info(keys, nkeys, &pmix_info[wait], wait, NULL != pset_ptr ? pset_ptr->name : pset_name, &results, &nresults);
            if(0 != strcmp(coll_pset, "mpi://SELF")){
                if(OMPI_SUCCESS != (rc = get_pset_members(coll_pset, &pset_members, &pset_size))) {
                    ompi_info_free(&info);
                    goto CLEANUP;            
                }
                send_collective_data_lookup(pset_members, rc, pset_size, pdata, nkeys, pmix_info, ninfo, results, nresults);
            }
            
            if(OMPI_SUCCESS != rc){
                ompi_info_free(&info);
                goto CLEANUP;
            }
        }else{
            if(OMPI_SUCCESS != (rc = get_pset_members(coll_pset, &pset_members, &pset_size))) {
                ompi_info_free(&info);
                goto CLEANUP;            
            }
            
            
            rc = recv_collective_data_lookup(pset_members, pset_size, pdata, nkeys, pmix_info, ninfo, coll_lookup_cb, &lookup_results);
            if(OMPI_SUCCESS != rc || OMPI_SUCCESS != lookup_results.status){
                ompi_info_free(&info);
                goto CLEANUP;
            }
            results = lookup_results.results;
            nresults = lookup_results.nresults;
        }

        /* For now we only support string values */
        for(n = 0; n < nresults; n++){
            if(results[n].value.type != PMIX_STRING){
                continue;
            }
            rc = ompi_info_set(info, results[n].key, results[n].value.data.string);
            if(rc != OMPI_SUCCESS){
                printf("error in ompi_info_set\n");
                ompi_info_free(&info);
                goto CLEANUP;
            }
        }
    }


    *info_used = &info->super;

CLEANUP:
    if(0 != ninfo){
        PMIX_INFO_FREE(pmix_info, ninfo);
    }
    if(0 != nresults){
        PMIX_INFO_FREE(results, nresults);
    }
    if(0 != pset_size && NULL != pset_members){
        PMIX_PROC_FREE(pset_members, pset_size);
    }

    return rc;
}



int ompi_instance_get_pset_data_nb (ompi_instance_t *instance, char *coll_pset, char *pset_name, char **keys, int nkeys, int wait, opal_info_t **info_used, ompi_request_t **req){
    
    ompi_info_t *info = NULL;
    ompi_mpi_instance_pset_t *pset_ptr, *coll_pset_ptr;
    pmix_info_t *pmix_info = NULL;
    pmix_proc_t *pset_members = NULL;
    pmix_pdata_t *pdata;
    pset_data_results *pdata_results;
    size_t ninfo = 0, pset_size = 0;
    char ** argv = NULL;
    int n, rc = OMPI_SUCCESS;

    bool b_wait = (1 == wait);

    refresh_pmix_psets(PMIX_QUERY_PSET_NAMES);
    pset_ptr = get_pset_by_name(pset_name);

    *info_used = (opal_info_t *) MPI_INFO_NULL;

    if(nkeys < 0){
        return OMPI_ERR_BAD_PARAM;
    }

    info = ompi_info_allocate ();


    if(NULL == (coll_pset_ptr = get_pset_by_name(coll_pset))){
        ompi_info_free(&info);
        goto CLEANUP;  
    }
    
    if(!OMPI_PSET_FLAG_TEST(coll_pset_ptr, OMPI_PSET_FLAG_INIT)){
        if(OMPI_SUCCESS != (rc = pset_init_flags(coll_pset_ptr->name))){
            ompi_info_free(&info);
            goto CLEANUP;
        }
    }

    /* Get the procs in the collective PSet */
    if(OMPI_SUCCESS != (rc = get_pset_members(coll_pset_ptr->name, &pset_members, &pset_size))) {
        ompi_info_free(&info);
        goto CLEANUP;            
    }

    ompi_instance_nb_req_create(req);
    

    if(0 < nkeys){

        pdata_results = (pset_data_results *) malloc(sizeof(pset_data_results));
        nb_chain_info *chain_info = &pdata_results->chain_info;
        chain_info->func = GET_PSET_DATA;
        chain_info->nstages = 2;
        chain_info->cur_stage = 0;
        chain_info->stages = malloc(2 * sizeof(nb_chain_stage));
        chain_info->stages[0] = LOOKUP_STAGE;
        chain_info->stages[1] = LAST_STAGE;
        chain_info->req = *req;
        pdata_results->coll_pset = coll_pset_ptr->name;
        pdata_results->coll_procs = pset_members;
        pdata_results->n_coll_procs = pset_size;
        pdata_results->nkeys = (size_t) nkeys;
        pdata_results->info = info;
        pdata_results->info_used = (ompi_info_t **) info_used;

        ninfo = 1 + wait;
        PMIX_INFO_CREATE(pmix_info, ninfo);
        if(NULL != pset_ptr){
            PMIX_INFO_LOAD(&pmix_info[0], PMIX_PSET_NAME, pset_ptr->name, PMIX_STRING);
        }else{
            PMIX_INFO_LOAD(&pmix_info[0], PMIX_PSET_NAME, pset_name, PMIX_STRING);
        }
        if(wait){
            PMIX_INFO_LOAD(&pmix_info[1], PMIX_WAIT, &b_wait, PMIX_BOOL);
        }
        PMIX_PDATA_CREATE(pdata, nkeys);
        for(n = 0; n < nkeys; n++){
            PMIX_LOAD_KEY(pdata[n].key, keys[n]);
            PMIX_ARGV_APPEND(rc, argv, keys[n]);
        }

        pdata_results->pdata = pdata;
        pdata_results->pmix_info = pmix_info;
        pdata_results->ninfo = ninfo;

        if(OMPI_PSET_FLAG_TEST(coll_pset_ptr, OMPI_PSET_FLAG_PRIMARY)){

            if(PMIX_SUCCESS != (rc = PMIx_Lookup_nb(argv, pmix_info, ninfo, pmix_lookup_cb_nb, (void *) pdata_results))){
                free(pdata_results);
                ompi_info_free(&info);
                goto CLEANUP;
            }
        }else{

            if(OMPI_SUCCESS != (rc = recv_collective_data_lookup_nb(pset_members, pset_size, pdata, (size_t) nkeys, pmix_info, ninfo, pmix_info_cb_nb, (void *) pdata_results))){
                free(pdata_results);
                ompi_info_free(&info);
                goto CLEANUP;
            }
        
        }
    }else{

        (*req)->req_status.MPI_ERROR = OMPI_SUCCESS;                    
        (*req)->req_complete = REQUEST_COMPLETED;
        (*req)->req_state = OMPI_REQUEST_INVALID;
        *info_used = &info->super;
    }

CLEANUP:
    if(OMPI_SUCCESS != rc && 0 != ninfo){
        PMIX_INFO_FREE(pmix_info, ninfo);
    }

    if(OMPI_SUCCESS != rc && 0 != pset_size && NULL != pset_members){
        PMIX_PROC_FREE(pset_members, pset_size);
    }

    PMIX_ARGV_FREE(argv);
    return rc;
}

/* TODO: Need to get info from PMIx */
int ompi_instance_rc_op_handle_add_failed_procs(ompi_instance_rc_op_handle_t *rc_op_handle)
{
    pmix_data_array_t darray;
    pmix_info_t info;
    pmix_proc_t *procs;
    int i, size, rc;

    opal_mutex_lock(&ompi_group_afp_mutex);
    size = ompi_group_size(ompi_group_all_failed_procs);
    if (0 == size) {
        opal_mutex_unlock(&ompi_group_afp_mutex);
        return OMPI_SUCCESS;            /* nothing known locally */
    }

    PMIX_DATA_ARRAY_CONSTRUCT(&darray, (size_t) size, PMIX_PROC);
    procs = (pmix_proc_t *) darray.array;
    for (i = 0; i < size; i++) {
        /* accessor instead of grp_proc_pointers[i] so sentinels get resolved */
        ompi_proc_t *p = ompi_group_get_proc_ptr(ompi_group_all_failed_procs, i, true);
        OPAL_PMIX_CONVERT_NAME(&procs[i], &p->super.proc_name);
    }
    opal_mutex_unlock(&ompi_group_afp_mutex);

    PMIX_INFO_LOAD(&info, PMIX_PSETOP_FT_FAILED_PROCS, &darray, PMIX_DATA_ARRAY);
    PMIX_DATA_ARRAY_DESTRUCT(&darray);   /* INFO_LOAD deep-copies */

    rc = rc_op_handle_add_op_infos(rc_op_handle, &info, 1);
    PMIX_INFO_DESTRUCT(&info);
    return rc;
}

int ompi_instance_get_pset_info (ompi_instance_t *instance, const char *pset_name, opal_info_t **info_used)
{
    ompi_info_t *info = ompi_info_allocate ();
    ompi_mpi_instance_pset_t *pset_ptr;
    char tmp[16];
    size_t size = 0UL;
    int ret = OMPI_SUCCESS ;

    *info_used = (opal_info_t *) MPI_INFO_NULL;

    if (OPAL_UNLIKELY(NULL == info)) {
        return OMPI_ERR_OUT_OF_RESOURCE;
    }

    int num_try = 0;
    while(NULL == (pset_ptr = get_pset_by_name((char *) pset_name))){
        refresh_pmix_psets(PMIX_QUERY_PSET_NAMES);
        if(NULL == (pset_ptr = get_pset_by_name((char *) pset_name))){
            usleep(10000);
        }
        if(num_try >= 500){
            if(NULL == pset_ptr){
                printf("ERROR: pset was not found\n");
                return OMPI_ERR_BAD_PARAM;
            }
            break;
        }
        num_try++;
    }


    if(!OMPI_PSET_FLAG_TEST(pset_ptr, OMPI_PSET_FLAG_INIT)){
        if(OMPI_SUCCESS != (ret = pset_init_flags(pset_ptr->name))){
            ompi_info_free(&info);
            return ret;
        }
    }

    if (0 == strcmp (pset_name, "mpi://self")) {
        size = 1;
    } else if (0 == strcmp (pset_name, "mpi://shared")) {
        size = ompi_process_info.num_local_peers + 1;
    }else{
         if(OMPI_SUCCESS != (ret = get_pset_size(pset_ptr->name, &size))){
            /* "mpi_size" is madatory, so this is an error */
            ompi_info_free(&info);
            return ret;
        }
    }  

    snprintf (tmp, 16, "%" PRIsize_t, size);
    ret = opal_info_set (&info->super, MPI_INFO_KEY_SESSION_PSET_SIZE, tmp);
    if (OPAL_UNLIKELY(OPAL_SUCCESS != ret)) {
        ompi_info_free (&info);
        return ret;
    }

    ret = ompi_info_set(info, "mpi_dyn", OMPI_PSET_FLAG_TEST(pset_ptr, OMPI_PSET_FLAG_DYN) ? "True" : "False");
    if(ret != OMPI_SUCCESS){
        printf("error in ompi_info_set\n");
        ompi_info_free(&info);
        return ret;
    }

    ret = ompi_info_set(info, "mpi_included", OMPI_PSET_FLAG_TEST(pset_ptr, OMPI_PSET_FLAG_INCLUDED) ? "True" : "False");
    if(ret != OMPI_SUCCESS){
        printf("error in ompi_info_set\n");
        ompi_info_free(&info);
        return ret;
    }

    ret = ompi_info_set(info, "mpi_primary", OMPI_PSET_FLAG_TEST(pset_ptr, OMPI_PSET_FLAG_PRIMARY) ? "True" : "False");
    if(ret != OMPI_SUCCESS){
        printf("error in ompi_info_set\n");
        ompi_info_free(&info);
        return ret;
    }

    ret = ompi_info_set(info, "mpi_alias", pset_ptr->alias != NULL ? pset_ptr->alias : pset_ptr->name);
    if(ret != OMPI_SUCCESS){
        printf("error in ompi_info_set\n");
        ompi_info_free(&info);
        return ret;
    }

    *info_used = &info->super;

    return ret;
}

