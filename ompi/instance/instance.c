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
#include "instance_dpp.h"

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

ompi_predefined_instance_t ompi_mpi_instance_null = {{{{0}}}};

#if defined(OPAL_RECURSIVE_MUTEX_STATIC_INIT)
static opal_recursive_mutex_t instance_lock = OPAL_RECURSIVE_MUTEX_STATIC_INIT;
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


static int ompi_mpi_instance_finalize_common (void);

/*
 * Hash tables for MPI_Type_create_f90* functions
 */
opal_hash_table_t ompi_mpi_f90_integer_hashtable = {{0}};
opal_hash_table_t ompi_mpi_f90_real_hashtable = {{0}};
opal_hash_table_t ompi_mpi_f90_complex_hashtable = {{0}};

static size_t  ompi_mpi_instance_num_pmix_psets;
static char  **ompi_mpi_instance_pmix_psets;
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

    opal_argv_free (ompi_mpi_instance_pmix_psets);
    ompi_mpi_instance_pmix_psets = NULL;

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
static pmix_status_t register_evhandler(pmix_status_t codes[], size_t ncodes,
                                        pmix_info_t info[], size_t ninfo,
                                        size_t *evhandler_ref)
{
    opal_pmix_lock_t lock;
    pmix_status_t rc;

    *evhandler_ref = SIZE_MAX;

    OPAL_PMIX_CONSTRUCT_LOCK(&lock);
    rc = PMIx_Register_event_handler(codes, ncodes, info, ninfo, ompi_errhandler_callback,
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


    /* Register the default errhandler callback  */
    /* give it a name so we can distinguish it */
    PMIX_INFO_LOAD(&info[0], PMIX_EVENT_HDLR_NAME, "MPI-Default", PMIX_STRING);
    rc = register_evhandler(NULL, 0, info, 1, &ompi_default_pmix_err_handler);
    PMIX_INFO_DESTRUCT(&info[0]);
    if (PMIX_SUCCESS != rc) {
        ret = opal_pmix_convert_status(rc);
        return ret;
    }

    /* Register the ULFM errhandler callback  */
    /* we want to go first */
    PMIX_INFO_LOAD(&info[0], PMIX_EVENT_HDLR_PREPEND, NULL, PMIX_BOOL);
    /* give it a name so we can distinguish it */
    PMIX_INFO_LOAD(&info[1], PMIX_EVENT_HDLR_NAME, "ULFM-Event-handler", PMIX_STRING);
    pmix_status_t codes[3] = {
        PMIX_ERR_PROC_TERM_WO_SYNC,
        PMIX_ERR_PROC_ABORTED_BY_SIG,
        PMIX_ERR_PROC_ABORTED
    };
    rc = register_evhandler(codes, 3, info, 2, &ompi_ulfm_pmix_err_handler);
    PMIX_INFO_DESTRUCT(&info[0]);
    PMIX_INFO_DESTRUCT(&info[1]);
    if (PMIX_SUCCESS != rc) {
        ret = opal_pmix_convert_status(rc);
        return ret;
    }

    /* set operations on process sets */
    if (OMPI_SUCCESS != (ret = ompi_instance_dpp_init ())) {
        return ompi_instance_print_error ("ompi_instance_dpp_init() failed", ret);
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

    /* All of this rank's publishes must be committed before this. */
    ret = ompi_modex_start_exchange();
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
            rc = PMIx_Fence_nb(NULL, 0, info, 1, fence_release, (void*)&active);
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

static int ompi_mpi_instance_finalize_common (void)
{
    uint32_t key;
    ompi_datatype_t *datatype;
    int ret;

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

    ompi_instance_dpp_finalize ();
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

static void ompi_instance_get_num_psets_complete (pmix_status_t status,
                                                  pmix_info_t *info,
                                                  size_t ninfo,
                                                  void *cbdata,
                                                  pmix_release_cbfunc_t release_fn,
                                                  void *release_cbdata)
{
    pmix_info_t *num = ompi_instance_query_find (info, ninfo, PMIX_QUERY_NUM_PSETS);
    pmix_info_t *names = ompi_instance_query_find (info, ninfo, PMIX_QUERY_PSET_NAMES);
    size_t num_pmix_psets = 0, *num_pmix_psets_ptr = &num_pmix_psets, sz;
    opal_pmix_lock_t *lock = (opal_pmix_lock_t *) cbdata;
    char *pset_names = NULL;
    pmix_status_t rc;

    if (NULL != names) {
        PMIX_VALUE_UNLOAD(rc, &names->value, (void **)&pset_names, &sz);
        opal_argv_free (ompi_mpi_instance_pmix_psets);
        ompi_mpi_instance_pmix_psets = NULL;
        if (PMIX_SUCCESS == rc && NULL != pset_names) {
            ompi_mpi_instance_pmix_psets = opal_argv_split (pset_names, ',');
        }
        ompi_mpi_instance_num_pmix_psets = opal_argv_count (ompi_mpi_instance_pmix_psets);
        free (pset_names);
    } else if (NULL != num) {
        PMIX_VALUE_UNLOAD(rc, &num->value, (void **)&num_pmix_psets_ptr, &sz);
        if (PMIX_SUCCESS != rc || num_pmix_psets != ompi_mpi_instance_num_pmix_psets) {
            opal_argv_free (ompi_mpi_instance_pmix_psets);
            ompi_mpi_instance_pmix_psets = NULL;
        }
        if (PMIX_SUCCESS == rc) {
            ompi_mpi_instance_num_pmix_psets = num_pmix_psets;
        }
    }

    if (NULL != release_fn) {
        release_fn(release_cbdata);
    }
    OPAL_PMIX_WAKEUP_THREAD(lock);
}

static void ompi_instance_refresh_pmix_psets (const char *key)
{
    pmix_status_t rc;
    pmix_query_t query;
    opal_pmix_lock_t lock;
    bool refresh = true;

    ompi_mpi_instance_lock ();

    PMIX_QUERY_CONSTRUCT(&query);
    PMIX_ARGV_APPEND(rc, query.keys, key);
    PMIX_INFO_CREATE(query.qualifiers, 1);
    query.nqual = 1;
    PMIX_INFO_LOAD(&query.qualifiers[0], PMIX_QUERY_REFRESH_CACHE, &refresh, PMIX_BOOL);

    OPAL_PMIX_CONSTRUCT_LOCK(&lock);

    /*
     * TODO: need to handle this better
     */
    if (PMIX_SUCCESS != (rc = PMIx_Query_info_nb(&query, 1, 
                                                 ompi_instance_get_num_psets_complete,
                                                 (void*)&lock))) {
       ompi_mpi_instance_unlock ();
       return;
    }

    OPAL_PMIX_WAIT_THREAD(&lock);
    OPAL_PMIX_DESTRUCT_LOCK(&lock);

    ompi_mpi_instance_unlock ();
}


int ompi_instance_get_num_psets (ompi_instance_t *instance, int *npset_names)
{
    /* the names, not just their number: process sets come and go */
    ompi_instance_refresh_pmix_psets (PMIX_QUERY_PSET_NAMES);
    *npset_names = ompi_instance_builtin_count + ompi_mpi_instance_num_pmix_psets;

    return OMPI_SUCCESS;
}

int ompi_instance_get_nth_pset (ompi_instance_t *instance, int n, int *len, char *pset_name)
{
    if (NULL == ompi_mpi_instance_pmix_psets ||
        (size_t) n >= (ompi_instance_builtin_count + ompi_mpi_instance_num_pmix_psets)) {
        ompi_instance_refresh_pmix_psets (PMIX_QUERY_PSET_NAMES);
    }

    if ((size_t) n >= (ompi_instance_builtin_count + ompi_mpi_instance_num_pmix_psets) || n < 0) {
        return OMPI_ERR_BAD_PARAM;
    }

    if (0 == *len) {
        if (n < ompi_instance_builtin_count) {
            *len = strlen(ompi_instance_builtin_psets[n]) + 1;
        } else {
            *len = strlen (ompi_mpi_instance_pmix_psets[n - ompi_instance_builtin_count]) + 1;
        }
        return OMPI_SUCCESS;
    }

    if (n < ompi_instance_builtin_count) {
        strncpy (pset_name, ompi_instance_builtin_psets[n], *len);
    } else {
        strncpy (pset_name, ompi_mpi_instance_pmix_psets[n - ompi_instance_builtin_count], *len);
    }

    return OMPI_SUCCESS;
}

static int ompi_instance_group_world (ompi_instance_t *instance, ompi_group_t **group_out)
{
    ompi_group_t *group;
    size_t size;

    size = ompi_process_info.num_procs;

    group = ompi_group_allocate (NULL,size);
    if (OPAL_UNLIKELY(NULL == group)) {
        return OMPI_ERR_OUT_OF_RESOURCE;
    }

    for (size_t i = 0 ; i < size ; ++i) {
        opal_process_name_t name = {.vpid = i, .jobid = OMPI_PROC_MY_NAME->jobid};
        /* look for existing ompi_proc_t that matches this name */
        group->grp_proc_pointers[i] = (ompi_proc_t *) ompi_proc_lookup (name);
        if (NULL == group->grp_proc_pointers[i]) {
            /* set sentinel value */
            group->grp_proc_pointers[i] = (ompi_proc_t *) ompi_proc_name_to_sentinel (name);
        } else {
            OBJ_RETAIN (group->grp_proc_pointers[i]);
        }
    }

    ompi_set_group_rank (group, ompi_proc_local());

    group->grp_instance = instance;

    *group_out = group;
    return OMPI_SUCCESS;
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

pmix_info_t *ompi_instance_query_find (pmix_info_t *info, size_t ninfo, const char *key)
{
    pmix_info_t *found;

    for (size_t n = 0 ; n < ninfo ; ++n) {
        if (PMIX_CHECK_KEY(&info[n], key)) {
            return &info[n];
        }
#ifdef PMIX_QUERY_RESULTS
        if (PMIX_CHECK_KEY(&info[n], PMIX_QUERY_RESULTS) && PMIX_DATA_ARRAY == info[n].value.type &&
            NULL != info[n].value.data.darray && PMIX_INFO == info[n].value.data.darray->type) {
            found = ompi_instance_query_find ((pmix_info_t *) info[n].value.data.darray->array,
                                              info[n].value.data.darray->size, key);
            if (NULL != found) {
                return found;
            }
        }
#endif
    }

    return NULL;
}

pmix_status_t ompi_instance_pset_members (const char *pset_name, pmix_proc_t **members, size_t *nmembers)
{
    pmix_info_t *info = NULL, *found;
    pmix_data_array_t *darray;
    pmix_query_t query;
    pmix_status_t rc;
    size_t ninfo = 0;
    bool refresh = true;

    *members = NULL;
    *nmembers = 0;

    /* first look in the local PMIx cache, then ask the server: a set that
     * another process just created reaches it after a delay. Without DPP
     * no process creates sets, so ask once. */
    int timeout = ompi_mpi_dpp ? ompi_mpi_pset_timeout : 0;

    for (int ms = -10 ; ms <= timeout ; ms += 10) {
        PMIX_QUERY_CONSTRUCT(&query);
        PMIX_ARGV_APPEND(rc, query.keys, PMIX_QUERY_PSET_MEMBERSHIP);
        query.nqual = (0 > ms) ? 1 : 2;
        PMIX_INFO_CREATE(query.qualifiers, query.nqual);
        PMIX_INFO_LOAD(&query.qualifiers[0], PMIX_PSET_NAME, pset_name, PMIX_STRING);
        if (0 <= ms) {
            PMIX_INFO_LOAD(&query.qualifiers[1], PMIX_QUERY_REFRESH_CACHE, &refresh, PMIX_BOOL);
        }
        rc = PMIx_Query_info(&query, 1, &info, &ninfo);
        PMIX_QUERY_DESTRUCT(&query);

        if ((PMIX_SUCCESS == rc || PMIX_ERR_PARTIAL_SUCCESS == rc) &&
            NULL != (found = ompi_instance_query_find (info, ninfo, PMIX_QUERY_PSET_MEMBERSHIP)) &&
            PMIX_DATA_ARRAY == found->value.type && NULL != found->value.data.darray) {
            darray = found->value.data.darray;
            if (0 < darray->size) {
                PMIX_PROC_CREATE(*members, darray->size);
                memcpy (*members, darray->array, darray->size * sizeof (pmix_proc_t));
            }
            *nmembers = darray->size;
            PMIX_INFO_FREE(info, ninfo);
            return PMIX_SUCCESS;
        }
        if (NULL != info) {
            PMIX_INFO_FREE(info, ninfo);
            info = NULL;
        }
        if (PMIX_SUCCESS != rc && PMIX_ERR_NOT_FOUND != rc && PMIX_ERR_PARTIAL_SUCCESS != rc) {
            return rc;
        }
        if (0 <= ms) {
            usleep (10000);
        }
    }

    return PMIX_ERR_NOT_FOUND;
}

static int ompi_instance_group_pmix_pset (ompi_instance_t *instance, const char *pset_name, ompi_group_t **group_out)
{
    int ret = OMPI_SUCCESS;
    bool isnew;
    pmix_status_t rc;
    ompi_group_t *group;
    pmix_proc_t *members;
    size_t nmembers;
    opal_process_name_t pname;

    rc = ompi_instance_pset_members (pset_name, &members, &nmembers);
    if (PMIX_SUCCESS != rc) {
        char msg_string[1024];
        switch (rc) {
        case PMIX_ERR_NOT_FOUND:
            ret = MPI_ERR_ARG; /* pset_name not valid */
            break;
        case PMIX_ERR_UNREACH:
            snprintf(msg_string, sizeof(msg_string), "PMIx server unreachable");
            opal_show_help("help-comm.txt",
                           "MPI function not supported",
                           true,
                           "MPI_Group_from_session_pset",
                           msg_string);
            ret = MPI_ERR_UNSUPPORTED_OPERATION;
            break;
        case PMIX_ERR_NOT_SUPPORTED:
            snprintf(msg_string, sizeof(msg_string), "PMIx server does not support PMIX_QUERY_PSET_MEMBERSHIP operation");
            opal_show_help("help-comm.txt",
                           "MPI function not supported",
                           true,
                           "MPI_Group_from_session_pset",
                           msg_string);
            ret = MPI_ERR_UNSUPPORTED_OPERATION;
            break;
        default:
            ret = opal_pmix_convert_status(rc);
            break;
        }
        return ret;
    }

    group = ompi_group_allocate (NULL, nmembers);
    if (OPAL_UNLIKELY(NULL == group)) {
        PMIX_PROC_FREE(members, nmembers);
        return OMPI_ERR_OUT_OF_RESOURCE;
    }
    for (size_t i = 0 ; i < nmembers ; ++i) {
        OPAL_PMIX_CONVERT_PROCT(ret, &pname, &members[i]);
        if (OPAL_SUCCESS != ret) {
            ompi_group_free(&group);
            PMIX_PROC_FREE(members, nmembers);
            return ret;
        }
        /* the runtime introduces the member, possibly of another job */
        group->grp_proc_pointers[i] = ompi_proc_find_and_add (&pname, &isnew);
        if (NULL == group->grp_proc_pointers[i]) {
            ompi_group_free (&group);
            PMIX_PROC_FREE(members, nmembers);
            return OMPI_ERR_OUT_OF_RESOURCE;
        }
        /* the group's reference, which ompi_group_free() drops */
        OBJ_RETAIN (group->grp_proc_pointers[i]);
    }
    PMIX_PROC_FREE(members, nmembers);

    ompi_set_group_rank (group, ompi_proc_local());
    group->grp_instance = instance;
    *group_out = group;

    return OMPI_SUCCESS;
}

/* the size of a PMIx process set is the number of its members */
static int ompi_instance_get_pmix_pset_size (ompi_instance_t *instance, const char *pset_name, size_t *size_out)
{
    pmix_proc_t *members;
    size_t nmembers;
    pmix_status_t rc;

    (void) instance;
    rc = ompi_instance_pset_members (pset_name, &members, &nmembers);
    if (PMIX_SUCCESS != rc) {
        return (PMIX_ERR_NOT_FOUND == rc) ? OMPI_ERR_NOT_FOUND : opal_pmix_convert_status(rc);
    }
    if (NULL != members) {
        PMIX_PROC_FREE(members, nmembers);
    }
    *size_out = nmembers;

    return OMPI_SUCCESS;
}

int ompi_group_from_pset (ompi_instance_t *instance, const char *pset_name, ompi_group_t **group_out)
{
    if (NULL == group_out) {
        return OMPI_ERR_BAD_PARAM;
    }

    /* the empty name stands for the empty set, as in the outputs of a
     * set operation that adds or removes no process */
    if ('\0' == pset_name[0]) {
        *group_out = MPI_GROUP_EMPTY;
        OBJ_RETAIN(*group_out);
        return OMPI_SUCCESS;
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

int ompi_instance_get_pset_info (ompi_instance_t *instance, const char *pset_name, opal_info_t **info_used)
{
    ompi_info_t *info = ompi_info_allocate ();
    const char *name = pset_name;
    char tmp[16];
    size_t size = 0UL;
    int ret = OMPI_SUCCESS ;

    *info_used = (opal_info_t *) MPI_INFO_NULL;

    if (OPAL_UNLIKELY(NULL == info)) {
        return OMPI_ERR_OUT_OF_RESOURCE;
    }

    if (0 == strncmp (pset_name, "mpi://", 6)) {
        pset_name += 6;
        if (0 == strcasecmp (pset_name, "WORLD")) {
            size = ompi_process_info.num_procs;
        } else if (0 == strcasecmp (pset_name, "SELF")) {
            size = 1;
        } 
    } else if (0 == strncmp (pset_name, "mpix://", 7)) {
        pset_name += 7;
        if (0 == strcasecmp (pset_name, "SHARED")) {
            size = ompi_process_info.num_local_peers + 1;
        }
    } else {
        ret = ompi_instance_get_pmix_pset_size (instance, pset_name, &size);
    }

    if (OMPI_SUCCESS == ret) {
        snprintf (tmp, 16, "%" PRIsize_t, size);
        ret = opal_info_set (&info->super, MPI_INFO_KEY_SESSION_PSET_SIZE, tmp);
        if (OPAL_UNLIKELY(OPAL_SUCCESS != ret)) {
            ompi_info_free (&info);
            return ret;
        }
        /* how the process set relates to set operations */
        ret = ompi_instance_dpp_pset_info (name, &info->super);
        if (OPAL_UNLIKELY(OMPI_SUCCESS != ret)) {
            ompi_info_free (&info);
            return ret;
        }
        *info_used = &info->super;
    } else { 
        ompi_info_free (&info);
    }

    return ret;
}
