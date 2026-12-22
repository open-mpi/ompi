/* -*- Mode: C; c-basic-offset:4 ; indent-tabs-mode:nil -*- */
/*
 * Copyright (c) 2004-2007 The Trustees of Indiana University and Indiana
 *                         University Research and Technology
 *                         Corporation.  All rights reserved.
 * Copyright (c) 2004-2006 The University of Tennessee and The University
 *                         of Tennessee Research Foundation.  All rights
 *                         reserved.
 * Copyright (c) 2004-2005 High Performance Computing Center Stuttgart,
 *                         University of Stuttgart.  All rights reserved.
 * Copyright (c) 2004-2005 The Regents of the University of California.
 *                         All rights reserved.
 * Copyright (c) 2008      Cisco Systems, Inc.  All rights reserved.
 * Copyright (c) 2012-2013 Los Alamos National Security, LLC. All rights
 *                         reserved.
 * Copyright (c) 2017      Research Organization for Information Science
 *                         and Technology (RIST). All rights reserved.
 * Copyright (c) 2017      IBM Corporation. All rights reserved.
 * Copyright (c) 2026      Jeffrey M. Squyres.  All rights reserved.
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 * SPDX-License-Identifier: BSD-3-Clause-Open-MPI
 */

/**
 * @file
 *
 * This is the private declarations for the MCA variable system.
 * This file is internal to the MCA variable system and should not
 * need to be used by any other elements in Open MPI except the
 * special case of the ompi_info command.
 *
 * All the rest of the doxygen documentation in this file is marked as
 * "internal" and won't show up unless you specifically tell doxygen
 * to generate internal documentation (by default, it is skipped).
 */

#ifndef OPAL_MCA_BASE_VAR_INTERNAL_H
#define OPAL_MCA_BASE_VAR_INTERNAL_H

#include "opal_config.h"

#include "opal/class/opal_hash_table.h"
#include "opal/class/opal_list.h"
#include "opal/class/opal_object.h"
#include "opal/class/opal_pointer_array.h"
#include "opal/class/opal_value_array.h"
#include "opal/mca/base/mca_base_pvar.h"
#include "opal/mca/base/mca_base_var.h"

BEGIN_C_DECLS

/* Internal flags start at bit 16 */
#define MCA_BASE_VAR_FLAG_EXTERNAL_MASK 0x0000ffff

typedef enum {
    /** Variable is valid */
    MCA_BASE_VAR_FLAG_VALID = 0x00010000,
    /** Variable is a synonym */
    MCA_BASE_VAR_FLAG_SYNONYM = 0x00020000,
    /** mbv_source_file needs to be freed */
    MCA_BASE_VAR_FLAG_SOURCE_FILE_NEEDS_FREE = 0x00040000
} mca_base_var_flag_internal_t;

#define VAR_FLAG_ISSET(var, flag) (!!((var).mbp_flags & (flag)))

#define VAR_IS_VALID(var)        (!!((var).mbv_flags & MCA_BASE_VAR_FLAG_VALID))
#define VAR_IS_SYNONYM(var)      (!!((var).mbv_flags & MCA_BASE_VAR_FLAG_SYNONYM))
#define VAR_IS_INTERNAL(var)     (!!((var).mbv_flags & MCA_BASE_VAR_FLAG_INTERNAL))
#define VAR_IS_DEFAULT_ONLY(var) (!!((var).mbv_flags & MCA_BASE_VAR_FLAG_DEFAULT_ONLY))
#define VAR_IS_SETTABLE(var)     (!!((var).mbv_flags & MCA_BASE_VAR_FLAG_SETTABLE))
#define VAR_IS_DEPRECATED(var)   (!!((var).mbv_flags & MCA_BASE_VAR_FLAG_DEPRECATED))

extern const char *ompi_var_type_names[];
extern const size_t ompi_var_type_sizes[];
extern bool mca_base_var_initialized;

/**
 * \internal
 *
 * Structure for holding param names and values read in from files.
 */
struct mca_base_var_file_value_t {
    /** Allow this to be an OPAL OBJ */
    opal_list_item_t super;

    /** Parameter name */
    char *mbvfv_var;
    /** Parameter value */
    char *mbvfv_value;
    /** File it came from */
    char *mbvfv_file;
    /** Line it came from */
    int mbvfv_lineno;
    /** Header of the INI section it came from, e.g. "[machine == x86_64]"
        (NULL if it did not come from a conditional section of an INI file) */
    char *mbvfv_section;
    /** Line of the header of that section */
    int mbvfv_section_lineno;
    /** If it came from an included INI file: where it was included from
        ("<file>:<line>[, included from <file>:<line>...]"), else NULL */
    char *mbvfv_included_from;
};

/**
 * \internal
 *
 * Convenience typedef
 */
typedef struct mca_base_var_file_value_t mca_base_var_file_value_t;

/**
 * Object declaration for mca_base_var_file_value_t
 */
OPAL_DECLSPEC OBJ_CLASS_DECLARATION(mca_base_var_file_value_t);

/**
 * \internal
 *
 * Get a group
 *
 * @param[in]  group_index Group index
 * @param[out] group       Returned group if it exists
 * @param[in]  invalidok   Return group even if it has been deregistered
 */
OPAL_DECLSPEC int mca_base_var_group_get_internal(const int group_index,
                                                  mca_base_var_group_t **group, bool invalidok);

/**
 * \internal
 *
 * Parse a parameter file.
 */
OPAL_DECLSPEC int mca_base_parse_paramfile(const char *paramfile, opal_list_t *list);

/**
 * \internal
 *
 * Return a pointer to a copy of a file name that stays valid until
 * the MCA variable system is finalized, so that it can be stored in
 * mca_base_var_file_value_t::mbvfv_file.  The copy is shared by all
 * callers passing the same name.
 *
 * @returns NULL on out of memory.
 */
OPAL_DECLSPEC const char *mca_base_var_intern_filename(const char *filename);

/*
 * The *_locked functions below are for callers that already hold the MCA
 * tool lock (mca_base_tool_lock()), which is not recursive.  The public
 * functions of the same names without the suffix take the lock
 * themselves.
 */

/**
 * \internal
 *
 * Register a group (see mca_base_var_group_register())
 */
OPAL_DECLSPEC int mca_base_var_group_register_locked(const char *project_name,
                                                     const char *framework_name,
                                                     const char *component_name,
                                                     const char *description);

/**
 * \internal
 *
 * Find a group (see mca_base_var_group_find())
 */
OPAL_DECLSPEC int mca_base_var_group_find_locked(const char *project_name,
                                                 const char *framework_name,
                                                 const char *component_name);

/**
 * \internal
 *
 * Deregister a group (see mca_base_var_group_deregister())
 */
OPAL_DECLSPEC int mca_base_var_group_deregister_locked(int group_index);

/**
 * \internal
 *
 * Invalidate a group's performance variables and events (see
 * mca_base_var_group_invalidate())
 */
OPAL_DECLSPEC int mca_base_var_group_invalidate_locked(int group_index);

/**
 * \internal
 *
 * Add a variable to a group
 */
OPAL_DECLSPEC int mca_base_var_group_add_var_locked(const int group_index, const int param_index);

/**
 * \internal
 *
 * Add a performance variable to a group
 */
OPAL_DECLSPEC int mca_base_var_group_add_pvar_locked(const int group_index, const int param_index);

/**
 * Add an MPI_T event (by index) to a group.  Append-only and order-preserving
 * (sec. 15.3.9): an event is never removed from or reordered within a category.
 */
OPAL_DECLSPEC int mca_base_var_group_add_event_locked(const int group_index, const int event_index);

/**
 * \internal
 *
 * Add an enum to a group
 */
OPAL_DECLSPEC int mca_base_var_group_add_enum_locked(const int group_index, const void *storage);

/**
 * \internal
 *
 * Deregister a variable (see mca_base_var_deregister())
 */
OPAL_DECLSPEC int mca_base_var_deregister_locked(int vari);

/**
 * \internal
 *
 * Mark a performance variable invalid (see mca_base_pvar_mark_invalid())
 */
OPAL_DECLSPEC int mca_base_pvar_mark_invalid_locked(int index);

/**
 * \internal
 *
 * Generate a full name with _ between all of the non-NULL arguments
 */
OPAL_DECLSPEC int mca_base_var_generate_full_name4(const char *project, const char *framework,
                                                   const char *component, const char *variable,
                                                   char **full_name);

/**
 * \internal
 *
 * Call save_value callback for generated internal mca parameter storing env variables
 */
OPAL_DECLSPEC int mca_base_internal_env_store(void);

/**
 * \internal
 *
 * Initialize/finalize MCA variable groups
 */
OPAL_DECLSPEC int mca_base_var_group_init(void);
OPAL_DECLSPEC int mca_base_var_group_finalize(void);

/**
 * \internal
 *
 * Initialize MCA performance variables
 */
OPAL_DECLSPEC int mca_base_pvar_init(void);
OPAL_DECLSPEC int mca_base_pvar_finalize(void);

END_C_DECLS

#endif /* OPAL_MCA_BASE_VAR_INTERNAL_H */
