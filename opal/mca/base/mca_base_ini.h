/* -*- Mode: C; c-basic-offset:4 ; indent-tabs-mode:nil -*- */
/*
 * Copyright (c) 2026      NVIDIA Corporation.  All rights reserved.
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
 * Conditional MCA parameter files in INI format.
 *
 * An INI file is a list of "name = value" lines, optionally grouped
 * into sections whose header is a condition on a small, fixed set of
 * keys that can be determined very early in the startup process:
 *
 * @code
 * # Lines before any section header always apply
 * coll_base_verbose = 0
 *
 * [machine == x86_64]
 * btl_sm_eager_limit = 4096
 *
 * [cpu_vendor == amd && cpu_family == 0x19 && ppn >= 64]
 * coll_han_priority = 100
 *
 * [include && host == node*]
 * path = /etc/openmpi/site.d/ *.ini
 * @endcode
 *
 * See docs/mca.rst for the full description of the file format and of
 * the available keys.
 *
 * Values from the INI files are stored in the same list as the values
 * read from the "classic" MCA parameter files, so they are subject to
 * the usual precedence rules (command line and environment override
 * files) and are reported by ompi_info together with the file, line
 * and section they were read from.
 *
 * This file is internal to the MCA variable system.
 */

#ifndef OPAL_MCA_BASE_INI_H
#define OPAL_MCA_BASE_INI_H

#include "opal_config.h"

#include "opal/class/opal_list.h"

BEGIN_C_DECLS

/** Maximum nesting depth of INI includes */
#define MCA_BASE_INI_MAX_INCLUDE_DEPTH 8

/**
 * The type of the value of an INI condition key.  It selects how the
 * conditions on the key are evaluated, unless the key has its own
 * comparison function (see mca_base_ini_key_set_compare()).
 */
typedef enum {
    /** The key has a string value: "==" and "!=" compare it with a
        list of shell patterns */
    MCA_BASE_INI_KEY_STRING,
    /** The key has a numeric value: all the operators work */
    MCA_BASE_INI_KEY_NUMBER,
    /** The key has several string values, given as a comma-separated
        string without blanks (for instance "tcp,mlx5,sm"): "==" is
        true if any of the patterns matches any of the values, and
        "!=" if none does */
    MCA_BASE_INI_KEY_LIST
} mca_base_ini_key_type_t;

/** The operators of the conditions */
typedef enum {
    MCA_BASE_INI_OP_EQ,
    MCA_BASE_INI_OP_NE,
    MCA_BASE_INI_OP_LT,
    MCA_BASE_INI_OP_LE,
    MCA_BASE_INI_OP_GT,
    MCA_BASE_INI_OP_GE
} mca_base_ini_op_t;

/**
 * A function that evaluates the condition "key OP wanted" for a key
 * that knows better than the default comparison of its type how to do
 * it.
 *
 * @param[in]  context    The pointer given to mca_base_ini_key_set_compare().
 * @param[in]  op         The operator.
 * @param[in]  wanted     What is on the right of the operator, as it was
 *                        written (for instance "mlx5, efa"), trimmed.
 * @param[out] result     Whether the condition holds.  It has to be false
 *                        if the key has no value.
 * @param[out] reason     Receives what is wrong if the function fails.
 * @param[in]  reason_len Size of "reason".
 *
 * @returns OPAL_SUCCESS if the condition could be evaluated (and
 * *result is set), or OPAL_ERR_BAD_PARAM if the operator or the value
 * cannot be used with the key (and "reason" says why).  The function
 * is only called for a key that has a value (or is known to have none).
 */
typedef int (*mca_base_ini_compare_fn_t)(void *context, mca_base_ini_op_t op, const char *wanted,
                                         bool *result, char *reason, size_t reason_len);

/**
 * A function that computes the value of a key, called the first time a
 * condition refers to the key (and again after
 * mca_base_ini_keys_reset()).
 *
 * @param[in]  context      The pointer given when the key was registered.
 * @param[out] string_value Value of a string key.  Only has to remain
 *                          valid until the function is called again.
 * @param[out] number_value Value of a numeric key.
 *
 * @returns OPAL_SUCCESS if the key has a value.
 * @returns OPAL_ERR_NOT_FOUND if it has none on this system (conditions
 * on it are false, for good).
 * @returns OPAL_ERR_NOT_AVAILABLE if the value is not known yet: the
 * key will be registered later (for example "ppn" before PMIx is
 * initialized, in a process that was not started by mpirun).  The
 * probe is called again the next time.
 */
typedef int (*mca_base_ini_key_probe_fn_t)(void *context, const char **string_value,
                                           long long *number_value);

/**
 * \internal
 *
 * Register the MCA parameters that control the INI support and read
 * the INI files named by the "mca_base_param_ini_files" parameter.
 *
 * Must be called after the classic MCA parameter files have been
 * read, so that "mca_base_param_ini_files" can itself be set from one
 * of them.
 *
 * @param[in,out] file_values List of file values to add to.
 */
OPAL_DECLSPEC int mca_base_ini_init(opal_list_t *file_values);

/**
 * \internal
 *
 * Read a comma-separated list of INI files.  As for the classic MCA
 * parameter files, the files are read from right to left, so that the
 * entries farthest to the left take precedence.
 *
 * @param[in]     file_list   Comma-separated list of files.
 * @param[in,out] file_values List of file values to add to.
 *
 * @returns OPAL_SUCCESS (problems with individual files are reported
 * to the user and the offending file, section or line is skipped).
 */
OPAL_DECLSPEC int mca_base_ini_load_files(const char *file_list, opal_list_t *file_values);

/**
 * \internal
 *
 * Read one INI file (and, recursively, the files it includes).
 *
 * @param[in]     path        File to read.
 * @param[in,out] file_values List of file values to add to.
 *
 * @returns OPAL_SUCCESS if the file was read.
 * @returns OPAL_ERR_NOT_FOUND if the file could not be opened.
 */
OPAL_DECLSPEC int mca_base_ini_load_file(const char *path, opal_list_t *file_values);

/**
 * \internal
 *
 * Number of problems (syntax errors, unknown keys, unreadable
 * included files, ...) reported so far.  Mostly useful for testing.
 */
OPAL_DECLSPEC int mca_base_ini_warning_count(void);

/**
 * \internal
 *
 * Look up the value of a condition key.
 *
 * @param[in]  key          Key name (for instance "machine" or
 *                          "env.HOME").
 * @param[out] type         Type of the key.  Can be NULL.
 * @param[out] string_value Value of a string or list key.  Owned by the
 *                          registry: valid until the key is registered
 *                          again or mca_base_ini_keys_reset() is called.
 *                          Can be NULL.
 * @param[out] number_value Value of a numeric key.  Can be NULL.
 *
 * @returns OPAL_SUCCESS if the key is registered and has a value.
 * @returns OPAL_ERR_NOT_FOUND if the key is registered but has no value
 * on this system.  A condition on it is false, for good.
 * @returns OPAL_ERR_NOT_AVAILABLE if the key is registered, but its
 * value is not known yet.
 * @returns OPAL_ERR_BAD_PARAM if the key is not registered.  A
 * condition on such a key is pending, and false until the key is
 * registered.
 */
OPAL_DECLSPEC int mca_base_ini_key_get(const char *key, mca_base_ini_key_type_t *type,
                                       const char **string_value, long long *number_value);

/**
 * \internal
 *
 * Register a condition key that has a string value.  The value of a key
 * never changes: a key that has a value (or is known to have none)
 * cannot be registered again.  Whoever learns something that
 * can be useful in a section header of the INI files registers it,
 * once it is known: for instance the accelerator framework registers
 * "accelerator" when it has selected a component.  The names are global:
 * prefix them with the name of the subsystem.
 *
 * Call mca_base_ini_keys_publish() after registering a group of keys.
 *
 * @param[in] name  Name of the key: no white space, and none of
 *                  "=<>!&,[]".  Must not start with "env.".
 * @param[in] value Value, or NULL if the key has no value in this
 *                  process (conditions on it are false).
 *
 * @returns OPAL_SUCCESS.
 * @returns OPAL_EXISTS if the key was registered already: nothing changes.
 * @returns OPAL_ERR_BAD_PARAM if the name is not valid, or the key was
 * registered with the other type.
 */
OPAL_DECLSPEC int mca_base_ini_key_register_string(const char *name, const char *value);

/**
 * \internal
 *
 * Same as mca_base_ini_key_register_string(), for a key that has
 * several values: "values" is a comma-separated list without blanks.
 * The values have no order: "key == x" is true if one of them matches
 * x (the key includes x), and "key != x" if none does.
 */
OPAL_DECLSPEC int mca_base_ini_key_register_list(const char *name, const char *values);

/** \internal Same as mca_base_ini_key_register_string(), for a numeric key. */
OPAL_DECLSPEC int mca_base_ini_key_register_number(const char *name, long long value);

/** \internal Register a key of the given type that has no value in this process. */
OPAL_DECLSPEC int mca_base_ini_key_register_unavailable(const char *name,
                                                        mca_base_ini_key_type_t type);

/**
 * \internal
 *
 * Register a key whose value is computed when a condition first needs
 * it (use this for what is expensive to find out).  The value is
 * cached until mca_base_ini_keys_reset().
 */
OPAL_DECLSPEC int mca_base_ini_key_register_probe(const char *name, mca_base_ini_key_type_t type,
                                                  mca_base_ini_key_probe_fn_t probe,
                                                  void *context);

/**
 * \internal
 *
 * Give a registered key its own way of evaluating the conditions
 * on it, instead of the default one of its type.  The default ones
 * handle strings (patterns), numbers and lists of strings.  The
 * function is kept when the key is registered again.
 *
 * @param[in] name    Name of a registered key.
 * @param[in] compare The function, or NULL to restore the default.
 * @param[in] context Given to the function.
 *
 * @returns OPAL_SUCCESS, or OPAL_ERR_NOT_FOUND if the key is not
 * registered.
 */
OPAL_DECLSPEC int mca_base_ini_key_set_compare(const char *name, mca_base_ini_compare_fn_t compare,
                                               void *context);

/**
 * \internal
 *
 * Evaluate the condition "name op wanted".
 *
 * @param[in]  name       Name of the key (also "env.NAME").
 * @param[in]  op         The operator.
 * @param[in]  wanted     The text on the right of the operator.
 * @param[out] result     Whether the condition holds: false if the
 *                        key has no value.
 * @param[out] reason     Receives what is wrong if OPAL_ERR_BAD_PARAM
 *                        is returned.
 * @param[in]  reason_len Size of "reason".
 *
 * @returns OPAL_SUCCESS, OPAL_ERR_BAD_PARAM if the operator or the
 * value cannot be used with the key, OPAL_ERR_NOT_FOUND if the key is
 * not registered, or OPAL_ERR_NOT_AVAILABLE if its value is not known
 * yet (a condition on it is pending).
 */
OPAL_DECLSPEC int mca_base_ini_key_compare(const char *name, mca_base_ini_op_t op,
                                           const char *wanted, bool *result, char *reason,
                                           size_t reason_len);

/** \internal Remove a key: conditions on it are false again. */
OPAL_DECLSPEC int mca_base_ini_key_deregister(const char *name);

/**
 * \internal
 *
 * Whether a condition of the INI files refers to a key that is not
 * registered and whose name starts with "prefix".  Lets the code that
 * could register the keys skip an expensive search when nobody is
 * going to use the result.
 */
OPAL_DECLSPEC bool mca_base_ini_key_wanted(const char *prefix);

/**
 * \internal
 *
 * To be called after registering keys.  The sections whose conditions
 * were waiting for keys that were not registered (the pending sections:
 * the ones that no condition had decided yet) are evaluated again.  A
 * section that is found true is read, in place, as if it had been when
 * the files were read, and one that is found false is dropped, for good:
 * the value of a key never changes, so it cannot become true.  The
 * sections that were decided when the files were read are not looked at
 * again.
 *
 * Parameters that have already been registered keep the value they
 * got: a section that would change one of them is reported to the
 * user, with its file and line.
 */
OPAL_DECLSPEC void mca_base_ini_keys_publish(void);

/**
 * \internal
 *
 * Forget the registered keys and the memory of the files that were
 * read.  Called when the MCA variable system is closed.
 */
OPAL_DECLSPEC void mca_base_ini_finalize(void);

/**
 * \internal
 *
 * Look for the files used by the "gpu" and "nic" keys (/dev, /sys and
 * /proc) below the given directory instead of "/".  Mostly useful for
 * testing.  NULL restores the default.
 */
OPAL_DECLSPEC void mca_base_ini_set_fs_root(const char *root);

/**
 * \internal
 *
 * Read the PCI vendor and device identifiers of a PCI function from
 * sysfs.
 *
 * @returns OPAL_SUCCESS, or OPAL_ERR_NOT_FOUND if unavailable.
 */
OPAL_DECLSPEC int mca_base_ini_pci_ids(unsigned int domain, unsigned int bus, unsigned int device,
                                       unsigned int function, unsigned int *vendor_id,
                                       unsigned int *device_id);

/**
 * \internal
 *
 * Count the accelerators (display controllers and processing
 * accelerators) of a vendor in the PCI devices of sysfs.  Unlike what
 * the accelerator components report, this does not depend on the
 * runtime library having been initialized by the application.
 *
 * @param[in]  vendor_id PCI vendor identifier (for instance 0x10de).
 * @param[out] count     Number of devices (0 if none).
 * @param[out] device_id PCI device identifier of the device with the
 *                       lowest PCI address.
 *
 * @returns OPAL_SUCCESS, or OPAL_ERR_NOT_FOUND if there is none or
 * the PCI devices cannot be listed.
 */
OPAL_DECLSPEC int mca_base_ini_pci_accelerators(unsigned int vendor_id, int *count,
                                                unsigned int *device_id);

/**
 * \internal
 *
 * Map the PCI identifiers of an accelerator to its model name (for
 * instance "h100").
 *
 * @returns The name, or NULL if the model is not known.
 */
OPAL_DECLSPEC const char *mca_base_ini_accelerator_model(unsigned int vendor_id,
                                                         unsigned int device_id);

/* Between mca_base_ini.c, mca_base_ini_keys.c and mca_base_ini_probes.c */
void mca_base_ini_keys_finalize(void);
/** A registration made a difference to the conditions of the last pass (clears the flag) */
bool mca_base_ini_keys_take_changed(void);
/** The files are about to be read: start the bookkeeping of the keys they use */
void mca_base_ini_keys_begin_pass(void);
/** Register the keys that every process has */
void mca_base_ini_probes_register(void);
void mca_base_ini_probes_reset(void);
void mca_base_ini_probes_finalize(void);

/**
 * \internal
 *
 * Forget all the cached values of the condition keys.  The next
 * lookup re-probes the system and the environment.
 */
OPAL_DECLSPEC void mca_base_ini_keys_reset(void);

END_C_DECLS

#endif /* OPAL_MCA_BASE_INI_H */
