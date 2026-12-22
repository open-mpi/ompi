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

/*
 * The registry of the keys that can be used in the section headers of
 * the INI MCA parameter files.
 *
 * Whoever knows a piece of information registers it as a key: a name,
 * a type (string, number or list) and either its value or a probe
 * function that computes it the first time a condition refers to it
 * (see mca_base_ini_probes.c for the keys that every process has, and
 * the accelerator framework for one that is registered once a
 * component has been selected).
 *
 * The value of a key never changes: once a key has a value (or is known
 * to have none), registering it again is refused.  The only keys that
 * can still be registered are the ones that do not exist yet, and the
 * ones whose probe said that the value is not known yet.  That is what
 * makes the answer of a condition final as soon as its key is known.
 *
 * A condition that uses a key that is not registered is pending (and
 * false as long as nothing registers the key).  The registry remembers
 * the names of such keys, so that the code that could provide them can
 * tell that somebody is interested (mca_base_ini_key_wanted()) and so
 * that the sections that wait for them are evaluated when they are
 * registered (mca_base_ini_keys_publish()).
 */

#include "opal_config.h"

#include <ctype.h>
#include <errno.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#ifdef HAVE_FNMATCH_H
#    include <fnmatch.h>
#endif

#include "opal/constants.h"
#include "opal/mca/base/mca_base_ini.h"
#include "opal/util/argv.h"

typedef struct {
    char *name;
    mca_base_ini_key_type_t type;
    /** Computes the value, or NULL if the value is given directly */
    mca_base_ini_key_probe_fn_t probe;
    void *context;
    /** The value has been determined (always true without a probe) */
    bool resolved;
    /** The probe said that the value is not known yet (so the key can still be registered) */
    bool pending;
    /** There is a value (otherwise the key is known, but has none here) */
    bool available;
    char *string;
    long long number;
    /** A condition of the last pass over the files refers to the key */
    bool referenced;
    /** Evaluates the conditions on the key, or NULL for the default of its type */
    mca_base_ini_compare_fn_t compare;
    void *compare_context;
} ini_key_t;

static ini_key_t **ini_keys = NULL;
static size_t ini_num_keys = 0;
static size_t ini_keys_capacity = 0;

/** Names used by the conditions of the last pass over the files that
    are not registered (so that these conditions were false) */
static char **ini_unknown = NULL;
/** A registration changed what a condition of the last pass saw */
static bool ini_changed = false;
static bool ini_builtin_registered = false;
/** The value of the last env.NAME that was looked up */
static char *ini_env_value = NULL;

static void ini_ensure_builtin(void)
{
    if (!ini_builtin_registered) {
        ini_builtin_registered = true;
        mca_base_ini_probes_register();
    }
}

static ini_key_t *ini_find(const char *name)
{
    for (size_t i = 0; i < ini_num_keys; ++i) {
        if (0 == strcmp(ini_keys[i]->name, name)) {
            return ini_keys[i];
        }
    }
    return NULL;
}

static bool ini_name_is_valid(const char *name)
{
    if (NULL == name || '\0' == name[0] || 0 == strncmp(name, "env.", 4)) {
        return false;
    }
    /* What could never be written in a condition */
    return NULL == strpbrk(name, " \t=<>!&,[]");
}

static void ini_forget_string(ini_key_t *key)
{
    free(key->string);
    key->string = NULL;
}

/* Give a key a value (or none: it is known, but has no value here) */
static void ini_set_value(ini_key_t *key, bool has_value, const char *string, long long number)
{
    ini_forget_string(key);
    key->resolved = true;
    key->available = false;
    key->number = 0;
    if (!has_value) {
        return;
    }
    if (MCA_BASE_INI_KEY_NUMBER != key->type) {
        if (NULL != string && '\0' != string[0] && NULL != (key->string = strdup(string))) {
            key->available = true;
        }
    } else {
        key->available = true;
        key->number = number;
    }
}

static void ini_resolve(ini_key_t *key)
{
    const char *string = NULL;
    long long number = 0;

    if (!key->resolved) {
        int rc = key->probe(key->context, &string, &number);

        if (OPAL_ERR_NOT_AVAILABLE == rc) {
            /* Not known yet: ask again next time */
            key->pending = true;
            return;
        }
        key->pending = false;
        ini_set_value(key, OPAL_SUCCESS == rc, string, number);
    }
}

static bool ini_is_unknown(const char *name)
{
    if (NULL != ini_unknown) {
        for (int i = 0; NULL != ini_unknown[i]; ++i) {
            if (0 == strcmp(ini_unknown[i], name)) {
                return true;
            }
        }
    }
    return false;
}

static void ini_forget_unknown(const char *name)
{
    int argc;

    if (NULL == ini_unknown) {
        return;
    }
    for (int i = 0; NULL != ini_unknown[i]; ++i) {
        if (0 == strcmp(ini_unknown[i], name)) {
            argc = opal_argv_count(ini_unknown);
            (void) opal_argv_delete(&argc, &ini_unknown, i, 1);
            return;
        }
    }
}

/*
 * Register a key.  "probe" is NULL if the value is given.  The value of
 * a key that has one cannot change: OPAL_EXISTS.
 */
static int ini_register(const char *name, mca_base_ini_key_type_t type,
                        mca_base_ini_key_probe_fn_t probe, void *context, bool has_value,
                        const char *string, long long number)
{
    ini_key_t *key;
    bool referenced = false;

    ini_ensure_builtin();
    if (!ini_name_is_valid(name)) {
        return OPAL_ERR_BAD_PARAM;
    }

    key = ini_find(name);
    if (NULL == key) {
        if (ini_num_keys == ini_keys_capacity) {
            size_t capacity = (0 == ini_keys_capacity) ? 32 : 2 * ini_keys_capacity;
            ini_key_t **grown = (ini_key_t **) realloc(ini_keys, capacity * sizeof(*grown));

            if (NULL == grown) {
                return OPAL_ERR_OUT_OF_RESOURCE;
            }
            ini_keys = grown;
            ini_keys_capacity = capacity;
        }
        key = (ini_key_t *) calloc(1, sizeof(*key));
        if (NULL == key || NULL == (key->name = strdup(name))) {
            free(key);
            return OPAL_ERR_OUT_OF_RESOURCE;
        }
        key->type = type;
        ini_keys[ini_num_keys++] = key;
        /* Some conditions were false only because this key did not exist */
        if (ini_is_unknown(name)) {
            ini_changed = true;
            ini_forget_unknown(name);
        }
    } else {
        if (key->type != type) {
            return OPAL_ERR_BAD_PARAM;
        }
        if (NULL != key->probe) {
            ini_resolve(key);
        }
        if (key->resolved) {
            /* The conditions that used the key have their answer for good */
            return OPAL_EXISTS;
        }
        /* The value was not known: a section waits for it, if it was used */
        referenced = key->referenced;
    }

    key->probe = probe;
    key->context = context;
    key->pending = false;
    if (NULL == probe) {
        ini_set_value(key, has_value, string, number);
    } else {
        ini_forget_string(key);
        key->resolved = false;
        key->available = false;
    }

    if (referenced) {
        ini_changed = true;
    }
    return OPAL_SUCCESS;
}

int mca_base_ini_key_register_string(const char *name, const char *value)
{
    return ini_register(name, MCA_BASE_INI_KEY_STRING, NULL, NULL, NULL != value, value, 0);
}

int mca_base_ini_key_register_list(const char *name, const char *values)
{
    return ini_register(name, MCA_BASE_INI_KEY_LIST, NULL, NULL, NULL != values, values, 0);
}

int mca_base_ini_key_register_number(const char *name, long long value)
{
    return ini_register(name, MCA_BASE_INI_KEY_NUMBER, NULL, NULL, true, NULL, value);
}

int mca_base_ini_key_register_unavailable(const char *name, mca_base_ini_key_type_t type)
{
    return ini_register(name, type, NULL, NULL, false, NULL, 0);
}

int mca_base_ini_key_register_probe(const char *name, mca_base_ini_key_type_t type,
                                    mca_base_ini_key_probe_fn_t probe, void *context)
{
    if (NULL == probe) {
        return OPAL_ERR_BAD_PARAM;
    }
    return ini_register(name, type, probe, context, false, NULL, 0);
}

int mca_base_ini_key_deregister(const char *name)
{
    ini_ensure_builtin();
    if (NULL == name) {
        return OPAL_ERR_BAD_PARAM;
    }
    for (size_t i = 0; i < ini_num_keys; ++i) {
        ini_key_t *key = ini_keys[i];

        if (0 == strcmp(key->name, name)) {
            if (key->referenced) {
                ini_changed = true;
            }
            ini_keys[i] = ini_keys[--ini_num_keys];
            free(key->name);
            free(key->string);
            free(key);
            return OPAL_SUCCESS;
        }
    }
    return OPAL_ERR_NOT_FOUND;
}

int mca_base_ini_key_set_compare(const char *name, mca_base_ini_compare_fn_t compare,
                                 void *context)
{
    ini_key_t *key;

    ini_ensure_builtin();
    if (NULL == name || NULL == (key = ini_find(name))) {
        return OPAL_ERR_NOT_FOUND;
    }
    key->compare = compare;
    key->compare_context = context;
    return OPAL_SUCCESS;
}

bool mca_base_ini_key_wanted(const char *prefix)
{
    if (NULL == prefix || NULL == ini_unknown) {
        return false;
    }
    for (int i = 0; NULL != ini_unknown[i]; ++i) {
        if (0 == strncmp(ini_unknown[i], prefix, strlen(prefix))) {
            return true;
        }
    }
    return false;
}

static int ini_return_string(const char *value, const char **string_value)
{
    if (NULL == value || '\0' == value[0]) {
        return OPAL_ERR_NOT_FOUND;
    }
    if (NULL != string_value) {
        *string_value = value;
    }
    return OPAL_SUCCESS;
}

int mca_base_ini_key_get(const char *key_name, mca_base_ini_key_type_t *type,
                         const char **string_value, long long *number_value)
{
    ini_key_t *key;

    if (NULL == key_name) {
        return OPAL_ERR_BAD_PARAM;
    }
    ini_ensure_builtin();

    /* env.NAME: the value of an environment variable.  Not registered:
       any name is valid. */
    if (0 == strncmp(key_name, "env.", 4)) {
        const char *env;

        if ('\0' == key_name[4]) {
            return OPAL_ERR_BAD_PARAM;
        }
        if (NULL != type) {
            *type = MCA_BASE_INI_KEY_STRING;
        }
        free(ini_env_value);
        ini_env_value = NULL;
        env = getenv(key_name + 4);
        if (NULL != env) {
            ini_env_value = strdup(env);
        }
        return ini_return_string(ini_env_value, string_value);
    }

    key = ini_find(key_name);
    if (NULL == key) {
        if (!ini_is_unknown(key_name)) {
            (void) opal_argv_append_nosize(&ini_unknown, key_name);
        }
        return OPAL_ERR_BAD_PARAM;
    }

    key->referenced = true;
    if (NULL != type) {
        *type = key->type;
    }
    ini_resolve(key);
    if (key->pending) {
        return OPAL_ERR_NOT_AVAILABLE;
    }
    if (!key->available) {
        return OPAL_ERR_NOT_FOUND;
    }
    if (MCA_BASE_INI_KEY_NUMBER != key->type) {
        return ini_return_string(key->string, string_value);
    }
    if (NULL != number_value) {
        *number_value = key->number;
    }
    return OPAL_SUCCESS;
}

/**********************************************************************
 * The default comparisons: strings, lists of strings and numbers
 **********************************************************************/

/* Remove the white space around a string, in place */
static void ini_strip(char *str)
{
    size_t length = strlen(str), start = 0;

    while (length > 0 && isspace((unsigned char) str[length - 1])) {
        str[--length] = '\0';
    }
    while (isspace((unsigned char) str[start])) {
        ++start;
    }
    if (start > 0) {
        memmove(str, str + start, length - start + 1);
    }
}

/*
 * Split a comma-delimited list of values, whose items are stripped.
 * "strict" makes an empty item an error: that is for what the user wrote.
 */
static int ini_split_list(const char *list, bool strict, char ***items, char *reason,
                          size_t reason_len)
{
    char **split = opal_argv_split(list, ',');
    int count = opal_argv_count(split);

    if (strict && 0 == count) {
        snprintf(reason, reason_len, "a condition needs a value");
        opal_argv_free(split);
        return OPAL_ERR_BAD_PARAM;
    }
    for (int i = 0; i < count; ++i) {
        ini_strip(split[i]);
        if (strict && '\0' == split[i][0]) {
            snprintf(reason, reason_len, "empty value in the list of values");
            opal_argv_free(split);
            return OPAL_ERR_BAD_PARAM;
        }
    }
    *items = split;
    return OPAL_SUCCESS;
}

static bool ini_pattern_matches(const char *pattern, const char *value)
{
#ifdef HAVE_FNMATCH_H
    return 0 == fnmatch(pattern, value, 0);
#else
    return 0 == strcmp(pattern, value);
#endif
}

/* A number, in any base understood by strtoll(); nothing may follow it */
static bool ini_parse_number(const char *str, long long *value)
{
    char *end;

    if ('\0' == str[0]) {
        return false;
    }
    errno = 0;
    *value = strtoll(str, &end, 0);
    return 0 == errno && '\0' == *end;
}

/*
 * Strings and lists of strings.  "wanted" is a list of patterns.
 * "==" is true if one of them matches (one of the values, for a
 * list), "!=" if none does.
 */
static int ini_compare_text(const char *name, bool is_list, bool available, const char *value,
                            mca_base_ini_op_t op, const char *wanted, bool *result, char *reason,
                            size_t reason_len)
{
    char **patterns = NULL, **values = NULL;
    bool matched = false;
    int rc;

    if (MCA_BASE_INI_OP_EQ != op && MCA_BASE_INI_OP_NE != op) {
        snprintf(reason, reason_len, "only \"==\" and \"!=\" can be used with the key \"%s\"",
                 name);
        return OPAL_ERR_BAD_PARAM;
    }
    rc = ini_split_list(wanted, true, &patterns, reason, reason_len);
    if (OPAL_SUCCESS != rc) {
        return rc;
    }
    if (available) {
        if (is_list) {
            (void) ini_split_list(value, false, &values, reason, reason_len);
        }
        if (NULL != values) {
            for (int v = 0; NULL != values[v] && !matched; ++v) {
                for (int i = 0; NULL != patterns[i] && !matched; ++i) {
                    matched = ini_pattern_matches(patterns[i], values[v]);
                }
            }
        } else {
            for (int i = 0; NULL != patterns[i] && !matched; ++i) {
                matched = ini_pattern_matches(patterns[i], value);
            }
        }
        *result = (MCA_BASE_INI_OP_NE == op) ? !matched : matched;
    }
    opal_argv_free(values);
    opal_argv_free(patterns);
    return OPAL_SUCCESS;
}

/* Numbers: all the operators; a list of values only with "==" and "!=" */
static int ini_compare_number(const char *name, bool available, long long value,
                              mca_base_ini_op_t op, const char *wanted, bool *result, char *reason,
                              size_t reason_len)
{
    char **items = NULL;
    long long number = 0;
    bool matched = false;
    int rc, count;

    rc = ini_split_list(wanted, true, &items, reason, reason_len);
    if (OPAL_SUCCESS != rc) {
        return rc;
    }
    count = opal_argv_count(items);
    for (int i = 0; i < count; ++i) {
        if (!ini_parse_number(items[i], &number)) {
            snprintf(reason, reason_len, "\"%s\" is not a number (the key \"%s\" is numeric)",
                     items[i], name);
            opal_argv_free(items);
            return OPAL_ERR_BAD_PARAM;
        }
        if (number == value) {
            matched = true;
        }
    }
    opal_argv_free(items);
    if (MCA_BASE_INI_OP_EQ != op && MCA_BASE_INI_OP_NE != op && 1 != count) {
        snprintf(reason, reason_len, "a list of values can only be used with \"==\" and \"!=\"");
        return OPAL_ERR_BAD_PARAM;
    }
    if (!available) {
        return OPAL_SUCCESS;
    }
    switch (op) {
    case MCA_BASE_INI_OP_EQ:
        *result = matched;
        break;
    case MCA_BASE_INI_OP_NE:
        *result = !matched;
        break;
    case MCA_BASE_INI_OP_LT:
        *result = value < number;
        break;
    case MCA_BASE_INI_OP_LE:
        *result = value <= number;
        break;
    case MCA_BASE_INI_OP_GT:
        *result = value > number;
        break;
    case MCA_BASE_INI_OP_GE:
        *result = value >= number;
        break;
    }
    return OPAL_SUCCESS;
}

int mca_base_ini_key_compare(const char *name, mca_base_ini_op_t op, const char *wanted,
                             bool *result, char *reason, size_t reason_len)
{
    mca_base_ini_key_type_t type = MCA_BASE_INI_KEY_STRING;
    const char *string_value = NULL;
    long long number_value = 0;
    ini_key_t *key = NULL;
    bool available;
    int rc;

    *result = false;
    if (NULL == name || NULL == wanted) {
        return OPAL_ERR_BAD_PARAM;
    }
    rc = mca_base_ini_key_get(name, &type, &string_value, &number_value);
    if (OPAL_ERR_BAD_PARAM == rc) {
        return OPAL_ERR_NOT_FOUND;
    }
    if (OPAL_ERR_NOT_AVAILABLE == rc) {
        return OPAL_ERR_NOT_AVAILABLE;
    }
    available = (OPAL_SUCCESS == rc);

    if (0 != strncmp(name, "env.", 4)) {
        key = ini_find(name);
    }
    if (NULL != key && NULL != key->compare) {
        return key->compare(key->compare_context, op, wanted, result, reason, reason_len);
    }
    if (MCA_BASE_INI_KEY_NUMBER == type) {
        return ini_compare_number(name, available, number_value, op, wanted, result, reason,
                                  reason_len);
    }
    return ini_compare_text(name, MCA_BASE_INI_KEY_LIST == type, available, string_value, op,
                            wanted, result, reason, reason_len);
}

bool mca_base_ini_keys_take_changed(void)
{
    bool changed = ini_changed;

    ini_changed = false;
    return changed;
}

void mca_base_ini_keys_begin_pass(void)
{
    opal_argv_free(ini_unknown);
    ini_unknown = NULL;
    for (size_t i = 0; i < ini_num_keys; ++i) {
        ini_keys[i]->referenced = false;
    }
}

void mca_base_ini_keys_reset(void)
{
    ini_ensure_builtin();
    for (size_t i = 0; i < ini_num_keys; ++i) {
        if (NULL != ini_keys[i]->probe) {
            ini_keys[i]->resolved = false;
            ini_keys[i]->pending = false;
            ini_forget_string(ini_keys[i]);
            ini_keys[i]->available = false;
        }
    }
    free(ini_env_value);
    ini_env_value = NULL;
    mca_base_ini_probes_reset();
}

void mca_base_ini_keys_finalize(void)
{
    for (size_t i = 0; i < ini_num_keys; ++i) {
        free(ini_keys[i]->name);
        free(ini_keys[i]->string);
        free(ini_keys[i]);
    }
    free(ini_keys);
    ini_keys = NULL;
    ini_num_keys = 0;
    ini_keys_capacity = 0;
    opal_argv_free(ini_unknown);
    ini_unknown = NULL;
    ini_changed = false;
    ini_builtin_registered = false;
    free(ini_env_value);
    ini_env_value = NULL;
    mca_base_ini_probes_finalize();
}
