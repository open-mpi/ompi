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
 * Reader for the INI-format MCA parameter files.  See mca_base_ini.h
 * for an overview and docs/mca.rst for the user-level description.
 *
 * The syntax is the one of the classic MCA parameter files, read by the
 * same lexer (opal/util/keyval) with the section headers it returns.
 *
 * The condition of a section header is evaluated as the file is read,
 * and gives true, false or pending (it uses a key that is not
 * registered yet).  The value of a key never changes, so a false
 * section is dropped on the spot: its body is not even kept.  A true
 * section is read.  A pending section keeps its body, until the keys
 * are registered (mca_base_ini_keys_publish()) and it is decided.
 */

#include "opal_config.h"

#include <ctype.h>
#include <errno.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#ifdef HAVE_UNISTD_H
#    include <unistd.h>
#endif
#ifdef HAVE_SYS_STAT_H
#    include <sys/stat.h>
#endif
#ifdef HAVE_GLOB_H
#    include <glob.h>
#endif

#include "opal/class/opal_list.h"
#include "opal/constants.h"
#include "opal/mca/base/mca_base_ini.h"
#include "opal/mca/base/mca_base_var.h"
#include "opal/mca/base/mca_base_vari.h"
#include "opal/util/argv.h"
#include "opal/util/basename.h"
#include "opal/util/keyval_parse.h"
#include "opal/util/opal_environ.h"
#include "opal/util/output.h"
#include "opal/util/path.h"
#include "opal/util/printf.h"
#include "opal/util/show_help.h"
#include "opal/util/string_copy.h"

/*
 * MCA parameters
 */
static char *mca_base_ini_files = NULL;
static int mca_base_ini_verbose = 0;

/** The list the parameters of the files go to */
static opal_list_t *ini_target = NULL;
/** The problems already reported, as "file:line:problem" */
static char **ini_reported = NULL;

#define INI_VERBOSE(...)                                          \
    do {                                                          \
        if (mca_base_ini_verbose > 0) {                           \
            opal_output(0, "mca_base_ini: " __VA_ARGS__);         \
        }                                                         \
    } while (0)

/* Number of problems reported (for the unit tests) */
static int ini_warning_count = 0;

/* The parameters that control this very code: they are registered
   before the INI files are read, so setting them in a file is useless */
static const char *const ini_reserved_names[] = {"mca_base_param_ini_files",
                                                 "mca_base_ini_verbose", NULL};

/* The file being read (copied for a section that has to wait) */
typedef struct {
    /** Absolute path of the file, as reported to the user (interned) */
    const char *path;
    /** "<file>:<line>[, included from ...]" of the include that led
        here, or NULL for a file that was not included */
    char *chain;
    /** realpath() of the file, to detect include cycles */
    char *real;
    /** realpath() of the files that include it, the first one first */
    char **ancestors;
    int depth;
} ini_file_ctx_t;

/* State of the section being read */
typedef struct {
    /** The header could be parsed (otherwise the body is skipped) */
    bool valid;
    /** The conditions of the header are true */
    bool active;
    /** No condition is false, but some use a key that is not registered yet */
    bool pending;
    /** The header contains the "include" keyword */
    bool is_include;
    /** The header as written, e.g. "[machine == x86_64]" (NULL before the first one) */
    char *text;
    int lineno;
} ini_section_t;

/**********************************************************************
 * small helpers
 **********************************************************************/

static char *ini_trim(char *str)
{
    char *end;

    while (isspace((unsigned char) *str)) {
        ++str;
    }
    end = str + strlen(str);
    while (end > str && isspace((unsigned char) end[-1])) {
        --end;
    }
    *end = '\0';

    return str;
}

/*
 * Remember that a problem was reported.  Returns true if it had been
 * reported before.
 */
static bool ini_already_reported(const char *path, int lineno, const char *reason)
{
    char *key = NULL;
    bool seen = false;

    (void) opal_asprintf(&key, "%s:%d:%s", path, lineno, reason);
    if (NULL == key) {
        return false;
    }
    if (NULL != ini_reported) {
        for (int i = 0; NULL != ini_reported[i]; ++i) {
            if (0 == strcmp(ini_reported[i], key)) {
                seen = true;
                break;
            }
        }
    }
    if (!seen) {
        (void) opal_argv_append_nosize(&ini_reported, key);
    }
    free(key);

    return seen;
}

static void ini_report(const char *path, int lineno, const char *chain, const char *reason,
                       const char *text)
{
    char *location = NULL;

    ++ini_warning_count;

    if (lineno > 0) {
        (void) opal_asprintf(&location, "%s:%d", path, lineno);
    } else {
        location = strdup(path);
    }
    opal_show_help("help-mca-var.txt", "ini-problem", true, (NULL != location) ? location : path,
                   (NULL != chain) ? chain : "(not included)", reason,
                   (NULL != text) ? text : "");
    free(location);
}

static void ini_warn(const ini_file_ctx_t *ctx, int lineno, const char *reason, const char *text)
{
    ini_report(ctx->path, lineno, ctx->chain, reason, text);
}

static bool ini_is_reserved_name(const char *name)
{
    for (int i = 0; NULL != ini_reserved_names[i]; ++i) {
        if (0 == strcmp(name, ini_reserved_names[i])) {
            return true;
        }
    }
    return false;
}

/**********************************************************************
 * conditions
 **********************************************************************/

/* Value of a condition */
typedef enum {
    INI_FALSE = 0,
    INI_TRUE = 1,
    /** A key is not registered yet */
    INI_PENDING = 2
} ini_truth_t;

/*
 * Evaluate one "key OP value[, value...]" condition.  What the
 * operators mean is decided by the key (see mca_base_ini_key_compare()).
 *
 * Returns OPAL_SUCCESS and sets *result, or OPAL_ERR_BAD_PARAM and
 * fills in "reason".  "observed" receives a description of the value
 * of the key, for the verbose output.  A key that is not registered, or
 * whose value is not known yet, makes the condition pending.
 */
static int ini_eval_term(char *term, ini_truth_t *result, char *reason, size_t reason_len,
                         char *observed, size_t observed_len)
{
    char *op_pos = NULL, *key, *wanted;
    size_t op_len = 0;
    mca_base_ini_op_t op = MCA_BASE_INI_OP_EQ;
    mca_base_ini_key_type_t type = MCA_BASE_INI_KEY_STRING;
    const char *string_value = NULL;
    long long number_value = 0;
    bool matched = false;
    int rc;

    *result = INI_FALSE;
    observed[0] = '\0';

    for (char *pos = term; '\0' != *pos; ++pos) {
        if ('=' == pos[0] && '=' == pos[1]) {
            op = MCA_BASE_INI_OP_EQ;
            op_len = 2;
        } else if ('!' == pos[0] && '=' == pos[1]) {
            op = MCA_BASE_INI_OP_NE;
            op_len = 2;
        } else if ('<' == pos[0] && '=' == pos[1]) {
            op = MCA_BASE_INI_OP_LE;
            op_len = 2;
        } else if ('>' == pos[0] && '=' == pos[1]) {
            op = MCA_BASE_INI_OP_GE;
            op_len = 2;
        } else if ('<' == pos[0]) {
            op = MCA_BASE_INI_OP_LT;
            op_len = 1;
        } else if ('>' == pos[0]) {
            op = MCA_BASE_INI_OP_GT;
            op_len = 1;
        } else if ('=' == pos[0]) {
            snprintf(reason, reason_len, "\"=\" is not a comparison operator (use \"==\")");
            return OPAL_ERR_BAD_PARAM;
        } else {
            continue;
        }
        op_pos = pos;
        break;
    }
    if (NULL == op_pos) {
        snprintf(reason, reason_len,
                 "expected a condition of the form \"key OPERATOR value\" or the keyword "
                 "\"include\"");
        return OPAL_ERR_BAD_PARAM;
    }

    *op_pos = '\0';
    key = ini_trim(term);
    wanted = ini_trim(op_pos + op_len);
    if ('\0' == key[0] || '\0' == wanted[0]) {
        snprintf(reason, reason_len, "a condition needs both a key and a value");
        return OPAL_ERR_BAD_PARAM;
    }

    rc = mca_base_ini_key_get(key, &type, &string_value, &number_value);
    if (OPAL_ERR_BAD_PARAM == rc || OPAL_ERR_NOT_AVAILABLE == rc) {
        /* The value of the key is not known (yet): the condition cannot
           be decided, and the values cannot be checked */
        snprintf(observed, observed_len, "%s=%s", key,
                 (OPAL_ERR_BAD_PARAM == rc) ? "<unknown key>" : "<not known yet>");
        *result = INI_PENDING;
        return OPAL_SUCCESS;
    }
    if (OPAL_SUCCESS != rc) {
        /* Known key that has no value here: the condition is false */
        snprintf(observed, observed_len, "%s=<not available>", key);
    } else if (MCA_BASE_INI_KEY_NUMBER == type) {
        snprintf(observed, observed_len, "%s=%lld", key, number_value);
    } else {
        snprintf(observed, observed_len, "%s=%s", key, string_value);
    }

    if (OPAL_SUCCESS != mca_base_ini_key_compare(key, op, wanted, &matched, reason, reason_len)) {
        return OPAL_ERR_BAD_PARAM;
    }
    *result = matched ? INI_TRUE : INI_FALSE;
    return OPAL_SUCCESS;
}

/*
 * Parse and evaluate the header of a section: "[term && term && ...]".
 * "line" is the whole (trimmed) line.
 */
static void ini_parse_header(const ini_file_ctx_t *ctx, const char *line, int lineno,
                             ini_section_t *section)
{
    char *copy, *inner, *last_bracket, *cursor;
    char reason[256], observed[160];
    char all_observed[512] = "";
    bool any_false = false, any_pending = false, have_include = false, ok = true;

    free(section->text);
    section->text = strdup(line);
    section->lineno = lineno;
    section->valid = false;
    section->active = false;
    section->pending = false;
    section->is_include = false;

    copy = strdup(line);
    if (NULL == copy) {
        return;
    }

    /* The last ']' closes the header: a glob such as "host == n[0-9]*"
       may contain brackets itself */
    last_bracket = strrchr(copy, ']');
    if (NULL == last_bracket || '\0' != last_bracket[1]) {
        ini_warn(ctx, lineno, "a section header must end with \"]\"", line);
        free(copy);
        return;
    }
    *last_bracket = '\0';
    inner = copy + 1;

    cursor = inner;
    while (NULL != cursor && ok) {
        char *next = strstr(cursor, "&&");
        char *term;
        ini_truth_t term_result = INI_FALSE;

        if (NULL != next) {
            *next = '\0';
            next += 2;
        }
        term = ini_trim(cursor);
        cursor = next;

        if ('\0' == term[0]) {
            snprintf(reason, sizeof(reason), "empty condition in the section header");
            ok = false;
        } else if (0 == strcmp(term, "include")) {
            if (have_include) {
                snprintf(reason, sizeof(reason), "\"include\" appears twice in the section header");
                ok = false;
            }
            have_include = true;
        } else if (0 == strncmp(term, "include", 7) && !isalnum((unsigned char) term[7])
                   && '_' != term[7] && '.' != term[7]) {
            snprintf(reason, sizeof(reason),
                     "\"include\" can only be combined with other conditions using \"&&\"");
            ok = false;
        } else {
            if (OPAL_SUCCESS == ini_eval_term(term, &term_result, reason, sizeof(reason), observed,
                                              sizeof(observed))) {
                if (INI_FALSE == term_result) {
                    any_false = true;
                } else if (INI_PENDING == term_result) {
                    any_pending = true;
                }
                if ('\0' != observed[0] && strlen(all_observed) + strlen(observed) + 3
                                               < sizeof(all_observed)) {
                    strcat(all_observed, all_observed[0] ? ", " : "");
                    strcat(all_observed, observed);
                }
            } else {
                ok = false;
            }
        }
    }

    if (!ok) {
        ini_warn(ctx, lineno, reason, line);
        free(copy);
        return;
    }

    section->valid = true;
    section->is_include = have_include;
    /* A condition that is false decides the section, whatever the others say */
    section->active = !any_false && !any_pending;
    section->pending = !any_false && any_pending;
    INI_VERBOSE("%s:%d: section %s is %s%s%s%s", ctx->path, lineno, line,
                section->active ? "active" : (section->pending ? "pending" : "skipped"),
                all_observed[0] ? " (" : "", all_observed, all_observed[0] ? ")" : "");

    free(copy);
}

/**********************************************************************
 * what was read
 **********************************************************************/

typedef enum {
    /** A "name = value" line: what it means depends on the section
        that holds it (see ini_commit()) */
    INI_ITEM_KEYVAL,
    /** A parameter that is set */
    INI_ITEM_SET,
    /** A section that waits for keys that are not registered yet */
    INI_ITEM_PENDING
} ini_item_kind_t;

typedef struct ini_item_t {
    struct ini_item_t *next;
    ini_item_kind_t kind;
    int lineno;
    /** KEYVAL, SET: the name */
    char *name;
    /** KEYVAL, SET: the value (NULL if there is none) */
    char *value;
    /** KEYVAL, SET: where it comes from (the file name is interned) */
    const char *file;
    char *chain;
    char *section;
    int section_lineno;
    /** KEYVAL: the section is an [include] one */
    bool in_include;
    /** PENDING: the header, the file it is in, and what is in the body */
    char *header;
    ini_file_ctx_t ctx;
    struct ini_item_t *body_head, *body_tail;
} ini_item_t;

typedef struct {
    ini_item_t *head, *tail;
} ini_list_t;

/*
 * What was read, in order, as long as a section waits for a key: the
 * parameters that are set and the pending sections.  Once nothing waits
 * any longer, it is released.
 */
static ini_list_t ini_program = {NULL, NULL};

static void ini_list_append(ini_list_t *list, ini_item_t *item)
{
    item->next = NULL;
    if (NULL == list->tail) {
        list->head = item;
    } else {
        list->tail->next = item;
    }
    list->tail = item;
}

static void ini_ctx_release(ini_file_ctx_t *ctx)
{
    free(ctx->chain);
    free(ctx->real);
    opal_argv_free(ctx->ancestors);
    memset(ctx, 0, sizeof(*ctx));
}

static void ini_ctx_clone(ini_file_ctx_t *to, const ini_file_ctx_t *from)
{
    to->path = from->path;
    to->depth = from->depth;
    to->chain = (NULL != from->chain) ? strdup(from->chain) : NULL;
    to->real = (NULL != from->real) ? strdup(from->real) : NULL;
    to->ancestors = opal_argv_copy(from->ancestors);
}

static void ini_item_free(ini_item_t *item)
{
    ini_item_t *body = item->body_head, *next;

    while (NULL != body) {
        next = body->next;
        ini_item_free(body);
        body = next;
    }
    free(item->name);
    free(item->value);
    free(item->chain);
    free(item->section);
    free(item->header);
    ini_ctx_release(&item->ctx);
    free(item);
}

static void ini_list_free(ini_list_t *list)
{
    ini_item_t *item = list->head, *next;

    while (NULL != item) {
        next = item->next;
        ini_item_free(item);
        item = next;
    }
    list->head = list->tail = NULL;
}

static bool ini_list_has_pending(const ini_list_t *list)
{
    for (const ini_item_t *item = list->head; NULL != item; item = item->next) {
        if (INI_ITEM_PENDING == item->kind) {
            return true;
        }
    }
    return false;
}

/* Nothing waits for a key any longer: what was read cannot change */
static void ini_release_if_decided(void)
{
    if (!ini_list_has_pending(&ini_program)) {
        ini_list_free(&ini_program);
    }
}

static ini_item_t *ini_keyval_new(const ini_file_ctx_t *ctx, const ini_section_t *section,
                                  const char *name, const char *value, int lineno)
{
    ini_item_t *item = (ini_item_t *) calloc(1, sizeof(*item));

    if (NULL == item) {
        return NULL;
    }
    item->kind = INI_ITEM_KEYVAL;
    item->lineno = lineno;
    item->name = strdup(name);
    item->value = (NULL != value && '\0' != value[0]) ? strdup(value) : NULL;
    item->file = ctx->path;
    item->chain = (NULL != ctx->chain) ? strdup(ctx->chain) : NULL;
    if (NULL != section->text) {
        item->section = strdup(section->text);
        item->section_lineno = section->lineno;
    }
    item->in_include = section->is_include;
    return item;
}

/**********************************************************************
 * storing values
 **********************************************************************/

/* Give the parameter of a SET item its value (the last one wins) */
static void ini_store(opal_list_t *file_values, const ini_item_t *item, bool verbose)
{
    mca_base_var_file_value_t *fv, *found = NULL;

    OPAL_LIST_FOREACH (fv, file_values, mca_base_var_file_value_t) {
        if (0 == strcmp(item->name, fv->mbvfv_var)) {
            found = fv;
            break;
        }
    }

    if (NULL != found) {
        if (verbose) {
            INI_VERBOSE("%s:%d: %s = %s replaces the value \"%s\" set at %s:%d", item->file,
                        item->lineno, item->name, (NULL != item->value) ? item->value : "",
                        (NULL != found->mbvfv_value) ? found->mbvfv_value : "",
                        (NULL != found->mbvfv_file) ? found->mbvfv_file : "?",
                        found->mbvfv_lineno);
        }
        free(found->mbvfv_value);
        free(found->mbvfv_section);
        free(found->mbvfv_included_from);
        fv = found;
    } else {
        if (verbose) {
            INI_VERBOSE("%s:%d: %s = %s", item->file, item->lineno, item->name,
                        (NULL != item->value) ? item->value : "");
        }
        fv = OBJ_NEW(mca_base_var_file_value_t);
        if (NULL == fv) {
            return;
        }
        fv->mbvfv_var = strdup(item->name);
        opal_list_append(file_values, &fv->super);
    }

    fv->mbvfv_value = (NULL != item->value) ? strdup(item->value) : NULL;
    fv->mbvfv_file = (char *) item->file;
    fv->mbvfv_lineno = item->lineno;
    fv->mbvfv_section = (NULL != item->section) ? strdup(item->section) : NULL;
    fv->mbvfv_section_lineno = (NULL != item->section) ? item->section_lineno : 0;
    fv->mbvfv_included_from = (NULL != item->chain) ? strdup(item->chain) : NULL;
}

/* The parameters that the SET items give, the last one winning */
static void ini_fold(const ini_list_t *list, opal_list_t *file_values, bool verbose)
{
    for (const ini_item_t *item = list->head; NULL != item; item = item->next) {
        if (INI_ITEM_SET == item->kind) {
            ini_store(file_values, item, verbose);
        }
    }
}

/**********************************************************************
 * reading files
 **********************************************************************/

static int ini_process_file(const char *path, const ini_file_ctx_t *includer, int include_lineno,
                            ini_list_t *emit);

/* Process one "include" directive: expand the pattern and read the files */
static void ini_include(const ini_file_ctx_t *ctx, int lineno, const char *pattern,
                        ini_list_t *emit)
{
    char *full = NULL;

    if ('~' == pattern[0] && ('\0' == pattern[1] || OPAL_PATH_SEP[0] == pattern[1])) {
        const char *home = opal_home_directory();

        if (NULL == home) {
            ini_warn(ctx, lineno, "cannot expand \"~\": the home directory is unknown", pattern);
            return;
        }
        (void) opal_asprintf(&full, "%s%s", home, pattern + 1);
    } else if (opal_path_is_absolute(pattern)) {
        full = strdup(pattern);
    } else {
        char *dir = opal_dirname(ctx->path);

        if (NULL == dir) {
            ini_warn(ctx, lineno, "cannot determine the directory of the including file", pattern);
            return;
        }
        (void) opal_asprintf(&full, "%s" OPAL_PATH_SEP "%s", dir, pattern);
        free(dir);
    }
    if (NULL == full) {
        return;
    }

#ifdef HAVE_GLOB_H
    {
        glob_t matches;
        int rc;

        memset(&matches, 0, sizeof(matches));
        rc = glob(full, 0, NULL, &matches);
        if (GLOB_NOMATCH == rc) {
            if (NULL == strpbrk(full, "*?[")) {
                /* A file that was named explicitly must exist, whereas a
                   pattern may legitimately match nothing */
                ini_warn(ctx, lineno, "the included file does not exist", full);
            } else {
                INI_VERBOSE("%s:%d: include \"%s\" matches no file", ctx->path, lineno, full);
            }
        } else if (0 != rc) {
            ini_warn(ctx, lineno, "unable to expand the include pattern", full);
        } else {
            INI_VERBOSE("%s:%d: include \"%s\" matches %d file(s)", ctx->path, lineno, full,
                        (int) matches.gl_pathc);
            for (size_t i = 0; i < matches.gl_pathc; ++i) {
                struct stat info;

                /* Skip what is not a file (e.g. a directory matched by "*") */
                if (0 == stat(matches.gl_pathv[i], &info) && !S_ISREG(info.st_mode)) {
                    INI_VERBOSE("%s:%d: skipping \"%s\": not a regular file", ctx->path, lineno,
                                matches.gl_pathv[i]);
                    continue;
                }
                (void) ini_process_file(matches.gl_pathv[i], ctx, lineno, emit);
            }
        }
        globfree(&matches);
    }
#else
    if (NULL != strpbrk(full, "*?[")) {
        ini_warn(ctx, lineno, "wildcards in include patterns are not supported on this system",
                 full);
    } else {
        (void) ini_process_file(full, ctx, lineno, emit);
    }
#endif

    free(full);
}

/*
 * Give a meaning to the lines of a part of a file that belong to a
 * section that applies: a line is an include directive, a parameter
 * that cannot be set, or a parameter that is set.  What is set (and the
 * pending sections) is appended to "emit", and the files that are
 * included are read at this point, so that the order is the one of the
 * files.
 */
static void ini_commit(ini_list_t *source, const ini_file_ctx_t *ctx, ini_list_t *emit)
{
    ini_item_t *item = source->head, *next;

    source->head = source->tail = NULL;
    for (; NULL != item; item = next) {
        bool is_directive = false;

        next = item->next;
        item->next = NULL;
        if (INI_ITEM_PENDING == item->kind) {
            ini_list_append(emit, item);
            continue;
        }

        if (item->in_include) {
            if (0 != strcmp(item->name, "path")) {
                ini_warn(ctx, item->lineno, "only \"path\" can be set in an [include] section",
                         item->name);
                ini_item_free(item);
                continue;
            }
            is_directive = true;
        } else if (0 == strcmp(item->name, "include")) {
            is_directive = true;
        }

        if (is_directive) {
            if (NULL == item->value) {
                ini_warn(ctx, item->lineno, "the include path is empty", item->name);
            } else {
                ini_include(ctx, item->lineno, item->value, emit);
            }
            ini_item_free(item);
        } else if (ini_is_reserved_name(item->name)) {
            ini_warn(ctx, item->lineno,
                     "this parameter controls the reading of the INI files and cannot be set from "
                     "one of them",
                     item->name);
            ini_item_free(item);
        } else {
            item->kind = INI_ITEM_SET;
            ini_list_append(emit, item);
        }
    }
}

/* The text of a line of a file (to show where a syntax error is) */
static void ini_line_text(const char *path, int lineno, char *text, size_t length)
{
    FILE *fp = fopen(path, "r");
    char line[512];

    text[0] = '\0';
    if (NULL == fp) {
        return;
    }
    for (int current = 1; NULL != fgets(line, sizeof(line), fp); ++current) {
        if (current == lineno) {
            opal_string_copy(text, ini_trim(line), length);
            break;
        }
        /* A line longer than the buffer is several reads */
        if (NULL == strchr(line, '\n')) {
            --current;
        }
    }
    fclose(fp);
}

/*
 * The syntax is the one of the other MCA parameter files, read by the
 * same lexer (opal/util/keyval) plus section headers.  The conditions
 * are evaluated by the callbacks, as the lexer returns the headers: the
 * lines of a section that is false are dropped at once, those of a
 * pending section are kept with it, and the others are collected.
 * They are given a meaning after the whole file has been read, because
 * reading an included file from a callback would make the lexer
 * reenter itself.
 */
typedef struct {
    const ini_file_ctx_t *ctx;
    ini_section_t section;
    /** The lines that apply, and the pending sections, in order */
    ini_list_t items;
    /** The pending section that holds the lines being read, if any */
    ini_item_t *pending;
} ini_read_t;

static void ini_on_section(const char *header, int lineno, void *context)
{
    ini_read_t *read = (ini_read_t *) context;
    char *line = strdup(header);

    read->pending = NULL;
    if (NULL == line) {
        read->section.valid = false;
        return;
    }
    ini_parse_header(read->ctx, ini_trim(line), lineno, &read->section);
    free(line);

    if (read->section.valid && read->section.pending) {
        ini_item_t *item = (ini_item_t *) calloc(1, sizeof(*item));

        if (NULL == item) {
            read->section.valid = false;
            return;
        }
        item->kind = INI_ITEM_PENDING;
        item->lineno = lineno;
        item->header = strdup(read->section.text);
        item->file = read->ctx->path;
        ini_ctx_clone(&item->ctx, read->ctx);
        ini_list_append(&read->items, item);
        read->pending = item;
    }
}

static void ini_on_keyval(const char *key, const char *value, int lineno, void *context)
{
    ini_read_t *read = (ini_read_t *) context;
    ini_item_t *item;

    /* A header with a problem was reported, and a false section is
       decided: they are not read */
    if (!read->section.valid || (!read->section.active && !read->section.pending)) {
        return;
    }
    item = ini_keyval_new(read->ctx, &read->section, key, value, lineno);
    if (NULL == item) {
        return;
    }
    if (NULL != read->pending) {
        if (NULL == read->pending->body_tail) {
            read->pending->body_head = item;
        } else {
            read->pending->body_tail->next = item;
        }
        read->pending->body_tail = item;
    } else {
        ini_list_append(&read->items, item);
    }
}

static void ini_on_error(const char *reason, const char *text, int lineno, void *context)
{
    ini_read_t *read = (ini_read_t *) context;
    char line[256];

    ini_line_text(read->ctx->path, lineno, line, sizeof(line));
    ini_warn(read->ctx, lineno, reason, ('\0' != line[0]) ? line : text);
}

static const opal_keyval_parse_ext_t ini_syntax = {
    .keyval = ini_on_keyval,
    .section = ini_on_section,
    .error = ini_on_error,
};

static int ini_process_file(const char *path, const ini_file_ctx_t *includer, int include_lineno,
                            ini_list_t *emit)
{
    ini_file_ctx_t ctx;
    ini_read_t read;
    FILE *fp = NULL;
    int rc = OPAL_SUCCESS;
    const ini_file_ctx_t *attribute_to;
    int attribute_line;

    memset(&ctx, 0, sizeof(ctx));
    memset(&read, 0, sizeof(read));
    read.ctx = &ctx;
    /* Before the first section header, everything applies */
    read.section.valid = true;
    read.section.active = true;

    ctx.path = mca_base_var_intern_filename(path);
    if (NULL == ctx.path) {
        return OPAL_ERR_OUT_OF_RESOURCE;
    }
    ctx.depth = (NULL != includer) ? includer->depth + 1 : 0;
    if (NULL != includer) {
        (void) opal_asprintf(&ctx.chain, "%s:%d%s%s", includer->path, include_lineno,
                             (NULL != includer->chain) ? ", included from " : "",
                             (NULL != includer->chain) ? includer->chain : "");
        ctx.ancestors = opal_argv_copy(includer->ancestors);
        if (NULL != includer->real) {
            (void) opal_argv_append_nosize(&ctx.ancestors, includer->real);
        }
    }

    /* Problems that prevent reading the file are attributed to the
       include directive that asked for it, if any */
    attribute_to = (NULL != includer) ? includer : &ctx;
    attribute_line = (NULL != includer) ? include_lineno : 0;

    if (ctx.depth > MCA_BASE_INI_MAX_INCLUDE_DEPTH) {
        char limit[64];

        snprintf(limit, sizeof(limit), "includes are nested more than %d levels deep",
                 MCA_BASE_INI_MAX_INCLUDE_DEPTH);
        ini_warn(attribute_to, attribute_line, limit, path);
        rc = OPAL_ERR_BAD_PARAM;
        goto done;
    }

    ctx.real = realpath(path, NULL);
    if (NULL == ctx.real) {
        ini_warn(attribute_to, attribute_line, strerror(errno), path);
        rc = OPAL_ERR_NOT_FOUND;
        goto done;
    }
    if (NULL != ctx.ancestors) {
        for (int i = 0; NULL != ctx.ancestors[i]; ++i) {
            if (0 == strcmp(ctx.ancestors[i], ctx.real)) {
                ini_warn(attribute_to, attribute_line,
                         "include cycle: the file is already being read", path);
                rc = OPAL_ERR_BAD_PARAM;
                goto done;
            }
        }
    }

    fp = fopen(path, "r");
    if (NULL == fp) {
        ini_warn(attribute_to, attribute_line, strerror(errno), path);
        rc = OPAL_ERR_NOT_FOUND;
        goto done;
    }
    fclose(fp);
    fp = NULL;

    INI_VERBOSE("reading %s%s%s", ctx.path, (NULL != ctx.chain) ? ", included from " : "",
                (NULL != ctx.chain) ? ctx.chain : "");

    if (OPAL_SUCCESS != opal_util_keyval_parse_ext(path, &ini_syntax, &read)) {
        ini_warn(attribute_to, attribute_line, "unable to read the file", path);
        rc = OPAL_ERR_NOT_FOUND;
        goto done;
    }

    ini_commit(&read.items, &ctx, emit);

done:
    ini_list_free(&read.items);
    free(read.section.text);
    ini_ctx_release(&ctx);
    return rc;
}

static char *ini_absolute_path(const char *path)
{
    char *absolute = NULL, *cwd;

    if (opal_path_is_absolute(path)) {
        return strdup(path);
    }

    cwd = getcwd(NULL, 0);
    if (NULL == cwd) {
        return strdup(path);
    }
    (void) opal_asprintf(&absolute, "%s" OPAL_PATH_SEP "%s", cwd, path);
    free(cwd);

    return absolute;
}

static int ini_load_one(const char *path, ini_list_t *emit)
{
    char *absolute = ini_absolute_path(path);
    int rc;

    if (NULL == absolute) {
        return OPAL_ERR_OUT_OF_RESOURCE;
    }
    rc = ini_process_file(absolute, NULL, 0, emit);
    free(absolute);

    return rc;
}

/**********************************************************************
 * public interface
 **********************************************************************/

/* Read a comma-separated list of files */
static int ini_read_list(const char *file_list, ini_list_t *emit)
{
    char **files = opal_argv_split(file_list, ',');
    int count;

    if (NULL == files) {
        return OPAL_ERR_OUT_OF_RESOURCE;
    }
    count = opal_argv_count(files);

    /* Same convention as the classic files: the entries farthest to
       the left take precedence, so read them last */
    for (int i = count - 1; i >= 0; --i) {
        char *file = ini_trim(files[i]);

        if ('\0' != file[0]) {
            (void) ini_load_one(file, emit);
        }
    }

    opal_argv_free(files);

    return OPAL_SUCCESS;
}

/* A new set of files is read: forget about the previous one */
static void ini_remember(opal_list_t *file_values)
{
    ini_list_free(&ini_program);
    ini_target = file_values;

    opal_argv_free(ini_reported);
    ini_reported = NULL;
    mca_base_ini_keys_begin_pass();
}

/* The files have been read: the parameters they set go to the list */
static void ini_finish(opal_list_t *file_values)
{
    ini_fold(&ini_program, file_values, true);
    ini_release_if_decided();
    mca_base_ini_keys_reset();
}

int mca_base_ini_load_file(const char *path, opal_list_t *file_values)
{
    int rc;

    ini_remember(file_values);
    rc = ini_load_one(path, &ini_program);
    ini_finish(file_values);

    return rc;
}

int mca_base_ini_load_files(const char *file_list, opal_list_t *file_values)
{
    int rc;

    ini_remember(file_values);
    rc = ini_read_list(file_list, &ini_program);
    ini_finish(file_values);

    return rc;
}

/**********************************************************************
 * the keys that are learned later: deciding the pending sections
 **********************************************************************/

static mca_base_var_file_value_t *ini_find_value(opal_list_t *file_values, const char *name)
{
    mca_base_var_file_value_t *fv;

    OPAL_LIST_FOREACH (fv, file_values, mca_base_var_file_value_t) {
        if (0 == strcmp(name, fv->mbvfv_var)) {
            return fv;
        }
    }
    return NULL;
}

static bool ini_string_equal(const char *first, const char *second)
{
    if (NULL == first || NULL == second) {
        return first == second;
    }
    return 0 == strcmp(first, second);
}

/* Is it the same line of the same file, in the same context? */
static bool ini_same_origin(const mca_base_var_file_value_t *first,
                            const mca_base_var_file_value_t *second)
{
    return first->mbvfv_lineno == second->mbvfv_lineno
           && ini_string_equal(first->mbvfv_file, second->mbvfv_file)
           && ini_string_equal(first->mbvfv_value, second->mbvfv_value)
           && ini_string_equal(first->mbvfv_section, second->mbvfv_section)
           && ini_string_equal(first->mbvfv_included_from, second->mbvfv_included_from);
}

/* Give "to" the content of "from" (the name of the parameter stays) */
static void ini_copy_origin(mca_base_var_file_value_t *to, const mca_base_var_file_value_t *from)
{
    free(to->mbvfv_value);
    free(to->mbvfv_section);
    free(to->mbvfv_included_from);

    to->mbvfv_value = (NULL != from->mbvfv_value) ? strdup(from->mbvfv_value) : NULL;
    /* The file names are interned: they are never freed */
    to->mbvfv_file = from->mbvfv_file;
    to->mbvfv_lineno = from->mbvfv_lineno;
    to->mbvfv_section = (NULL != from->mbvfv_section) ? strdup(from->mbvfv_section) : NULL;
    to->mbvfv_section_lineno = from->mbvfv_section_lineno;
    to->mbvfv_included_from = (NULL != from->mbvfv_included_from)
                                  ? strdup(from->mbvfv_included_from)
                                  : NULL;
}

/*
 * Has the parameter been registered already (so that it has read its
 * value)?  *user_set tells whether the user gave its value on the
 * command line or in the environment (or the program set it): that
 * value wins over any file, and nothing is wrong if a section that
 * became true late sets the parameter.
 */
static bool ini_var_is_registered(const char *name, bool *user_set)
{
    const mca_base_var_t *var = NULL;
    int index;

    *user_set = false;
    if (!mca_base_var_initialized || OPAL_SUCCESS != mca_base_var_find_by_name(name, &index)) {
        return false;
    }
    if (OPAL_SUCCESS == mca_base_var_get(index, &var) && NULL != var) {
        *user_set = MCA_BASE_VAR_SOURCE_DEFAULT != var->mbv_source
                    && MCA_BASE_VAR_SOURCE_FILE != var->mbv_source;
    }
    return true;
}

/*
 * Make the list of parameters the one that "fresh", the result of
 * reading all the files with the keys known now, describes.
 *
 * Only what the new keys made possible differs: the entries that
 * are the same are left alone.  The entries of the parameters that
 * have been registered are not touched either, as these parameters
 * have taken their value already.
 *
 * Returns the number of parameters that were added or changed.
 */
static int ini_apply(opal_list_t *fresh)
{
    mca_base_var_file_value_t *fv, *existing;
    int changed = 0;
    bool user_set;

    OPAL_LIST_FOREACH (fv, fresh, mca_base_var_file_value_t) {
        existing = ini_find_value(ini_target, fv->mbvfv_var);
        if (NULL != existing && ini_same_origin(existing, fv)) {
            continue;
        }

        if (ini_var_is_registered(fv->mbvfv_var, &user_set)) {
            if (user_set) {
                /* What the user asked for wins over the files */
                INI_VERBOSE("%s:%d: %s is not set: the user gave a value", fv->mbvfv_file,
                            fv->mbvfv_lineno, fv->mbvfv_var);
            } else if (!ini_already_reported(fv->mbvfv_file, fv->mbvfv_lineno, "too late")) {
                ini_report(fv->mbvfv_file, fv->mbvfv_lineno, fv->mbvfv_included_from,
                           "the parameter was already registered when this section became "
                           "applicable, so its value is ignored: a parameter that is registered "
                           "early can only depend on keys that are registered early (see the "
                           "documentation of the INI files)",
                           fv->mbvfv_var);
            }
            continue;
        }

        if (NULL == existing) {
            existing = OBJ_NEW(mca_base_var_file_value_t);
            if (NULL == existing) {
                continue;
            }
            existing->mbvfv_var = strdup(fv->mbvfv_var);
            opal_list_append(ini_target, &existing->super);
        }
        ini_copy_origin(existing, fv);
        INI_VERBOSE("%s:%d: %s = %s (section %s)", fv->mbvfv_file, fv->mbvfv_lineno,
                           fv->mbvfv_var, (NULL != fv->mbvfv_value) ? fv->mbvfv_value : "",
                           (NULL != fv->mbvfv_section) ? fv->mbvfv_section : "(none)");
        ++changed;
    }

    return changed;
}

/*
 * Decide the pending sections whose conditions are decided by the keys
 * that were registered since the last time.  The program is rebuilt:
 * the sections that are false are dropped, the ones that are true are
 * replaced by what they contain (which can hold pending sections of
 * included files), and the others stay.
 */
static void ini_decide_pending(void)
{
    ini_list_t rebuilt = {NULL, NULL};
    ini_item_t *item = ini_program.head, *next;

    ini_program.head = ini_program.tail = NULL;
    for (; NULL != item; item = next) {
        ini_section_t section;

        next = item->next;
        item->next = NULL;
        if (INI_ITEM_PENDING != item->kind) {
            ini_list_append(&rebuilt, item);
            continue;
        }

        memset(&section, 0, sizeof(section));
        ini_parse_header(&item->ctx, item->header, item->lineno, &section);
        if (section.valid && section.pending) {
            ini_list_append(&rebuilt, item);
        } else {
            if (section.valid && section.active) {
                ini_list_t body = {item->body_head, item->body_tail};

                item->body_head = item->body_tail = NULL;
                ini_commit(&body, &item->ctx, &rebuilt);
            }
            ini_item_free(item);
        }
        free(section.text);
    }
    ini_program = rebuilt;
}

void mca_base_ini_keys_publish(void)
{
    opal_list_t fresh;
    opal_list_item_t *item;
    int changed;

    /* Nothing waits, or the keys that were registered are not the ones
       that are waited for: nothing can be decided */
    if (NULL == ini_program.head || NULL == ini_target || !mca_base_ini_keys_take_changed()) {
        return;
    }

    mca_base_ini_keys_begin_pass();
    ini_decide_pending();

    OBJ_CONSTRUCT(&fresh, opal_list_t);
    ini_fold(&ini_program, &fresh, false);
    changed = ini_apply(&fresh);

    while (NULL != (item = opal_list_remove_first(&fresh))) {
        OBJ_RELEASE(item);
    }
    OBJ_DESTRUCT(&fresh);

    ini_release_if_decided();

    INI_VERBOSE("new keys were registered: %d parameter(s) set", changed);
}

void mca_base_ini_finalize(void)
{
    ini_list_free(&ini_program);
    ini_target = NULL;
    opal_argv_free(ini_reported);
    ini_reported = NULL;
    mca_base_ini_keys_finalize();
}

int mca_base_ini_warning_count(void)
{
    return ini_warning_count;
}

int mca_base_ini_init(opal_list_t *file_values)
{
    int ret;

    mca_base_ini_files = NULL;
    ret = mca_base_var_register("opal", "mca", "base", "param_ini_files",
                                "Comma-separated list of MCA parameter files in INI format, "
                                "whose sections can be made conditional on the machine "
                                "(see the documentation for the syntax)",
                                MCA_BASE_VAR_TYPE_STRING, NULL, 0, 0, OPAL_INFO_LVL_2,
                                MCA_BASE_VAR_SCOPE_READONLY, &mca_base_ini_files);
    if (0 > ret) {
        return ret;
    }

    mca_base_ini_verbose = 0;
    ret = mca_base_var_register("opal", "mca", "base", "ini_verbose",
                                "Verbosity of the reading of the INI MCA parameter files: 0 "
                                "(silent, only report problems) or 1 (report the sections that "
                                "are used or skipped, the files that are included and the "
                                "parameters that are set, with their file and line)",
                                MCA_BASE_VAR_TYPE_INT, NULL, 0, 0, OPAL_INFO_LVL_3,
                                MCA_BASE_VAR_SCOPE_READONLY, &mca_base_ini_verbose);
    if (0 > ret) {
        return ret;
    }

    if (NULL != mca_base_ini_files && '\0' != mca_base_ini_files[0]) {
        (void) mca_base_ini_load_files(mca_base_ini_files, file_values);
    }

    return OPAL_SUCCESS;
}
