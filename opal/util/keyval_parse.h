/* -*- Mode: C; c-basic-offset:4 ; indent-tabs-mode:nil -*- */
/*
 * Copyright (c) 2004-2005 The Trustees of Indiana University and Indiana
 *                         University Research and Technology
 *                         Corporation.  All rights reserved.
 * Copyright (c) 2004-2005 The University of Tennessee and The University
 *                         of Tennessee Research Foundation.  All rights
 *                         reserved.
 * Copyright (c) 2004-2005 High Performance Computing Center Stuttgart,
 *                         University of Stuttgart.  All rights reserved.
 * Copyright (c) 2004-2005 The Regents of the University of California.
 *                         All rights reserved.
 * Copyright (c) 2018      Triad National Security, LLC. All rights
 *                         reserved.
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 * SPDX-License-Identifier: BSD-3-Clause-Open-MPI
 */

/** @file */

#ifndef OPAL_UTIL_KEYVAL_PARSE_H
#define OPAL_UTIL_KEYVAL_PARSE_H

#include "opal_config.h"

BEGIN_C_DECLS

extern int opal_util_keyval_parse_lineno;

/**
 * Callback triggered for each key = value pair
 *
 * Callback triggered from opal_util_keyval_parse for each key = value
 * pair.  Both key and value will be pointers into static buffers.
 * The buffers must not be free()ed and contents may be overwritten
 * immediately after the callback returns.
 */
typedef void (*opal_keyval_parse_fn_t)(const char *key, const char *value);

/**
 * Parse \c filename, made up of key = value pairs.
 *
 * Parse \c filename, made up of key = value pairs.  For each line
 * that appears to contain a key = value pair, \c callback will be
 * called exactly once.  In a multithreaded context, calls to
 * opal_util_keyval_parse() will serialize multiple calls.
 */
OPAL_DECLSPEC int opal_util_keyval_parse(const char *filename, opal_keyval_parse_fn_t callback);

/**
 * The callbacks of opal_util_keyval_parse_ext(): files that extend the
 * key = value format with sections.  The strings are only valid during
 * the call.  Entries are called in the order of the file.
 */
typedef struct opal_keyval_parse_ext_t {
    /** A "key = value" or "-mca key value" line.  \c value is NULL if
        the line has no value.  \c lineno is the line where the entry
        starts. */
    void (*keyval)(const char *key, const char *value, int lineno, void *context);
    /** A section header, "[...]", as written (including the brackets
        and anything that follows them on the line). */
    void (*section)(const char *header, int lineno, void *context);
    /** A line that cannot be understood.  \c text is what was being
        read when the problem was found.  The rest of the line is
        skipped. */
    void (*error)(const char *reason, const char *text, int lineno, void *context);
} opal_keyval_parse_ext_t;

/**
 * Parse \c filename like opal_util_keyval_parse() does, with the same
 * syntax (comments, "-mca" lines, quoting of values), plus section
 * headers: a line that starts with "[".  Environment variable lines
 * ("-x") are not accepted.
 *
 * Unlike opal_util_keyval_parse(), problems are given to the \c error
 * callback (instead of being printed) and the parsing resumes at the
 * next line.  Nothing is called back while the file is being opened:
 * returns OPAL_ERR_NOT_FOUND if it cannot be.
 *
 * The parser is not reentrant: the callbacks must not parse files.
 */
OPAL_DECLSPEC int opal_util_keyval_parse_ext(const char *filename,
                                             const opal_keyval_parse_ext_t *callbacks,
                                             void *context);

OPAL_DECLSPEC int opal_util_keyval_parse_init(void);

OPAL_DECLSPEC int opal_util_keyval_save_internal_envars(opal_keyval_parse_fn_t callback);

END_C_DECLS

#endif
