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
 * Unit tests for the conditional INI MCA parameter files
 * (opal/mca/base/mca_base_ini.c and mca_base_ini_keys.c).
 *
 * The conditions are evaluated on the machine running the test, so the
 * tests build their conditions from what the key lookup reports for
 * this machine (or from environment variables that the test sets).
 *
 * The problems found in the files are reported to the user with
 * opal_show_help(), so the "expected" warnings of the negative tests
 * show up on stderr; they are also counted, which is what is checked.
 */

#include "opal_config.h"

#include "support.h"

#include <errno.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
#include <unistd.h>

#include "opal/class/opal_list.h"
#include "opal/constants.h"
#include "opal/mca/base/mca_base_ini.h"
#include "opal/mca/base/mca_base_var.h"
#include "opal/mca/base/mca_base_vari.h"
#include "opal/runtime/opal.h"

#define MAX_CREATED 512

static char test_dir[64];
static char *created_files[MAX_CREATED];
static int num_created_files = 0;
static char *created_dirs[MAX_CREATED];
static int num_created_dirs = 0;

static char machine[64];
static char os_name[64];

/* ------------------------------------------------------------------ */
/* helpers                                                             */
/* ------------------------------------------------------------------ */

static char *path_in_test_dir(const char *relative)
{
    char *path;

    if (0 > asprintf(&path, "%s/%s", test_dir, relative)) {
        return NULL;
    }
    return path;
}

static void make_directory(const char *relative)
{
    char *path = path_in_test_dir(relative);

    if (NULL != path && 0 == mkdir(path, 0700) && num_created_dirs < MAX_CREATED) {
        created_dirs[num_created_dirs++] = path;
    } else if (NULL != path) {
        free(path);
    }
}

/* Write a file in the test directory; returns its (malloc'ed) path */
static char *write_file(const char *relative, const char *content)
{
    char *path = path_in_test_dir(relative);
    FILE *fp;

    if (NULL == path) {
        return NULL;
    }
    fp = fopen(path, "w");
    if (NULL == fp) {
        test_failure("could not create a test file");
        free(path);
        return NULL;
    }
    fputs(content, fp);
    fclose(fp);
    if (num_created_files < MAX_CREATED) {
        created_files[num_created_files++] = strdup(path);
    }
    return path;
}

static void cleanup_files(void)
{
    for (int i = 0; i < num_created_files; ++i) {
        unlink(created_files[i]);
        free(created_files[i]);
    }
    num_created_files = 0;
    for (int i = num_created_dirs - 1; i >= 0; --i) {
        rmdir(created_dirs[i]);
        free(created_dirs[i]);
    }
    num_created_dirs = 0;
    rmdir(test_dir);
}

static mca_base_var_file_value_t *find_value(opal_list_t *list, const char *name)
{
    mca_base_var_file_value_t *fv;

    OPAL_LIST_FOREACH (fv, list, mca_base_var_file_value_t) {
        if (0 == strcmp(fv->mbvfv_var, name)) {
            return fv;
        }
    }
    return NULL;
}

static bool value_is(opal_list_t *list, const char *name, const char *expected)
{
    mca_base_var_file_value_t *fv = find_value(list, name);

    if (NULL == fv) {
        return false;
    }
    if (NULL == expected || NULL == fv->mbvfv_value) {
        return expected == fv->mbvfv_value;
    }
    return 0 == strcmp(expected, fv->mbvfv_value);
}

static bool is_set(opal_list_t *list, const char *name)
{
    return NULL != find_value(list, name);
}

static void clear_list(opal_list_t *list)
{
    opal_list_item_t *item;

    while (NULL != (item = opal_list_remove_first(list))) {
        OBJ_RELEASE(item);
    }
}

/* Load a file into an empty list; returns the number of warnings issued */
static int load(const char *path, opal_list_t *list)
{
    int before = mca_base_ini_warning_count();

    (void) mca_base_ini_load_file(path, list);
    return mca_base_ini_warning_count() - before;
}

static bool ends_with(const char *str, const char *suffix)
{
    size_t str_len, suffix_len;

    if (NULL == str) {
        return false;
    }
    str_len = strlen(str);
    suffix_len = strlen(suffix);
    return str_len >= suffix_len && 0 == strcmp(str + str_len - suffix_len, suffix);
}

/* ------------------------------------------------------------------ */
/* keys                                                                */
/* ------------------------------------------------------------------ */

static void test_keys(void)
{
    mca_base_ini_key_type_t type;
    const char *string_value = NULL;
    long long number_value = 0;
    int rc;

    mca_base_ini_keys_reset();

    rc = mca_base_ini_key_get("machine", &type, &string_value, NULL);
    test_verify("keys: machine is available", OPAL_SUCCESS == rc && NULL != string_value);
    test_verify("keys: machine is a string", MCA_BASE_INI_KEY_STRING == type);
    if (NULL != string_value) {
        snprintf(machine, sizeof(machine), "%s", string_value);
    }

    rc = mca_base_ini_key_get("os", NULL, &string_value, NULL);
    test_verify("keys: os is available", OPAL_SUCCESS == rc && NULL != string_value);
    if (NULL != string_value) {
        snprintf(os_name, sizeof(os_name), "%s", string_value);
    }

    rc = mca_base_ini_key_get("cpu_vendor", NULL, &string_value, NULL);
    test_verify("keys: cpu_vendor is always available", OPAL_SUCCESS == rc);
    test_verify("keys: arch no longer exists",
                OPAL_ERR_BAD_PARAM == mca_base_ini_key_get("arch", NULL, NULL, NULL));

    /* The identification of the CPU: the family exists on x86 only, the
       vendor of an Arm CPU is the implementer, as hexadecimal text.  The
       MIDR_EL1 register of an Arm CPU cannot be read everywhere (e.g., not
       on macOS), the vendor is then unknown and there is no model. */
    {
        bool have_family = OPAL_SUCCESS
                           == mca_base_ini_key_get("cpu_family", NULL, NULL, &number_value);
        bool have_model = OPAL_SUCCESS
                          == mca_base_ini_key_get("cpu_model", NULL, NULL, &number_value);

        test_verify("keys: the old cpu keys are gone",
                    OPAL_ERR_BAD_PARAM == mca_base_ini_key_get("cpu_stepping", NULL, NULL, NULL)
                        && OPAL_ERR_BAD_PARAM
                               == mca_base_ini_key_get("cpu_implementer", NULL, NULL, NULL)
                        && OPAL_ERR_BAD_PARAM
                               == mca_base_ini_key_get("cpu_part", NULL, NULL, NULL));
        if (0 == strcmp("x86_64", machine)) {
            test_verify("keys: x86 cpu identification", have_family && have_model);
        } else if (0 == strcmp("aarch64", machine)) {
            test_verify("keys: Arm cpu identification",
                        !have_family && NULL != string_value
                            && (have_model ? 0 == strncmp("0x", string_value, 2)
                                           : 0 == strcmp("unknown", string_value)));
        }
    }

    rc = mca_base_ini_key_get("launcher", NULL, &string_value, NULL);
    test_verify("keys: launcher is always available", OPAL_SUCCESS == rc);

    rc = mca_base_ini_key_get("host", NULL, &string_value, NULL);
    test_verify("keys: host is available", OPAL_SUCCESS == rc);

    rc = mca_base_ini_key_get("no_such_key", NULL, NULL, NULL);
    test_verify("keys: unknown key", OPAL_ERR_BAD_PARAM == rc);
    rc = mca_base_ini_key_get("env.", NULL, NULL, NULL);
    test_verify("keys: env. without a name is unknown", OPAL_ERR_BAD_PARAM == rc);
    rc = mca_base_ini_key_get(NULL, NULL, NULL, NULL);
    test_verify("keys: NULL key", OPAL_ERR_BAD_PARAM == rc);

    unsetenv("OMPI_COMM_WORLD_LOCAL_SIZE");
    unsetenv("OMPI_COMM_WORLD_SIZE");
    mca_base_ini_keys_reset();
    rc = mca_base_ini_key_get("ppn", &type, NULL, &number_value);
    test_verify("keys: ppn is not known yet outside of a job", OPAL_ERR_NOT_AVAILABLE == rc);
    test_verify("keys: ppn is numeric", MCA_BASE_INI_KEY_NUMBER == type);

    setenv("OMPI_COMM_WORLD_LOCAL_SIZE", "16", 1);
    setenv("OMPI_COMM_WORLD_SIZE", "64", 1);
    mca_base_ini_keys_reset();
    rc = mca_base_ini_key_get("ppn", NULL, NULL, &number_value);
    test_verify("keys: ppn", OPAL_SUCCESS == rc && 16 == number_value);
    rc = mca_base_ini_key_get("job_size", NULL, NULL, &number_value);
    test_verify("keys: job_size", OPAL_SUCCESS == rc && 64 == number_value);

    setenv("OMPI_COMM_WORLD_LOCAL_SIZE", "garbage", 1);
    mca_base_ini_keys_reset();
    rc = mca_base_ini_key_get("ppn", NULL, NULL, &number_value);
    test_verify("keys: a bad ppn is not known", OPAL_ERR_NOT_AVAILABLE == rc);

    setenv("MCA_INI_TEST_VAR", "hello", 1);
    rc = mca_base_ini_key_get("env.MCA_INI_TEST_VAR", NULL, &string_value, NULL);
    test_verify("keys: env.NAME", OPAL_SUCCESS == rc && 0 == strcmp("hello", string_value));
    unsetenv("MCA_INI_TEST_VAR");
    rc = mca_base_ini_key_get("env.MCA_INI_TEST_VAR", NULL, &string_value, NULL);
    test_verify("keys: unset env.NAME is not available", OPAL_ERR_NOT_FOUND == rc);

    unsetenv("OMPI_COMM_WORLD_LOCAL_SIZE");
    unsetenv("OMPI_COMM_WORLD_SIZE");
    mca_base_ini_keys_reset();
}

/* ------------------------------------------------------------------ */
/* sections and conditions                                             */
/* ------------------------------------------------------------------ */

static void test_basic_conditions(void)
{
    opal_list_t list;
    char content[4096];
    char *path;
    int warnings;

    snprintf(content, sizeof(content),
             "# a comment\n"
             "// another comment\n"
             "always = yes\n"
             "quoted = \"two words\"\n"
             "single = 'x y'\n"
             "empty =\n"
             "\n"
             "[machine == %s]\n"
             "machine_eq = yes\n"
             "\n"
             "[machine != %s]\n"
             "machine_ne = yes\n"
             "\n"
             "[machine == nonesuch, %s]\n"
             "machine_list = yes\n"
             "\n"
             "[machine == nonesuch*]\n"
             "machine_glob_no = yes\n"
             "\n"
             "[machine == %.1s*]\n"
             "machine_glob = yes\n"
             "\n"
             "[os == %s && machine == %s]\n"
             "and_true = yes\n"
             "\n"
             "[os == %s && machine == nonesuch]\n"
             "and_false = yes\n"
             "\n"
             "  [  machine   ==   %s  ]  \n"
             "spaces = yes\n"
             "\n"
             "[host == *]\n"
             "host_glob = yes\n"
             "\n"
             "[launcher == none, slurm, pbs, lsf, flux, sge]\n"
             "launcher = yes\n"
             "\n"
             "[cpu_vendor != nonesuch]\n"
             "cpu_ne = yes\n",
             machine, machine, machine, machine, os_name, machine, os_name, machine);

    path = write_file("basic.ini", content);
    OBJ_CONSTRUCT(&list, opal_list_t);
    warnings = load(path, &list);

    test_verify("basic: no warnings", 0 == warnings);
    test_verify("basic: unconditional line", value_is(&list, "always", "yes"));
    test_verify("basic: quotes are part of the value, as in the .conf files",
                value_is(&list, "quoted", "\"two words\"") && value_is(&list, "single", "'x y'"));
    test_verify("basic: empty value is NULL", value_is(&list, "empty", NULL));
    test_verify("basic: == true", value_is(&list, "machine_eq", "yes"));
    test_verify("basic: != false", !is_set(&list, "machine_ne"));
    test_verify("basic: value list", value_is(&list, "machine_list", "yes"));
    test_verify("basic: glob false", !is_set(&list, "machine_glob_no"));
    test_verify("basic: glob true", value_is(&list, "machine_glob", "yes"));
    test_verify("basic: && true", value_is(&list, "and_true", "yes"));
    test_verify("basic: && false", !is_set(&list, "and_false"));
    test_verify("basic: spaces are ignored", value_is(&list, "spaces", "yes"));
    test_verify("basic: host glob", value_is(&list, "host_glob", "yes"));
    test_verify("basic: launcher", value_is(&list, "launcher", "yes"));
    test_verify("basic: cpu_vendor !=", value_is(&list, "cpu_ne", "yes"));

    clear_list(&list);
    OBJ_DESTRUCT(&list);
    free(path);
}

static void test_numeric_conditions(void)
{
    opal_list_t list;
    char *path;
    int warnings;
    const char *content =
        "[ppn >= 16]\nge = yes\n"
        "[ppn > 16]\ngt = yes\n"
        "[ppn <= 16]\nle = yes\n"
        "[ppn < 16]\nlt = yes\n"
        "[ppn == 16]\neq = yes\n"
        "[ppn != 16]\nne = yes\n"
        "[ppn == 8, 16, 32]\nlist = yes\n"
        "[ppn != 8, 32]\nnotlist = yes\n"
        "[ppn >= 0x10]\nhex = yes\n"
        "[ppn >= 16 && job_size < 100]\nand_true = yes\n"
        "[ppn >= 16 && job_size < 64]\nand_false = yes\n"
        "[job_size == 64]\njob = yes\n";

    path = write_file("numeric.ini", content);

    setenv("OMPI_COMM_WORLD_LOCAL_SIZE", "16", 1);
    setenv("OMPI_COMM_WORLD_SIZE", "64", 1);
    OBJ_CONSTRUCT(&list, opal_list_t);
    warnings = load(path, &list);
    test_verify("numeric: no warnings", 0 == warnings);
    test_verify("numeric: >=", is_set(&list, "ge"));
    test_verify("numeric: >", !is_set(&list, "gt"));
    test_verify("numeric: <=", is_set(&list, "le"));
    test_verify("numeric: <", !is_set(&list, "lt"));
    test_verify("numeric: ==", is_set(&list, "eq"));
    test_verify("numeric: !=", !is_set(&list, "ne"));
    test_verify("numeric: == list", is_set(&list, "list"));
    test_verify("numeric: != list", is_set(&list, "notlist"));
    test_verify("numeric: hexadecimal", is_set(&list, "hex"));
    test_verify("numeric: && true", is_set(&list, "and_true"));
    test_verify("numeric: && false", !is_set(&list, "and_false"));
    test_verify("numeric: job_size", is_set(&list, "job"));
    clear_list(&list);

    /* Outside of a job the keys have no value: every condition is false,
       including the negative ones */
    unsetenv("OMPI_COMM_WORLD_LOCAL_SIZE");
    unsetenv("OMPI_COMM_WORLD_SIZE");
    warnings = load(path, &list);
    test_verify("numeric: unavailable key, no warnings", 0 == warnings);
    test_verify("numeric: unavailable key makes >= false", !is_set(&list, "ge"));
    test_verify("numeric: unavailable key makes != false", !is_set(&list, "ne"));
    test_verify("numeric: unavailable key makes != list false", !is_set(&list, "notlist"));
    test_verify("numeric: nothing was set", 0 == opal_list_get_size(&list));

    clear_list(&list);
    OBJ_DESTRUCT(&list);
    free(path);
}

static void test_env_conditions(void)
{
    opal_list_t list;
    char *path;
    int warnings;
    const char *content =
        "[env.MCA_INI_TEST_VAR == hel*]\nglob = yes\n"
        "[env.MCA_INI_TEST_VAR == other]\nother = yes\n"
        "[env.MCA_INI_TEST_VAR != other]\nnot_other = yes\n"
        "[env.MCA_INI_TEST_UNSET == x]\nunset_eq = yes\n"
        "[env.MCA_INI_TEST_UNSET != x]\nunset_ne = yes\n";

    path = write_file("env.ini", content);
    setenv("MCA_INI_TEST_VAR", "hello", 1);
    unsetenv("MCA_INI_TEST_UNSET");

    OBJ_CONSTRUCT(&list, opal_list_t);
    warnings = load(path, &list);
    test_verify("env: no warnings", 0 == warnings);
    test_verify("env: glob", is_set(&list, "glob"));
    test_verify("env: other value", !is_set(&list, "other"));
    test_verify("env: !=", is_set(&list, "not_other"));
    test_verify("env: unset == is false", !is_set(&list, "unset_eq"));
    test_verify("env: unset != is false", !is_set(&list, "unset_ne"));

    clear_list(&list);
    OBJ_DESTRUCT(&list);
    free(path);
    unsetenv("MCA_INI_TEST_VAR");
}

static void test_errors(void)
{
    opal_list_t list;
    char *path;
    int warnings;

    OBJ_CONSTRUCT(&list, opal_list_t);

    path = write_file("e_unknown_key.ini",
                      "[nonesuch == 1]\nx = 1\n[nonesuch != 1]\nx2 = 1\n[machine == *]\ny = 1\n");
    warnings = load(path, &list);
    test_verify("errors: an unknown key is not an error", 0 == warnings);
    test_verify("errors: a condition on an unknown key is false, whatever the operator",
                !is_set(&list, "x") && !is_set(&list, "x2"));
    test_verify("errors: reading continues after a section with an unknown key",
                is_set(&list, "y"));
    clear_list(&list);
    free(path);

    path = write_file("e_bad_op.ini", "[machine < x86]\na = 1\n[ppn =~ 3]\nb = 1\n[machine = x]\nc = 1\n"
                      "[ppn &= 3]\nd = 1\n[nic < x]\ne = 1\n");
    warnings = load(path, &list);
    test_verify("errors: bad operators", 5 == warnings);
    test_verify("errors: nothing set by bad sections",
                !is_set(&list, "a") && !is_set(&list, "b") && !is_set(&list, "c")
                    && !is_set(&list, "d") && !is_set(&list, "e"));
    clear_list(&list);
    free(path);

    path = write_file("e_bad_number.ini", "[cpu_family >= many]\na = 1\n[cpu_family >= 1, 2]\nb = 1\n");
    warnings = load(path, &list);
    test_verify("errors: non-numeric value and list with an ordered operator", 2 == warnings);
    clear_list(&list);
    free(path);

    path = write_file("e_syntax.ini",
                      "[machine == x\nx = 1\n"           /* no closing bracket */
                      "[]\ny = 1\n"                      /* empty */
                      "[machine == x &&]\nz = 1\n"       /* empty condition */
                      "[machine]\nw = 1\n"               /* no operator */
                      "no equal sign\n"                  /* not an assignment */
                      "bad name = 1\n"                   /* invalid name */
                      "= 1\n"                            /* no name */
                      "[machine == *]\nok = 1\n");
    warnings = load(path, &list);
    test_verify("errors: syntax errors are all reported", 7 == warnings);
    test_verify("errors: valid content after errors is read", is_set(&list, "ok"));
    test_verify("errors: invalid sections set nothing",
                !is_set(&list, "x") && !is_set(&list, "y") && !is_set(&list, "z")
                    && !is_set(&list, "w"));
    clear_list(&list);
    free(path);

    path = write_file("e_include_mix.ini",
                      "[include || machine == *]\npath = nothing\n"
                      "[include && include]\npath = nothing\n"
                      "[include]\nnot_path = 1\n");
    warnings = load(path, &list);
    test_verify("errors: bad include headers and keys", 3 == warnings);
    clear_list(&list);
    free(path);

    path = write_file("e_reserved.ini",
                      "mca_base_param_ini_files = /nonexistent\nmca_base_ini_verbose = 3\nok = 1\n");
    warnings = load(path, &list);
    test_verify("errors: reserved parameters", 2 == warnings);
    test_verify("errors: reserved parameters are not stored",
                !is_set(&list, "mca_base_param_ini_files") && !is_set(&list, "mca_base_ini_verbose")
                    && is_set(&list, "ok"));
    clear_list(&list);
    free(path);

    path = path_in_test_dir("does_not_exist.ini");
    warnings = load(path, &list);
    test_verify("errors: a missing file warns", 1 == warnings);
    test_verify("errors: a missing file sets nothing", 0 == opal_list_get_size(&list));
    free(path);

    OBJ_DESTRUCT(&list);
}

/* ------------------------------------------------------------------ */
/* the syntax of the other MCA parameter files                         */
/* ------------------------------------------------------------------ */

static void test_shared_syntax(void)
{
    opal_list_t list;
    mca_base_var_file_value_t *fv;
    char *path;
    int warnings;

    OBJ_CONSTRUCT(&list, opal_list_t);

    path = write_file("syntax.ini",
                      "-mca syntax_first 1\n"                    /* 1 */
                      "[machine == *]\n"                         /* 2 */
                      "--mca syntax_second 2\n"                  /* 3 */
                      "/* a block comment\n"                     /* 4 */
                      "   over two lines */\n"                   /* 5 */
                      "// another kind of comment\n"             /* 6 */
                      "syntax_third=3\n"                         /* 7 */
                      "-x SYNTAX_ENV=1\n"                        /* 8 */
                      "syntax_after_env = 4\n"                   /* 9 */
                      "this is not valid\n"                      /* 10 */
                      "syntax_after_error = 5\n"                 /* 11 */
                      "syntax_empty =\n"                         /* 12 */
                      "syntax_last = 6");                        /* no end of line */
    warnings = load(path, &list);
    test_verify("syntax: exactly the two bad lines are reported", 2 == warnings);
    test_verify("syntax: -mca lines are accepted",
                value_is(&list, "syntax_first", "1") && value_is(&list, "syntax_second", "2"));
    fv = find_value(&list, "syntax_second");
    test_verify("syntax: ... inside of a section, with the line and the section",
                NULL != fv && 3 == fv->mbvfv_lineno && 2 == fv->mbvfv_section_lineno);
    test_verify("syntax: comments are the ones of the other files", value_is(&list, "syntax_third", "3"));
    test_verify("syntax: reading resumes after a line that is not valid",
                value_is(&list, "syntax_after_env", "4")
                    && value_is(&list, "syntax_after_error", "5"));
    test_verify("syntax: an empty value", value_is(&list, "syntax_empty", NULL));
    test_verify("syntax: the last line does not need an end of line",
                value_is(&list, "syntax_last", "6"));
    fv = find_value(&list, "syntax_last");
    test_verify("syntax: ... and its line is right", NULL != fv && 13 == fv->mbvfv_lineno);
    clear_list(&list);
    free(path);

    /* A header can contain brackets, and text after the header is part of it */
    path = write_file("syntax_header.ini", "   [machine == n[0-9]*, *]  \nsyntax_h = 1\n");
    warnings = load(path, &list);
    test_verify("syntax: a header can be indented and contain brackets",
                0 == warnings && is_set(&list, "syntax_h"));
    clear_list(&list);
    free(path);

    path = write_file("syntax_open.ini", "[machine == *\nsyntax_o = 1\nsyntax_p = 2\n");
    warnings = load(path, &list);
    test_verify("syntax: a header without its closing bracket is reported once and the "
                "section is ignored",
                1 == warnings && !is_set(&list, "syntax_o") && !is_set(&list, "syntax_p"));
    clear_list(&list);
    free(path);

    OBJ_DESTRUCT(&list);
}

/* ------------------------------------------------------------------ */
/* precedence and provenance                                           */
/* ------------------------------------------------------------------ */

static void test_precedence_and_provenance(void)
{
    opal_list_t list;
    mca_base_var_file_value_t *fv;
    char content[1024], *path, *path_a, *path_b, *files;
    int warnings;

    snprintf(content, sizeof(content),
             "dup = first\n"                         /* line 1 */
             "plain = p\n"                           /* line 2 */
             "\n"                                    /* line 3 */
             "[machine == %s]\n"                     /* line 4 */
             "dup = second\n"                        /* line 5 */
             "cond = c\n"                            /* line 6 */
             "\n"                                    /* line 7 */
             "[machine != %s]\n"                     /* line 8 */
             "dup = never\n",                        /* line 9 */
             machine, machine);
    path = write_file("prov.ini", content);

    OBJ_CONSTRUCT(&list, opal_list_t);
    warnings = load(path, &list);
    test_verify("prov: no warnings", 0 == warnings);
    test_verify("prov: a later section overrides an earlier line", value_is(&list, "dup", "second"));

    fv = find_value(&list, "plain");
    test_verify("prov: plain line file", NULL != fv && 0 == strcmp(path, fv->mbvfv_file));
    test_verify("prov: plain line number", NULL != fv && 2 == fv->mbvfv_lineno);
    test_verify("prov: plain line has no section", NULL != fv && NULL == fv->mbvfv_section);
    test_verify("prov: plain line is not included", NULL != fv && NULL == fv->mbvfv_included_from);

    fv = find_value(&list, "cond");
    test_verify("prov: conditional line number", NULL != fv && 6 == fv->mbvfv_lineno);
    test_verify("prov: section line number", NULL != fv && 4 == fv->mbvfv_section_lineno);
    test_verify("prov: section text",
                NULL != fv && NULL != fv->mbvfv_section && '[' == fv->mbvfv_section[0]
                    && ends_with(fv->mbvfv_section, "]") && NULL != strstr(fv->mbvfv_section, machine));

    fv = find_value(&list, "dup");
    test_verify("prov: the winning line is reported", NULL != fv && 5 == fv->mbvfv_lineno);

    clear_list(&list);

    /* Several files: the leftmost wins */
    path_a = write_file("lr_a.ini", "who = a\nonly_a = 1\n");
    path_b = write_file("lr_b.ini", "who = b\nonly_b = 1\n");
    if (0 > asprintf(&files, "%s,%s", path_a, path_b)) {
        files = NULL;
    }
    warnings = mca_base_ini_warning_count();
    (void) mca_base_ini_load_files(files, &list);
    test_verify("lr: no warnings", warnings == mca_base_ini_warning_count());
    test_verify("lr: the leftmost file wins", value_is(&list, "who", "a"));
    test_verify("lr: the other values are all there", is_set(&list, "only_a") && is_set(&list, "only_b"));
    fv = find_value(&list, "who");
    test_verify("lr: the winning file is reported", NULL != fv && 0 == strcmp(path_a, fv->mbvfv_file));
    clear_list(&list);

    /* Blanks around the file names, empty entries */
    free(files);
    if (0 > asprintf(&files, " %s , ,%s ", path_a, path_b)) {
        files = NULL;
    }
    (void) mca_base_ini_load_files(files, &list);
    test_verify("lr: blanks and empty entries are ignored",
                warnings == mca_base_ini_warning_count() && value_is(&list, "who", "a"));
    clear_list(&list);

    free(files);
    free(path_a);
    free(path_b);
    OBJ_DESTRUCT(&list);
    free(path);
}

/* ------------------------------------------------------------------ */
/* includes                                                            */
/* ------------------------------------------------------------------ */

static void test_includes(void)
{
    opal_list_t list;
    mca_base_var_file_value_t *fv;
    char content[2048], *main_path, *path;
    int warnings;

    make_directory("inc");
    make_directory("inc/sub");

    write_file("inc/sub/10-a.ini", "who = a\nfrom_a = 1\n");
    write_file("inc/sub/20-b.ini", "who = b\nfrom_b = 1\n");
    write_file("inc/sub/not_ini.txt", "from_txt = 1\n");
    write_file("inc/other.ini", "other = 1\n");
    write_file("inc/twice.ini", "twice = 1\n");
    write_file("inc/conditional.ini",
               "inner_plain = 1\n"
               "[machine == nonesuch]\ninner_no = 1\n"
               "[machine == *]\ninner_yes = 1\n");

    snprintf(content, sizeof(content),
             "before = 1\n"                           /* line 1 */
             "who = main\n"                           /* line 2 */
             "[include]\n"                            /* line 3 */
             "path = sub/*.ini\n"                     /* line 4: relative, glob */
             "path = other.ini\n"                     /* line 5 */
             "path = missing/*.ini\n"                 /* line 6: no match, silent */
             "[include && machine == nonesuch]\n"     /* line 7 */
             "path = never.ini\n"                     /* line 8: must not be read */
             "[include && machine == %s]\n"           /* line 9 */
             "path = twice.ini\n"                     /* line 10 */
             "path = twice.ini\n"                     /* line 11: not a cycle */
             "[machine == %s]\n"                      /* line 12 */
             "include = conditional.ini\n"            /* line 13 */
             "after_include = 1\n"                    /* line 14 */
             "[machine == nonesuch]\n"
             "include = never.ini\n"
             "[machine == *]\n"
             "last = 1\n",
             machine, machine);
    main_path = write_file("inc/main.ini", content);

    OBJ_CONSTRUCT(&list, opal_list_t);
    warnings = load(main_path, &list);

    test_verify("include: no warnings (no match and skipped includes are silent)", 0 == warnings);
    test_verify("include: glob files are read", is_set(&list, "from_a") && is_set(&list, "from_b"));
    test_verify("include: glob files are read in lexical order, the last wins",
                value_is(&list, "who", "b"));
    test_verify("include: only the files that match the glob", !is_set(&list, "from_txt"));
    test_verify("include: second include line", is_set(&list, "other"));
    test_verify("include: a false condition skips the include", !is_set(&list, "never"));
    test_verify("include: the same file twice is not a cycle", is_set(&list, "twice"));
    test_verify("include: line before the include", is_set(&list, "before"));
    test_verify("include: include = key form", is_set(&list, "inner_plain"));
    test_verify("include: the included file has its own sections",
                is_set(&list, "inner_yes") && !is_set(&list, "inner_no"));
    test_verify("include: the including section is restored", is_set(&list, "after_include"));
    test_verify("include: later lines", is_set(&list, "last"));

    fv = find_value(&list, "from_a");
    test_verify("include: value reports the included file",
                NULL != fv && ends_with(fv->mbvfv_file, "/inc/sub/10-a.ini") && 2 == fv->mbvfv_lineno);
    test_verify("include: value reports where it was included from",
                NULL != fv && NULL != fv->mbvfv_included_from
                    && ends_with(fv->mbvfv_included_from, "/inc/main.ini:4"));
    fv = find_value(&list, "after_include");
    test_verify("include: lines after an include are not marked as included",
                NULL != fv && NULL == fv->mbvfv_included_from && 14 == fv->mbvfv_lineno
                    && 12 == fv->mbvfv_section_lineno);
    fv = find_value(&list, "inner_yes");
    test_verify("include: section of an included file",
                NULL != fv && NULL != fv->mbvfv_section && 4 == fv->mbvfv_section_lineno
                    && NULL != fv->mbvfv_included_from
                    && ends_with(fv->mbvfv_included_from, "/inc/main.ini:13"));

    /* A literal path that does not exist is reported; a pattern that
       does not match is not */
    clear_list(&list);
    free(main_path);
    main_path = write_file("inc/missing_literal.ini", "include = nonexistent_file.ini\ninclude = nonexistent_*.ini\n");
    warnings = load(main_path, &list);
    test_verify("include: a missing literal file warns, a missing pattern does not", 1 == warnings);
    free(main_path);

    /* include = at the top (before any section) */
    main_path = write_file("inc/top.ini", "include = other.ini\n");
    warnings = load(main_path, &list);
    test_verify("include: include = before any section", 0 == warnings && is_set(&list, "other"));
    clear_list(&list);
    free(main_path);

    /* Nested includes and the chain */
    write_file("inc/n3.ini", "deep = 1\n");
    write_file("inc/n2.ini", "x = 1\ninclude = n3.ini\n");
    main_path = write_file("inc/n1.ini", "[include]\npath = n2.ini\n");
    warnings = load(main_path, &list);
    fv = find_value(&list, "deep");
    test_verify("include: nested include", 0 == warnings && NULL != fv);
    test_verify("include: nested include chain",
                NULL != fv && NULL != fv->mbvfv_included_from
                    && NULL != strstr(fv->mbvfv_included_from, "/inc/n2.ini:2, included from ")
                    && ends_with(fv->mbvfv_included_from, "/inc/n1.ini:2"));
    clear_list(&list);
    free(main_path);

    /* ~ expansion (opal_home_directory() looks at $HOME) */
    {
        const char *home = getenv("HOME");
        char *saved = (NULL != home) ? strdup(home) : NULL;

        setenv("HOME", test_dir, 1);
        main_path = write_file("inc/tilde.ini", "include = ~/inc/other.ini\n");
        warnings = load(main_path, &list);
        test_verify("include: ~ is expanded", 0 == warnings && is_set(&list, "other"));
        clear_list(&list);
        free(main_path);
        if (NULL != saved) {
            setenv("HOME", saved, 1);
            free(saved);
        } else {
            unsetenv("HOME");
        }
    }

    /* Cycles */
    write_file("inc/cyc_b.ini", "from_b = 1\ninclude = cyc_a.ini\n");
    main_path = write_file("inc/cyc_a.ini", "from_a = 1\ninclude = cyc_b.ini\n");
    warnings = load(main_path, &list);
    test_verify("include: a cycle is reported once and broken",
                1 == warnings && is_set(&list, "from_a") && is_set(&list, "from_b"));
    clear_list(&list);
    free(main_path);

    main_path = write_file("inc/self.ini", "s = 1\ninclude = self.ini\n");
    warnings = load(main_path, &list);
    test_verify("include: a file including itself", 1 == warnings && is_set(&list, "s"));
    clear_list(&list);
    free(main_path);

    /* Depth: chain of MAX + 3 files */
    for (int i = 0; i < MCA_BASE_INI_MAX_INCLUDE_DEPTH + 3; ++i) {
        char name[64], text[128];

        snprintf(name, sizeof(name), "inc/d%d.ini", i);
        snprintf(text, sizeof(text), "level%d = 1\ninclude = d%d.ini\n", i, i + 1);
        path = write_file(name, text);
        free(path);
    }
    path = write_file("inc/d11.ini", "last = 1\n");
    free(path);
    main_path = path_in_test_dir("inc/d0.ini");
    warnings = load(main_path, &list);
    test_verify("include: too deep nesting is reported", 1 == warnings);
    {
        char name[32];
        snprintf(name, sizeof(name), "level%d", MCA_BASE_INI_MAX_INCLUDE_DEPTH);
        test_verify("include: the deepest allowed level is read", is_set(&list, name));
        snprintf(name, sizeof(name), "level%d", MCA_BASE_INI_MAX_INCLUDE_DEPTH + 1);
        test_verify("include: deeper levels are not read", !is_set(&list, name));
    }
    clear_list(&list);
    free(main_path);

    /* A pattern matching a directory skips it */
    main_path = write_file("inc/dirmatch.ini", "include = sub*\n");
    warnings = load(main_path, &list);
    test_verify("include: directories matched by the pattern are skipped", 0 == warnings);
    clear_list(&list);
    free(main_path);

    OBJ_DESTRUCT(&list);
}

/* ------------------------------------------------------------------ */
/* the registry of the keys                                            */
/* ------------------------------------------------------------------ */

static int probe_calls = 0;

static int probe_answer(void *context, const char **string_value, long long *number_value)
{
    ++probe_calls;
    if (NULL == context) {
        return OPAL_ERR_NOT_FOUND;
    }
    if (0 == strcmp("number", (const char *) context)) {
        *number_value = 42;
    } else {
        *string_value = (const char *) context;
    }
    return OPAL_SUCCESS;
}

/* Versions "major.minor": compared numerically, field by field */
static int compare_version(void *context, mca_base_ini_op_t op, const char *wanted, bool *result,
                           char *reason, size_t reason_len)
{
    unsigned int have_major = 0, have_minor = 0, want_major = 0, want_minor = 0;
    int cmp;

    *result = false;
    if (2 != sscanf(wanted, "%u.%u", &want_major, &want_minor)) {
        snprintf(reason, reason_len, "\"%s\" is not a version", wanted);
        return OPAL_ERR_BAD_PARAM;
    }
    if (2 != sscanf((const char *) context, "%u.%u", &have_major, &have_minor)) {
        return OPAL_SUCCESS;
    }
    cmp = (have_major != want_major) ? ((have_major < want_major) ? -1 : 1)
                                     : ((have_minor < want_minor) ? -1 : (have_minor > want_minor));
    switch (op) {
    case MCA_BASE_INI_OP_EQ:
        *result = 0 == cmp;
        break;
    case MCA_BASE_INI_OP_NE:
        *result = 0 != cmp;
        break;
    case MCA_BASE_INI_OP_LT:
        *result = cmp < 0;
        break;
    case MCA_BASE_INI_OP_LE:
        *result = cmp <= 0;
        break;
    case MCA_BASE_INI_OP_GT:
        *result = cmp > 0;
        break;
    case MCA_BASE_INI_OP_GE:
        *result = cmp >= 0;
        break;
    }
    return OPAL_SUCCESS;
}

static void test_registry(void)
{
    mca_base_ini_key_type_t type;
    const char *string_value = NULL;
    long long number_value = 0;
    int rc;

    unsetenv("OMPI_COMM_WORLD_LOCAL_SIZE");
    unsetenv("OMPI_COMM_WORLD_SIZE");
    mca_base_ini_finalize();

    rc = mca_base_ini_key_get("accelerator", &type, &string_value, NULL);
    test_verify("registry: a key nobody registered is unknown", OPAL_ERR_BAD_PARAM == rc);

    test_verify("registry: register a string", OPAL_SUCCESS
                                                   == mca_base_ini_key_register_string("test_name",
                                                                                       "cuda"));
    rc = mca_base_ini_key_get("test_name", &type, &string_value, NULL);
    test_verify("registry: ... and read it",
                OPAL_SUCCESS == rc && MCA_BASE_INI_KEY_STRING == type
                    && 0 == strcmp("cuda", string_value));
    test_verify("registry: register a number",
                OPAL_SUCCESS == mca_base_ini_key_register_number("test_count", 8));
    rc = mca_base_ini_key_get("test_count", &type, NULL, &number_value);
    test_verify("registry: ... and read it",
                OPAL_SUCCESS == rc && MCA_BASE_INI_KEY_NUMBER == type && 8 == number_value);

    test_verify("registry: the value of a key cannot change",
                OPAL_EXISTS == mca_base_ini_key_register_string("test_name", "rocm")
                    && OPAL_EXISTS == mca_base_ini_key_register_number("test_count", 9));
    rc = mca_base_ini_key_get("test_name", NULL, &string_value, NULL);
    test_verify("registry: ... and is still", OPAL_SUCCESS == rc && 0 == strcmp("cuda", string_value));
    test_verify("registry: the type cannot change either",
                OPAL_ERR_BAD_PARAM == mca_base_ini_key_register_number("test_name", 1)
                    && OPAL_ERR_BAD_PARAM == mca_base_ini_key_register_string("test_count", "x"));

    test_verify("registry: a key can be registered without a value",
                OPAL_SUCCESS == mca_base_ini_key_register_string("test_none", NULL));
    rc = mca_base_ini_key_get("test_none", &type, &string_value, NULL);
    test_verify("registry: ... then it is known but has no value",
                OPAL_ERR_NOT_FOUND == rc && MCA_BASE_INI_KEY_STRING == type);
    test_verify("registry: ... for good",
                OPAL_EXISTS == mca_base_ini_key_register_string("test_none", "now"));
    test_verify("registry: ... also for a number",
                OPAL_SUCCESS
                    == mca_base_ini_key_register_unavailable("test_unset", MCA_BASE_INI_KEY_NUMBER));
    rc = mca_base_ini_key_get("test_unset", &type, NULL, &number_value);
    test_verify("registry: ... of the right type",
                OPAL_ERR_NOT_FOUND == rc && MCA_BASE_INI_KEY_NUMBER == type);

    /* A key with several values */
    test_verify("registry: register a list",
                OPAL_SUCCESS == mca_base_ini_key_register_list("test_nets", "tcp,mlx5,sm"));
    rc = mca_base_ini_key_get("test_nets", &type, &string_value, NULL);
    test_verify("registry: ... and read it",
                OPAL_SUCCESS == rc && MCA_BASE_INI_KEY_LIST == type
                    && 0 == strcmp("tcp,mlx5,sm", string_value));
    {
        opal_list_t list;
        char *path = write_file("list_key.ini",
                                "[test_nets == mlx5]\nincludes = yes\n"
                                "[test_nets == ucx]\nno_ucx = yes\n"
                                "[test_nets == ucx, sm]\nany_of = yes\n"
                                "[test_nets == s*]\nglob = yes\n"
                                "[test_nets != mlx5]\nexcludes_mlx5 = yes\n"
                                "[test_nets != ucx]\nexcludes_ucx = yes\n"
                                "[test_nets != ucx, ib]\nexcludes_both = yes\n"
                                "[test_nets != ucx, sm]\nexcludes_one = yes\n"
                                "[test_nets == tcp && test_nets == sm]\nboth = yes\n"
                                "[test_nets == tcp && test_nets == ucx]\nnot_both = yes\n"
                                "[test_nets < 3]\nbad_op = yes\n");
        OBJ_CONSTRUCT(&list, opal_list_t);
        test_verify("registry: conditions on a list, only the bad one is reported",
                    1 == load(path, &list));
        test_verify("registry: \"==\" on a list is true if it includes one of the values",
                    value_is(&list, "includes", "yes") && value_is(&list, "any_of", "yes")
                        && value_is(&list, "glob", "yes") && value_is(&list, "both", "yes")
                        && !is_set(&list, "no_ucx") && !is_set(&list, "not_both"));
        test_verify("registry: \"!=\" on a list is true if it includes none of the values",
                    value_is(&list, "excludes_ucx", "yes") && value_is(&list, "excludes_both", "yes")
                        && !is_set(&list, "excludes_mlx5") && !is_set(&list, "excludes_one")
                        && !is_set(&list, "bad_op"));
        clear_list(&list);
        OBJ_DESTRUCT(&list);
        free(path);
    }

    /* A key that evaluates its own conditions: here, versions "major.minor" */
    {
        opal_list_t list;
        char *path;

        (void) mca_base_ini_key_register_string("test_version", "4.2");
        test_verify("registry: a key can have its own comparison",
                    OPAL_SUCCESS == mca_base_ini_key_set_compare("test_version", compare_version,
                                                                 (void *) "4.2")
                        && OPAL_ERR_NOT_FOUND
                               == mca_base_ini_key_set_compare("test_nonesuch", compare_version,
                                                               NULL));
        path = write_file("custom_compare.ini",
                          "[test_version >= 4.0]\nnew_enough = yes\n"
                          "[test_version >= 4.10]\nnot_that_new = yes\n"
                          "[test_version == 4.2]\nexact = yes\n"
                          "[test_version < 5]\nbad_version = yes\n");
        OBJ_CONSTRUCT(&list, opal_list_t);
        test_verify("registry: ... the function reports what it refuses",
                    1 == load(path, &list));
        test_verify("registry: ... and decides the conditions",
                    value_is(&list, "new_enough", "yes") && value_is(&list, "exact", "yes")
                        && !is_set(&list, "not_that_new") && !is_set(&list, "bad_version"));
        clear_list(&list);
        OBJ_DESTRUCT(&list);
        free(path);
        test_verify("registry: ... and the default can be restored",
                    OPAL_SUCCESS == mca_base_ini_key_set_compare("test_version", NULL, NULL));
    }

    test_verify("registry: invalid names",
                OPAL_ERR_BAD_PARAM == mca_base_ini_key_register_number(NULL, 1)
                    && OPAL_ERR_BAD_PARAM == mca_base_ini_key_register_number("", 1)
                    && OPAL_ERR_BAD_PARAM == mca_base_ini_key_register_number("a b", 1)
                    && OPAL_ERR_BAD_PARAM == mca_base_ini_key_register_number("a==b", 1)
                    && OPAL_ERR_BAD_PARAM == mca_base_ini_key_register_number("env.HOME", 1));

    /* A probe runs when the value is needed, once */
    probe_calls = 0;
    test_verify("registry: register a probe",
                OPAL_SUCCESS
                    == mca_base_ini_key_register_probe("test_probe", MCA_BASE_INI_KEY_NUMBER,
                                                       probe_answer, (void *) "number"));
    test_verify("registry: ... that is not called yet", 0 == probe_calls);
    rc = mca_base_ini_key_get("test_probe", NULL, NULL, &number_value);
    test_verify("registry: ... but when the key is read",
                OPAL_SUCCESS == rc && 42 == number_value && 1 == probe_calls);
    (void) mca_base_ini_key_get("test_probe", NULL, NULL, &number_value);
    test_verify("registry: ... and its value is kept", 1 == probe_calls);
    mca_base_ini_keys_reset();
    (void) mca_base_ini_key_get("test_probe", NULL, NULL, &number_value);
    test_verify("registry: ... until the keys are reset", 2 == probe_calls);
    test_verify("registry: a probe is needed",
                OPAL_ERR_BAD_PARAM
                    == mca_base_ini_key_register_probe("test_noprobe", MCA_BASE_INI_KEY_NUMBER,
                                                       NULL, NULL));
    (void) mca_base_ini_key_register_probe("test_probe_string", MCA_BASE_INI_KEY_STRING,
                                           probe_answer, (void *) "hello");
    rc = mca_base_ini_key_get("test_probe_string", NULL, &string_value, NULL);
    test_verify("registry: a probe can give a string",
                OPAL_SUCCESS == rc && 0 == strcmp("hello", string_value));
    (void) mca_base_ini_key_register_probe("test_probe_none", MCA_BASE_INI_KEY_STRING,
                                           probe_answer, NULL);
    rc = mca_base_ini_key_get("test_probe_none", NULL, &string_value, NULL);
    test_verify("registry: a probe can give nothing", OPAL_ERR_NOT_FOUND == rc);

    /* Registered values survive a reset, the keys of the registry can go */
    mca_base_ini_keys_reset();
    rc = mca_base_ini_key_get("test_count", NULL, NULL, &number_value);
    test_verify("registry: a registered value survives a reset", OPAL_SUCCESS == rc);
    test_verify("registry: a key can be removed",
                OPAL_SUCCESS == mca_base_ini_key_deregister("test_count")
                    && OPAL_ERR_BAD_PARAM == mca_base_ini_key_get("test_count", NULL, NULL, NULL)
                    && OPAL_ERR_NOT_FOUND == mca_base_ini_key_deregister("test_count"));

    /* ppn and job_size: the environment tells, and PMIx if it does not */
    mca_base_ini_finalize();
    rc = mca_base_ini_key_get("ppn", NULL, NULL, &number_value);
    test_verify("registry: ppn is not known yet without an environment",
                OPAL_ERR_NOT_AVAILABLE == rc);
    test_verify("registry: ... so it can be registered", OPAL_SUCCESS
                                                             == mca_base_ini_key_register_number("ppn",
                                                                                                 8));
    mca_base_ini_keys_reset();
    rc = mca_base_ini_key_get("ppn", NULL, NULL, &number_value);
    test_verify("registry: ... and is known for good", OPAL_SUCCESS == rc && 8 == number_value);

    mca_base_ini_finalize();
    setenv("OMPI_COMM_WORLD_LOCAL_SIZE", "16", 1);
    rc = mca_base_ini_key_get("ppn", NULL, NULL, &number_value);
    test_verify("registry: ppn comes from the environment",
                OPAL_SUCCESS == rc && 16 == number_value);
    test_verify("registry: ... and pmix cannot change it",
                OPAL_EXISTS == mca_base_ini_key_register_number("ppn", 8));
    unsetenv("OMPI_COMM_WORLD_LOCAL_SIZE");

    mca_base_ini_finalize();
}

static int compare_calls = 0;

static int compare_counting(void *context, mca_base_ini_op_t op, const char *wanted, bool *result,
                            char *reason, size_t reason_len)
{
    (void) context;
    (void) reason;
    (void) reason_len;
    ++compare_calls;
    *result = (MCA_BASE_INI_OP_EQ == op) ? 0 == strcmp(wanted, "a") : false;
    return OPAL_SUCCESS;
}

static void test_registered_later(void)
{
    opal_list_t list;
    mca_base_var_file_value_t *fv;
    char content[2048], *path, *include_path;
    int warnings, late_value = 0, user_value = 0, rc;

    unsetenv("OMPI_COMM_WORLD_LOCAL_SIZE");
    unsetenv("OMPI_COMM_WORLD_SIZE");

    make_directory("later_inc");
    include_path = write_file("later_inc/inc_1.ini", "from_inc = 1\n");
    free(include_path);

    snprintf(content, sizeof(content),
             "base = 1\n"                                            /* 1 */
             "[accelerator == cuda]\n"                               /* 2 */
             "which = cuda\n"                                        /* 3 */
             "x = from_cuda\n"                                       /* 4 */
             "[accelerator == rocm]\n"                               /* 5 */
             "which = rocm\n"                                        /* 6 */
             "[machine == %s]\n"                                     /* 7 */
             "x = from_machine\n"                                    /* 8 */
             "y = early\n"                                           /* 9 */
             "[accelerator == cuda && accelerator_pci_vendor == 0x10de]\n" /* 10 */
             "y = late\n"                                            /* 11 */
             "many = yes\n"                                          /* 12 */
             "[nnodes > 1 && accelerator == cuda]\n"                 /* 13 */
             "multi = yes\n"                                         /* 14 */
             "[sockets == 2]\n"                                      /* 15 */
             "two = yes\n"                                           /* 16 */
             "[machine == nowhere && sockets == 2]\n"                /* 17 */
             "never = yes\n"                                         /* 18 */
             "[include && accelerator == cuda]\n"                    /* 19 */
             "path = %s/later_inc/*.ini\n"                           /* 20 */
             "[accelerator_model == h100]\n"                         /* 21 */
             "model = h100\n",                                       /* 22 */
             machine, test_dir);
    path = write_file("later.ini", content);

    mca_base_ini_finalize();
    OBJ_CONSTRUCT(&list, opal_list_t);
    warnings = load(path, &list);
    test_verify("later: no warnings when reading", 0 == warnings);
    test_verify("later: lines outside of sections apply", value_is(&list, "base", "1"));
    test_verify("later: early sections apply",
                value_is(&list, "x", "from_machine") && value_is(&list, "y", "early"));
    test_verify("later: sections that use an unknown key do not apply",
                !is_set(&list, "which") && !is_set(&list, "many") && !is_set(&list, "multi")
                    && !is_set(&list, "two") && !is_set(&list, "from_inc")
                    && !is_set(&list, "model"));
    test_verify("later: the unknown keys are known to be wanted",
                mca_base_ini_key_wanted("accelerator") && mca_base_ini_key_wanted("nnodes")
                    && mca_base_ini_key_wanted("sockets")
                    && mca_base_ini_key_wanted("accelerator_mod"));
    test_verify("later: ... and only these", !mca_base_ini_key_wanted("machine")
                                                 && !mca_base_ini_key_wanted("gpu")
                                                 && !mca_base_ini_key_wanted("cores"));

    /* The accelerator framework registers what it found */
    (void) mca_base_ini_key_register_string("accelerator", "cuda");
    (void) mca_base_ini_key_register_number("accelerator_pci_vendor", 0x10de);
    (void) mca_base_ini_key_register_string("accelerator_model", "h100");
    mca_base_ini_keys_publish();
    test_verify("later: the keys that were registered are no longer wanted",
                !mca_base_ini_key_wanted("accelerator") && mca_base_ini_key_wanted("nnodes"));
    test_verify("later: a section applies once its key is registered",
                value_is(&list, "which", "cuda") && value_is(&list, "many", "yes")
                    && value_is(&list, "model", "h100"));
    test_verify("later: the other branch of the condition does not apply",
                !is_set(&list, "multi") && !is_set(&list, "two"));
    test_verify("later: the later line of the file still wins over a section that "
                "became applicable afterwards",
                value_is(&list, "x", "from_machine"));
    fv = find_value(&list, "x");
    test_verify("later: ... and its origin is unchanged", NULL != fv && 8 == fv->mbvfv_lineno);
    test_verify("later: a section that became applicable can override an earlier line",
                value_is(&list, "y", "late"));
    fv = find_value(&list, "y");
    test_verify("later: ... and is reported as the origin",
                NULL != fv && 11 == fv->mbvfv_lineno && 10 == fv->mbvfv_section_lineno
                    && NULL != fv->mbvfv_section
                    && 0 == strcmp("[accelerator == cuda && accelerator_pci_vendor == 0x10de]",
                                   fv->mbvfv_section));
    fv = find_value(&list, "from_inc");
    test_verify("later: an [include] section includes its files once it applies",
                NULL != fv && 1 == fv->mbvfv_lineno && NULL != fv->mbvfv_included_from
                    && NULL != strstr(fv->mbvfv_included_from, "later.ini:20"));

    /* PMIx, then hwloc */
    (void) mca_base_ini_key_register_number("nnodes", 2);
    mca_base_ini_keys_publish();
    test_verify("later: more keys", value_is(&list, "multi", "yes") && !is_set(&list, "two"));
    (void) mca_base_ini_key_register_number("sockets", 2);
    mca_base_ini_keys_publish();
    test_verify("later: and more", value_is(&list, "two", "yes"));
    test_verify("later: a condition that is false stays false", !is_set(&list, "never"));
    test_verify("later: no warning at any point", 0 == warnings);
    clear_list(&list);

    /* A key that nobody registers: the section is just false */
    mca_base_ini_finalize();
    free(path);
    path = write_file("later_never.ini", "[accelerator == cuda]\nq = 1\n");
    warnings = load(path, &list);
    mca_base_ini_keys_publish();
    test_verify("later: a key that is never registered is not a problem",
                0 == warnings && !is_set(&list, "q"));
    clear_list(&list);

    /* Keys that are already registered are used right away */
    mca_base_ini_finalize();
    (void) mca_base_ini_key_register_string("accelerator", "cuda");
    warnings = load(path, &list);
    test_verify("later: a key registered before the files are read applies directly",
                0 == warnings && value_is(&list, "q", "1")
                    && !mca_base_ini_key_wanted("accelerator"));
    clear_list(&list);

    /* Registering something nobody asked about changes nothing */
    mca_base_ini_finalize();
    warnings = load(path, &list);
    (void) mca_base_ini_key_register_string("unrelated", "x");
    mca_base_ini_keys_publish();
    test_verify("later: registering an unrelated key does not apply anything",
                !is_set(&list, "q") && mca_base_ini_key_wanted("accelerator"));
    clear_list(&list);

    /* A section that becomes true can include a file with sections that
       wait for other keys: they are decided in their turn, when these
       keys are registered (even several levels deep) */
    mca_base_ini_finalize();
    free(path);
    make_directory("nested_inc");
    include_path = write_file("nested_inc/level2.ini",
                              "deep_always = 1\n"
                              "[test_n3 == 1]\ndeep = 1\n");
    free(include_path);
    snprintf(content, sizeof(content),
             "[include && test_n1 == 1]\npath = %s/nested_inc/level2.ini\n"
             "[test_n1 == 1 && test_n2 == 1]\nafter_n2 = 1\n",
             test_dir);
    include_path = write_file("nested_inc/level1.ini", content);
    free(include_path);
    snprintf(content, sizeof(content), "include = %s/nested_inc/level1.ini\n", test_dir);
    path = write_file("nested.ini", content);
    warnings = load(path, &list);
    test_verify("later: a pending section in an included file is pending",
                0 == warnings && !is_set(&list, "deep_always") && !is_set(&list, "after_n2")
                    && mca_base_ini_key_wanted("test_n1"));
    (void) mca_base_ini_key_register_number("test_n1", 1);
    mca_base_ini_keys_publish();
    test_verify("later: the section that was pending in the included file applies and "
                "its own pending sections wait for their keys",
                value_is(&list, "deep_always", "1") && !is_set(&list, "deep")
                    && !is_set(&list, "after_n2") && mca_base_ini_key_wanted("test_n3")
                    && mca_base_ini_key_wanted("test_n2"));
    (void) mca_base_ini_key_register_number("test_n3", 1);
    mca_base_ini_keys_publish();
    test_verify("later: ... and are decided when these keys are registered",
                value_is(&list, "deep", "1") && !is_set(&list, "after_n2")
                    && mca_base_ini_key_wanted("test_n2"));
    (void) mca_base_ini_key_register_number("test_n2", 1);
    mca_base_ini_keys_publish();
    test_verify("later: ... one after the other",
                value_is(&list, "after_n2", "1") && !mca_base_ini_key_wanted("test_n2"));
    clear_list(&list);

    /* A key that is registered without a value decides the sections that
       use it (they are false, whatever the operator) instead of leaving
       them pending */
    mca_base_ini_finalize();
    free(path);
    path = write_file("later_novalue.ini",
                      "[accelerator_pci_vendor == 0x10de]\npci = 1\n"
                      "[accelerator_pci_vendor != 0x10de]\nnot_pci = 1\n");
    warnings = load(path, &list);
    test_verify("later: a section that waits for a key is pending",
                0 == warnings && !is_set(&list, "pci") && !is_set(&list, "not_pci")
                    && mca_base_ini_key_wanted("accelerator_pci_vendor"));
    (void) mca_base_ini_key_register_unavailable("accelerator_pci_vendor",
                                                 MCA_BASE_INI_KEY_NUMBER);
    mca_base_ini_keys_publish();
    test_verify("later: ... and is decided (false) when the key is registered without a value",
                !is_set(&list, "pci") && !is_set(&list, "not_pci")
                    && !mca_base_ini_key_wanted("accelerator_pci_vendor"));
    clear_list(&list);

    /* ppn: not known yet without the launcher's environment, which does not change */
    mca_base_ini_finalize();
    free(path);
    path = write_file("later_ppn.ini", "[ppn >= 8]\nbig = 1\n[ppn >= 32]\nbigger = 1\n");
    warnings = load(path, &list);
    test_verify("later: ppn is not known yet", 0 == warnings && !is_set(&list, "big")
                                                   && mca_base_ini_key_wanted("ppn") == false);
    (void) mca_base_ini_key_register_number("ppn", 16);
    mca_base_ini_keys_publish();
    test_verify("later: the value that is registered decides the sections",
                value_is(&list, "big", "1") && !is_set(&list, "bigger"));
    clear_list(&list);

    /* ... and if the runtime does not know it either, it has no value */
    mca_base_ini_keys_reset();
    mca_base_ini_finalize();
    warnings = load(path, &list);
    (void) mca_base_ini_key_register_unavailable("ppn", MCA_BASE_INI_KEY_NUMBER);
    mca_base_ini_keys_publish();
    test_verify("later: a key without a value decides the sections that use it (false)",
                0 == warnings && !is_set(&list, "big") && !is_set(&list, "bigger")
                    && OPAL_ERR_NOT_FOUND == mca_base_ini_key_get("ppn", NULL, NULL, NULL));
    clear_list(&list);

    mca_base_ini_finalize();
    setenv("OMPI_COMM_WORLD_LOCAL_SIZE", "4", 1);
    warnings = load(path, &list);
    test_verify("later: ppn from the environment", 0 == warnings && !is_set(&list, "big"));
    (void) mca_base_ini_key_register_number("ppn", 16);
    mca_base_ini_keys_publish();
    test_verify("later: ... is final", !is_set(&list, "big") && !is_set(&list, "bigger"));
    unsetenv("OMPI_COMM_WORLD_LOCAL_SIZE");
    mca_base_ini_keys_reset();
    clear_list(&list);

    /* A section that is false is dropped: it is not evaluated again.  A
       pending one is evaluated each time a key it waits for arrives. */
    mca_base_ini_finalize();
    free(path);
    compare_calls = 0;
    (void) mca_base_ini_key_register_string("test_cmp", "a");
    (void) mca_base_ini_key_set_compare("test_cmp", compare_counting, NULL);
    path = write_file("later_drop.ini",
                      "[test_cmp == b && test_a == 1]\nfalse_section = 1\n"
                      "[test_cmp == a && test_a == 1 && test_b == 1]\nwaiting = 1\n");
    warnings = load(path, &list);
    test_verify("later: both sections are pending or false when read",
                0 == warnings && 2 == compare_calls && !is_set(&list, "false_section")
                    && !is_set(&list, "waiting"));
    (void) mca_base_ini_key_register_number("test_a", 1);
    mca_base_ini_keys_publish();
    test_verify("later: only the pending section is evaluated again",
                3 == compare_calls && !is_set(&list, "waiting"));
    (void) mca_base_ini_key_register_number("test_b", 1);
    mca_base_ini_keys_publish();
    test_verify("later: ... until it is decided", 4 == compare_calls
                                                      && value_is(&list, "waiting", "1")
                                                      && !is_set(&list, "false_section"));
    (void) mca_base_ini_key_register_number("test_c", 1);
    mca_base_ini_keys_publish();
    test_verify("later: nothing is evaluated once everything is decided", 4 == compare_calls);
    clear_list(&list);

    /* Problems are reported once, not every time the files are read */
    mca_base_ini_finalize();
    free(path);
    path = write_file("later_syntax.ini",
                      "not a valid line\n[accelerator == cuda]\nok = 1\nmca_base_ini_verbose = 3\n");
    warnings = load(path, &list);
    test_verify("later: syntax errors are reported when reading", 1 == warnings);
    (void) mca_base_ini_key_register_string("accelerator", "cuda");
    warnings = mca_base_ini_warning_count();
    mca_base_ini_keys_publish();
    test_verify("later: a problem in a section that did not apply is reported when it applies",
                value_is(&list, "ok", "1") && warnings + 1 == mca_base_ini_warning_count());
    warnings = mca_base_ini_warning_count();
    (void) mca_base_ini_key_register_number("nnodes", 1);
    mca_base_ini_keys_publish();
    test_verify("later: ... and not again", warnings == mca_base_ini_warning_count());
    clear_list(&list);

    /* A parameter that was registered has taken its value: report it */
    rc = mca_base_var_register("opal", "ini", "test", "late", "Used by the INI unit test",
                               MCA_BASE_VAR_TYPE_INT, NULL, 0, 0, OPAL_INFO_LVL_9,
                               MCA_BASE_VAR_SCOPE_READONLY, &late_value);
    test_verify("later: could register a parameter", 0 <= rc);
    mca_base_ini_finalize();
    free(path);
    path = write_file("later_late.ini",
                      "[accelerator == cuda]\nini_test_late = 5\nini_test_free = 6\n");
    warnings = load(path, &list);
    (void) mca_base_ini_key_register_string("accelerator", "cuda");
    warnings = mca_base_ini_warning_count();
    mca_base_ini_keys_publish();
    test_verify("later: a registered parameter is not changed, and the problem is reported",
                !is_set(&list, "ini_test_late") && 0 == late_value
                    && warnings + 1 == mca_base_ini_warning_count());
    test_verify("later: the other parameters of the section apply",
                value_is(&list, "ini_test_free", "6"));
    (void) mca_base_ini_key_register_number("nnodes", 1);
    mca_base_ini_keys_publish();
    test_verify("later: the problem is reported once",
                warnings + 1 == mca_base_ini_warning_count());
    clear_list(&list);

    /* A parameter that the user set (in the environment) is not touched, and
       nothing is reported: the user wins over the files */
    setenv("OMPI_MCA_ini_test_user", "3", 1);
    rc = mca_base_var_register("opal", "ini", "test", "user", "Used by the INI unit test",
                               MCA_BASE_VAR_TYPE_INT, NULL, 0, 0, OPAL_INFO_LVL_9,
                               MCA_BASE_VAR_SCOPE_READONLY, &user_value);
    test_verify("later: could register a parameter set in the environment",
                0 <= rc && 3 == user_value);
    mca_base_ini_finalize();
    free(path);
    path = write_file("later_user.ini",
                      "[accelerator == cuda]\nini_test_user = 5\nini_test_other = 6\n");
    warnings = load(path, &list);
    (void) mca_base_ini_key_register_string("accelerator", "cuda");
    warnings = mca_base_ini_warning_count();
    mca_base_ini_keys_publish();
    test_verify("later: a parameter that the user set is left alone, without a warning",
                3 == user_value && !is_set(&list, "ini_test_user")
                    && warnings == mca_base_ini_warning_count());
    test_verify("later: ... and the others of the section apply",
                value_is(&list, "ini_test_other", "6"));
    unsetenv("OMPI_MCA_ini_test_user");
    clear_list(&list);

    OBJ_DESTRUCT(&list);
    free(path);
    mca_base_ini_finalize();
}

/* ------------------------------------------------------------------ */
/* gpu and nic                                                         */
/* ------------------------------------------------------------------ */

static void make_directories(const char *relative)
{
    char partial[256];
    const char *slash;

    for (slash = strchr(relative, '/'); NULL != slash; slash = strchr(slash + 1, '/')) {
        snprintf(partial, sizeof(partial), "%.*s", (int) (slash - relative), relative);
        make_directory(partial);
    }
    make_directory(relative);
}

static void write_in(const char *directory, const char *name, const char *content)
{
    char relative[256];
    char *path;

    snprintf(relative, sizeof(relative), "%s/%s", directory, name);
    path = write_file(relative, content);
    free(path);
}

static void make_pci_device(const char *root, const char *address, const char *pci_class,
                            const char *vendor, const char *device)
{
    char directory[256];

    snprintf(directory, sizeof(directory), "%s/sys/bus/pci/devices/%s", root, address);
    make_directories(directory);
    write_in(directory, "class", pci_class);
    write_in(directory, "vendor", vendor);
    write_in(directory, "device", device);
}

static void use_root(const char *root)
{
    char *path = path_in_test_dir(root);

    mca_base_ini_set_fs_root(path);
    free(path);
}

static bool hardware_is(const char *gpu, const char *nic)
{
    const char *string_value = NULL;

    return OPAL_SUCCESS == mca_base_ini_key_get("gpu", NULL, &string_value, NULL)
           && 0 == strcmp(gpu, string_value)
           && OPAL_SUCCESS == mca_base_ini_key_get("nic", NULL, &string_value, NULL)
           && 0 == strcmp(nic, string_value);
}

static void test_hardware_probes(void)
{
    opal_list_t list;
    char content[512], *path;
    unsigned int vendor = 0, device = 0;
    int count = 0;

    /* NVIDIA GPUs, a BMC graphics chip, a network card, and mlx5 devices */
    make_directories("fs1");
    make_pci_device("fs1", "0000:01:00.0", "0x030200\n", "0x10de\n", "0x2330\n");
    make_pci_device("fs1", "0000:02:00.0", "0x030200\n", "0x10de\n", "0x2330\n");
    make_pci_device("fs1", "0000:03:00.0", "0x030000\n", "0x1a03\n", "0x2000\n");
    make_pci_device("fs1", "0000:04:00.0", "0x020000\n", "0x15b3\n", "0x101d\n");
    make_pci_device("fs1", "0000:05:00.0", "0x068000\n", "0x10de\n", "0x22a3\n");
    make_directories("fs1/sys/class/infiniband/mlx5_0");
    make_directories("fs1/sys/class/infiniband/mlx5_1");
    make_directories("fs1/sys/class/net/lo");
    make_directories("fs1/sys/class/net/eth0/device");
    use_root("fs1");
    test_verify("hardware: nvidia gpus, mlx5 and ethernet nics", hardware_is("nvidia", "mlx5,eth"));

    snprintf(content, sizeof(content),
             "[gpu == nvidia]\ntwo_gpus = yes\n"
             "[gpu == amd, intel]\nother_gpu = yes\n"
             "[nic == mlx5, efa]\nfast_nic = yes\n"
             "[nic == eth]\nhas_eth = yes\n"
             "[nic == efa, cxi]\nhas_efa_or_cxi = yes\n"
             "[nic == m*]\nglob_mlx = yes\n"
             "[nic == mlx5 && nic == eth]\nboth = yes\n"
             "[nic == mlx5 && nic == ib]\nmlx_and_ib = yes\n"
             "[nic != ib]\nno_ib = yes\n"
             "[nic != efa, ib]\nnone_of = yes\n"
             "[nic != mlx5]\nno_mlx5 = yes\n"
             "[gpu == none]\nno_gpu = yes\n");
    path = write_file("hw.ini", content);
    OBJ_CONSTRUCT(&list, opal_list_t);
    test_verify("hardware: conditions read without warnings", 0 == load(path, &list));
    test_verify("hardware: gpu and nic conditions",
                value_is(&list, "two_gpus", "yes") && value_is(&list, "fast_nic", "yes")
                    && !is_set(&list, "other_gpu") && !is_set(&list, "no_gpu"));
    test_verify("hardware: \"==\" on a list of networks tests the inclusion",
                value_is(&list, "has_eth", "yes") && value_is(&list, "glob_mlx", "yes")
                    && value_is(&list, "both", "yes") && !is_set(&list, "has_efa_or_cxi")
                    && !is_set(&list, "mlx_and_ib"));
    test_verify("hardware: \"!=\" on a list of networks tests the exclusion",
                value_is(&list, "no_ib", "yes") && value_is(&list, "none_of", "yes")
                    && !is_set(&list, "no_mlx5"));
    clear_list(&list);
    OBJ_DESTRUCT(&list);
    free(path);

    /* No PCI information: look at the device nodes of the NVIDIA driver */
    make_directories("fs2/dev");
    write_in("fs2/dev", "nvidiactl", "");
    write_in("fs2/dev", "nvidia0", "");
    write_in("fs2/dev", "nvidia1", "");
    write_in("fs2/dev", "nvidia2", "");
    write_in("fs2/dev", "nvidia-uvm", "");
    use_root("fs2");
    test_verify("hardware: nvidia device nodes", hardware_is("nvidia", "none"));

    /* AMD: kfd and render nodes */
    make_directories("fs3/dev/dri");
    write_in("fs3/dev", "kfd", "");
    write_in("fs3/dev/dri", "renderD128", "");
    write_in("fs3/dev/dri", "renderD129", "");
    write_in("fs3/dev/dri", "card0", "");
    use_root("fs3");
    test_verify("hardware: amd device nodes", hardware_is("amd", "none"));

    /* AMD and Intel accelerators in PCI */
    make_directories("fs4");
    make_pci_device("fs4", "0000:41:00.0", "0x038000\n", "0x1002\n", "0x74a1\n");
    make_pci_device("fs4", "0000:42:00.0", "0x038000\n", "0x1002\n", "0x74a1\n");
    make_pci_device("fs4", "0000:43:00.0", "0x038000\n", "0x8086\n", "0x0bd5\n");
    make_directories("fs4/sys/class/infiniband/hfi1_0");
    make_directories("fs4/sys/class/cxi/cxi0");
    make_directories("fs4/sys/class/cxi/cxi1");
    use_root("fs4");
    test_verify("hardware: amd and intel, cxi and infiniband",
                hardware_is("amd,intel", "cxi,ib"));

    /* Several GPU vendors are a list as well */
    path = write_file("hw_gpu.ini",
                      "[gpu == amd]\namd = yes\n"
                      "[gpu == amd && gpu == intel]\nboth = yes\n"
                      "[gpu == nvidia, intel]\neither = yes\n"
                      "[gpu == nvidia]\nnvidia = yes\n"
                      "[gpu != nvidia]\nno_nvidia = yes\n"
                      "[gpu != amd]\nno_amd = yes\n"
                      "[gpu != amd, intel]\nneither = yes\n"
                      "[gpu == none]\nnone = yes\n");
    OBJ_CONSTRUCT(&list, opal_list_t);
    test_verify("hardware: gpu conditions read without warnings", 0 == load(path, &list));
    test_verify("hardware: \"==\" on a list of gpus tests the inclusion",
                value_is(&list, "amd", "yes") && value_is(&list, "both", "yes")
                    && value_is(&list, "either", "yes") && !is_set(&list, "nvidia")
                    && !is_set(&list, "none"));
    test_verify("hardware: \"!=\" on a list of gpus tests the exclusion",
                value_is(&list, "no_nvidia", "yes") && !is_set(&list, "no_amd")
                    && !is_set(&list, "neither"));
    clear_list(&list);
    OBJ_DESTRUCT(&list);
    free(path);

    make_directories("fs5");
    make_pci_device("fs5", "0000:43:00.0", "0x120000\n", "0x8086\n", "0x0bd5\n");
    make_directories("fs5/sys/class/infiniband/efa_0");
    make_directories("fs5/sys/class/infiniband/mlx5_0");
    use_root("fs5");
    test_verify("hardware: intel accelerator, efa before mlx5",
                hardware_is("intel", "efa,mlx5"));

    make_directories("fs6/sys/class/infiniband/qib0");
    use_root("fs6");
    test_verify("hardware: other infiniband devices", hardware_is("none", "ib"));

    make_directories("fs7/sys/class/net/lo");
    make_directories("fs7/sys/class/net/br0");
    make_directories("fs7/sys/class/net/ens1/device");
    make_directories("fs7/sys/class/net/ens2/device");
    use_root("fs7");
    test_verify("hardware: only the interfaces on a bus count", hardware_is("none", "eth"));

    /* PCI identifiers and models */
    use_root("fs1");
    test_verify("hardware: pci identifiers",
                OPAL_SUCCESS == mca_base_ini_pci_ids(0, 1, 0, 0, &vendor, &device) && 0x10de == vendor
                    && 0x2330 == device);
    test_verify("hardware: unknown pci function",
                OPAL_ERR_NOT_FOUND == mca_base_ini_pci_ids(0, 9, 0, 0, &vendor, &device));
    test_verify("hardware: models",
                0 == strcmp("h100", mca_base_ini_accelerator_model(0x10de, 0x2330))
                    && 0 == strcmp("mi300x", mca_base_ini_accelerator_model(0x1002, 0x74a1))
                    && NULL == mca_base_ini_accelerator_model(0x10de, 0xffff)
                    && NULL == mca_base_ini_accelerator_model(0x1234, 0x2330));

    test_verify("hardware: accelerators of a vendor",
                OPAL_SUCCESS == mca_base_ini_pci_accelerators(0x10de, &count, &device)
                    && 2 == count && 0x2330 == device);
    use_root("fs4");
    test_verify("hardware: accelerators of another vendor",
                OPAL_SUCCESS == mca_base_ini_pci_accelerators(0x1002, &count, &device)
                    && 2 == count && 0x74a1 == device);
    test_verify("hardware: no accelerator of a vendor",
                OPAL_ERR_NOT_FOUND == mca_base_ini_pci_accelerators(0x10de, &count, &device)
                    && 0 == count);
    use_root("fs6");
    test_verify("hardware: no pci information",
                OPAL_ERR_NOT_FOUND == mca_base_ini_pci_accelerators(0x10de, &count, &device));

    mca_base_ini_set_fs_root(NULL);
}

/* ------------------------------------------------------------------ */
/* main                                                                */
/* ------------------------------------------------------------------ */

int main(int argc, char *argv[])
{
    int ret;

    opal_init_util(&argc, &argv);
    test_init("mca_base_ini_test");

    snprintf(test_dir, sizeof(test_dir), "/tmp/mca_base_ini_test_XXXXXX");
    if (NULL == mkdtemp(test_dir)) {
        test_failure("could not create the test directory");
        ret = test_finalize();
        opal_finalize_util();
        return ret;
    }

    test_keys();
    test_basic_conditions();
    test_numeric_conditions();
    test_env_conditions();
    test_errors();
    test_shared_syntax();
    test_precedence_and_provenance();
    test_includes();
    test_registry();
    test_registered_later();
    test_hardware_probes();

    cleanup_files();

    ret = test_finalize();
    opal_finalize_util();
    return ret;
}
