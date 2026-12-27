/* -*- Mode: C; c-basic-offset:4 ; indent-tabs-mode:nil -*- */
/*
 * Copyright (c) 2026      Brad Smith.  All rights reserved.
 * $COPYRIGHT$
 *
 * Additional copyrights may follow
 *
 * $HEADER$
 * SPDX-License-Identifier: BSD-3-Clause-Open-MPI
 *
 * Unit test for how the MCA base uses HOME.  An unset or empty HOME must
 * not fail initialization, and must not add per-user search paths.
 *
 * HOME is read once at initialization, so each case runs in its own
 * process.
 */

#include "opal_config.h"

#include <fcntl.h>
#include <limits.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <unistd.h>

#include "opal/constants.h"
#include "opal/mca/base/base.h"
#include "opal/mca/base/mca_base_component_repository.h"
#include "opal/mca/base/mca_base_framework.h"
#include "opal/mca/base/mca_base_var.h"
#include "opal/mca/installdirs/installdirs.h"
#include "opal/runtime/opal.h"
#include "opal/util/opal_environ.h"

#define COMPONENT_PATH_ENV "OMPI_MCA_opal_mca_base_component_path"

static int failures = 0;

/* The temporary directory, and the home directory and an extra component
   directory in it. */
static char top_dir[PATH_MAX];
static char home_dir[PATH_MAX + 32];
static char extra_dir[PATH_MAX + 32];

/* The value of HOME for the case being run, or NULL if it is not set. */
static const char *home_env;

static bool have_home(void)
{
    return NULL != home_env && '\0' != home_env[0];
}

static void check(const char *what, int cond)
{
    const char *state = NULL == home_env ? "unset" : (have_home() ? "set" : "empty");

    if (cond) {
        printf("PASS: HOME %s: %s\n", state, what);
    } else {
        ++failures;
        printf("FAIL: HOME %s: %s\n", state, what);
    }
}

static void check_var(const char *name, const char *expected)
{
    const char **value = NULL;
    int index;

    index = mca_base_var_find("opal", "mca", "base", name);
    if (0 > index || OPAL_SUCCESS != mca_base_var_get_value(index, &value, NULL, NULL)
        || NULL == value || NULL == *value) {
        check(name, 0);
        return;
    }

    check(name, 0 == strcmp(expected, *value));
    if (0 != strcmp(expected, *value)) {
        printf("  expected: %s\n  got:      %s\n", expected, *value);
    }
}

/* The default search paths */
static void test_default_paths(void)
{
    char expected[4 * PATH_MAX];
    bool user_paths = OPAL_WANT_HOME_CONFIG_FILES && have_home();

    unsetenv(COMPONENT_PATH_ENV);

    check("opal_init_util succeeds", OPAL_SUCCESS == opal_init_util(NULL, NULL));
    if (0 != failures) {
        return;
    }

    check("opal_home_directory", have_home() ? (NULL != opal_home_directory()
                                                && 0 == strcmp(home_env, opal_home_directory()))
                                             : NULL == opal_home_directory());

    snprintf(expected, sizeof(expected), "%s%s%s/openmpi-mca-params.conf",
             user_paths ? home_env : "", user_paths ? "/.openmpi/mca-params.conf," : "",
             opal_install_dirs.sysconfdir);
    check_var("param_files", expected);

    snprintf(expected, sizeof(expected), "%s%s%s%s", opal_install_dirs.opallibdir,
             user_paths ? ":" : "", user_paths ? home_env : "",
             user_paths ? "/.openmpi/components" : "");
    check_var("component_path", expected);

    opal_finalize_util();
}

/* ~/ is only replaced if there is a home directory */
static void test_tilde(void)
{
    char expected[4 * PATH_MAX];
    const char *prefix = have_home() ? home_env : "~";

    setenv(COMPONENT_PATH_ENV, "~/foo:~/bar", 1);

    check("opal_init_util succeeds with ~/", OPAL_SUCCESS == opal_init_util(NULL, NULL));
    if (0 != failures) {
        return;
    }

    snprintf(expected, sizeof(expected), "%s/foo:%s/bar", prefix, prefix);
    check_var("component_path", expected);

    opal_finalize_util();
}

#if OPAL_HAVE_DL_SUPPORT
static bool have_component(const char *name)
{
    mca_base_framework_t framework = {.framework_name = "hometest"};
    mca_base_component_repository_item_t *ri;
    opal_list_t *components = NULL;

    if (OPAL_SUCCESS != mca_base_component_repository_get_components(&framework, &components)) {
        return false;
    }

    OPAL_LIST_FOREACH (ri, components, mca_base_component_repository_item_t) {
        if (0 == strcmp(name, ri->ri_name)) {
            return true;
        }
    }

    return false;
}

/* USER_DEFAULT and USR_DEFAULT are skipped if there is no user default
   path, and the rest of the path is still searched */
static void test_user_default(void)
{
    char path[2 * PATH_MAX];
    bool user_paths = OPAL_WANT_HOME_CONFIG_FILES && have_home();

    /* Do not find the components in the default path.  There are none in
       top_dir itself. */
    setenv(COMPONENT_PATH_ENV, top_dir, 1);

    check("opal_init_util succeeds", OPAL_SUCCESS == opal_init_util(NULL, NULL));
    if (0 != failures) {
        return;
    }

    snprintf(path, sizeof(path), "USER_DEFAULT:USR_DEFAULT:%s", extra_dir);
    check("mca_base_component_repository_add",
          OPAL_SUCCESS == mca_base_component_repository_add(path));
    check("component in the user default path", user_paths == have_component("user"));
    check("component after USER_DEFAULT", have_component("extra"));

    opal_finalize_util();
}
#endif

static void run(void (*test)(void), const char *home)
{
    int status;
    pid_t pid;

    home_env = home;

    fflush(stdout);
    pid = fork();
    if (0 == pid) {
        failures = 0;
        if (NULL == home) {
            unsetenv("HOME");
        } else {
            setenv("HOME", home, 1);
        }
        test();
        fflush(stdout);
        _exit(0 == failures ? 0 : 1);
    }

    if (0 > pid || pid != waitpid(pid, &status, 0) || !WIFEXITED(status)
        || 0 != WEXITSTATUS(status)) {
        ++failures;
    }
}

static int make_file(const char *dir, const char *name)
{
    char path[2 * PATH_MAX];
    int fd;

    snprintf(path, sizeof(path), "%s/%s", dir, name);
    fd = open(path, O_CREAT | O_WRONLY, 0600);
    if (0 > fd) {
        return -1;
    }
    return close(fd);
}

/* Create or remove the directories and the (empty) components in them.  The
   components are only looked up by name, and never opened. */
static int setup(void)
{
    char path[2 * PATH_MAX];

    snprintf(top_dir, sizeof(top_dir), "%s/mca_base_home_test.XXXXXX", opal_tmp_directory());
    if (NULL == mkdtemp(top_dir)) {
        return -1;
    }
    snprintf(home_dir, sizeof(home_dir), "%s/home", top_dir);
    snprintf(extra_dir, sizeof(extra_dir), "%s/extra", top_dir);

    if (0 != mkdir(home_dir, 0700) || 0 != mkdir(extra_dir, 0700)) {
        return -1;
    }
    snprintf(path, sizeof(path), "%s/.openmpi", home_dir);
    if (0 != mkdir(path, 0700)) {
        return -1;
    }
    snprintf(path, sizeof(path), "%s/.openmpi/components", home_dir);
    if (0 != mkdir(path, 0700)) {
        return -1;
    }

    return (0 == make_file(path, "mca_hometest_user.so")
            && 0 == make_file(extra_dir, "mca_hometest_extra.so")) ? 0 : -1;
}

static void cleanup(void)
{
    static const char *const names[] = {"home/.openmpi/components/mca_hometest_user.so",
                                        "home/.openmpi/components",
                                        "home/.openmpi",
                                        "home",
                                        "extra/mca_hometest_extra.so",
                                        "extra"};
    char path[2 * PATH_MAX];

    for (size_t i = 0; i < sizeof(names) / sizeof(names[0]); ++i) {
        snprintf(path, sizeof(path), "%s/%s", top_dir, names[i]);
        (void) remove(path);
    }
    (void) remove(top_dir);
}

int main(void)
{
    /* These change the default search paths */
    unsetenv("OPAL_USER_PARAMS_GIVEN");
    unsetenv("OPAL_SYS_PARAMS_GIVEN");
    unsetenv("OMPI_MCA_opal_mca_base_param_files");
    unsetenv("OMPI_MCA_mca_base_param_files");
    unsetenv("OMPI_MCA_opal_mca_param_files");
    unsetenv("OMPI_MCA_mca_param_files");
    unsetenv("OMPI_MCA_opal_mca_base_param_file_prefix");
    unsetenv("OMPI_MCA_mca_base_param_file_prefix");
    unsetenv("OMPI_MCA_mca_base_component_path");
    unsetenv("OMPI_MCA_opal_mca_component_path");
    unsetenv("OMPI_MCA_mca_component_path");

    if (0 != setup()) {
        perror("setup");
        cleanup();
        return 1;
    }

    const char *const homes[] = {home_dir, NULL, ""};
    for (size_t i = 0; i < sizeof(homes) / sizeof(homes[0]); ++i) {
        run(test_default_paths, homes[i]);
        run(test_tilde, homes[i]);
#if OPAL_HAVE_DL_SUPPORT
        run(test_user_default, homes[i]);
#endif
    }

    cleanup();

    return 0 == failures ? 0 : 1;
}
