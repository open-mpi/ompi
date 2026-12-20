#
# Copyright (C) Mellanox Technologies Ltd. 2001-2015.  ALL RIGHTS RESERVED.
# Copyright (c) 2022      Amazon.com, Inc. or its affiliates.  All Rights reserved.
# Copyright (c) 2026      NVIDIA CORPORATION & AFFILIATES. All rights reserved.
# $COPYRIGHT$
#
# Additional copyrights may follow
#
# $HEADER$
#


AC_DEFUN([MCA_ompi_pml_ucx_POST_CONFIG], [
    AS_IF([test "$1" = "1"], [OMPI_REQUIRE_ENDPOINT_TAG([PML])])
])

AC_DEFUN([MCA_ompi_pml_ucx_CONFIG], [
    AC_CONFIG_FILES([ompi/mca/pml/ucx/Makefile])

    OMPI_CHECK_UCX([pml_ucx],
                   [pml_ucx_happy="yes"],
                   [pml_ucx_happy="no"])

    AS_IF([test "${pml_ucx_happy}" = "yes"],
          [OPAL_MCA_CHECK_DEPENDENCY([ompi], [pml], [ucx], [opal], [common], [ucx])])

    # The optional import detector reads the main executable via /proc/self/exe.
    pml_ucx_have_libelf=0
    pml_ucx_have_config_parser=0
    AS_IF([test "$pml_ucx_happy" = "yes"], [
        AS_CASE([$host_os], [linux*], [
            AC_CHECK_HEADER([gelf.h], [
                AC_CHECK_LIB([elf], [elf_getshdrnum], [
                    pml_ucx_have_libelf=1
                    pml_ucx_LIBS="$pml_ucx_LIBS -lelf"
                ])
            ])
        ])

        # Probe the installed UCS parser API used to respect ucx.conf.
        OPAL_VAR_SCOPE_PUSH([pml_ucx_save_cppflags pml_ucx_save_libs pml_ucx_save_ldflags])
        pml_ucx_save_cppflags=$CPPFLAGS
        pml_ucx_save_ldflags=$LDFLAGS
        pml_ucx_save_libs=$LIBS
        CPPFLAGS="$CPPFLAGS $pml_ucx_CPPFLAGS"
        LDFLAGS="$LDFLAGS $pml_ucx_LDFLAGS"
        LIBS="$pml_ucx_LIBS $LIBS"
        AC_MSG_CHECKING([for UCS configuration file support in PML UCX])
        AC_LINK_IFELSE([AC_LANG_PROGRAM([[#include <ucs/config/parser.h>]], [[
            int configured = 0;
            ucs_config_parser_t parser = {.release = ucs_config_release_nop};
            ucs_config_field_t fields[] = {{.name = "TEST", .parser = parser}, {0}};
            ucs_config_global_list_entry_t entry = {.table = fields, .size = sizeof(configured)};
            return UCS_OK != ucs_config_parser_fill_opts(&configured, &entry, "MPI_UCX_", 0);
        ]])], [pml_ucx_have_config_parser=1])
        AC_MSG_RESULT([$pml_ucx_have_config_parser])
        CPPFLAGS=$pml_ucx_save_cppflags
        LDFLAGS=$pml_ucx_save_ldflags
        LIBS=$pml_ucx_save_libs
        OPAL_VAR_SCOPE_POP
    ])
    AC_DEFINE_UNQUOTED([OMPI_PML_UCX_HAVE_CONFIG_PARSER], [$pml_ucx_have_config_parser],
                       [Whether PML UCX can check UCX configuration file overrides])
    AC_DEFINE_UNQUOTED([OMPI_PML_UCX_HAVE_LIBELF], [$pml_ucx_have_libelf],
                       [Whether PML UCX can inspect ELF imports])
    AM_CONDITIONAL([OMPI_PML_UCX_TEST_IMPORTS],
                   [test "$pml_ucx_have_libelf" = 1 && test "$enable_shared" = yes])

    AS_IF([test "$pml_ucx_happy" = "yes"],
          [$1],
          [$2])

    # substitute in the things needed to build ucx
    AC_SUBST([pml_ucx_CPPFLAGS])
    AC_SUBST([pml_ucx_LDFLAGS])
    AC_SUBST([pml_ucx_LIBS])
])
