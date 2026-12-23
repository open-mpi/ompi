# -*- shell-script -*-
#
# Copyright (c) 2009-2017 Cisco Systems, Inc.  All rights reserved
#
# $COPYRIGHT$
#
# Additional copyrights may follow
#
# $HEADER$
# SPDX-License-Identifier: BSD-3-Clause-Open-MPI
#

AC_DEFUN([MCA_opal_dl_dlopen_PRIORITY], [80])

#
# Force this component to compile in static-only mode
#
AC_DEFUN([MCA_opal_dl_dlopen_COMPILE_MODE], [
    AC_MSG_CHECKING([for MCA component $2:$3 compile mode])
    $4="static"
    AC_MSG_RESULT([$$4])
])

# MCA_dl_dlopen_CONFIG([action-if-can-compile],
#                      [action-if-cant-compile])
# ------------------------------------------------
AC_DEFUN([MCA_opal_dl_dlopen_CONFIG],[
    AC_CONFIG_FILES([opal/mca/dl/dlopen/Makefile])

    dnl dlopen is in libc on some systems, so only add -ldl if it is needed
    opal_dl_dlopen_happy=no
    AC_CHECK_HEADER([dlfcn.h],
        [opal_dl_dlopen_save_LIBS=$LIBS
         AC_SEARCH_LIBS([dlopen], [dl],
             [opal_dl_dlopen_happy=yes
              AS_IF([test "$ac_cv_search_dlopen" != "none required"],
                    [opal_dl_dlopen_LIBS=$ac_cv_search_dlopen])])
         LIBS=$opal_dl_dlopen_save_LIBS])

    AS_IF([test "$opal_dl_dlopen_happy" = "yes"],
          [$1],
          [$2])

    AC_SUBST(opal_dl_dlopen_LIBS)
])
