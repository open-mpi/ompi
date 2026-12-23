dnl -*- shell-script -*-
dnl
dnl Copyright (c) 2004-2007 The Trustees of Indiana University and Indiana
dnl                         University Research and Technology
dnl                         Corporation.  All rights reserved.
dnl Copyright (c) 2004-2005 The University of Tennessee and The University
dnl                         of Tennessee Research Foundation.  All rights
dnl                         reserved.
dnl Copyright (c) 2004-2005 High Performance Computing Center Stuttgart,
dnl                         University of Stuttgart.  All rights reserved.
dnl Copyright (c) 2004-2005 The Regents of the University of California.
dnl                         All rights reserved.
dnl Copyright (c) 2006-2017 Cisco Systems, Inc.  All rights reserved
dnl Copyright (c) 2007      Sun Microsystems, Inc.  All rights reserved.
dnl Copyright (c) 2009      IBM Corporation.  All rights reserved.
dnl Copyright (c) 2009-2018 Los Alamos National Security, LLC.  All rights
dnl                         reserved.
dnl Copyright (c) 2009      Oak Ridge National Labs.  All rights reserved.
dnl Copyright (c) 2013      Intel, Inc.  All rights reserved.
dnl Copyright (c) 2015-2018 Research Organization for Information Science
dnl                         and Technology (RIST). All rights reserved.
dnl Copyright (c) 2026      Triad National Security, LLC. All rights
dnl                         reserved.
dnl
dnl $COPYRIGHT$
dnl
dnl Additional copyrights may follow
dnl
dnl $HEADER$
dnl SPDX-License-Identifier: BSD-3-Clause-Open-MPI
dnl

AC_DEFUN([OMPI_CONFIGURE_OPTIONS],[
opal_show_subtitle "MPI layer configuration options"

#
# Disable MPI layer?
#
AC_ARG_ENABLE([mpi],
  [AS_HELP_STRING([--disable-mpi],
     [Disable building the MPI layer (default:enabled)])])

#
# Do we want to enable MPI interface warnings (e.g. deprecated
# functionality and others)?
#
# This was disabled by default in v1.5, but will be enabled by default
# in 1.7 and beyond.
#

AC_MSG_CHECKING([if want compile-time warnings inside of mpi.h])
AC_ARG_ENABLE([mpi-interface-warning],
    [AS_HELP_STRING([--enable-mpi-interface-warning],
                   [enable compile-time warnings when deprecated MPI functions are used (default: enabled)])])
if test "$enable_mpi_interface_warning" != "no"; then
    AC_MSG_RESULT([yes])
    OMPI_WANT_MPI_INTERFACE_WARNING=1
else
    AC_MSG_RESULT([no])
    OMPI_WANT_MPI_INTERFACE_WARNING=0
fi
AC_DEFINE_UNQUOTED([OMPI_WANT_MPI_INTERFACE_WARNING], [$OMPI_WANT_MPI_INTERFACE_WARNING],
    [Enable warnings when using deprecated MPI functions])

#
# Sparse Groups
#

AC_MSG_CHECKING([if want sparse process groups])
AC_ARG_ENABLE([sparse-groups],
    [AS_HELP_STRING([--enable-sparse-groups],
                   [enable sparse process groups (default: not enabled)])])
if test "$enable_sparse_groups" = "yes"; then
    AC_MSG_RESULT([yes])
    GROUP_SPARSE=1
else
    AC_MSG_RESULT([no])
    GROUP_SPARSE=0
fi
AC_DEFINE_UNQUOTED([OMPI_GROUP_SPARSE],$GROUP_SPARSE,
    [Whether we want sparse process groups])

#
# Fortran MPI bindings
#
AC_MSG_CHECKING([if want Fortran MPI bindings])
AC_ARG_ENABLE([mpi-fortran],
    [AS_HELP_STRING([--enable-mpi-fortran],
                   [specify which Fortran MPI bindings to build: yes, none (or no), best-effort, mpifh (build only mpif.h support), usempi (build mpif.h and the mpi module), or usempif08 (or all, build mpifh, the mpi module, and the mpi_f08 module) (default: "yes" if Fortran compiler found)])])

# These are the 4 monotonically-rising values indicating levels of
# Fortran bindings support.
OMPI_FORTRAN_NO_BINDINGS=0
OMPI_FORTRAN_MPIFH_BINDINGS=1
OMPI_FORTRAN_USEMPI_BINDINGS=2
OMPI_FORTRAN_USEMPIF08_BINDINGS=3

# Set this variable to minimum the level of Fortran bindings support
# that is *required* (i.e., if we can't achieve this level, then
# configure should abort).
OMPI_MIN_REQUIRED_FORTRAN_BINDINGS=$OMPI_FORTRAN_NO_BINDINGS
# Set this variable to the highest level of Fortran bindings support
# that should be attempted.  This value will never be <=
# $OMPI_MIN_REQUIRED_FORTRAN_BINDINGS.
OMPI_TRY_FORTRAN_BINDINGS=$OMPI_FORTRAN_NO_BINDINGS

case "x$enable_mpi_fortran" in
    x|xbest-effort)
        AC_MSG_RESULT([ (try)])
        OMPI_MIN_REQUIRED_FORTRAN_BINDINGS=$OMPI_FORTRAN_NO_BINDINGS
        OMPI_TRY_FORTRAN_BINDINGS=$OMPI_FORTRAN_USEMPIF08_BINDINGS
        ;;

    xyes)
        AC_MSG_RESULT([yes (default)])
        OMPI_MIN_REQUIRED_FORTRAN_BINDINGS=$OMPI_FORTRAN_MPIFH_BINDINGS
        OMPI_TRY_FORTRAN_BINDINGS=$OMPI_FORTRAN_USEMPIF08_BINDINGS
        ;;

    xall|xusempif08)
        AC_MSG_RESULT([all (usempif08)])
        OMPI_MIN_REQUIRED_FORTRAN_BINDINGS=$OMPI_FORTRAN_USEMPIF08_BINDINGS
        OMPI_TRY_FORTRAN_BINDINGS=$OMPI_FORTRAN_USEMPIF08_BINDINGS
        ;;

    xno|xnone)
        AC_MSG_RESULT([no (none)])
        OMPI_MIN_REQUIRED_FORTRAN_BINDINGS=$OMPI_FORTRAN_NO_BINDINGS
        OMPI_TRY_FORTRAN_BINDINGS=$OMPI_FORTRAN_NO_BINDINGS
        ;;

    xmpifh)
        AC_MSG_RESULT([yes (mpif.h)])
        OMPI_MIN_REQUIRED_FORTRAN_BINDINGS=$OMPI_FORTRAN_MPIFH_BINDINGS
        OMPI_TRY_FORTRAN_BINDINGS=$OMPI_FORTRAN_MPIFH_BINDINGS
        ;;

    xusempi)
        AC_MSG_RESULT([yes (mpif.h, mpi module)])
        OMPI_MIN_REQUIRED_FORTRAN_BINDINGS=$OMPI_FORTRAN_USEMPI_BINDINGS
        OMPI_TRY_FORTRAN_BINDINGS=$OMPI_FORTRAN_USEMPI_BINDINGS
        ;;

    *)
        AC_MSG_RESULT([unknown: $binding])
        AC_MSG_WARN([--enable-mpi-fortran supports only one of the following values: yes, all, none, best-effort, mpifh, usempi, or usempif08])
        AC_MSG_ERROR([Cannot continue])
        ;;
esac

AC_MSG_CHECKING([where to install Fortran MPI modules])
AC_ARG_WITH([mpi-moduledir],
    [AS_HELP_STRING([--with-mpi-moduledir],
                    [specify where to install Fortran MPI modules (default: $libdir)])],
    [OMPI_FORTRAN_MODULEDIR=$withval],
    [OMPI_FORTRAN_MODULEDIR=$libdir])
AC_SUBST(OMPI_FORTRAN_MODULEDIR)
AC_MSG_RESULT([$OMPI_FORTRAN_MODULEDIR])

# Remove these when we finally kill them once and for all
AC_ARG_ENABLE([mpi1-compatibility],
    [AS_HELP_STRING([--enable-mpi1-compatibility],
                    [Enable support for MPI-1.x functions removed from the current MPI standard (MPI-3.x). This option will go away in a future release of Open MPI (default: disabled)])])

if test "x$enable_mpi1_compatibility" = "xyes" ; then
ompi_mpi1_support=1
else
ompi_mpi1_support=0
fi


AC_DEFINE_UNQUOTED([OMPI_ENABLE_MPI1_COMPAT], [$ompi_mpi1_support], [whether we want MPI-1.x support])
AC_SUBST([OMPI_ENABLE_MPI1_COMPAT], [$ompi_mpi1_support])
AM_CONDITIONAL([OMPI_ENABLE_MPI1_COMPAT],[test $ompi_mpi1_support = 1])

AC_ARG_ENABLE([dpp],
    [AS_HELP_STRING([--enable-dpp],
                    [Enable the Dynamic Processes with Process Sets (DPP) extensions: MPI_Session_Ipsetop and the MPI_Dict_* functions. They are not part of the MPI standard, and they also need a PMIx with the process set operation interfaces (default: disabled)])])

AC_MSG_CHECKING([whether to build the DPP extensions])
if test "x$enable_dpp" = "xyes" ; then
ompi_enable_dpp=1
AC_MSG_RESULT([yes])
else
ompi_enable_dpp=0
AC_MSG_RESULT([no])
fi

AC_DEFINE_UNQUOTED([OMPI_ENABLE_DPP], [$ompi_enable_dpp],
                   [Whether to build the Dynamic Processes with Process Sets (DPP) extensions])
AM_CONDITIONAL([OMPI_ENABLE_DPP], [test $ompi_enable_dpp = 1])

AC_ARG_ENABLE([grequest-extensions],
    [AS_HELP_STRING([--enable-grequest-extensions],
                    [Enable support for Grequest extensions (default: disabled)])])

if test "x$enable_grequest_extensions" = "xyes" ; then
ompi_grequest_extensions=1
else
ompi_grequest_extensions=0
fi


AC_DEFINE_UNQUOTED([OMPI_ENABLE_GREQUEST_EXTENSIONS], [$ompi_grequest_extensions], [whether we support Grequest extensions])
AC_SUBST([OMPI_ENABLE_GREQUEST_EXTENSIONS], [$ompi_grequest_extensions])
AM_CONDITIONAL([OMPI_ENABLE_GREQUEST_EXTENSIONS],[test $ompi_grequest_extensions = 1])

#
# Do we want to disable MPI parameter checking at run-time?
#

AC_MSG_CHECKING([if want run-time MPI parameter checking])
AC_ARG_WITH([mpi-param-check],
    [AS_HELP_STRING([--with-mpi-param-check(=VALUE)],
                   [behavior of MPI function parameter checking.  Valid values are: always, never, runtime.  If --with-mpi-param-check is specified with no VALUE argument, it is equivalent to a VALUE of "always"; --without-mpi-param-check is equivalent to "never" (default: runtime).])])
mpi_param_check=ompi_mpi_param_check
if test "$with_mpi_param_check" = "no" || \
   test "$with_mpi_param_check" = "never"; then
    mpi_param_check=0
    ompi_param_check=0
    AC_MSG_RESULT([never])
elif test "$with_mpi_param_check" = "yes" || \
     test "$with_mpi_param_check" = "always"; then
    mpi_param_check=1
    ompi_param_check=1
    AC_MSG_RESULT([always])
elif test "$with_mpi_param_check" = "runtime" || \
     test -z "$with_mpi_params_check"; then
    ompi_param_check=1
    AC_MSG_RESULT([runtime])
else
    AC_MSG_RESULT([unknown])
    AC_MSG_WARN([*** Unrecognized --with-mpi-param-check value])
    AC_MSG_WARN([*** See "configure --help" output])
    AC_MSG_WARN([*** Defaulting to "runtime"])
fi
AC_DEFINE_UNQUOTED(MPI_PARAM_CHECK, $mpi_param_check,
    [Whether we want to check MPI parameters always, never, or decide at run-time])
AC_DEFINE_UNQUOTED(OMPI_PARAM_CHECK, $ompi_param_check,
    [Whether we want to check MPI parameters never or possible (an integer constant)])

AC_MSG_CHECKING([if want OMPIO support])
AC_ARG_ENABLE([io-ompio],
    [AS_HELP_STRING([--disable-io-ompio],
        [Disable the ompio MPI-IO component])])
if test "$enable_io_ompio" = "no" ; then
   AC_MSG_RESULT([no])
   ompi_want_ompio=0
else
   AC_MSG_RESULT([yes])
   ompi_want_ompio=1
fi
AM_CONDITIONAL(OMPI_OMPIO_SUPPORT, test "$ompi_want_ompio" = "1")

AC_ARG_ENABLE([deprecate-mpif-h],
              [AS_HELP_STRING([--enable-deprecate-mpif-h],
                              [Mark the mpif.h bindings as deprecated (default: enabled)])])
# If the C binding source files have already been generated (e.g. we are
# building from a release tarball), we can build without Python.  Otherwise
# we need Python to generate them.  Probe for any generated binding rather
# than a single hard-coded name so this stays correct if the per-function
# names change; it only needs updating if the "*_generated.c" suffix
# convention itself changes (see SUFFIXES in ompi/mpi/c/Makefile.am).
AM_PATH_PYTHON([3.6],,[:])
AS_IF([test "$PYTHON" = ":"],
      [AS_IF([! ls "${srcdir}"/ompi/mpi/c/*_generated.c >/dev/null 2>&1],
             [AC_MSG_ERROR([Open MPI requires Python >=3.6 for generating the bindings. Aborting])])])
AM_CONDITIONAL(OMPI_GENERATE_BINDINGS,[test "$PYTHON" != ":"])

#
# Which MPI ABIs do we build?  The primary control is the enumerated
# option --enable-mpi-abi=MODE (following MPICH, pmodels/mpich#7949):
#
#   ompi | no          Open MPI ABI only (no libmpi_abi)
#   standard | forum   MPI Forum standard ABI only (no libmpi) -- ABI-only
#   both | dual | yes  both ABIs (the default); bare --enable-mpi-abi
#                      preserves the historical synonym behavior
#
# The older boolean options --enable-standard-abi and
# --enable-ompi-abi/--disable-ompi-abi are kept as deprecated synonyms.
# All of these resolve down to the two booleans ompi_build_standard_abi
# and ompi_build_ompi_abi that the rest of the tree consumes.
#
AC_MSG_CHECKING([which MPI ABIs to build])
AC_ARG_ENABLE([mpi-abi],
    [AS_HELP_STRING([--enable-mpi-abi@<:@=MODE@:>@],
                    [Which MPI ABIs to build: "ompi" (Open MPI ABI only),
                     "standard"/"forum" (MPI Forum standard ABI only), or
                     "both" (default).  Bare --enable-mpi-abi means
                     "both".])])
AC_ARG_ENABLE([standard-abi],
    [AS_HELP_STRING([--enable-standard-abi],
                    [Deprecated synonym for --enable-mpi-abi=both; use
                     --disable-standard-abi for --enable-mpi-abi=ompi])])
AC_ARG_ENABLE([ompi-abi],
    [AS_HELP_STRING([--disable-ompi-abi],
                    [Deprecated synonym for --enable-mpi-abi=standard
                     (build only the MPI Forum standard ABI)])])

# Start undecided; each input source below sets these to 0/1.
ompi_build_standard_abi=
ompi_build_ompi_abi=

# (a) The enumerated --enable-mpi-abi=MODE option takes precedence.
AS_IF([test -n "${enable_mpi_abi}"],
    [AS_CASE([${enable_mpi_abi}],
        [ompi|no],
            [ompi_build_standard_abi=0
             ompi_build_ompi_abi=1],
        [standard|forum],
            [ompi_build_standard_abi=1
             ompi_build_ompi_abi=0],
        [both|dual|yes],
            [ompi_build_standard_abi=1
             ompi_build_ompi_abi=1],
        [AC_MSG_ERROR([invalid --enable-mpi-abi value "${enable_mpi_abi}"; use ompi, standard, forum, or both])])])

# (b) Otherwise honor the deprecated boolean options, preserving their
# historical semantics, and warn.
AS_IF([test -z "${ompi_build_standard_abi}"],
    [AS_IF([test -n "${enable_standard_abi}" || test -n "${enable_ompi_abi}"],
        [AC_MSG_WARN([--enable-standard-abi and --disable-ompi-abi are deprecated; use --enable-mpi-abi=MODE])])

     AS_IF([test "${enable_standard_abi}" = "no"],
         [ompi_build_standard_abi=0],
         [ompi_build_standard_abi=1])

     AS_IF([test "${enable_ompi_abi}" = "no"],
         [ompi_build_ompi_abi=0],
         [ompi_build_ompi_abi=1])])

# (c) Final validation: at least one ABI must be built.
AS_IF([test "${ompi_build_standard_abi}" = "0" && test "${ompi_build_ompi_abi}" = "0"],
    [AC_MSG_ERROR([cannot disable both ABIs; at least one of the Open MPI ABI and the MPI Forum standard ABI must be built])])

AS_IF([test "${ompi_build_ompi_abi}" = "1" && test "${ompi_build_standard_abi}" = "1"],
          [ompi_mpi_abi_mode="both"],
      [test "${ompi_build_standard_abi}" = "1"],
          [ompi_mpi_abi_mode="standard"],
      [ompi_mpi_abi_mode="ompi"])
AC_MSG_RESULT([${ompi_mpi_abi_mode}])

AC_DEFINE_UNQUOTED([OMPI_BUILD_STANDARD_ABI],[$ompi_build_standard_abi],
                   [Whether we want to build the MPI Forum ABI library])
AM_CONDITIONAL(OMPI_BUILD_STANDARD_ABI,[test $ompi_build_standard_abi = 1])
dnl AS_IF([test $ompi_build_standard_abi -eq 1],
dnl      [gen_abi="yes"],
dnl      [gen_abi="no"])
ompi_mpi_abi_summary="MPI Forum ABI support"
case "$ompi_mpi_abi_mode" in
    both)
        ompi_mpi_gen_abi="yes"
        ;;
    ompi)
        ompi_mpi_gen_abi="no"
        ;;
    standard)
        ompi_mpi_gen_abi="no Fortran bindings available and no OpenSHMEM support"
        ompi_mpi_abi_summary="MPI Forum ABI support only"
        ;;
esac
OPAL_SUMMARY_ADD([Miscellaneous], [$ompi_mpi_abi_summary], [], [$ompi_mpi_gen_abi])

# Warn about the limitations of ABI-only mode.
AS_IF([test "${ompi_build_ompi_abi}" = "0"],
    [AC_MSG_WARN([************************************************************])
     AC_MSG_WARN([Building in ABI-only mode (--enable-mpi-abi=standard)])
     AC_MSG_WARN([Limitations:])
     AC_MSG_WARN([  * No Fortran bindings (mpifort, mpif77, mpif90)])
     AC_MSG_WARN([  * No OpenSHMEM support])
     AC_MSG_WARN([  * Only C/C++ MPI applications are supported])
     AC_MSG_WARN([************************************************************])])

AC_DEFINE_UNQUOTED([OMPI_BUILD_OMPI_ABI], [$ompi_build_ompi_abi],
                   [Whether we are building the traditional Open MPI ABI library])
AC_SUBST([OMPI_BUILD_OMPI_ABI], [$ompi_build_ompi_abi])
AM_CONDITIONAL([OMPI_BUILD_OMPI_ABI], [test $ompi_build_ompi_abi = 1])
AM_CONDITIONAL([OMPI_STANDARD_ABI_ONLY], [test $ompi_build_ompi_abi = 0 && test $ompi_build_standard_abi = 1])
])dnl
