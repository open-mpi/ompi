#
# Copyright (c) 2026      Jeffrey M. Squyres.  All rights reserved.
# $COPYRIGHT$
#
# Additional copyrights may follow
#
# $HEADER$
# SPDX-License-Identifier: BSD-3-Clause-Open-MPI
#
# General unit tests for the OMPI layer (ompi/* top-level directories).
# Sibling directories under ompi/test/ are named for the single MPI
# object or interface that they exercise; this one is the catch-all, with
# one test program per OMPI-layer module.  Each test is a self-checking
# single-process program (no launcher required) that reports through the
# local harness in support.c.
#

# Nearly every test here calls MPI_Init(), and the file test additionally
# opens an MPI_File (io/ompio, which depends on libmca_common_ompio).
# Make "make check" work in an uninstalled --enable-mca-dso build tree.
include $(top_srcdir)/Makefile.mca-dso-check

# A self-contained copy of the test/support harness so that these tests
# do not depend on the top-level test/ tree.
EXTRA_DIST = README.md attr_interlang_source.F90 abi_fortran_f08.f90 values-f.h \
	error_class_f08.f90 strings_f08.f90 info_f08.f90 session_f08.f90 \
	attr_errors_f08.f90 edge_args_f08.f90 no_ierror_usempi.f90 \
	buffers_usempi.f90 param_check_f08.c

check_LIBRARIES = libompitest_support.a
libompitest_support_a_SOURCES = support.c support.h

# NOTE: test program names must avoid Automake's built-in recursive
# target names (info, dvi, ps, pdf, html, tags, check, ...).  The
# ompi/info test is therefore named "info_t" rather than "info".
#
# In ABI-only mode (--disable-ompi-abi) only libmpi_abi is built, so we
# build just the subset of tests that use only the public MPI C API.
# They are compiled with -DMPI_ABI (see AM_CPPFLAGS below) exactly as
# the mpicc_abi wrapper does, which makes <mpi.h> resolve to the MPI
# Forum ABI header, and are linked against libmpi_abi (see
# ompi_test_ldadd).  The tests omitted here call internal OMPI routines
# directly (e.g. ompi_info_get(), ompi_datatype_*(), ompi_seq_tracker_*)
# or exercise Open MPI-specific state (datatype, proc, info_t, info_mpi,
# seq_tracker), and abi_fortran needs the Fortran bindings that are
# disabled in ABI-only mode.
if OMPI_STANDARD_ABI_ONLY
check_PROGRAMS = \
	mpi_init \
	op \
	communicator \
	group \
	attribute \
	keyval_free_ref \
	errhandler \
	request \
	win \
	instance \
	file \
	message \
	hw_resource_info \
	coll_self

# Compile against the MPI Forum ABI header, as the mpicc_abi wrapper
# does.  -DMPI_ABI makes <mpi.h> short-circuit to "standard_abi/mpi.h";
# that header is generated in the build tree under ompi/mpi/c, so add it
# to the include path.
AM_CPPFLAGS = -DMPI_ABI -I$(top_builddir)/ompi/mpi/c
else
check_PROGRAMS = \
	info_t \
	seq_tracker \
	mpi_init \
	op \
	datatype \
	communicator \
	proc \
	group \
	attribute \
	keyval_free_ref \
	errhandler \
	info_mpi \
	request \
	win \
	instance \
	file \
	message \
	abi_fortran \
	hw_resource_info \
	coll_self
endif

TESTS = $(check_PROGRAMS)

# Common link line for OMPI-level unit tests.  These tests call MPI_*
# APIs (libmpi), but they also call internal OMPI routines directly
# (e.g. ompi_info_get(), ompi_datatype_*()) and reference predefined
# objects such as ompi_mpi_int that MPI_* macros expand to; all of those
# live in libopen_mpi.  libopen_mpi is a dependency of libmpi, but the
# linker does not always pull it in transitively (e.g. in some
# uninstalled "make check" / distro linker configurations), so link it
# explicitly.  libopen-pal underlies both.
#
# In ABI-only mode libopen_mpi is not built: the public-API tests built
# here reference only standard MPI_* entry points (plus a few OPAL
# symbols in libopen-pal), so link libmpi_abi
# (OMPI_MAKE_CHECK_LIBMPI_NAME) and libopen-pal only.
if OMPI_STANDARD_ABI_ONLY
ompi_test_ldadd = \
        $(top_builddir)/ompi/lib@OMPI_MAKE_CHECK_LIBMPI_NAME@.la \
        $(top_builddir)/opal/lib@OPAL_LIB_NAME@.la \
        libompitest_support.a
else
ompi_test_ldadd = \
        $(top_builddir)/ompi/lib@OMPI_MAKE_CHECK_LIBMPI_NAME@.la \
        $(top_builddir)/ompi/libopen_mpi.la \
        $(top_builddir)/opal/lib@OPAL_LIB_NAME@.la \
        libompitest_support.a
endif

info_t_SOURCES = info.c
info_t_LDADD = $(ompi_test_ldadd)
info_t_DEPENDENCIES = $(ompi_test_ldadd)

seq_tracker_SOURCES = seq_tracker.c
seq_tracker_LDADD = $(ompi_test_ldadd)
seq_tracker_DEPENDENCIES = $(ompi_test_ldadd)

mpi_init_SOURCES = mpi_init.c
mpi_init_LDADD = $(ompi_test_ldadd)
mpi_init_DEPENDENCIES = $(ompi_test_ldadd)

op_SOURCES = op.c
op_LDADD = $(ompi_test_ldadd)
op_DEPENDENCIES = $(ompi_test_ldadd)

datatype_SOURCES = datatype.c
datatype_LDADD = $(ompi_test_ldadd)
datatype_DEPENDENCIES = $(ompi_test_ldadd)

communicator_SOURCES = communicator.c
communicator_LDADD = $(ompi_test_ldadd)
communicator_DEPENDENCIES = $(ompi_test_ldadd)

proc_SOURCES = proc.c
proc_LDADD = $(ompi_test_ldadd)
proc_DEPENDENCIES = $(ompi_test_ldadd)

group_SOURCES = group.c
group_LDADD = $(ompi_test_ldadd)
group_DEPENDENCIES = $(ompi_test_ldadd)

attribute_SOURCES = attribute.c
attribute_LDADD = $(ompi_test_ldadd)
attribute_DEPENDENCIES = $(ompi_test_ldadd)

keyval_free_ref_SOURCES = keyval_free_ref.c
keyval_free_ref_LDADD = $(ompi_test_ldadd)
keyval_free_ref_DEPENDENCIES = $(ompi_test_ldadd)

errhandler_SOURCES = errhandler.c
errhandler_LDADD = $(ompi_test_ldadd)
errhandler_DEPENDENCIES = $(ompi_test_ldadd)

info_mpi_SOURCES = info_mpi.c
info_mpi_LDADD = $(ompi_test_ldadd)
info_mpi_DEPENDENCIES = $(ompi_test_ldadd)

request_SOURCES = request.c
request_LDADD = $(ompi_test_ldadd)
request_DEPENDENCIES = $(ompi_test_ldadd)

win_SOURCES = win.c
win_LDADD = $(ompi_test_ldadd)
win_DEPENDENCIES = $(ompi_test_ldadd)

instance_SOURCES = instance.c
instance_LDADD = $(ompi_test_ldadd)
instance_DEPENDENCIES = $(ompi_test_ldadd)

file_SOURCES = file.c
file_LDADD = $(ompi_test_ldadd)
file_DEPENDENCIES = $(ompi_test_ldadd)

message_SOURCES = message.c
message_LDADD = $(ompi_test_ldadd)
message_DEPENDENCIES = $(ompi_test_ldadd)

abi_fortran_SOURCES = abi_fortran.c
abi_fortran_LDADD = $(ompi_test_ldadd)
abi_fortran_DEPENDENCIES = $(ompi_test_ldadd)

hw_resource_info_SOURCES = hw_resource_info.c
hw_resource_info_LDADD = $(ompi_test_ldadd)
hw_resource_info_DEPENDENCIES = $(ompi_test_ldadd)

coll_self_SOURCES = coll_self.c
coll_self_LDADD = $(ompi_test_ldadd)
coll_self_DEPENDENCIES = $(ompi_test_ldadd)

# The Fortran attribute test drives the Fortran attribute back-end
# (ompi_attr_create_keyval_fint / set_fint / get_fint), which is only
# reachable through the mpif.h bindings.  Build it only when those
# bindings are present.
# --------------------------------------------------------------------------
# C <-> Fortran attribute interlanguage test.  Ported from
# open-mpi/ompi-tests simple/attr: a Fortran driver
# (attr_interlang_source.F90, a template) plus a shared C back-end
# (attr_interlang.c) exhaustively exercise the 9 cases of setting an
# attribute in one language and reading it in another (C, Fortran MPI-1
# default-INTEGER, Fortran MPI-2 address-kind), for communicators,
# datatypes, and windows.  Single process (MPI_COMM_SELF / MPI_INTEGER /
# a local window).  Built in all three Fortran flavors, each generated
# from the template by sed.  (The C back-end uses deprecated MPI-1
# attribute calls on purpose; it silences the deprecation warnings itself,
# after including ompi_config.h, rather than via a -D here.)
# --------------------------------------------------------------------------
# Empty, but kept so the shared attr_interlang.c object is named
# per-program (each flavor compiles it with its own Fortran flags).
attr_interlang_cppflags =
# Fortran INCLUDE path: generated mpif.h (build tree) + its mpif-*.h
# fragments (source tree) + values-f.h (this directory).
attr_interlang_fcflags = -I$(top_builddir)/ompi/include \
	-I$(top_srcdir)/ompi/include -I$(srcdir)

CLEANFILES = attr_interlang_mpifh.f90 attr_interlang_usempi.f90 \
	attr_interlang_usempif08.f90

if OMPI_BUILD_FORTRAN_MPIFH_BINDINGS
check_PROGRAMS += attr_interlang_mpifh
attr_interlang_mpifh_SOURCES = attr_interlang.c
nodist_attr_interlang_mpifh_SOURCES = attr_interlang_mpifh.f90
attr_interlang_mpifh_CPPFLAGS = $(attr_interlang_cppflags)
attr_interlang_mpifh_FCFLAGS = $(attr_interlang_fcflags)
attr_interlang_mpifh_LDADD = \
	$(top_builddir)/ompi/mpi/fortran/mpif-h/libmpi_mpifh.la \
	$(top_builddir)/ompi/lib@OMPI_MAKE_CHECK_LIBMPI_NAME@.la \
	$(top_builddir)/ompi/libopen_mpi.la \
	$(top_builddir)/opal/lib@OPAL_LIB_NAME@.la
attr_interlang_mpifh_DEPENDENCIES = $(attr_interlang_mpifh_LDADD)
attr_interlang_mpifh.f90: $(srcdir)/attr_interlang_source.F90
	$(AM_V_GEN)rm -f $@; sed \
	  -e 's/FORTRAN_SUB_LINE1/implicit none/g' \
	  -e 's@FORTRAN_SUB_LINE2@include "mpif.h"@g' \
	  -e 's/FORTRAN_[A-Z]*_TYPE/integer/g' \
	  $(srcdir)/attr_interlang_source.F90 > $@
endif

if OMPI_BUILD_FORTRAN_USEMPI_IGNORE_TKR_BINDINGS
check_PROGRAMS += attr_interlang_usempi
attr_interlang_usempi_SOURCES = attr_interlang.c
nodist_attr_interlang_usempi_SOURCES = attr_interlang_usempi.f90
attr_interlang_usempi_CPPFLAGS = $(attr_interlang_cppflags)
attr_interlang_usempi_FCFLAGS = $(attr_interlang_fcflags) \
	$(OMPI_FC_MODULE_FLAG)$(top_builddir)/ompi/mpi/fortran/use-mpi-ignore-tkr \
	$(OMPI_FC_MODULE_FLAG)$(top_builddir)/ompi/mpi/fortran/use-mpi
attr_interlang_usempi_LDADD = \
	$(top_builddir)/ompi/mpi/fortran/use-mpi-ignore-tkr/libmpi_usempi_ignore_tkr.la \
	$(top_builddir)/ompi/mpi/fortran/mpif-h/libmpi_mpifh.la \
	$(top_builddir)/ompi/lib@OMPI_MAKE_CHECK_LIBMPI_NAME@.la \
	$(top_builddir)/ompi/libopen_mpi.la \
	$(top_builddir)/opal/lib@OPAL_LIB_NAME@.la
attr_interlang_usempi_DEPENDENCIES = $(attr_interlang_usempi_LDADD)
attr_interlang_usempi.f90: $(srcdir)/attr_interlang_source.F90
	$(AM_V_GEN)rm -f $@; sed \
	  -e 's/FORTRAN_SUB_LINE1/use mpi/g' \
	  -e 's/FORTRAN_SUB_LINE2/implicit none/g' \
	  -e 's/FORTRAN_[A-Z]*_TYPE/integer/g' \
	  $(srcdir)/attr_interlang_source.F90 > $@

# use mpi unit test for the subroutines that the standard defines without
# an ierror argument (MPI_Pcontrol, MPI_F_sync_reg).
check_PROGRAMS += no_ierror_usempi
no_ierror_usempi_SOURCES = no_ierror_usempi.f90
no_ierror_usempi_FCFLAGS = \
	$(OMPI_FC_MODULE_FLAG)$(top_builddir)/ompi/mpi/fortran/use-mpi-ignore-tkr \
	$(OMPI_FC_MODULE_FLAG)$(top_builddir)/ompi/mpi/fortran/use-mpi
no_ierror_usempi_LDADD = \
	$(top_builddir)/ompi/mpi/fortran/use-mpi-ignore-tkr/libmpi_usempi_ignore_tkr.la \
	$(top_builddir)/ompi/mpi/fortran/mpif-h/libmpi_mpifh.la \
	$(top_builddir)/ompi/lib@OMPI_MAKE_CHECK_LIBMPI_NAME@.la \
	$(top_builddir)/ompi/libopen_mpi.la \
	$(top_builddir)/opal/lib@OPAL_LIB_NAME@.la
no_ierror_usempi_DEPENDENCIES = $(no_ierror_usempi_LDADD)

# use mpi unit test for procedures with choice buffers.  With TS 29113,
# these calls go to the generated _FTS procedures and their C wrappers
# (api_f90_generated.F90, base/api_f90_generated.c), not to the mpif.h
# or mpi_f08 bindings.
check_PROGRAMS += buffers_usempi
buffers_usempi_SOURCES = buffers_usempi.f90
buffers_usempi_FCFLAGS = $(no_ierror_usempi_FCFLAGS)
buffers_usempi_LDADD = $(no_ierror_usempi_LDADD)
buffers_usempi_DEPENDENCIES = $(buffers_usempi_LDADD)
endif

if OMPI_BUILD_FORTRAN_USEMPIF08_BINDINGS
check_PROGRAMS += attr_interlang_usempif08
attr_interlang_usempif08_SOURCES = attr_interlang.c
nodist_attr_interlang_usempif08_SOURCES = attr_interlang_usempif08.f90
attr_interlang_usempif08_CPPFLAGS = $(attr_interlang_cppflags)
attr_interlang_usempif08_FCFLAGS = $(attr_interlang_fcflags) \
	$(OMPI_FC_MODULE_FLAG)$(top_builddir)/ompi/mpi/fortran/use-mpi-f08 \
	$(OMPI_FC_MODULE_FLAG)$(top_builddir)/ompi/mpi/fortran/use-mpi-f08/mod \
	$(OMPI_FC_MODULE_FLAG)$(top_builddir)/ompi/mpi/fortran/use-mpi-ignore-tkr \
	$(OMPI_FC_MODULE_FLAG)$(top_builddir)/ompi/mpi/fortran/use-mpi
attr_interlang_usempif08_LDADD = \
	$(top_builddir)/ompi/mpi/fortran/use-mpi-f08/libmpi_usempif08.la \
	$(top_builddir)/ompi/mpi/fortran/use-mpi-ignore-tkr/libmpi_usempi_ignore_tkr.la \
	$(top_builddir)/ompi/mpi/fortran/mpif-h/libmpi_mpifh.la \
	$(top_builddir)/ompi/lib@OMPI_MAKE_CHECK_LIBMPI_NAME@.la \
	$(top_builddir)/ompi/libopen_mpi.la \
	$(top_builddir)/opal/lib@OPAL_LIB_NAME@.la
attr_interlang_usempif08_DEPENDENCIES = $(attr_interlang_usempif08_LDADD)
attr_interlang_usempif08.f90: $(srcdir)/attr_interlang_source.F90
	$(AM_V_GEN)rm -f $@; sed \
	  -e 's/FORTRAN_SUB_LINE1/use mpi_f08/g' \
	  -e 's/FORTRAN_SUB_LINE2/implicit none/g' \
	  -e 's/FORTRAN_COMM_TYPE/type(MPI_Comm)/g' \
	  -e 's/FORTRAN_WIN_TYPE/type(MPI_Win)/g' \
	  -e 's/FORTRAN_DATATYPE_TYPE/type(MPI_Datatype)/g' \
	  -e 's/MPI_NULL_COPY_FN/MPI_COMM_NULL_COPY_FN/g' \
	  -e 's/MPI_NULL_DELETE_FN/MPI_COMM_NULL_DELETE_FN/g' \
	  $(srcdir)/attr_interlang_source.F90 > $@

# Module search path and link line shared by the stand-alone mpi_f08
# test programs below.
f08_test_fcflags = \
	$(OMPI_FC_MODULE_FLAG)$(top_builddir)/ompi/mpi/fortran/use-mpi-f08 \
	$(OMPI_FC_MODULE_FLAG)$(top_builddir)/ompi/mpi/fortran/use-mpi-f08/mod \
	$(OMPI_FC_MODULE_FLAG)$(top_builddir)/ompi/mpi/fortran/use-mpi-ignore-tkr \
	$(OMPI_FC_MODULE_FLAG)$(top_builddir)/ompi/mpi/fortran/use-mpi
f08_test_ldadd = \
	$(top_builddir)/ompi/mpi/fortran/use-mpi-f08/libmpi_usempif08.la \
	$(top_builddir)/ompi/mpi/fortran/use-mpi-ignore-tkr/libmpi_usempi_ignore_tkr.la \
	$(top_builddir)/ompi/mpi/fortran/mpif-h/libmpi_mpifh.la \
	$(top_builddir)/ompi/lib@OMPI_LIBMPI_NAME@.la \
	$(top_builddir)/ompi/libopen_mpi.la \
	$(top_builddir)/opal/lib@OPAL_LIB_NAME@.la

# mpi_f08 unit test for MPI_Abi_get/set_fortran_booleans.  Unlike the C
# abi_fortran test, this one goes through the generated mpi_f08 bindings
# and therefore exercises the LOGICAL_PTR / LOGICAL_PTR_OUT type machinery
# in the Fortran binding generator.
check_PROGRAMS += abi_fortran_f08
abi_fortran_f08_SOURCES = abi_fortran_f08.f90
abi_fortran_f08_FCFLAGS = $(f08_test_fcflags)
abi_fortran_f08_LDADD = $(f08_test_ldadd)
abi_fortran_f08_DEPENDENCIES = $(abi_fortran_f08_LDADD)

# mpi_f08 unit tests for bindings generated from the templates in
# ompi/mpi/fortran/use-mpi-f08/*.c.in:
#   error_class_f08 - MPI_Add_error_class/code/string,
#                     MPI_Remove_error_class/code/string
#   strings_f08     - character IN/OUT arguments (the CHAR_ARRAY and
#                     CHAR_ARRAY_OUT generator types): blank padding, no
#                     overrun of the Fortran buffer, blank stripping
#   info_f08        - MPI_Info_get, _get_nthkey, _get_string, _get_valuelen
#   session_f08     - MPI_Session_get_nth_pset, MPI_Session_get_pset_info
#   attr_errors_f08 - errors of MPI_{Comm,Win,Type}_{get,set}_attr: invalid
#                     handles and keyvals, failing delete callbacks, and
#                     the error handlers they call
#   edge_args_f08   - edge cases of arguments: MPI_Startall counts,
#                     MPI_Comm_test_inter of MPI_COMM_NULL, MPI_Graph_create
#                     with no nodes, MPI_Comm_idup, MPI_COUNT_KIND
#                     MPI_Type_create_resized, MPI_Allgatherv_init with
#                     MPI_IN_PLACE, scatters with MPI_BOTTOM buffers,
#                     MPI_Cart_sub without a Cartesian topology,
#                     MPI_Dist_graph_neighbors with MPI_UNWEIGHTED
# param_check_f08.c tells error_class_f08, attr_errors_f08 and
# edge_args_f08 whether MPI parameter checking is on: they skip the
# checks of invalid arguments that only the parameter checks reject.
# Some of the tests in ../mpirun (check-mpirun) use it too.
check_PROGRAMS += error_class_f08 strings_f08 info_f08 session_f08 \
	attr_errors_f08 edge_args_f08
error_class_f08_SOURCES = error_class_f08.f90 param_check_f08.c
error_class_f08_FCFLAGS = $(f08_test_fcflags)
error_class_f08_LDADD = $(f08_test_ldadd)
error_class_f08_DEPENDENCIES = $(error_class_f08_LDADD)
strings_f08_SOURCES = strings_f08.f90
strings_f08_FCFLAGS = $(f08_test_fcflags)
strings_f08_LDADD = $(f08_test_ldadd)
strings_f08_DEPENDENCIES = $(strings_f08_LDADD)
info_f08_SOURCES = info_f08.f90
info_f08_FCFLAGS = $(f08_test_fcflags)
info_f08_LDADD = $(f08_test_ldadd)
info_f08_DEPENDENCIES = $(info_f08_LDADD)
session_f08_SOURCES = session_f08.f90
session_f08_FCFLAGS = $(f08_test_fcflags)
session_f08_LDADD = $(f08_test_ldadd)
session_f08_DEPENDENCIES = $(session_f08_LDADD)
attr_errors_f08_SOURCES = attr_errors_f08.f90 param_check_f08.c
attr_errors_f08_FCFLAGS = $(f08_test_fcflags)
attr_errors_f08_LDADD = $(f08_test_ldadd)
attr_errors_f08_DEPENDENCIES = $(attr_errors_f08_LDADD)
edge_args_f08_SOURCES = edge_args_f08.f90 param_check_f08.c
edge_args_f08_FCFLAGS = $(f08_test_fcflags)
edge_args_f08_LDADD = $(f08_test_ldadd)
edge_args_f08_DEPENDENCIES = $(edge_args_f08_LDADD)
endif

# attr_errors_f08.f90 and edge_args_f08.f90 define modules.  The name of the module file
# depends on the compiler, so remove all of them.
MOSTLYCLEANFILES = *.mod

distclean-local:
	rm -rf *.dSYM .deps .libs *.log *.o *.trs $(check_PROGRAMS) Makefile
