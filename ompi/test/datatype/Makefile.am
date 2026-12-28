#
# Copyright (c) 2004-2009 The University of Tennessee and The University
#                         of Tennessee Research Foundation.  All rights
#                         reserved.
# Copyright (c) 2006-2015 Cisco Systems, Inc.  All rights reserved.
# Copyright (c) 2009      Oak Ridge National Labs.  All rights reserved.
# Copyright (c) 2014-2019 Research Organization for Information Science
#                         and Technology (RIST).  All rights reserved.
# Copyright (c) 2016      IBM Corporation.  All rights reserved.
# Copyright (c) 2026      Jeffrey M. Squyres.  All rights reserved.
# Copyright (c) 2026      NVIDIA Corporation.  All rights reserved.
# $COPYRIGHT$
#
# Additional copyrights may follow
#
# $HEADER$
# SPDX-License-Identifier: BSD-3-Clause-Open-MPI
#
# Single-process tests of the OMPI datatype engine (ompi/datatype) and
# the MPI datatype API.  The OPAL-level datatype tests, which link only
# against libopen-pal, remain in test/datatype.
#

# mpi_datatype_bigcount calls MPI_Init().  Make "make check" work in an
# uninstalled --enable-mca-dso build tree.
include $(top_srcdir)/Makefile.mca-dso-check

# to_self and reduce_local are built but not run, as they were in
# test/datatype before this directory existed.  (reduce_local is driven
# by getopt() command-line arguments; see check_op.sh.)
#
# In ABI-only mode (--disable-ompi-abi) only libmpi_abi is built.  Every
# test here except sizedtypes either links libopen_mpi, calls
# ompi_datatype_*()/opal_datatype_*() directly, or (mpi_datatype_bigcount)
# touches Open MPI-specific MPI_Status fields that the Forum ABI does not
# expose.  So in ABI-only mode we build only sizedtypes, which uses just
# the public MPI datatype API; it is compiled with -DMPI_ABI (as the
# mpicc_abi wrapper does) and linked against libmpi_abi.
if OMPI_STANDARD_ABI_ONLY
TESTS = sizedtypes
MPI_CHECKS =
# -DMPI_ABI makes <mpi.h> short-circuit to "standard_abi/mpi.h", which is
# generated in the build tree under ompi/mpi/c.
AM_CPPFLAGS = -DMPI_ABI -I$(top_builddir)/ompi/mpi/c
else
TESTS = \
        position \
        position_noncontig \
        ddt_test \
        ddt_raw \
        ddt_raw2 \
        unpack_ooo \
        ddt_pack \
        resized_extent \
        external32 \
        large_data \
        partial \
        ompi_datatype_bigcount \
        mpi_datatype_bigcount \
        sizedtypes \
        abi_set_fortran_info \
        opt_desc_equiv

MPI_CHECKS = to_self pack_description_sweep reduce_local
endif

check_PROGRAMS = $(TESTS) $(MPI_CHECKS)

common_ldflags = $(OMPI_PKG_CONFIG_LDFLAGS)

# Tests that call MPI_* APIs must link libmpi.  They also reference
# internal OMPI symbols -- e.g. predefined datatype objects such as
# ompi_mpi_int (pulled in via MPI_* macro expansion) and, for the
# datatype-engine tests, ompi_datatype_* routines called directly --
# which live in libopen_mpi.  libopen_mpi is a dependency of libmpi, but
# the linker does not always pull it in transitively (e.g. in some
# uninstalled "make check" / distro linker configurations), so link it
# explicitly.
# In ABI-only mode libopen_mpi is not built; the only test built here
# (sizedtypes) uses just the public MPI datatype API, so link
# libmpi_abi (OMPI_MAKE_CHECK_LIBMPI_NAME) and libopen-pal only.
if OMPI_STANDARD_ABI_ONLY
mpi_ldadd = \
        $(top_builddir)/ompi/lib@OMPI_MAKE_CHECK_LIBMPI_NAME@.la \
        $(top_builddir)/opal/lib@OPAL_LIB_NAME@.la
else
mpi_ldadd = \
        $(top_builddir)/ompi/lib@OMPI_MAKE_CHECK_LIBMPI_NAME@.la \
        $(top_builddir)/ompi/libopen_mpi.la \
        $(top_builddir)/opal/lib@OPAL_LIB_NAME@.la
endif

# Tests that exercise only the internal datatype engine (no MPI_* APIs)
# link libopen_mpi directly for the internal OMPI symbols; they do not
# need libmpi.
internal_ldadd = \
        $(top_builddir)/ompi/libopen_mpi.la \
        $(top_builddir)/opal/lib@OPAL_LIB_NAME@.la

unpack_ooo_SOURCES = unpack_ooo.c ddt_lib.c ddt_lib.h
unpack_ooo_LDFLAGS = $(common_ldflags)
unpack_ooo_LDADD = $(mpi_ldadd)

ddt_test_SOURCES = ddt_test.c ddt_lib.c ddt_lib.h
ddt_test_LDFLAGS = $(common_ldflags)
ddt_test_LDADD = $(mpi_ldadd)

ddt_raw_SOURCES = ddt_raw.c ddt_lib.c ddt_lib.h
ddt_raw_LDFLAGS = $(common_ldflags)
ddt_raw_LDADD = $(mpi_ldadd)

ddt_raw2_SOURCES = ddt_raw2.c ddt_lib.c ddt_lib.h
ddt_raw2_LDFLAGS = $(common_ldflags)
ddt_raw2_LDADD = $(mpi_ldadd)

ddt_pack_SOURCES = ddt_pack.c
ddt_pack_LDFLAGS = $(common_ldflags)
ddt_pack_LDADD = $(internal_ldadd)

resized_extent_SOURCES = resized_extent.c
resized_extent_LDFLAGS = $(common_ldflags)
resized_extent_LDADD = $(internal_ldadd)

position_SOURCES = position.c
position_LDFLAGS = $(common_ldflags)
position_LDADD = $(internal_ldadd)

position_noncontig_SOURCES = position_noncontig.c
position_noncontig_LDFLAGS = $(common_ldflags)
position_noncontig_LDADD = $(internal_ldadd)

to_self_SOURCES = to_self.c datatype_corpus.c datatype_corpus.h
to_self_LDFLAGS = $(common_ldflags)
to_self_LDADD = $(mpi_ldadd) $(opal_dl_dlopen_LIBS)

opt_desc_equiv_SOURCES = opt_desc_equiv.c datatype_corpus.c datatype_corpus.h
opt_desc_equiv_LDFLAGS = $(common_ldflags)
opt_desc_equiv_LDADD = $(mpi_ldadd)

pack_description_sweep_SOURCES = pack_description_sweep.c
pack_description_sweep_LDFLAGS = $(common_ldflags)
pack_description_sweep_LDADD = $(mpi_ldadd)

large_data_SOURCES = large_data.c
large_data_LDFLAGS = $(common_ldflags)
large_data_LDADD = $(internal_ldadd)

ompi_datatype_bigcount_SOURCES = ompi_datatype_bigcount.c
ompi_datatype_bigcount_LDFLAGS = $(common_ldflags)
ompi_datatype_bigcount_LDADD = $(internal_ldadd)

mpi_datatype_bigcount_SOURCES = mpi_datatype_bigcount.c
mpi_datatype_bigcount_LDFLAGS = $(common_ldflags)
mpi_datatype_bigcount_LDADD = $(mpi_ldadd)

external32_SOURCES = external32.c
external32_LDFLAGS = $(common_ldflags)
external32_LDADD = $(internal_ldadd)

reduce_local_SOURCES = reduce_local.c
reduce_local_LDFLAGS = $(common_ldflags)
reduce_local_LDADD = $(mpi_ldadd)

partial_SOURCES = partial.c
partial_LDFLAGS = $(common_ldflags)
partial_LDADD = $(internal_ldadd)

sizedtypes_SOURCES = sizedtypes.c
sizedtypes_LDFLAGS = $(common_ldflags)
sizedtypes_LDADD = $(mpi_ldadd)

abi_set_fortran_info_SOURCES = abi_set_fortran_info.c
abi_set_fortran_info_LDFLAGS = $(common_ldflags)
abi_set_fortran_info_LDADD = $(mpi_ldadd)

distclean-local:
	rm -rf *.dSYM .deps .libs *.log *.o *.trs $(check_PROGRAMS) Makefile
