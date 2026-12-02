# -*- makefile -*-
#
# Copyright (c) 2019      Cisco Systems, Inc.  All rights reserved.
# Copyright (c) 2020      Research Organization for Information Science
#                         and Technology (RIST).  All rights reserved.
# Copyright (C) 2026      Triad National Security, LLC. All rights
#                         reserved.
#
# $COPYRIGHT$
#
# Additional copyrights may follow
#
# $HEADER$
# SPDX-License-Identifier: BSD-3-Clause-Open-MPI
#

include $(top_srcdir)/Makefile.ompi-rules

# This Makefile is only relevant if we're building the "use mpi_f08"
# MPI bindings.
if OMPI_BUILD_FORTRAN_USEMPIF08_BINDINGS

# This directory only exists so that we can separate C compilation
# from Fortran compilation.  Specifically: note that Automake's
# Fortran-buidling rules uses CPPFLAGS and AM_CPPFLAGS.  This can
# cause weirdness (e.g.,
# https://github.com/open-mpi/ompi/issues/7253).  So when compiling
# Fortran, we should zero out CPPFLAGS and AM_CPPFLAGS.

# HOWEVER, we have one .c file in the use-mpi-f08 library.  So we have
# to split it out to its own directory / Makefile.am where CPPFLAGS /
# AM_CPPFLAGS are *not* zeroed out.

noinst_LTLIBRARIES = libusempif08_ccode.la

libusempif08_ccode_la_SOURCES = \
        ts.h \
        bigcount.h \
        cart_sub_f08.c \
        datarep_f08.h \
        datarep_f08.c \
        api_f08_generated.c \
	ompi_type_get_extent_f_c.c \
	ompi_type_get_envelope_f_c.c \
        ompi_type_get_contents_f_c.c

if OMPI_FORTRAN_HAVE_TS
libusempif08_ccode_la_SOURCES += \
        ts.c
endif
#
# api_f08_generated.c should work with all compilers, supporting CFI or TS 29113 support
# through macros in ts.h and ts.c.
#

include ../Makefile.prototype_files
template_files =${prototype_files:%=$(abs_top_srcdir)/ompi/mpi/fortran/use-mpi-f08/%}

api_f08_generated.c: $(template_files) $(OMPI_BINDINGS_GENERATOR)
	$(OMPI_V_GEN) $(PYTHON) $(top_srcdir)/ompi/mpi/bindings/bindings.py \
	    --builddir $(abs_top_builddir) \
	    --srcdir $(abs_top_srcdir) \
	    --output $(abs_builddir)/$@ \
	    fortran \
	    code \
	    --lang c \
	    --prototype-files $(template_files)

# Delete generated files on maintainer-clean
MAINTAINERCLEANFILES = api_f08_generated.c
if OPAL_DEVEL_BUILD
CLEANFILES += api_f08_generated.c
endif

endif
