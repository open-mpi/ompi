# Copyright (c) 2025-2026 Bull SAS.  All rights reserved.
# Copyright (c) 2026      Jeffrey M. Squyres.  All rights reserved.
# $COPYRIGHT$
#
# Additional copyrights may follow
#
# $HEADER$
# SPDX-License-Identifier: BSD-3-Clause-Open-MPI
#

#AM_CPPFLAGS = $(common_ubcl_CPPFLAGS)

ompi_common_ubcl_sources  = \
	common_ubcl.c \
	common_ubcl.h

lib_LTLIBRARIES =
noinst_LTLIBRARIES =

#Common component naming is forced by MCA_PROCESS_COMPONENT in config/opal_mca.m4
# to lib${<PROJECT>_LIB_NAME}mca_common_ubcl.la but OMPI_LIB_NAME does not exist
# so let's hope that no other project name is empty or there are no other common
comp_inst = libmca_common_ubcl.la
comp_noinst = libmca_common_ubcl_noinst.la

if MCA_BUILD_ompi_common_ubcl_DSO
lib_LTLIBRARIES += $(comp_inst)
else
noinst_LTLIBRARIES += $(comp_noinst)
endif

libmca_common_ubcl_la_SOURCES = $(ompi_common_ubcl_sources)
libmca_common_ubcl_la_CFLAGS = $(ompi_common_ubcl_CFLAGS)
libmca_common_ubcl_la_CPPFLAGS = $(ompi_common_ubcl_CPPFLAGS)
libmca_common_ubcl_la_LDFLAGS = $(ompi_common_ubcl_LDFLAGS)
libmca_common_ubcl_la_LIBADD = $(ompi_common_ubcl_LIBS) \
	$(OPAL_TOP_BUILDDIR)/opal/mca/common/ubcl/lib@OPAL_LIB_NAME@mca_common_ubcl.la

libmca_common_ubcl_noinst_la_SOURCES = $(ompi_common_ubcl_sources)
libmca_common_ubcl_noinst_la_CPPFLAGS = $(ompi_common_ubcl_CPPFLAGS)
libmca_common_ubcl_noinst_la_LDFLAGS = $(ompi_common_ubcl_LDFLAGS)

# Conditionally install the header files

if WANT_INSTALL_HEADERS
ompidir = $(ompiincludedir)/$(subdir)
ompi_HEADERS = common_ubcl.h
endif


# This library is linked against various MCA components.
# There's two cases:
#
# 1. libmca_common_ubcl.la is a shared library.  By linking that shared
# library to all components that need it, the OS linker will
# automatically load it into the process as necessary, and there will
# only be one copy (i.e., all the components will share *one* copy of
# the code and data).
#
# 2. libmca_common_ubcl.la is a static library.  In this case, it will
# be rolled up into the top-level libmpi.la.  It will also be rolled
# into each component, but then the component will also be rolled up
# into the upper-level libmpi.la.  Linkers universally know how to
# "figure this out" so that we end up with only one copy of the code
# and data.
#
# As per above, we'll either have an installable or noinst result.
# The installable one should follow the same MCA prefix naming rules
# (i.e., libmca_<type>_<name>.la).  The noinst one can be named
# whatever it wants, although libmca_<type>_<name>_noinst.la is
# recommended.

# To simplify components that link to this library, we will *always*
# have an output libtool library named libmca_<type>_<name>.la -- even
# for case 2) described above (i.e., so there's no conditional logic
# necessary in component Makefile.am's that link to this library).
# Hence, if we're creating a noinst version of this library (i.e.,
# case 2), we sym link it to the libmca_<type>_<name>.la name
# (libtool will do the Right Things under the covers).  See the
# all-local and clean-local rules, below, for how this is effected.
# These two rules will sym link the "noinst" libtool library filename
# to the installable libtool library filename in the case where we are
# compiling this component statically (case 2), described above).
OMPI_V_LN_SCOMP = $(ompi__v_LN_SCOMP_$V)
ompi__v_LN_SCOMP_ = $(ompi__v_LN_SCOMP_$(AM_DEFAULT_VERBOSITY))
ompi__v_LN_SCOMP_0 = @echo "  LN_S    " `basename $(comp_inst)`;

all-local:
	$(OMPI_V_LN_SCOMP) if test -z "$(lib_LTLIBRARIES)"; then \
	  rm -f "$(comp_inst)"; \
	  $(LN_S) "$(comp_noinst)" "$(comp_inst)"; \
	fi

clean-local:
	if test -z "$(lib_LTLIBRARIES)"; then \
	  rm -f "$(comp_inst)"; \
	fi
