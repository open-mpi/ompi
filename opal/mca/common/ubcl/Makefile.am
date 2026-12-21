#
# Copyright (c) 2020-2024 Bull SAS.  All rights reserved.
# Copyright (c) 2026      Jeffrey M. Squyres.  All rights reserved.
# $COPYRIGHT$
#
# Additional copyrights may follow
#
# $HEADER$
# SPDX-License-Identifier: BSD-3-Clause-Open-MPI
#

# Note that building this common component statically and linking
# against other dynamic components is *not* supported!

# Header files

headers = \
    common_ubcl.h

# Source files

sources = \
    common_ubcl.c

# Help file

dist_opaldata_DATA = \
	help-mpi-common-ubcl.txt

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

common_ubcl_CFLAGS= -Werror -Wall

lib_LTLIBRARIES =
noinst_LTLIBRARIES =
comp_inst = lib@OPAL_LIB_NAME@mca_common_ubcl.la
comp_noinst = lib@OPAL_LIB_NAME@mca_common_ubcl_noinst.la

if MCA_BUILD_opal_common_ubcl_DSO
lib_LTLIBRARIES += $(comp_inst)
else
noinst_LTLIBRARIES += $(comp_noinst)
endif

lib@OPAL_LIB_NAME@mca_common_ubcl_la_SOURCES = \
        $(headers) $(sources)
lib@OPAL_LIB_NAME@mca_common_ubcl_la_CFLAGS = \
		$(common_ubcl_CFLAGS)
lib@OPAL_LIB_NAME@mca_common_ubcl_la_CPPFLAGS = \
		$(common_ubcl_CPPFLAGS)
lib@OPAL_LIB_NAME@mca_common_ubcl_la_LDFLAGS = \
		$(common_ubcl_LDFLAGS)
lib@OPAL_LIB_NAME@mca_common_ubcl_la_LIBADD = \
		$(common_ubcl_LIBS) \
		$(top_builddir)/opal/lib@OPAL_LIB_NAME@.la

lib@OPAL_LIB_NAME@mca_common_ubcl_noinst_la_SOURCES = \
        $(headers) $(sources)
lib@OPAL_LIB_NAME@mca_common_ubcl_noinst_la_CFLAGS = \
		$(common_ubcl_CFLAGS)
lib@OPAL_LIB_NAME@mca_common_ubcl_noinst_la_CPPFLAGS = \
		$(common_ubcl_CPPFLAGS)
lib@OPAL_LIB_NAME@mca_common_ubcl_noinst_la_LDFLAGS = \
		$(common_ubcl_LDFLAGS)
lib@OPAL_LIB_NAME@mca_common_ubcl_noinst_la_LIBADD = \
		$(common_ubcl_LIBS)

# Conditionally install the header files

if WANT_INSTALL_HEADERS
opaldir = $(opalincludedir)/$(subdir)
opal_HEADERS = $(headers)
endif

# These two rules will sym link the "noinst" libtool library filename
# to the installable libtool library filename in the case where we are
# compiling this component statically (case 2), described above).

# See Makefile.ompi-rules for an explanation of the "V" macros, below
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
