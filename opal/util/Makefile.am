#
# Copyright (c) 2004-2005 The Trustees of Indiana University and Indiana
#                         University Research and Technology
#                         Corporation.  All rights reserved.
# Copyright (c) 2004-2005 The University of Tennessee and The University
#                         of Tennessee Research Foundation.  All rights
#                         reserved.
# Copyright (c) 2004-2005 High Performance Computing Center Stuttgart,
#                         University of Stuttgart.  All rights reserved.
# Copyright (c) 2004-2005 The Regents of the University of California.
#                         All rights reserved.
# Copyright (c) 2007-2022 Cisco Systems, Inc.  All rights reserved
# Copyright (c) 2013-2026 NVIDIA Corporation.  All rights reserved.
# Copyright (c) 2013      Intel, Inc. All rights reserved
# Copyright (c) 2016      Los Alamos National Security, LLC. All rights
#                         reserved.
# Copyright (c) 2016      Research Organization for Information Science
#                         and Technology (RIST). All rights reserved.
# Copyright (c) 2016-2017 IBM Corporation. All rights reserved.
# Copyright (c) 2020-2026 Amazon.com, Inc. or its affiliates.
#                         All Rights reserved.
# Copyright (c) 2021      Google, LLC. All rights reserved.
# Copyright (c) 2025      Jeffrey M. Squyres.  All rights reserved.
# Copyright (c) 2026      Stony Brook University.  All rights reserved.
# $COPYRIGHT$
#
# Additional copyrights may follow
#
# $HEADER$
# SPDX-License-Identifier: BSD-3-Clause-Open-MPI
#

include $(top_srcdir)/Makefile.ompi-rules

SUBDIRS = \
        json \
        keyval

EXTRA_DIST = \
        help-opal-util.txt \
        json/help-json.txt \
        convert-help-files-to-c-code.py

noinst_LTLIBRARIES = libopalutil.la libopalutil_core.la

AM_CPPFLAGS = $(LTDLINCL)

# Source code files

headers = \
        alfg.h \
        arch.h \
        argv.h \
        basename.h \
	bipartite_graph.h \
	bipartite_graph_internal.h \
        bit_ops.h \
        clock_gettime.h \
        cmd_line.h \
        count_disp_array.h \
	ethtool.h \
        error.h \
	event.h \
        fd.h \
        few.h \
        if.h \
        keyval_parse.h \
        malloc.h \
        misc.h \
        net.h \
        numtostr.h \
        opal_environ.h \
        opal_getcwd.h \
        os_dirpath.h \
        os_path.h \
        output.h \
        path.h \
        printf.h \
        proc.h \
        show_help.h \
        stacktrace.h \
        string_copy.h \
        sys_limits.h \
        timings.h \
        uri.h \
        info_subscriber.h \
	info.h \
	minmax.h \
	sha256.h

libopalutil_la_SOURCES = \
        $(headers) \
	ethtool.c \
	event.c \
        if.c \
        net.c \
        info_subscriber.c \
        info.c

libopalutil_core_la_SOURCES = \
        alfg.c \
        arch.c \
        argv.c \
        basename.c \
	bipartite_graph.c \
        cmd_line.c \
        error.c \
        fd.c \
        few.c \
        keyval_parse.c \
        malloc.c \
        numtostr.c \
        opal_environ.c \
        opal_getcwd.c \
        os_dirpath.c \
        os_path.c \
        output.c \
        path.c \
        printf.c \
        proc.c \
        sha256.c \
        show_help.c \
        show_help_content.c \
        stacktrace.c \
        string_copy.c \
        sys_limits.c \
        uri.c

# The generator slurps every help-*.txt in the tree, so the prerequisite
# list would be the tree; run it unconditionally instead. It rewrites
# the output only when the content differs, so an unchanged tree leaves
# the timestamp alone and nothing recompiles. A tarball ships the
# generated file, so only a developer tree needs to rebuild it; leaving
# it alone also keeps it out of a VPATH build directory, which matters
# because distclean would not remove it there.  Search every project,
# not just the ones configure enables (it drops OSHMEM if it finds no
# SPML), so the shipped file has the help text of all of them.
if OPAL_DEVEL_BUILD
show_help_content_deps = FORCE
else
show_help_content_deps = convert-help-files-to-c-code.py
endif

show_help_content.c: $(show_help_content_deps)
	$(OMPI_V_GEN) subdirs=""; \
	for dir in $(MCA_PROJECT_DIST_SUBDIRS); do \
	    subdirs="$(abs_top_srcdir)/$$dir $$subdirs"; \
	done; \
	$(PYTHON) $(abs_srcdir)/convert-help-files-to-c-code.py \
	    --roots $$subdirs \
	    --out show_help_content.c

FORCE:

if OPAL_COMPILE_TIMING
libopalutil_core_la_SOURCES += timings.c
endif

libopalutil_core_la_LIBADD = \
        json/libopalutil_json.la \
        keyval/libopalutilkeyval.la
libopalutil_core_la_DEPENDENCIES = \
        json/libopalutil_json.la \
        keyval/libopalutilkeyval.la

# Conditionally install the header files

if WANT_INSTALL_HEADERS
opaldir = $(opalincludedir)/$(subdir)
opal_HEADERS = $(headers)
endif

MAINTAINERCLEANFILES = show_help_content.c
if OPAL_DEVEL_BUILD
CLEANFILES += show_help_content.c
endif
