# -*- makefile -*-
#
# Copyright (c) 2004-2005 The Trustees of Indiana University and Indiana
#                         University Research and Technology
#                         Corporation.  All rights reserved.
# Copyright (c) 2004-2010 The University of Tennessee and The University
#                         of Tennessee Research Foundation.  All rights
#                         reserved.
# Copyright (c) 2004-2005 High Performance Computing Center Stuttgart,
#                         University of Stuttgart.  All rights reserved.
# Copyright (c) 2004-2005 The Regents of the University of California.
#                         All rights reserved.
# Copyright (c) 2007      Los Alamos National Security, LLC.  All rights
#                         reserved.
# Copyright (c) 2009      Oak Ridge National Labs.  All rights reserved.
# Copyright (c) 2010      Cisco Systems, Inc.  All rights reserved.
# Copyright (c) 2011-2026 NVIDIA Corporation.  All rights reserved.
# Copyright (c) 2018      Research Organization for Information Science
#                         and Technology (RIST). All rights reserved.
# Copyright (c) 2021      IBM Corporation. All rights reserved.
# $COPYRIGHT$
#
# Additional copyrights may follow
#
# $HEADER$
# SPDX-License-Identifier: BSD-3-Clause-Open-MPI
#

headers = \
        opal_convertor.h \
        opal_convertor_internal.h \
        opal_datatype.h \
        opal_datatype_internal.h \
        opal_datatype_copy.h \
        opal_datatype_memcpy.h \
        opal_datatype_accelerator_copy.h \
        opal_datatype_pack_unpack_predefined.h \
        opal_datatype_pack.h \
        opal_datatype_prototypes.h \
	opal_datatype_constructors.h \
        opal_datatype_unpack.h


noinst_LTLIBRARIES = libdatatype.la

# opal_datatype_pack.c and opal_datatype_unpack.c instantiate large
# families of macros, and compiling them takes far more memory than any
# other file in this directory.  On a memory-constrained build host a
# "make -jN" that compiles both at the same time (while all the other
# jobs are running as well) can run the compiler out of memory.  Make
# each of these files depend on the previous one so that they are
# compiled one after the other, without serializing the rest of the
# directory.  A plain prerequisite is used, rather than an order-only
# one, because the latter is a GNU make extension and the build has to
# work with BSD make.  The only side effect is that a change to a file
# also rebuilds the files listed after it.  If another file in this
# directory becomes just as heavy, add it to the end of this chain.
opal_datatype_unpack.lo: opal_datatype_pack.lo

# these sources will be compiled with the normal CFLAGS only
libdatatype_la_SOURCES = \
        opal_convertor.c \
        opal_convertor_raw.c \
        opal_copy_functions.c \
        opal_copy_functions_heterogeneous.c \
        opal_datatype_add.c \
        opal_datatype_clone.c \
        opal_datatype_copy.c \
        opal_datatype_create.c \
        opal_datatype_create_contiguous.c \
        opal_datatype_destroy.c \
        opal_datatype_dump.c \
        opal_datatype_fake_stack.c \
        opal_datatype_get_count.c \
        opal_datatype_module.c \
        opal_datatype_monotonic.c \
        opal_datatype_optimize.c \
        opal_datatype_pack.c \
        opal_datatype_pack_accelerator.c \
        opal_datatype_position.c \
        opal_datatype_resize.c \
        opal_datatype_unpack.c \
        opal_datatype_unpack_accelerator.c

# Conditionally install the header files
if WANT_INSTALL_HEADERS
opaldir = $(opalincludedir)/$(subdir)
opal_HEADERS = $(headers)
endif
