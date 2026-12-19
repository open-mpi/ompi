#
# Copyright (c) 2011-2012 Cisco Systems, Inc.  All rights reserved.
# Copyright (c) 2026      Triad National Security, LLC.  All rights reserved.
# $COPYRIGHT$
#
# Additional copyrights may follow
#
# $HEADER$
# SPDX-License-Identifier: BSD-3-Clause-Open-MPI
#

# Use the Open MPI-provided wrapper compilers.

CC = mpicc
FC = mpifort

# Using -g is not necessary, but it is helpful for example programs,
# especially if users want to examine them with debuggers.

CFLAGS = -g
CCFLAGS = -g
FCFLAGS = -g

# Example programs to build

EXAMPLES = \
        comm_create_keyval_x \
        errhandler_x \
        op_create_x \
        type_create_keyval_x \
        win_create_keyval_x \
        keyval_x_destructor_mpi

# Default target.  All of these tests are C-only.

all: $(EXAMPLES)

# The usual "clean" target

clean:
	rm -f $(EXAMPLES) *~ *.o

