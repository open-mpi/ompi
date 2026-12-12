# -*- makefile -*-
#
# Copyright (c) 2026      Jeffrey M. Squyres.  All rights reserved.
# Copyright (c) 2026      NVIDIA Corporation.  All rights reserved.
# $COPYRIGHT$
#
# Additional copyrights may follow
#
# $HEADER$
# SPDX-License-Identifier: BSD-3-Clause-Open-MPI
#

# These are singleton MPI tool / MPI_T tests: they need no launcher (an
# MPI_T-only test runs without MPI_Init; a test that calls MPI_Init or
# MPI_Session_init runs as a singleton), so they can run as part of
# 'make check'.
#
# Make "make check" work in an uninstalled --enable-mca-dso build tree
# (the tests that call MPI_Init()/MPI_Session_init() must be able to
# dlopen their component DSOs from the build tree before "make install").
include $(top_srcdir)/Makefile.mca-dso-check

#
# The mpi_t_lifecycle.h family walks the MPI_T init/finalize orderings
# against the world model and the sessions model.  Sessions repeat, so
# every sessions interleaving lives in one program; MPI_Init() is legal
# only once per process, so each world-model ordering is its own program.
check_PROGRAMS = \
        mpi_t_category_get_events \
        mpi_t_concurrent_init \
        mpi_t_cvar_read_long_string \
        mpi_t_errcodes \
        mpi_t_event_14019 \
        mpi_t_event_comm_name \
        mpi_t_event_inert_ok \
        mpi_t_event_producers \
        mpi_t_event_reinit \
        mpi_t_event_selftest \
        mpi_t_event_smoke \
        mpi_t_event_world \
        mpi_t_level_no_downgrade \
        mpi_t_level_pinning \
        mpi_t_lifecycle \
        mpi_t_lock_order \
        mpi_t_outlives_mpi \
        mpi_t_pvar_after_finalize \
        mpi_t_pvar_monitoring \
        mpi_t_pvar_null_args \
        mpi_t_pvar_readonly \
        mpi_t_read_vs_init \
        mpi_t_repeated_sessions \
        mpi_t_session_free_race \
        mpi_t_var_index \
        mpi_t_world_close_first \
        mpi_t_world_inner \
        mpi_t_world_outlast \
        mpi_t_sessions \
        mpi_t_stress \
        mpi_t_world_sessions
TESTS = $(check_PROGRAMS)

test_ldadd = \
        $(top_builddir)/ompi/lib@OMPI_MAKE_CHECK_LIBMPI_NAME@.la \
        $(top_builddir)/ompi/libopen_mpi.la \
        $(top_builddir)/opal/lib@OPAL_LIB_NAME@.la

mpi_t_category_get_events_SOURCES = mpi_t_category_get_events.c
mpi_t_category_get_events_LDFLAGS = $(OMPI_PKG_CONFIG_LDFLAGS)
mpi_t_category_get_events_LDADD = $(test_ldadd)

mpi_t_concurrent_init_SOURCES = mpi_t_concurrent_init.c mpi_t_lifecycle.h
mpi_t_concurrent_init_LDFLAGS = $(OMPI_PKG_CONFIG_LDFLAGS)
# This test calls pthread_* APIs directly, so it explicitly links
# -lpthread -- which has been working on all supported systems since
# 42a05e9a741 (2004) established the same convention in
# test/threads/Makefile.am.  Configure's THREAD_CFLAGS / THREAD_LDFLAGS
# / THREAD_LIBS describe whatever threading package the threads MCA
# framework selected (not necessarily pthreads), and are only applied
# to the wrapper compilers -- they are not AC_SUBSTed for Makefile use.
mpi_t_concurrent_init_LDADD = $(test_ldadd) -lpthread

mpi_t_cvar_read_long_string_SOURCES = mpi_t_cvar_read_long_string.c mpi_t_lifecycle.h
mpi_t_cvar_read_long_string_LDFLAGS = $(OMPI_PKG_CONFIG_LDFLAGS)
mpi_t_cvar_read_long_string_LDADD = $(test_ldadd)

mpi_t_errcodes_SOURCES = mpi_t_errcodes.c
mpi_t_errcodes_LDFLAGS = $(OMPI_PKG_CONFIG_LDFLAGS)
mpi_t_errcodes_LDADD = $(test_ldadd)

mpi_t_event_14019_SOURCES = mpi_t_event_14019.c
mpi_t_event_14019_LDFLAGS = $(OMPI_PKG_CONFIG_LDFLAGS)
mpi_t_event_14019_LDADD = $(test_ldadd)

mpi_t_event_comm_name_SOURCES = mpi_t_event_comm_name.c
mpi_t_event_comm_name_LDFLAGS = $(OMPI_PKG_CONFIG_LDFLAGS)
mpi_t_event_comm_name_LDADD = $(test_ldadd)

mpi_t_event_inert_ok_SOURCES = mpi_t_event_inert_ok.c
mpi_t_event_inert_ok_LDFLAGS = $(OMPI_PKG_CONFIG_LDFLAGS)
mpi_t_event_inert_ok_LDADD = $(test_ldadd)

mpi_t_event_producers_SOURCES = mpi_t_event_producers.c
mpi_t_event_producers_LDFLAGS = $(OMPI_PKG_CONFIG_LDFLAGS)
mpi_t_event_producers_LDADD = $(test_ldadd)

mpi_t_event_reinit_SOURCES = mpi_t_event_reinit.c
mpi_t_event_reinit_LDFLAGS = $(OMPI_PKG_CONFIG_LDFLAGS)
mpi_t_event_reinit_LDADD = $(test_ldadd)

mpi_t_event_selftest_SOURCES = mpi_t_event_selftest.c
mpi_t_event_selftest_LDFLAGS = $(OMPI_PKG_CONFIG_LDFLAGS)
mpi_t_event_selftest_LDADD = $(test_ldadd)

mpi_t_event_smoke_SOURCES = mpi_t_event_smoke.c
mpi_t_event_smoke_LDFLAGS = $(OMPI_PKG_CONFIG_LDFLAGS)
mpi_t_event_smoke_LDADD = $(test_ldadd)

mpi_t_event_world_SOURCES = mpi_t_event_world.c
mpi_t_event_world_LDFLAGS = $(OMPI_PKG_CONFIG_LDFLAGS)
mpi_t_event_world_LDADD = $(test_ldadd)

mpi_t_level_no_downgrade_SOURCES = mpi_t_level_no_downgrade.c mpi_t_lifecycle.h
mpi_t_level_no_downgrade_LDFLAGS = $(OMPI_PKG_CONFIG_LDFLAGS)
mpi_t_level_no_downgrade_LDADD = $(test_ldadd)

mpi_t_level_pinning_SOURCES = mpi_t_level_pinning.c mpi_t_lifecycle.h
mpi_t_level_pinning_LDFLAGS = $(OMPI_PKG_CONFIG_LDFLAGS)
mpi_t_level_pinning_LDADD = $(test_ldadd)

mpi_t_lifecycle_SOURCES = mpi_t_lifecycle.c mpi_t_lifecycle.h
mpi_t_lifecycle_LDFLAGS = $(OMPI_PKG_CONFIG_LDFLAGS)
mpi_t_lifecycle_LDADD = $(test_ldadd)

mpi_t_lock_order_SOURCES = mpi_t_lock_order.c
mpi_t_lock_order_LDFLAGS = $(OMPI_PKG_CONFIG_LDFLAGS)
mpi_t_lock_order_LDADD = $(test_ldadd)

mpi_t_outlives_mpi_SOURCES = mpi_t_outlives_mpi.c
mpi_t_outlives_mpi_LDFLAGS = $(OMPI_PKG_CONFIG_LDFLAGS)
mpi_t_outlives_mpi_LDADD = $(test_ldadd)

mpi_t_pvar_after_finalize_SOURCES = mpi_t_pvar_after_finalize.c mpi_t_lifecycle.h
mpi_t_pvar_after_finalize_LDFLAGS = $(OMPI_PKG_CONFIG_LDFLAGS)
mpi_t_pvar_after_finalize_LDADD = $(test_ldadd)

mpi_t_pvar_monitoring_SOURCES = mpi_t_pvar_monitoring.c
mpi_t_pvar_monitoring_LDFLAGS = $(OMPI_PKG_CONFIG_LDFLAGS)
mpi_t_pvar_monitoring_LDADD = $(test_ldadd)

mpi_t_pvar_null_args_SOURCES = mpi_t_pvar_null_args.c
mpi_t_pvar_null_args_LDFLAGS = $(OMPI_PKG_CONFIG_LDFLAGS)
mpi_t_pvar_null_args_LDADD = $(test_ldadd)

mpi_t_pvar_readonly_SOURCES = mpi_t_pvar_readonly.c
mpi_t_pvar_readonly_LDFLAGS = $(OMPI_PKG_CONFIG_LDFLAGS)
mpi_t_pvar_readonly_LDADD = $(test_ldadd)

mpi_t_read_vs_init_SOURCES = mpi_t_read_vs_init.c mpi_t_lifecycle.h
mpi_t_read_vs_init_LDFLAGS = $(OMPI_PKG_CONFIG_LDFLAGS)
# Calls pthread_* directly; see mpi_t_concurrent_init above.
mpi_t_read_vs_init_LDADD = $(test_ldadd) -lpthread

mpi_t_session_free_race_SOURCES = mpi_t_session_free_race.c mpi_t_lifecycle.h
mpi_t_session_free_race_LDFLAGS = $(OMPI_PKG_CONFIG_LDFLAGS)
# Calls pthread_* directly; see mpi_t_concurrent_init above.
mpi_t_session_free_race_LDADD = $(test_ldadd) -lpthread

mpi_t_var_index_SOURCES = mpi_t_var_index.c
mpi_t_var_index_LDFLAGS = $(OMPI_PKG_CONFIG_LDFLAGS)
mpi_t_var_index_LDADD = $(test_ldadd)

mpi_t_world_close_first_SOURCES = mpi_t_world_close_first.c mpi_t_lifecycle.h
mpi_t_world_close_first_LDFLAGS = $(OMPI_PKG_CONFIG_LDFLAGS)
mpi_t_world_close_first_LDADD = $(test_ldadd)

mpi_t_world_inner_SOURCES = mpi_t_world_inner.c mpi_t_lifecycle.h
mpi_t_world_inner_LDFLAGS = $(OMPI_PKG_CONFIG_LDFLAGS)
mpi_t_world_inner_LDADD = $(test_ldadd)

mpi_t_world_outlast_SOURCES = mpi_t_world_outlast.c mpi_t_lifecycle.h
mpi_t_world_outlast_LDFLAGS = $(OMPI_PKG_CONFIG_LDFLAGS)
mpi_t_world_outlast_LDADD = $(test_ldadd)

mpi_t_repeated_sessions_SOURCES = mpi_t_repeated_sessions.c mpi_t_lifecycle.h
mpi_t_repeated_sessions_LDFLAGS = $(OMPI_PKG_CONFIG_LDFLAGS)
mpi_t_repeated_sessions_LDADD = $(test_ldadd)

mpi_t_sessions_SOURCES = mpi_t_sessions.c mpi_t_lifecycle.h
mpi_t_sessions_LDFLAGS = $(OMPI_PKG_CONFIG_LDFLAGS)
mpi_t_sessions_LDADD = $(test_ldadd)

mpi_t_stress_SOURCES = mpi_t_stress.c mpi_t_lifecycle.h
mpi_t_stress_LDFLAGS = $(OMPI_PKG_CONFIG_LDFLAGS)
mpi_t_stress_LDADD = $(test_ldadd)

mpi_t_world_sessions_SOURCES = mpi_t_world_sessions.c mpi_t_lifecycle.h
mpi_t_world_sessions_LDFLAGS = $(OMPI_PKG_CONFIG_LDFLAGS)
mpi_t_world_sessions_LDADD = $(test_ldadd)

distclean-local:
	rm -rf *.dSYM .deps .libs *.la *.lo $(check_PROGRAMS) *.log *.o *.trs Makefile
