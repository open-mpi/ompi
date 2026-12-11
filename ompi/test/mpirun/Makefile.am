#
# Copyright (c) 2026      Jeffrey M. Squyres.  All rights reserved.
# Copyright (c) 2026      NVIDIA Corporation.  All rights reserved.
# Copyright (c) 2026      Triad National Security, LLC. All rights
#                         reserved.
# $COPYRIGHT$
#
# Additional copyrights may follow
#
# $HEADER$
# SPDX-License-Identifier: BSD-3-Clause-Open-MPI
#
# Tests that have to be launched by mpirun.
#
# Everything run by "make check" elsewhere in the tree is either a
# non-MPI unit test or an MPI singleton, because Automake runs each test
# binary directly.  Some behavior, though, only exists between two ranks
# of a real job -- endpoint wire-up being the obvious example -- and
# cannot be reached without a launcher.  Those tests live here.
#
# Like ompi/test/mpi-abi's check-abi, this target requires Open MPI to
# have been INSTALLED first, and the installation's bin directory to be
# in the PATH.  "make check" deliberately runs before "make install", so
# these tests cannot be part of it.  Requiring the install is not just a
# scheduling convenience: the mpirun in the build tree is a thin wrapper
# that exec's $(bindir)/prterun, so it does not work until Open MPI has
# been installed.  Testing the installed tree also means the wrapper
# compiler, the launcher, and the component DSOs are all exactly what a
# user would get.
#
#     make install
#     PATH=$prefix/bin:$PATH make -C ompi/test/mpirun check-mpirun
#
# Ground rules for anything added here:
#
# 1. Use no more than 2 ranks, unless the test cannot distinguish its
#    cases with a pair (wireup_stress uses 4, oversubscribed).  These
#    run on CI machines with very few cores, alongside whatever else the
#    job is doing; a test that needs a big job does not belong here.
#
# 2. Always pass --timeout.  A bug in this area is at least as likely to
#    hang as it is to fail, and a hang must not stall CI until the
#    job-level timeout kills it.

EXTRA_DIST = \
        aint_f08.f90 \
        async_modex_wireup.c \
        any_source_oneway.c \
        coll_accelerator_host_bufs.c \
        cart_f08.f90 \
        comm_idup_overlap.c \
        completion_f08.f90 \
        comm_spawn_f08.f90 \
        count_x_f08.f90 \
        error_outputs_f08.f90 \
        file_sync_f08.f90 \
        grequest_start_f08.f90 \
        group_range_f08.f90 \
        late_first_contact.c \
        op_create_f08.f90 \
        parrived_f08.f90 \
        register_datarep_f08.f90 \
        register_datarep_f08_c.c \
        session_first_touch.c \
        session_partial_batch.c \
        spawn_first_touch.c \
        status_convert_mpi.f90 \
        string_out_f08.f90 \
        tcp_stranger_connect.c \
        thread_sendrecv.c \
        type_get_contents_f08.f90 \
        type_set_name_f08.f90 \
        vcoll_sizes_f08.f90 \
        wireup_stress.c

# Deliberately built by the check-mpirun target rather than by Automake:
# these are compiled with the *installed* wrapper compiler.
MPICC = mpicc
MPIFORT = mpifort
MPIRUN = mpirun
OMPI_INFO = ompi_info

# Rule 1 above: no more than 2 ranks.
MPIRUN_NP = 2

# Rule 2 above: never let a hung test run forever.
MPIRUN_TIMEOUT = 60

mpirun_runner = $(MPIRUN) --timeout $(MPIRUN_TIMEOUT) \
        -n $(MPIRUN_NP) --map-by ppr:$(MPIRUN_NP):node

# Four processes, oversubscribed onto one node.  Ring / star /
# all-to-all only differ with more than two ranks, and a test that keeps
# a peer in reserve while two others talk needs a third.  Four covers
# both without turning this into a "big job".
OVERSUB_NP = 4
oversub_runner = $(MPIRUN) --timeout $(MPIRUN_TIMEOUT) --oversubscribe \
        -n $(OVERSUB_NP) --map-by ppr:$(OVERSUB_NP):node

# Three processes, oversubscribed.  A test whose point is that one rank
# is left out of an early communicator needs a rank to leave out, and
# three is the fewest that gives the pair something to exclude.  It is
# also the fewest for an intercommunicator whose groups differ in size,
# or a neighborhood smaller than the communicator.
TRIO_NP = 3
trio_runner = $(MPIRUN) --timeout $(MPIRUN_TIMEOUT) --oversubscribe \
        -n $(TRIO_NP) --map-by ppr:$(TRIO_NP):node

# Same four processes as oversub_runner, but two of them arrive by
# MPI_Comm_spawn, so the slots have to be free for the child job.
spawn_runner = $(MPIRUN) --timeout $(MPIRUN_TIMEOUT) --oversubscribe \
        -n $(MPIRUN_NP) --map-by ppr:$(MPIRUN_NP):node

# Two ranks with the TCP BTL and nothing else to fall back to.  The
# default transports pick shared memory for a same-node pair, so none of
# the runs above exercise the TCP accept path, endpoint construction, or
# del_procs at all -- a TCP-only leg is the only way any of that is
# reached by these tests.
#
# tcp_stranger_connect pins its own port range, per rank, before
# MPI_Init; it needs to know where its peers are listening and that is
# not something a launcher option can arrange per rank.
tcp_runner = $(MPIRUN) --timeout $(MPIRUN_TIMEOUT) \
        -n $(MPIRUN_NP) --map-by ppr:$(MPIRUN_NP):node \
        --mca pml ob1 --mca btl self,tcp

# The modex settings have to be in the *MPI processes'* environment;
# "mpirun --mca pmix_base_async_modex 1" does not reach them.
#
# ASYNC_MODEX keeps the job-wide data-collecting fence but runs it in the
# background, so a peer read before it lands reports "not yet" and
# whoever wanted that peer has to come back for it.
#
# DIRECT_MODEX removes the fence as well.  Nothing then makes a peer's
# data local except somebody asking about that one peer, and only the
# asking process's own progress finishes the job -- so every path that
# parks work has to re-drive it itself.  Both modes are run, because the
# fence is the safety net that hides a missing retry: a wire-up that
# only ever succeeds because the fence landed passes the first mode and
# hangs in the second.
ASYNC_MODEX = OMPI_MCA_pmix_base_async_modex=1
DIRECT_MODEX = OMPI_MCA_pmix_base_async_modex=1 \
        OMPI_MCA_pmix_base_collect_data=0

# Run each wire-up test twice: once with only the shared memory BTL,
# where a wire-up failure shows up as a prompt "unable to reach" abort,
# and once with the default transports, where a fallback transport turns
# the same failure into a hang.  Both must pass.
#
# "Shared memory only" means self,sm, and sm is not the only BTL that
# wires a node: smcuda carries its own node-local numbering and its own
# synchronization, shares none of that code, and is skipped by both legs
# above -- the default transports hand every node-local peer to sm,
# which has the higher exclusivity.
#
# The rma pattern is the one a hang would not catch.  A window picks one
# BTL for the whole window when it is created, from per-peer
# reachability, and a rank that had not resolved a peer yet would pick
# differently from its peers -- then address their state at an offset
# computed from its own choice.  Nothing fails; it writes into the wrong
# rank's state.  It is worst within a node, where the ranks share the
# segment they are sizing differently, hence the shared-memory-only run.
#
# Everything below goes through the "run" wrapper, which fails the target
# on a run that exits 0 while announcing that it could not reach a peer.
# That is not a pedantic reading of the output: a wire-up bug reaches the
# user as exactly this message, and these tests are two ranks doing the
# simplest thing they can, so nothing here has an unreachable peer to
# report.  It is worth checking for because a peer wrongly given up on is
# often retried by whoever asked next and never seen again -- which is
# how one of these runs spent a while passing while printing it.
#
# Not an Automake-recognized hook, so declare it phony to keep make from
# skipping it if a like-named file ever appears here.
.PHONY: check-mpirun

check-mpirun:
	@if ! command -v $(MPICC) >/dev/null 2>&1 || \
	    ! command -v $(MPIRUN) >/dev/null 2>&1; then \
	    echo "SKIP: $(MPICC)/$(MPIRUN) not found in PATH (is Open MPI installed?)"; \
	else \
	    set -e; \
	    run() { \
	        st=0; \
	        out=`"$$@" 2>&1` || st=$$?; \
	        printf '%s\n' "$$out"; \
	        if test 0 -ne $$st; then exit $$st; fi; \
	        case "$$out" in \
	            *"unable to reach"*) \
	                echo "FAIL: a reachable peer was reported unreachable"; \
	                exit 1;; \
	        esac; \
	    }; \
	    $(MPICC) -g "$(srcdir)/async_modex_wireup.c" -o async_modex_wireup; \
	    $(MPICC) -g "$(srcdir)/any_source_oneway.c" -o any_source_oneway; \
	    $(MPICC) -g "$(srcdir)/late_first_contact.c" -o late_first_contact; \
	    echo "=== async modex wire-up, shared memory only ==="; \
	    run env $(ASYNC_MODEX) \
	        $(mpirun_runner) --mca btl self,sm ./async_modex_wireup; \
	    echo "=== async modex wire-up, default transports ==="; \
	    run env $(ASYNC_MODEX) \
	        $(mpirun_runner) ./async_modex_wireup; \
	    echo "=== direct modex wire-up, shared memory only ==="; \
	    run env $(DIRECT_MODEX) \
	        $(mpirun_runner) --mca btl self,sm ./async_modex_wireup; \
	    echo "=== direct modex wire-up, default transports ==="; \
	    run env $(DIRECT_MODEX) \
	        $(mpirun_runner) ./async_modex_wireup; \
	    echo "=== ANY_SOURCE one-way, shared memory only ==="; \
	    run $(mpirun_runner) --mca btl self,sm ./any_source_oneway; \
	    echo "=== ANY_SOURCE one-way, default transports ==="; \
	    run $(mpirun_runner) ./any_source_oneway; \
	    echo "=== ANY_SOURCE one-way, direct modex, shared memory only ==="; \
	    run env $(DIRECT_MODEX) \
	        $(mpirun_runner) --mca btl self,sm ./any_source_oneway; \
	    echo "=== ANY_SOURCE one-way, direct modex, default transports ==="; \
	    run env $(DIRECT_MODEX) $(mpirun_runner) ./any_source_oneway; \
	    if $(OMPI_INFO) --param btl smcuda --level 9 2>/dev/null \
	            | grep -q btl_smcuda_flags; then \
	        echo "=== async modex wire-up, smcuda only ==="; \
	        run env $(ASYNC_MODEX) \
	            $(mpirun_runner) --mca pml ob1 --mca btl self,smcuda \
	            ./async_modex_wireup; \
	        echo "=== async modex wire-up, direct modex, smcuda only ==="; \
	        run env $(DIRECT_MODEX) \
	            $(mpirun_runner) --mca pml ob1 --mca btl self,smcuda \
	            ./async_modex_wireup; \
	        echo "=== ANY_SOURCE one-way, smcuda only ==="; \
	        run $(mpirun_runner) --mca pml ob1 --mca btl self,smcuda \
	            ./any_source_oneway; \
	    else \
	        echo "SKIP: btl/smcuda is not built"; \
	    fi; \
	    echo "=== async modex wire-up, tcp only ==="; \
	    run env $(ASYNC_MODEX) $(tcp_runner) ./async_modex_wireup; \
	    echo "=== async modex wire-up, direct modex, tcp only ==="; \
	    run env $(DIRECT_MODEX) $(tcp_runner) ./async_modex_wireup; \
	    echo "=== ANY_SOURCE one-way, tcp only ==="; \
	    run $(tcp_runner) ./any_source_oneway; \
	    $(MPICC) -g "$(srcdir)/tcp_stranger_connect.c" -o tcp_stranger_connect; \
	    echo "=== tcp stranger connect ==="; \
	    run $(tcp_runner) ./tcp_stranger_connect; \
	    echo "=== tcp stranger connect, several links per interface ==="; \
	    run $(tcp_runner) --mca btl_tcp_links 2 ./tcp_stranger_connect; \
	    echo "=== tcp stranger connect, direct modex ==="; \
	    run env $(DIRECT_MODEX) $(tcp_runner) ./tcp_stranger_connect; \
	    echo "=== late first contact, full modex ==="; \
	    run $(oversub_runner) ./late_first_contact; \
	    echo "=== late first contact, direct modex, shared memory only ==="; \
	    run env $(DIRECT_MODEX) \
	        $(oversub_runner) --mca btl self,sm ./late_first_contact; \
	    echo "=== late first contact, direct modex, default transports ==="; \
	    run env $(DIRECT_MODEX) $(oversub_runner) ./late_first_contact; \
	    $(MPICC) -g "$(srcdir)/wireup_stress.c" -o wireup_stress; \
	    for pattern in ring bcast reduce alltoall; do \
	        echo "=== wireup stress p2p $$pattern ==="; \
	        run $(oversub_runner) ./wireup_stress $$pattern p2p; \
	    done; \
	    for pattern in bcast reduce alltoall; do \
	        echo "=== wireup stress coll $$pattern ==="; \
	        run $(oversub_runner) ./wireup_stress $$pattern coll; \
	    done; \
	    for flavor in p2p coll; do \
	        echo "=== wireup stress alltoall $$flavor, direct modex ==="; \
	        run env $(DIRECT_MODEX) \
	            $(oversub_runner) ./wireup_stress alltoall $$flavor; \
	    done; \
	    echo "=== wireup stress rma ==="; \
	    run $(oversub_runner) ./wireup_stress rma; \
	    echo "=== wireup stress rma, direct modex ==="; \
	    run env $(DIRECT_MODEX) $(oversub_runner) ./wireup_stress rma; \
	    echo "=== wireup stress rma, direct modex, shared memory only ==="; \
	    run env $(DIRECT_MODEX) \
	        $(oversub_runner) --mca btl self,sm ./wireup_stress rma; \
	    if $(OMPI_INFO) --param btl smcuda --level 9 2>/dev/null \
	            | grep -q btl_smcuda_flags; then \
	        echo "=== wireup stress rma, smcuda only ==="; \
	        run $(oversub_runner) --mca pml ob1 --mca btl self,smcuda \
	            ./wireup_stress rma; \
	    fi; \
	    $(MPICC) -g "$(srcdir)/comm_idup_overlap.c" -o comm_idup_overlap; \
	    echo "=== comm idup overlap, default transports ==="; \
	    run $(mpirun_runner) ./comm_idup_overlap; \
	    echo "=== comm idup overlap, four ranks ==="; \
	    run $(oversub_runner) ./comm_idup_overlap; \
	    $(MPICC) -g "$(srcdir)/thread_sendrecv.c" -o thread_sendrecv -lpthread; \
	    echo "=== threads sharing a communicator, shared memory only ==="; \
	    run $(mpirun_runner) --mca btl self,sm ./thread_sendrecv; \
	    echo "=== threads sharing a communicator, default transports ==="; \
	    run $(mpirun_runner) ./thread_sendrecv; \
	    echo "=== threads sharing a communicator, direct modex, shared memory only ==="; \
	    run env $(DIRECT_MODEX) \
	        $(mpirun_runner) --mca btl self,sm ./thread_sendrecv; \
	    echo "=== threads sharing a communicator, tcp only ==="; \
	    run $(tcp_runner) ./thread_sendrecv; \
	    $(MPICC) -g "$(srcdir)/session_first_touch.c" -o session_first_touch -lpthread; \
	    echo "=== session first touch, direct modex, shared memory only ==="; \
	    run env $(DIRECT_MODEX) \
	        $(oversub_runner) --mca btl self,sm ./session_first_touch; \
	    echo "=== session first touch, direct modex, default transports ==="; \
	    run env $(DIRECT_MODEX) $(oversub_runner) ./session_first_touch; \
	    $(MPICC) -g "$(srcdir)/session_partial_batch.c" -o session_partial_batch; \
	    echo "=== session partial batch, shared memory only ==="; \
	    run $(trio_runner) --mca pml ob1 --mca btl self,sm \
	        ./session_partial_batch; \
	    echo "=== session partial batch, tcp only ==="; \
	    run $(trio_runner) --mca pml ob1 --mca btl self,tcp \
	        ./session_partial_batch; \
	    echo "=== session partial batch, direct modex, tcp only ==="; \
	    run env $(DIRECT_MODEX) $(trio_runner) --mca pml ob1 --mca btl self,tcp \
	        ./session_partial_batch; \
	    echo "=== session partial batch, tcp connecting the full job ==="; \
	    run $(trio_runner) --mca pml ob1 --mca btl self,tcp \
	        --mca btl_tcp_connect_mode full ./session_partial_batch; \
	    echo "=== session partial batch, default transports ==="; \
	    run $(trio_runner) ./session_partial_batch; \
	    echo "=== session partial batch, direct modex, default transports ==="; \
	    run env $(DIRECT_MODEX) $(trio_runner) ./session_partial_batch; \
	    if $(OMPI_INFO) --param btl smcuda --level 9 2>/dev/null \
	            | grep -q btl_smcuda_flags; then \
	        echo "=== session partial batch, smcuda only ==="; \
	        run $(trio_runner) --mca pml ob1 --mca btl self,smcuda \
	            ./session_partial_batch; \
	    fi; \
	    $(MPICC) -g "$(srcdir)/spawn_first_touch.c" -o spawn_first_touch; \
	    echo "=== spawn first touch, direct modex ==="; \
	    run env $(DIRECT_MODEX) $(spawn_runner) ./spawn_first_touch; \
	    if $(OMPI_INFO) --param coll accelerator --level 9 2>/dev/null \
	            | grep -q coll_accelerator_staging_max; then \
	        $(MPICC) -g "$(srcdir)/coll_accelerator_host_bufs.c" \
	            -o coll_accelerator_host_bufs -lpthread -ldl; \
	        echo "=== coll/accelerator host buffers ==="; \
	        run $(mpirun_runner) ./coll_accelerator_host_bufs; \
	        echo "=== coll/accelerator host buffers, small staging_max ==="; \
	        run $(mpirun_runner) --mca coll_accelerator_staging_max 65536 \
	            ./coll_accelerator_host_bufs; \
	        echo "=== coll/accelerator host buffers, no kept buffers ==="; \
	        run $(mpirun_runner) --mca coll_accelerator_staging_max 0 \
	            ./coll_accelerator_host_bufs; \
	    else \
	        echo "SKIP: coll/accelerator is not built"; \
	    fi; \
	    if command -v $(MPIFORT) >/dev/null 2>&1 && \
	            $(OMPI_INFO) --parsable 2>/dev/null \
	            | grep -q '^bindings:use_mpi_f08:yes'; then \
	        $(MPICC) -g -c "$(srcdir)/../general/param_check_f08.c" \
	            -o param_check_f08.o; \
	        $(MPIFORT) -g "$(srcdir)/group_range_f08.f90" param_check_f08.o \
	            -o group_range_f08; \
	        echo "=== mpi_f08 group range incl/excl ==="; \
	        run $(oversub_runner) ./group_range_f08; \
	        $(MPIFORT) -g "$(srcdir)/cart_f08.f90" -o cart_f08; \
	        echo "=== mpi_f08 cart_sub / cart_get LOGICAL arrays ==="; \
	        run $(mpirun_runner) ./cart_f08; \
	        $(MPIFORT) -g "$(srcdir)/type_set_name_f08.f90" -o type_set_name_f08; \
	        echo "=== mpi_f08 type_set_name ==="; \
	        run $(mpirun_runner) ./type_set_name_f08; \
	        $(MPIFORT) -g "$(srcdir)/comm_spawn_f08.f90" -o comm_spawn_f08; \
	        echo "=== mpi_f08 comm_spawn / comm_spawn_multiple ==="; \
	        run $(spawn_runner) ./comm_spawn_f08; \
	        $(MPIFORT) -g "$(srcdir)/op_create_f08.f90" -o op_create_f08; \
	        echo "=== mpi_f08 op_create / op_create_c ==="; \
	        run $(mpirun_runner) ./op_create_f08; \
	        $(MPIFORT) -g "$(srcdir)/grequest_start_f08.f90" -o grequest_start_f08; \
	        echo "=== mpi_f08 grequest_start ==="; \
	        run $(mpirun_runner) ./grequest_start_f08; \
	        $(MPICC) -g -c "$(srcdir)/register_datarep_f08_c.c" \
	            -o register_datarep_f08_c.o; \
	        $(MPIFORT) -g "$(srcdir)/register_datarep_f08.f90" \
	            register_datarep_f08_c.o -o register_datarep_f08; \
	        echo "=== mpi_f08 register_datarep ==="; \
	        run $(mpirun_runner) ./register_datarep_f08; \
	        $(MPIFORT) -g "$(srcdir)/count_x_f08.f90" param_check_f08.o \
	            -o count_x_f08; \
	        echo "=== mpi_f08 type_size_x / type_get_(true_)extent_x / status_set_elements_x ==="; \
	        run $(mpirun_runner) ./count_x_f08; \
	        $(MPIFORT) -g "$(srcdir)/type_get_contents_f08.f90" param_check_f08.o \
	            -o type_get_contents_f08; \
	        echo "=== mpi_f08 type_get_envelope / type_get_contents ==="; \
	        run $(mpirun_runner) ./type_get_contents_f08; \
	        $(MPIFORT) -g "$(srcdir)/parrived_f08.f90" -o parrived_f08; \
	        echo "=== mpi_f08 parrived ==="; \
	        run $(mpirun_runner) ./parrived_f08; \
	        $(MPIFORT) -g "$(srcdir)/completion_f08.f90" -o completion_f08; \
	        echo "=== mpi_f08 testsome, waitsome, testall, request_get_status_* ==="; \
	        run $(mpirun_runner) ./completion_f08; \
	        $(MPIFORT) -g "$(srcdir)/file_sync_f08.f90" param_check_f08.o \
	            -o file_sync_f08; \
	        echo "=== mpi_f08 file_preallocate / file_sync ==="; \
	        run $(mpirun_runner) ./file_sync_f08; \
	        $(MPIFORT) -g "$(srcdir)/error_outputs_f08.f90" param_check_f08.o \
	            -o error_outputs_f08; \
	        echo "=== mpi_f08 output handles of failed calls ==="; \
	        run $(mpirun_runner) ./error_outputs_f08; \
	        $(MPIFORT) -g "$(srcdir)/vcoll_sizes_f08.f90" param_check_f08.o \
	            -o vcoll_sizes_f08; \
	        echo "=== mpi_f08 neighborhood and intercommunicator v-collectives ==="; \
	        run $(trio_runner) ./vcoll_sizes_f08; \
	        $(MPIFORT) -g "$(srcdir)/aint_f08.f90" -o aint_f08; \
	        echo "=== mpi_f08 aint_add / aint_diff ==="; \
	        run $(mpirun_runner) ./aint_f08; \
	        $(MPIFORT) -g "$(srcdir)/string_out_f08.f90" -o string_out_f08; \
	        echo "=== mpi_f08 string outputs: blank padding, truncation ==="; \
	        run $(mpirun_runner) ./string_out_f08; \
	    else \
	        echo "SKIP: the mpi_f08 module is not built"; \
	    fi; \
	    if command -v $(MPIFORT) >/dev/null 2>&1 && \
	            $(OMPI_INFO) --parsable 2>/dev/null \
	            | grep -q '^bindings:use_mpi:"\{0,1\}yes'; then \
	        $(MPIFORT) -g "$(srcdir)/status_convert_mpi.f90" -o status_convert_mpi; \
	        echo "=== use mpi status_f2f08 / status_f082f ==="; \
	        run $(mpirun_runner) ./status_convert_mpi; \
	    else \
	        echo "SKIP: the mpi module is not built"; \
	    fi; \
	fi

clean-local:
	rm -rf aint_f08 aint_f08.dSYM \
	    async_modex_wireup async_modex_wireup.dSYM \
	    any_source_oneway any_source_oneway.dSYM \
	    coll_accelerator_host_bufs coll_accelerator_host_bufs.dSYM \
	    cart_f08 cart_f08.dSYM \
	    comm_idup_overlap comm_idup_overlap.dSYM \
	    comm_spawn_f08 comm_spawn_f08.dSYM \
	    completion_f08 completion_f08.dSYM \
	    count_x_f08 count_x_f08.dSYM \
	    error_outputs_f08 error_outputs_f08.dSYM \
	    file_sync_f08 file_sync_f08.dSYM file_sync_f08.*.tmp \
	    grequest_start_f08 grequest_start_f08.dSYM \
	    group_range_f08 group_range_f08.dSYM \
	    late_first_contact late_first_contact.dSYM \
	    op_create_f08 op_create_f08.dSYM \
	    parrived_f08 parrived_f08.dSYM \
	    register_datarep_f08 register_datarep_f08.dSYM \
	    register_datarep_f08_c.o param_check_f08.o \
	    session_first_touch session_first_touch.dSYM \
	    session_partial_batch session_partial_batch.dSYM \
	    spawn_first_touch spawn_first_touch.dSYM \
	    status_convert_mpi status_convert_mpi.dSYM \
	    string_out_f08 string_out_f08.dSYM \
	    tcp_stranger_connect tcp_stranger_connect.dSYM \
	    thread_sendrecv thread_sendrecv.dSYM \
	    type_get_contents_f08 type_get_contents_f08.dSYM \
	    type_set_name_f08 type_set_name_f08.dSYM \
	    vcoll_sizes_f08 vcoll_sizes_f08.dSYM \
	    wireup_stress wireup_stress.dSYM \
	    grequest_start_f08_fns.mod op_create_f08_fns.mod \
	    register_datarep_f08_fns.mod
