#
# Copyright (c) 2004-2005 The Trustees of Indiana University and Indiana
#                         University Research and Technology
#                         Corporation.  All rights reserved.
# Copyright (c) 2004-2013 The University of Tennessee and The University
#                         of Tennessee Research Foundation.  All rights
#                         reserved.
# Copyright (c) 2004-2005 High Performance Computing Center Stuttgart,
#                         University of Stuttgart.  All rights reserved.
# Copyright (c) 2004-2005 The Regents of the University of California.
#                         All rights reserved.
# Copyright (c) 2009-2021 Cisco Systems, Inc.  All rights reserved.
# Copyright (c) 2011      Sandia National Laboratories. All rights reserved.
# Copyright (c) 2012      Oak Rigde National Laboratory. All rights reserved.
# Copyright (c) 2012-2013 Inria.  All rights reserved.
# Copyright (c) 2013-2018 Los Alamos National Security, LLC. All rights
#                         reserved.
# Copyright (c) 2015-2020 Research Organization for Information Science
#                         and Technology (RIST).  All rights reserved.
# Copyright (c) 2021      Amazon.com, Inc. or its affiliates.  All Rights
#                         reserved.
# Copyright (c) 2025      Advanced Micro Devices, Inc. All Rights reserved.
# Copyright (c) 2025-2026 Triad National Security, LLC.  All rights reserved.
# Copyright (c) 2025      UT-Battelle, LLC.  All rights reserved.
# Copyright (c) 2026      NVIDIA Corporation.  All rights reserved.
# $COPYRIGHT$
#
# Additional copyrights may follow
#
# $HEADER$
# SPDX-License-Identifier: BSD-3-Clause-Open-MPI
#

# The purpose of the profiling layer is to allow intercept libraries
# which override the MPI_ namespace symbols.  We potentially compile
# every MPI function twice.  We always build the profiling layer,
# because the symbols that are always implemented as functions are the
# PMPI_ namespace symbols.  We sometimes also build the non-profiling
# layer, if weak aliases can't be used to alias the MPI_ namespace
# into the PMPI_ namespace.

include $(top_srcdir)/Makefile.ompi-rules

# The "_ompi_generated.c" / "_abi_generated.c" suffixes name every C binding
# emitted by bindings.py (see the .c.in_ompi_generated.c suffix rule below).
# These suffixes are load-bearing beyond this file: the configure-time probe
# in config/ompi_configure_options.m4 globs the tree for "*_generated.c"
# to decide whether pregenerated sources exist (and thus whether Python is
# required to build), and the MAINTAINERCLEANFILES / CLEANFILES "*_generated.c"
# globs rely on them too.  If you change a suffix, update those sites in
# lockstep.
SUFFIXES= _ompi_generated.c _abi_generated.c .c.in .c.in_obc .c.in_nbc

# The C bindings are compiled exactly once: the profiling compile emits both
# the strong PMPI_* symbols and the weak MPI_* symbols (via a weak alias
# where the platform has them, and via a weak forwarding definition where it
# does not).  There is therefore no second, non-profiling compile.
noinst_LTLIBRARIES = libmpi_c.la libmpi_c_profile.la

headers = bindings.h \
          abi.h \
          abi_converters.h

#
# Template/prototype source files used for generating MPI functions
#

prototype_sources = \
        abi_get_fortran_info.c.in \
        abi_set_fortran_info.c.in \
        abi_get_fortran_booleans.c.in \
        abi_set_fortran_booleans.c.in \
        abi_get_info.c.in \
        abi_get_version.c.in \
        abort.c.in \
        accumulate.c.in \
        add_error_class.c.in \
        add_error_code.c.in \
        add_error_string.c.in \
        allgather.c.in \
        allgather_init.c.in \
        allgatherv.c.in \
        allgatherv_init.c.in \
        alloc_mem.c.in \
        allreduce.c.in \
        allreduce_init.c.in \
        alltoall.c.in \
        alltoall_init.c.in \
        alltoallv.c.in \
        alltoallv_init.c.in \
        alltoallw.c.in \
        alltoallw_init.c.in \
        barrier.c.in \
        barrier_init.c.in \
        bcast.c.in \
        bcast_init.c.in \
        bsend.c.in \
        bsend_init.c.in \
        buffer_attach.c.in \
        buffer_detach.c.in \
        buffer_flush.c.in \
        buffer_iflush.c.in \
        cancel.c.in \
        cart_coords.c.in \
        cart_create.c.in \
        cartdim_get.c.in \
        cart_get.c.in \
        cart_map.c.in \
        cart_rank.c.in \
        cart_shift.c.in \
        cart_sub.c.in \
        close_port.c.in \
        comm_accept.c.in \
        comm_attach_buffer.c.in \
        comm_call_errhandler.c.in \
	comm_compare.c.in \
        comm_connect.c.in \
	comm_create.c.in \
	comm_create_errhandler.c.in \
	comm_create_group.c.in \
	comm_create_from_group.c.in \
	comm_create_keyval.c.in \
        comm_delete_attr.c.in \
        comm_detach_buffer.c.in \
        comm_disconnect.c.in \
        comm_dup.c.in \
        comm_dup_with_info.c.in \
        comm_flush_buffer.c.in \
        comm_free.c.in \
        comm_free_keyval.c.in \
        comm_get_attr.c.in \
	comm_get_errhandler.c.in \
	comm_get_info.c.in \
	comm_get_name.c.in \
	comm_get_parent.c.in \
	comm_group.c.in \
        comm_idup.c.in \
        comm_idup_with_info.c.in \
        comm_iflush_buffer.c.in \
	comm_join.c.in \
        comm_rank.c.in \
	comm_remote_group.c.in \
	comm_remote_size.c.in \
	comm_set_attr.c.in \
	comm_set_errhandler.c.in \
	comm_set_info.c.in \
	comm_set_name.c.in \
        comm_size.c.in \
	comm_spawn.c.in \
	comm_spawn_multiple.c.in \
        comm_split.c.in \
        comm_split_type.c.in \
	comm_test_inter.c.in \
	compare_and_swap.c.in \
	dims_create.c.in \
	dist_graph_create_adjacent.c.in \
	dist_graph_create.c.in \
	dist_graph_neighbors.c.in \
	dist_graph_neighbors_count.c.in \
	errhandler_free.c.in \
	error_class.c.in \
	error_string.c.in \
	exscan.c.in \
	exscan_init.c.in \
	fetch_and_op.c.in \
	file_call_errhandler.c.in \
	file_close.c.in \
	file_create_errhandler.c.in \
	file_delete.c.in \
	file_get_amode.c.in \
	file_get_atomicity.c.in \
	file_get_byte_offset.c.in \
	file_get_errhandler.c.in \
	file_get_group.c.in \
	file_get_info.c.in \
	file_get_position.c.in \
	file_get_position_shared.c.in \
	file_get_size.c.in \
	file_get_type_extent.c.in \
	file_get_view.c.in \
	file_iread_all.c.in \
	file_iread_at_all.c.in \
	file_iread_at.c.in \
	file_iread.c.in \
	file_iread_shared.c.in \
	file_iwrite_all.c.in \
	file_iwrite_at_all.c.in \
	file_iwrite_at.c.in \
	file_iwrite.c.in \
	file_iwrite_shared.c.in \
        file_open.c.in \
	file_preallocate.c.in \
	file_read_all_begin.c.in \
	file_read_all.c.in \
	file_read_all_end.c.in \
	file_read_at_all_begin.c.in \
	file_read_at_all.c.in \
	file_read_at_all_end.c.in \
	file_read_at.c.in \
	file_read.c.in \
	file_read_ordered_begin.c.in \
	file_read_ordered.c.in \
	file_read_ordered_end.c.in \
	file_read_shared.c.in \
	file_seek.c.in \
	file_seek_shared.c.in \
	file_set_atomicity.c.in \
	file_set_errhandler.c.in \
	file_set_info.c.in \
	file_set_size.c.in \
	file_set_view.c.in \
	file_sync.c.in \
	file_write_all_begin.c.in \
	file_write_all.c.in \
	file_write_all_end.c.in \
	file_write_at_all_begin.c.in \
	file_write_at_all.c.in \
	file_write_at_all_end.c.in \
	file_write_at.c.in \
	file_write.c.in \
	file_write_ordered_begin.c.in \
	file_write_ordered.c.in \
	file_write_ordered_end.c.in \
	file_write_shared.c.in \
        finalize.c.in \
        finalized.c.in \
	free_mem.c.in \
	gather.c.in \
	gather_init.c.in \
	gatherv.c.in \
	gatherv_init.c.in \
	get_accumulate.c.in \
	get_address.c.in \
	get.c.in \
	get_count.c.in \
	get_elements.c.in \
	get_elements_x.c.in \
	get_hw_resource_info.c.in \
	get_library_version.c.in \
	get_processor_name.c.in \
	get_version.c.in \
	graph_create.c.in \
	graphdims_get.c.in \
	graph_get.c.in \
	graph_map.c.in \
	graph_neighbors.c.in \
	graph_neighbors_count.c.in \
	grequest_complete.c.in \
	grequest_start.c.in \
	group_compare.c.in \
	group_difference.c.in \
	group_excl.c.in \
	group_free.c.in \
	group_from_session_pset.c.in \
	group_incl.c.in \
	group_intersection.c.in \
	group_range_excl.c.in \
	group_range_incl.c.in \
	group_rank.c.in \
	group_size.c.in \
	group_translate_ranks.c.in \
	group_union.c.in \
        iallgather.c.in \
        iallgatherv.c.in \
        ialltoall.c.in \
        ialltoallv.c.in \
        ialltoallw.c.in \
        ibarrier.c.in \
        ibcast.c.in \
	ibsend.c.in \
	iexscan.c.in \
	igather.c.in \
	igatherv.c.in \
	improbe.c.in \
	imrecv.c.in \
        ineighbor_allgather.c.in \
        ineighbor_allgatherv.c.in \
        ineighbor_alltoall.c.in \
	ineighbor_alltoallv.c.in \
	ineighbor_alltoallw.c.in \
	info_create.c.in \
	info_create_env.c.in \
	info_delete.c.in \
	info_dup.c.in \
	info_free.c.in \
	info_get.c.in \
	info_get_nkeys.c.in \
	info_get_nthkey.c.in \
	info_get_string.c.in \
	info_get_valuelen.c.in \
	info_set.c.in \
        init.c.in \
        initialized.c.in \
	init_thread.c.in \
	intercomm_create.c.in \
	intercomm_create_from_groups.c.in \
	intercomm_merge.c.in \
	iprobe.c.in \
        iallreduce.c.in \
        irecv.c.in \
	ireduce.c.in \
	ireduce_scatter_block.c.in \
	ireduce_scatter.c.in \
	irsend.c.in \
	iscan.c.in \
	iscatter.c.in \
	iscatterv.c.in \
        isend.c.in \
	isendrecv.c.in \
	isendrecv_replace.c.in \
	issend.c.in \
	is_thread_main.c.in \
	lookup_name.c.in \
	mprobe.c.in \
	mrecv.c.in \
	neighbor_allgather.c.in \
        neighbor_allgather_init.c.in \
        neighbor_allgatherv.c.in \
        neighbor_allgatherv_init.c.in \
        neighbor_alltoall.c.in \
        neighbor_alltoall_init.c.in \
        neighbor_alltoallv.c.in \
        neighbor_alltoallv_init.c.in\
	neighbor_alltoallw.c.in \
	neighbor_alltoallw_init.c.in \
        open_port.c.in \
	op_commutative.c.in \
	op_create.c.in \
	op_free.c.in \
	pack.c.in \
	pack_external.c.in \
	pack_external_size.c.in \
	pack_size.c.in \
	parrived.c.in \
	pready.c.in \
	pready_list.c.in \
	pready_range.c.in \
	precv_init.c.in \
	probe.c.in \
	psend_init.c.in \
	publish_name.c.in \
	put.c.in \
	query_thread.c.in \
	raccumulate.c.in \
        recv.c.in \
	recv_init.c.in \
	reduce.c.in \
	reduce_init.c.in \
	reduce_local.c.in \
	reduce_scatter_block.c.in \
	reduce_scatter_block_init.c.in \
	reduce_scatter.c.in \
	reduce_scatter_init.c.in \
	register_datarep.c.in \
	remove_error_class.c.in \
	remove_error_code.c.in \
	remove_error_string.c.in \
	request_free.c.in \
	request_get_status.c.in \
	request_get_status_all.c.in \
	request_get_status_any.c.in \
	request_get_status_some.c.in \
	rget_accumulate.c.in \
	rget.c.in \
	rput.c.in \
	rsend.c.in \
	rsend_init.c.in \
        scan.c.in \
	scan_init.c.in \
	scatter.c.in \
	scatter_init.c.in \
	scatterv.c.in \
	scatterv_init.c.in \
        send.c.in \
	send_init.c.in \
	sendrecv.c.in \
	sendrecv_replace.c.in \
	session_attach_buffer.c.in \
	session_call_errhandler.c.in \
	session_create_errhandler.c.in \
	session_detach_buffer.c.in \
	session_finalize.c.in \
	session_flush_buffer.c.in \
	session_get_errhandler.c.in \
	session_get_info.c.in \
	session_get_nth_pset.c.in \
	session_get_num_psets.c.in \
	session_get_pset_info.c.in \
	session_iflush_buffer.c.in \
	session_init.c.in \
	session_set_errhandler.c.in \
	ssend.c.in \
	ssend_init.c.in \
	startall.c.in \
	start.c.in \
        status_get_error.c.in \
        status_get_source.c.in \
        status_get_tag.c.in \
	status_set_cancelled.c.in \
	status_set_elements.c.in \
	status_set_elements_x.c.in \
        status_set_error.c.in \
        status_set_source.c.in \
        status_set_tag.c.in \
	testall.c.in \
	testany.c.in \
	test.c.in \
	test_cancelled.c.in \
	testsome.c.in \
	topo_test.c.in \
	type_commit.c.in \
	type_contiguous.c.in \
	type_create_darray.c.in \
	type_create_f90_complex.c.in \
	type_create_f90_integer.c.in \
	type_create_f90_real.c.in \
        type_create_hindexed.c.in \
	type_create_hindexed_block.c.in \
	type_create_hvector.c.in \
	type_create_indexed_block.c.in \
	type_create_keyval.c.in \
	type_create_resized.c.in \
        type_create_struct.c.in \
	type_create_subarray.c.in \
	type_delete_attr.c.in \
	type_dup.c.in \
	type_free.c.in \
	type_free_keyval.c.in \
	type_get_attr.c.in \
	type_get_extent.c.in \
	type_get_extent_x.c.in \
	type_get_name.c.in \
	type_get_true_extent.c.in \
	type_get_true_extent_x.c.in \
	type_get_value_index.c.in \
	type_indexed.c.in \
	type_match_size.c.in \
	type_set_attr.c.in \
	type_set_name.c.in \
	type_size.c.in \
	type_size_x.c.in \
	type_vector.c.in \
	unpack.c.in \
	unpack_external.c.in \
	unpublish_name.c.in \
        waitall.c.in \
	waitany.c.in \
	wait.c.in \
        waitsome.c.in \
	win_allocate.c.in \
	win_allocate_shared.c.in \
        win_attach.c.in \
        win_call_errhandler.c.in \
        win_complete.c.in  \
	win_create.c.in \
	win_create_dynamic.c.in \
	win_create_errhandler.c.in \
	win_create_keyval.c.in \
        win_delete_attr.c.in \
        win_detach.c.in \
        win_fence.c.in \
        win_flush_all.c.in \
        win_flush.c.in \
        win_flush_local_all.c.in \
        win_flush_local.c.in \
	win_free.c.in \
        win_free_keyval.c.in \
	win_get_attr.c.in \
	win_get_errhandler.c.in \
	win_get_group.c.in \
	win_get_info.c.in \
	win_get_name.c.in \
	win_lock_all.c.in \
	win_lock.c.in \
	win_post.c.in \
	win_set_attr.c.in \
	win_set_errhandler.c.in \
	win_set_info.c.in \
	win_set_name.c.in \
	win_shared_query.c.in \
	win_start.c.in \
	win_sync.c.in \
	win_test.c.in \
	win_unlock_all.c.in \
	win_unlock.c.in \
	win_wait.c.in \
        wtick.c.in \
        wtime.c.in

prototype_sources_nbc = \
	type_get_contents.c.in_nbc \
	type_get_envelope.c.in_nbc

prototype_sources_obc = \
	type_get_contents_c.c.in_obc \
	type_get_envelope_c.c.in_obc

# See MPI-5 standard Chapter 20 sections 2 and 4
prototype_sources_not_in_abi = \
        attr_delete.c.in \
        attr_get.c.in \
        attr_put.c.in \
        comm_c2f.c.in \
        errhandler_c2f.c.in \
        file_c2f.c.in \
        group_c2f.c.in \
        info_c2f.c.in \
        message_c2f.c.in \
        op_c2f.c.in \
        request_c2f.c.in \
        session_c2f.c.in \
        status_c2f08.c.in \
        status_c2f.c.in \
        status_f082c.c.in \
        status_f082f.c.in \
        status_f2f08.c.in \
        type_c2f.c.in \
        win_c2f.c.in \
        comm_f2c.c.in \
        errhandler_f2c.c.in \
        file_f2c.c.in \
        group_f2c.c.in \
        info_f2c.c.in \
        message_f2c.c.in \
        op_f2c.c.in \
        request_f2c.c.in \
        session_f2c.c.in \
        status_f2c.c.in \
        type_f2c.c.in \
        win_f2c.c.in

EXTRA_DIST = $(prototype_sources) \
	$(prototype_sources_nbc) \
	$(prototype_sources_obc) \
	$(prototype_sources_not_in_abi) \
	abi_converters.h \
	abi_converters.c \
	abi_handle_convert.h \
	mpit_abi_handle_convert.h \
	mpit_abi_handle_convert.c \
	abi_get_info.c.in \
        abi.h.in

# functions that do not require profiling implementations.
libmpi_c_la_SOURCES = \
        session_dyn_finalize_psetop.c \
        session_dyn_v2a_psetop.c \
        session_dyn_v2a_psetop_nb.c \
        session_dyn_v2a_query_psetop.c \
        session_dyn_v2a_query_psetop_nb.c \
        session_dyn_v2b_psetop.c \
        session_dyn_v2b_psetop_nb.c \
        session_dyn_v2b_query_psetop.c \
        session_dyn_v2b_query_psetop_nb.c \
        session_dyn_v2b_rc_handle_add_op.c \
        session_dyn_v2b_rc_handle_add_pset_info.c \
        session_dyn_v2b_rc_handle_create.c \
        session_dyn_v2b_rc_handle_free.c \
        session_dyn_v2b_rc_handle_get_num_ops.c \
        session_dyn_v2b_rc_handle_get_num_output.c \
        session_dyn_v2b_rc_handle_get_op_type.c \
        session_dyn_v2b_rc_handle_get_output_pset.c \
        session_get_pset_data.c \
        session_get_pset_data_nb.c \
        session_pset_barrier.c \
        session_pset_barrier_nb.c \
        session_pset_from_group.c \
        session_set_pset_data.c \
        ompi_isendrecv.c \
        ompi_sendrecv.c \
        ompi_abi_fortran.c

libmpi_c_la_LIBADD = libmpi_c_profile.la

# Only install (and build) the MPI Forum ABI header when the ABI
# library it targets is actually built.
if OMPI_BUILD_STANDARD_ABI
if OMPI_STANDARD_ABI_ONLY
# In ABI-only mode, install the header as the main mpi.h at the top level
include_HEADERS = standard_abi/mpi.h
else
# In dual mode, install the header in standard_abi/ subdirectory
nobase_include_HEADERS = standard_abi/mpi.h
endif
endif

#
# List of all C files that have profile versions (*_generated.c files were
# generated from prototype_sources above).
#
#
#interface_profile_sources = $(prototype_sources:.c.in=_ompi_generated.c) \
#	$(prototype_sources_not_in_abi:.c.in=_ompi_generated.c) \
#        $(prototype_sources_nbc:.c.in_nbc=_ompi_generated.c) \
#        $(prototype_sources_obc:.c.in_obc=_ompi_generated.c)

#
# List of all C files that have profile versions (generated_*.c files were
# generated from prototype_sources above).
#
#
interface_profile_sources = \
        abi_get_fortran_info_ompi_generated.c \
        abi_set_fortran_info_ompi_generated.c \
        abi_get_fortran_booleans_ompi_generated.c \
        abi_set_fortran_booleans_ompi_generated.c \
        abi_get_info_ompi_generated.c \
        abi_get_version_ompi_generated.c \
	abort_ompi_generated.c \
	accumulate_ompi_generated.c \
	add_error_class_ompi_generated.c \
	add_error_code_ompi_generated.c \
	add_error_string_ompi_generated.c \
	allgather_ompi_generated.c \
	allgather_init_ompi_generated.c \
	allgatherv_ompi_generated.c \
	allgatherv_init_ompi_generated.c \
	alloc_mem_ompi_generated.c \
	allreduce_ompi_generated.c \
	allreduce_init_ompi_generated.c \
	alltoall_ompi_generated.c \
	alltoall_init_ompi_generated.c \
	alltoallv_ompi_generated.c \
	alltoallv_init_ompi_generated.c \
	alltoallw_ompi_generated.c \
	alltoallw_init_ompi_generated.c \
	barrier_ompi_generated.c \
	barrier_init_ompi_generated.c \
	bcast_ompi_generated.c \
	bcast_init_ompi_generated.c \
	bsend_ompi_generated.c \
	bsend_init_ompi_generated.c \
	buffer_attach_ompi_generated.c \
	buffer_detach_ompi_generated.c \
	buffer_flush_ompi_generated.c \
	buffer_iflush_ompi_generated.c \
	cancel_ompi_generated.c \
	cart_coords_ompi_generated.c \
	cart_create_ompi_generated.c \
	cartdim_get_ompi_generated.c \
	cart_get_ompi_generated.c \
	cart_map_ompi_generated.c \
	cart_rank_ompi_generated.c \
	cart_shift_ompi_generated.c \
	cart_sub_ompi_generated.c \
	close_port_ompi_generated.c \
	comm_accept_ompi_generated.c \
	comm_attach_buffer_ompi_generated.c \
	comm_call_errhandler_ompi_generated.c \
	comm_compare_ompi_generated.c \
	comm_connect_ompi_generated.c \
	comm_create_ompi_generated.c \
	comm_create_errhandler_ompi_generated.c \
	comm_create_group_ompi_generated.c \
	comm_create_from_group_ompi_generated.c \
	comm_create_keyval_ompi_generated.c \
	comm_delete_attr_ompi_generated.c \
	comm_detach_buffer_ompi_generated.c \
	comm_disconnect_ompi_generated.c \
	comm_dup_ompi_generated.c \
	comm_dup_with_info_ompi_generated.c \
	comm_flush_buffer_ompi_generated.c \
	comm_free_ompi_generated.c \
	comm_free_keyval_ompi_generated.c \
	comm_get_attr_ompi_generated.c \
	comm_get_errhandler_ompi_generated.c \
	comm_get_info_ompi_generated.c \
	comm_get_name_ompi_generated.c \
	comm_get_parent_ompi_generated.c \
	comm_group_ompi_generated.c \
	comm_idup_ompi_generated.c \
	comm_idup_with_info_ompi_generated.c \
	comm_iflush_buffer_ompi_generated.c \
	comm_join_ompi_generated.c \
	comm_rank_ompi_generated.c \
	comm_remote_group_ompi_generated.c \
	comm_remote_size_ompi_generated.c \
	comm_set_attr_ompi_generated.c \
	comm_set_errhandler_ompi_generated.c \
	comm_set_info_ompi_generated.c \
	comm_set_name_ompi_generated.c \
	comm_size_ompi_generated.c \
	comm_spawn_ompi_generated.c \
	comm_spawn_multiple_ompi_generated.c \
	comm_split_ompi_generated.c \
	comm_split_type_ompi_generated.c \
	comm_test_inter_ompi_generated.c \
	compare_and_swap_ompi_generated.c \
	dims_create_ompi_generated.c \
	dist_graph_create_adjacent_ompi_generated.c \
	dist_graph_create_ompi_generated.c \
	dist_graph_neighbors_ompi_generated.c \
	dist_graph_neighbors_count_ompi_generated.c \
	errhandler_free_ompi_generated.c \
	error_class_ompi_generated.c \
	error_string_ompi_generated.c \
	exscan_ompi_generated.c \
	exscan_init_ompi_generated.c \
	fetch_and_op_ompi_generated.c \
	file_call_errhandler_ompi_generated.c \
	file_close_ompi_generated.c \
	file_create_errhandler_ompi_generated.c \
	file_delete_ompi_generated.c \
	file_get_amode_ompi_generated.c \
	file_get_atomicity_ompi_generated.c \
	file_get_byte_offset_ompi_generated.c \
	file_get_errhandler_ompi_generated.c \
	file_get_group_ompi_generated.c \
	file_get_info_ompi_generated.c \
	file_get_position_ompi_generated.c \
	file_get_position_shared_ompi_generated.c \
	file_get_size_ompi_generated.c \
	file_get_type_extent_ompi_generated.c \
	file_get_view_ompi_generated.c \
	file_iread_all_ompi_generated.c \
	file_iread_at_all_ompi_generated.c \
	file_iread_at_ompi_generated.c \
	file_iread_ompi_generated.c \
	file_iread_shared_ompi_generated.c \
	file_iwrite_all_ompi_generated.c \
	file_iwrite_at_all_ompi_generated.c \
	file_iwrite_at_ompi_generated.c \
	file_iwrite_ompi_generated.c \
	file_iwrite_shared_ompi_generated.c \
	file_open_ompi_generated.c \
	file_preallocate_ompi_generated.c \
	file_read_all_begin_ompi_generated.c \
	file_read_all_ompi_generated.c \
	file_read_all_end_ompi_generated.c \
	file_read_at_all_begin_ompi_generated.c \
	file_read_at_all_ompi_generated.c \
	file_read_at_all_end_ompi_generated.c \
	file_read_at_ompi_generated.c \
	file_read_ompi_generated.c \
	file_read_ordered_begin_ompi_generated.c \
	file_read_ordered_ompi_generated.c \
	file_read_ordered_end_ompi_generated.c \
	file_read_shared_ompi_generated.c \
	file_seek_ompi_generated.c \
	file_seek_shared_ompi_generated.c \
	file_set_atomicity_ompi_generated.c \
	file_set_errhandler_ompi_generated.c \
	file_set_info_ompi_generated.c \
	file_set_size_ompi_generated.c \
	file_set_view_ompi_generated.c \
	file_sync_ompi_generated.c \
	file_write_all_begin_ompi_generated.c \
	file_write_all_ompi_generated.c \
	file_write_all_end_ompi_generated.c \
	file_write_at_all_begin_ompi_generated.c \
	file_write_at_all_ompi_generated.c \
	file_write_at_all_end_ompi_generated.c \
	file_write_at_ompi_generated.c \
	file_write_ompi_generated.c \
	file_write_ordered_begin_ompi_generated.c \
	file_write_ordered_ompi_generated.c \
	file_write_ordered_end_ompi_generated.c \
	file_write_shared_ompi_generated.c \
	finalize_ompi_generated.c \
	finalized_ompi_generated.c \
	free_mem_ompi_generated.c \
	gather_ompi_generated.c \
	gather_init_ompi_generated.c \
	gatherv_ompi_generated.c \
	gatherv_init_ompi_generated.c \
	get_accumulate_ompi_generated.c \
	get_address_ompi_generated.c \
	get_ompi_generated.c \
	get_count_ompi_generated.c \
	get_elements_ompi_generated.c \
	get_elements_x_ompi_generated.c \
	get_hw_resource_info_ompi_generated.c \
	get_library_version_ompi_generated.c \
	get_processor_name_ompi_generated.c \
	get_version_ompi_generated.c \
	graph_create_ompi_generated.c \
	graphdims_get_ompi_generated.c \
	graph_get_ompi_generated.c \
	graph_map_ompi_generated.c \
	graph_neighbors_ompi_generated.c \
	graph_neighbors_count_ompi_generated.c \
	grequest_complete_ompi_generated.c \
	grequest_start_ompi_generated.c \
	group_compare_ompi_generated.c \
	group_difference_ompi_generated.c \
	group_excl_ompi_generated.c \
	group_free_ompi_generated.c \
	group_from_session_pset_ompi_generated.c \
	group_incl_ompi_generated.c \
	group_intersection_ompi_generated.c \
	group_range_excl_ompi_generated.c \
	group_range_incl_ompi_generated.c \
	group_rank_ompi_generated.c \
	group_size_ompi_generated.c \
	group_translate_ranks_ompi_generated.c \
	group_union_ompi_generated.c \
	iallgather_ompi_generated.c \
	iallgatherv_ompi_generated.c \
	ialltoall_ompi_generated.c \
	ialltoallv_ompi_generated.c \
	ialltoallw_ompi_generated.c \
	ibarrier_ompi_generated.c \
	ibcast_ompi_generated.c \
	ibsend_ompi_generated.c \
	iexscan_ompi_generated.c \
	igather_ompi_generated.c \
	igatherv_ompi_generated.c \
	improbe_ompi_generated.c \
	imrecv_ompi_generated.c \
	ineighbor_allgather_ompi_generated.c \
	ineighbor_allgatherv_ompi_generated.c \
	ineighbor_alltoall_ompi_generated.c \
	ineighbor_alltoallv_ompi_generated.c \
	ineighbor_alltoallw_ompi_generated.c \
	info_create_ompi_generated.c \
	info_create_env_ompi_generated.c \
	info_delete_ompi_generated.c \
	info_dup_ompi_generated.c \
	info_free_ompi_generated.c \
	info_get_ompi_generated.c \
	info_get_nkeys_ompi_generated.c \
	info_get_nthkey_ompi_generated.c \
	info_get_string_ompi_generated.c \
	info_get_valuelen_ompi_generated.c \
	info_set_ompi_generated.c \
	init_ompi_generated.c \
	initialized_ompi_generated.c \
	init_thread_ompi_generated.c \
	intercomm_create_ompi_generated.c \
	intercomm_create_from_groups_ompi_generated.c \
	intercomm_merge_ompi_generated.c \
	iprobe_ompi_generated.c \
	iallreduce_ompi_generated.c \
	irecv_ompi_generated.c \
	ireduce_ompi_generated.c \
	ireduce_scatter_block_ompi_generated.c \
	ireduce_scatter_ompi_generated.c \
	irsend_ompi_generated.c \
	iscan_ompi_generated.c \
	iscatter_ompi_generated.c \
	iscatterv_ompi_generated.c \
	isend_ompi_generated.c \
	isendrecv_ompi_generated.c \
	isendrecv_replace_ompi_generated.c \
	issend_ompi_generated.c \
	is_thread_main_ompi_generated.c \
	lookup_name_ompi_generated.c \
	mprobe_ompi_generated.c \
	mrecv_ompi_generated.c \
	neighbor_allgather_ompi_generated.c \
	neighbor_allgather_init_ompi_generated.c \
	neighbor_allgatherv_ompi_generated.c \
	neighbor_allgatherv_init_ompi_generated.c \
	neighbor_alltoall_ompi_generated.c \
	neighbor_alltoall_init_ompi_generated.c \
	neighbor_alltoallv_ompi_generated.c \
	neighbor_alltoallv_init_ompi_generated.c\
	neighbor_alltoallw_ompi_generated.c \
	neighbor_alltoallw_init_ompi_generated.c \
	open_port_ompi_generated.c \
	op_commutative_ompi_generated.c \
	op_create_ompi_generated.c \
	op_free_ompi_generated.c \
	pack_ompi_generated.c \
	pack_external_ompi_generated.c \
	pack_external_size_ompi_generated.c \
	pack_size_ompi_generated.c \
	parrived_ompi_generated.c \
	pready_ompi_generated.c \
	pready_list_ompi_generated.c \
	pready_range_ompi_generated.c \
	precv_init_ompi_generated.c \
	probe_ompi_generated.c \
	psend_init_ompi_generated.c \
	publish_name_ompi_generated.c \
	put_ompi_generated.c \
	query_thread_ompi_generated.c \
	raccumulate_ompi_generated.c \
	recv_ompi_generated.c \
	recv_init_ompi_generated.c \
	reduce_ompi_generated.c \
	reduce_init_ompi_generated.c \
	reduce_local_ompi_generated.c \
	reduce_scatter_block_ompi_generated.c \
	reduce_scatter_block_init_ompi_generated.c \
	reduce_scatter_ompi_generated.c \
	reduce_scatter_init_ompi_generated.c \
	register_datarep_ompi_generated.c \
	remove_error_class_ompi_generated.c \
	remove_error_code_ompi_generated.c \
	remove_error_string_ompi_generated.c \
	request_free_ompi_generated.c \
	request_get_status_ompi_generated.c \
	request_get_status_all_ompi_generated.c \
	request_get_status_any_ompi_generated.c \
	request_get_status_some_ompi_generated.c \
	rget_accumulate_ompi_generated.c \
	rget_ompi_generated.c \
	rput_ompi_generated.c \
	rsend_ompi_generated.c \
	rsend_init_ompi_generated.c \
	scan_ompi_generated.c \
	scan_init_ompi_generated.c \
	scatter_ompi_generated.c \
	scatter_init_ompi_generated.c \
	scatterv_ompi_generated.c \
	scatterv_init_ompi_generated.c \
	send_ompi_generated.c \
	send_init_ompi_generated.c \
	sendrecv_ompi_generated.c \
	sendrecv_replace_ompi_generated.c \
	session_attach_buffer_ompi_generated.c \
	session_call_errhandler_ompi_generated.c \
	session_create_errhandler_ompi_generated.c \
	session_detach_buffer_ompi_generated.c \
	session_finalize_ompi_generated.c \
	session_flush_buffer_ompi_generated.c \
	session_get_errhandler_ompi_generated.c \
	session_get_info_ompi_generated.c \
	session_get_nth_pset_ompi_generated.c \
	session_get_num_psets_ompi_generated.c \
	session_get_pset_info_ompi_generated.c \
	session_iflush_buffer_ompi_generated.c \
	session_init_ompi_generated.c \
	session_set_errhandler_ompi_generated.c \
	ssend_ompi_generated.c \
	ssend_init_ompi_generated.c \
	startall_ompi_generated.c \
	start_ompi_generated.c \
	status_get_error_ompi_generated.c \
	status_get_source_ompi_generated.c \
	status_get_tag_ompi_generated.c \
	status_set_cancelled_ompi_generated.c \
	status_set_elements_ompi_generated.c \
	status_set_elements_x_ompi_generated.c \
	status_set_error_ompi_generated.c \
	status_set_source_ompi_generated.c \
	status_set_tag_ompi_generated.c \
	testall_ompi_generated.c \
	testany_ompi_generated.c \
	test_ompi_generated.c \
	test_cancelled_ompi_generated.c \
	testsome_ompi_generated.c \
	topo_test_ompi_generated.c \
	type_commit_ompi_generated.c \
	type_contiguous_ompi_generated.c \
	type_create_darray_ompi_generated.c \
	type_create_f90_complex_ompi_generated.c \
	type_create_f90_integer_ompi_generated.c \
	type_create_f90_real_ompi_generated.c \
	type_create_hindexed_ompi_generated.c \
	type_create_hindexed_block_ompi_generated.c \
	type_create_hvector_ompi_generated.c \
	type_create_indexed_block_ompi_generated.c \
	type_create_keyval_ompi_generated.c \
	type_create_resized_ompi_generated.c \
	type_create_struct_ompi_generated.c \
	type_create_subarray_ompi_generated.c \
	type_delete_attr_ompi_generated.c \
	type_dup_ompi_generated.c \
	type_free_ompi_generated.c \
	type_free_keyval_ompi_generated.c \
	type_get_attr_ompi_generated.c \
	type_get_extent_ompi_generated.c \
	type_get_extent_x_ompi_generated.c \
	type_get_name_ompi_generated.c \
	type_get_true_extent_ompi_generated.c \
	type_get_true_extent_x_ompi_generated.c \
	type_get_value_index_ompi_generated.c \
	type_indexed_ompi_generated.c \
	type_match_size_ompi_generated.c \
	type_set_attr_ompi_generated.c \
	type_set_name_ompi_generated.c \
	type_size_ompi_generated.c \
	type_size_x_ompi_generated.c \
	type_vector_ompi_generated.c \
	unpack_ompi_generated.c \
	unpack_external_ompi_generated.c \
	unpublish_name_ompi_generated.c \
	waitall_ompi_generated.c \
	waitany_ompi_generated.c \
	wait_ompi_generated.c \
	waitsome_ompi_generated.c \
	win_allocate_ompi_generated.c \
	win_allocate_shared_ompi_generated.c \
	win_attach_ompi_generated.c \
	win_call_errhandler_ompi_generated.c \
	win_complete_ompi_generated.c  \
	win_create_ompi_generated.c \
	win_create_dynamic_ompi_generated.c \
	win_create_errhandler_ompi_generated.c \
	win_create_keyval_ompi_generated.c \
	win_delete_attr_ompi_generated.c \
	win_detach_ompi_generated.c \
	win_fence_ompi_generated.c \
	win_flush_all_ompi_generated.c \
	win_flush_ompi_generated.c \
	win_flush_local_all_ompi_generated.c \
	win_flush_local_ompi_generated.c \
	win_free_ompi_generated.c \
	win_free_keyval_ompi_generated.c \
	win_get_attr_ompi_generated.c \
	win_get_errhandler_ompi_generated.c \
	win_get_group_ompi_generated.c \
	win_get_info_ompi_generated.c \
	win_get_name_ompi_generated.c \
	win_lock_all_ompi_generated.c \
	win_lock_ompi_generated.c \
	win_post_ompi_generated.c \
	win_set_attr_ompi_generated.c \
	win_set_errhandler_ompi_generated.c \
	win_set_info_ompi_generated.c \
	win_set_name_ompi_generated.c \
	win_shared_query_ompi_generated.c \
	win_start_ompi_generated.c \
	win_sync_ompi_generated.c \
	win_test_ompi_generated.c \
	win_unlock_all_ompi_generated.c \
	win_unlock_ompi_generated.c \
	win_wait_ompi_generated.c \
        wtick_ompi_generated.c  \
	wtime_ompi_generated.c \
        attr_delete_ompi_generated.c \
        attr_get_ompi_generated.c \
        attr_put_ompi_generated.c \
        comm_c2f_ompi_generated.c \
        errhandler_c2f_ompi_generated.c \
        file_c2f_ompi_generated.c \
        group_c2f_ompi_generated.c \
        info_c2f_ompi_generated.c \
        message_c2f_ompi_generated.c \
        op_c2f_ompi_generated.c \
        request_c2f_ompi_generated.c \
        session_c2f_ompi_generated.c \
        status_c2f08_ompi_generated.c \
        status_c2f_ompi_generated.c \
        status_f082c_ompi_generated.c \
        status_f082f_ompi_generated.c \
        status_f2f08_ompi_generated.c \
        type_c2f_ompi_generated.c \
        win_c2f_ompi_generated.c \
        comm_f2c_ompi_generated.c \
        errhandler_f2c_ompi_generated.c \
        file_f2c_ompi_generated.c \
        group_f2c_ompi_generated.c \
        info_f2c_ompi_generated.c \
        message_f2c_ompi_generated.c \
        op_f2c_ompi_generated.c \
        request_f2c_ompi_generated.c \
        session_f2c_ompi_generated.c \
        status_f2c_ompi_generated.c \
        type_f2c_ompi_generated.c \
        win_f2c_ompi_generated.c \
        type_get_contents_ompi_generated.c \
        type_get_envelope_ompi_generated.c \
        type_get_contents_c_ompi_generated.c \
        type_get_envelope_c_ompi_generated.c


# Conditionally install the header files
if WANT_INSTALL_HEADERS
ompidir = $(ompiincludedir)/$(subdir)
ompi_HEADERS = $(headers)
endif

# The following are special case functions where we
# have to deal manually
#
extra_interface_profile_sources = \
        comm_fromint_ompi.c \
        comm_toint_ompi.c \
        errhandler_fromint_ompi.c \
        errhandler_toint_ompi.c \
        file_fromint_ompi.c \
        file_toint_ompi.c \
        group_fromint_ompi.c \
        group_toint_ompi.c \
        info_fromint_ompi.c \
        info_toint_ompi.c \
        message_fromint_ompi.c \
        message_toint_ompi.c \
        op_fromint_ompi.c \
        op_toint_ompi.c \
        pcontrol.c \
        request_fromint_ompi.c \
        request_toint_ompi.c \
        session_fromint_ompi.c \
        session_toint_ompi.c \
        type_fromint_ompi.c \
        type_toint_ompi.c \
        win_fromint_ompi.c \
        win_toint_ompi.c

# The following functions were removed from the MPI standard, but are
# retained for ABI compliance reasons.  They are listed independently
# of the other MPI functions in case we one day change behavior around
# ABI compliance.
deprecated_interface_profile_sources = \
        address.c \
        errhandler_create.c \
        errhandler_get.c \
        errhandler_set.c \
        keyval_create.c \
        keyval_free.c \
        type_extent.c \
        type_hindexed.c \
        type_hvector.c \
        type_lb.c \
        type_struct.c \
        type_ub.c

libmpi_c_profile_la_SOURCES = $(interface_profile_sources) $(extra_interface_profile_sources) $(deprecated_interface_profile_sources)
libmpi_c_profile_la_CPPFLAGS = -DOMPI_BUILD_MPI_PROFILING=1


if OMPI_GENERATE_BINDINGS
# The generated bindings depend on the generator itself, not just on the
# .c.in template.  See OMPI_BINDINGS_GENERATOR in Makefile.ompi-rules.
$(interface_profile_sources): $(OMPI_BINDINGS_GENERATOR)

.c.in_ompi_generated.c:
	$(OMPI_V_GEN) $(PYTHON) $(top_srcdir)/ompi/mpi/bindings/bindings.py \
	    --builddir $(abs_top_builddir) \
	    --srcdir $(abs_top_srcdir) \
	    --output $@ \
	    c \
	    source \
	    ompi \
	    $<

# Deal with oddballs wrt big count
type_get_contents_ompi_generated.c: type_get_contents.c.in_nbc
	$(OMPI_V_GEN) $(PYTHON) $(top_srcdir)/ompi/mpi/bindings/bindings.py \
	    --builddir $(abs_top_builddir) \
	    --srcdir $(abs_top_srcdir) \
	    --output $@ \
	    c \
	    source \
	    ompi \
	    --suppress_bc \
	    $(abs_top_srcdir)/ompi/mpi/c/type_get_contents.c.in_nbc

type_get_envelope_ompi_generated.c: type_get_envelope.c.in_nbc
	$(OMPI_V_GEN) $(PYTHON) $(top_srcdir)/ompi/mpi/bindings/bindings.py \
	    --builddir $(abs_top_builddir) \
	    --srcdir $(abs_top_srcdir) \
	    --output $@ \
	    c \
	    source \
	    ompi \
	    --suppress_bc \
	    $(abs_top_srcdir)/ompi/mpi/c/type_get_envelope.c.in_nbc

type_get_contents_c_ompi_generated.c: type_get_contents_c.c.in_obc
	$(OMPI_V_GEN) $(PYTHON) $(top_srcdir)/ompi/mpi/bindings/bindings.py \
	    --builddir $(abs_top_builddir) \
	    --srcdir $(abs_top_srcdir) \
	    --output $@ \
	    c \
	    source \
	    ompi \
	    --suppress_nbc \
	    $(abs_top_srcdir)/ompi/mpi/c/type_get_contents_c.c.in_obc

type_get_envelope_c_ompi_generated.c: type_get_envelope_c.c.in_obc
	$(OMPI_V_GEN) $(PYTHON) $(top_srcdir)/ompi/mpi/bindings/bindings.py \
	    --builddir $(abs_top_builddir) \
	    --srcdir $(abs_top_srcdir) \
	    --output $@ \
	    c \
	    source \
	    ompi \
	    --suppress_nbc \
	    $(abs_top_srcdir)/ompi/mpi/c/type_get_envelope_c.c.in_obc

# Non-mangled version of mpi.h
standard_abi/mpi.h: $(top_srcdir)/docs/mpi-standard-apis.json $(top_srcdir)/docs/mpi-standard-abi.json $(top_srcdir)/ompi/mpi/bindings/c_header.py $(top_srcdir)/ompi/mpi/c/abi.h.in
	mkdir -p standard_abi
	$(OMPI_V_GEN) $(PYTHON) $(top_srcdir)/ompi/mpi/bindings/c_header.py \
	--input $(top_srcdir)/ompi/mpi/c/abi.h.in \
	--abi-json $(top_srcdir)/docs/mpi-standard-abi.json \
	--apis-json $(top_srcdir)/docs/mpi-standard-apis.json \
	--pympistd-dir $(top_srcdir)/3rd-party/pympistandard \
	--output $@

# Mangled version of mpi.h (abi.h)
abi.h: $(top_srcdir)/docs/mpi-standard-apis.json $(top_srcdir)/docs/mpi-standard-abi.json $(top_srcdir)/ompi/mpi/bindings/c_header.py $(top_srcdir)/ompi/mpi/c/abi.h.in
	$(OMPI_V_GEN) $(PYTHON) $(top_srcdir)/ompi/mpi/bindings/c_header.py \
	--input $(top_srcdir)/ompi/mpi/c/abi.h.in \
	--output $@ \
	--abi-json $(top_srcdir)/docs/mpi-standard-abi.json \
	--apis-json $(top_srcdir)/docs/mpi-standard-apis.json \
	--pympistd-dir $(top_srcdir)/3rd-party/pympistandard \
	--mangle-names

abi_converters.h: abi.h $(OMPI_BINDINGS_GENERATOR)
	$(OMPI_V_GEN) $(PYTHON) $(top_srcdir)/ompi/mpi/bindings/bindings.py \
	    --builddir $(abs_top_builddir) \
	    --srcdir $(abs_top_srcdir) \
	    --output $@ \
	    c \
	    converters \
            --type include_file

abi_converters.c: abi.h abi_converters.h $(OMPI_BINDINGS_GENERATOR)
	$(OMPI_V_GEN) $(PYTHON) $(top_srcdir)/ompi/mpi/bindings/bindings.py \
	    --builddir $(abs_top_builddir) \
	    --srcdir $(abs_top_srcdir) \
	    --output $@ \
	    c \
	    converters \
            --type source_file

.c.in_abi_generated.c:
	$(OMPI_V_GEN) $(PYTHON) $(top_srcdir)/ompi/mpi/bindings/bindings.py \
	    --builddir $(abs_top_builddir) \
	    --srcdir $(abs_top_srcdir) \
	    --output $@ \
	    c \
	    source \
	    standard \
	    $<

# Deal with oddballs wrt big count
type_get_contents_abi_generated.c: type_get_contents.c.in_nbc
	$(OMPI_V_GEN) $(PYTHON) $(top_srcdir)/ompi/mpi/bindings/bindings.py \
	    --builddir $(abs_top_builddir) \
	    --srcdir $(abs_top_srcdir) \
	    --output $@ \
	    c \
	    source \
	    standard \
	    --suppress_bc \
	    $(abs_top_srcdir)/ompi/mpi/c/type_get_contents.c.in_nbc

type_get_envelope_abi_generated.c: type_get_envelope.c.in_nbc
	$(OMPI_V_GEN) $(PYTHON) $(top_srcdir)/ompi/mpi/bindings/bindings.py \
	    --builddir $(abs_top_builddir) \
	    --srcdir $(abs_top_srcdir) \
	    --output $@ \
	    c \
	    source \
	    standard \
	    --suppress_bc \
	    $(abs_top_srcdir)/ompi/mpi/c/type_get_envelope.c.in_nbc

type_get_contents_c_abi_generated.c: type_get_contents_c.c.in_obc
	$(OMPI_V_GEN) $(PYTHON) $(top_srcdir)/ompi/mpi/bindings/bindings.py \
	    --builddir $(abs_top_builddir) \
	    --srcdir $(abs_top_srcdir) \
	    --output $@ \
	    c \
	    source \
	    standard \
	    --suppress_nbc \
	    $(abs_top_srcdir)/ompi/mpi/c/type_get_contents_c.c.in_obc

type_get_envelope_c_abi_generated.c: type_get_envelope_c.c.in_obc
	$(OMPI_V_GEN) $(PYTHON) $(top_srcdir)/ompi/mpi/bindings/bindings.py \
	    --builddir $(abs_top_builddir) \
	    --srcdir $(abs_top_srcdir) \
	    --output $@ \
	    c \
	    source \
	    standard \
	    --suppress_nbc \
	    $(abs_top_srcdir)/ompi/mpi/c/type_get_envelope_c.c.in_obc
endif


MAINTAINERCLEANFILES = *_generated.c abi_get_info.c abi_converters.h abi_converters.c $(nobase_include_HEADERS)
if OPAL_DEVEL_BUILD
CLEANFILES += *_generated.c abi_get_info.c abi_converters.h abi_converters.c $(nobase_include_HEADERS)
endif
if OMPI_BUILD_STANDARD_ABI
include Makefile_abi.include
endif
