#
# Copyright (c) 2022 Cisco Systems, Inc.  All rights reserved.
# Copyright (c) 2023-2026 Jeffrey M. Squyres.  All rights reserved.
# Copyright (c) 2025      Triad National Security, LLC.  All rights reserved.
#
# $COPYRIGHT$
#
# Additional copyrights may follow
#
# $HEADER$
# SPDX-License-Identifier: BSD-3-Clause-Open-MPI
#

# We need this Makefile to be executed serially.  Below, we list all
# the man pages as the targets of the rule that invokes Sphinx for
# dependency/generation reasons.  But a *single* execution of the make
# target will generate *all* of the man pages and HTML files.  Hence,
# when "make" determines that none of the man page files exist, it
# should execute the Sphinx-invocation rule once, and then it will
# realize that all the man pages files exist.  More specifically: if
# someone invokes "make -j N", we need make to not execute the
# Sphinx-invocation rule multiple times simultaneously.  Both GNU Make
# and BSD Make will honor the .NOTPARALLEL target to disable all
# parallel invocation in this Makefile[.am].
#
# Note that even though we explicitly disable make's parallelism,
# we'll use Sphinx's internal parallelism via "-j auto" -- see
# SPHINX_JOBS.
.NOTPARALLEL:

OUTDIR             = _build
SPHINX_CONFIG      = $(srcdir)/conf.py
# Sphinx's parallelism.  Override it (e.g., "make SPHINX_JOBS='-j 2'",
# or set it in the environment) to limit how many processes Sphinx
# runs, such as on a memory-constrained build host.
SPHINX_JOBS       ?= -j auto
SPHINX_OPTS       ?= -W --keep-going $(SPHINX_JOBS)

# Environment variables that docs/conf.py reads to learn how Open MPI
# was configured (e.g., whether the embedded copies of the support
# libraries are being used).
SPHINX_ENV = \
        OMPI_TOP_SRCDIR="$(top_srcdir)" \
        OMPI_DOCDIR="$(docdir)" \
        OPAL_PMIX_DOCS_URL_BASE="$(OPAL_PMIX_DOCS_URL_BASE)" \
        OPAL_USING_INTERNAL_PMIX="$(OPAL_USING_INTERNAL_PMIX)" \
        OMPI_PRRTE_DOCS_URL_BASE="$(OMPI_PRRTE_DOCS_URL_BASE)" \
        OMPI_USING_INTERNAL_PRRTE="$(OMPI_USING_INTERNAL_PRRTE)" \
        OPAL_USING_INTERNAL_HWLOC="$(OPAL_USING_INTERNAL_HWLOC)" \
        OPAL_USING_INTERNAL_LIBEVENT="$(OPAL_USING_INTERNAL_LIBEVENT)"

# Note: it is significantly more convenient to list all the source
# files here using wildcards (vs. listing every single .rst file).
# However, it is necessary to list $(srcdir) when using wildcards.
TEXT_SOURCE_FILES  = \
        $(srcdir)/license/*.txt
TEMPLATE_SOURCE_FILES = \
        $(srcdir)/_templates/*.html
MARKDOWN_SOURCE_FILES = \
        $(top_srcdir)/.github/CODE_OF_CONDUCT.md
IMAGE_SOURCE_FILES = \
        $(srcdir)/openmpi_logo.png \
        $(srcdir)/installing-open-mpi/required-support-libraries-dependency-graph.png \
        $(srcdir)/tuning-apps/collectives/images/xhc-hierarchy.svg
RST_SOURCE_FILES   = \
        $(srcdir)/*.rst \
        $(srcdir)/release-notes/*.rst \
        $(srcdir)/release-notes/changelog/*.rst \
        $(srcdir)/installing-open-mpi/*.rst \
        $(srcdir)/installing-open-mpi/*/*.rst \
        $(srcdir)/features/*.rst \
        $(srcdir)/building-apps/*.rst \
        $(srcdir)/launching-apps/*.rst \
        $(srcdir)/tuning-apps/*.rst \
        $(srcdir)/tuning-apps/*/*.rst \
        $(srcdir)/app-debug/*.rst \
        $(srcdir)/developers/*.rst \
        $(srcdir)/license/*.rst \
        $(srcdir)/man-openmpi/*.rst \
        $(srcdir)/man-openmpi/man*/*.rst \
        $(srcdir)/man-openshmem/*.rst \
        $(srcdir)/man-openshmem/man*/*.rst

EXTRA_DIST         = \
        requirements.txt \
        no-prrte-content.rst.txt \
        generate-code-of-conduct-rst.py \
        generate-mpi-man3-bindings.py \
        generate-llm-docs.py \
        validate-llm-docs.py \
        ompi_docs_common.py \
        mpi-standard-abi.json \
        mpi-standard-apis.json \
        llms-src/openmpi-mpi-api.schema.json \
        llms-src/openmpi-docs-manifest.schema.json \
        llms-src/openmpi-mpi-interface-guide.md \
        llms-src/openmpi-mpi-examples.md \
        llms-src/openmpi-runtime-introspection.md \
        llms-src/openmpi-release-discovery.md \
        html \
        man \
        $(SPHINX_CONFIG) \
        $(TEXT_SOURCE_FILES) \
        $(TEMPLATE_SOURCE_FILES) \
        $(MARKDOWN_SOURCE_FILES) \
        $(IMAGE_SOURCE_FILES) \
        $(RST_SOURCE_FILES)

###########################################################################

# Note: we list all the man pages explicitly (as opposed to using
# wildcards, like we do to list all the RST source files in
# EXTRA_DIST) because these files get installed by Automake.  There
# are less complications and portability issues (between GNU and BSD
# make(1), for example) if all the files to be installed are
# explicitly listed.

OMPI_MAN1 = \
        ompi-wrapper-compiler.1 \
        mpirun.1 \
        mpisync.1 \
        ompi_info.1 \
        opal_wrapper.1

OMPI_MAN3 = \
        MPI_Abi_get_fortran_booleans.3 \
        MPI_Abi_get_fortran_info.3 \
        MPI_Abi_get_info.3 \
        MPI_Abi_get_version.3 \
        MPI_Abi_set_fortran_booleans.3 \
        MPI_Abi_set_fortran_info.3 \
        MPI_Abort.3 \
        MPI_Accumulate.3 \
        MPI_Add_error_class.3 \
        MPI_Add_error_code.3 \
        MPI_Add_error_string.3 \
        MPI_Address.3 \
        MPI_Aint_add.3 \
        MPI_Aint_diff.3 \
        MPI_Allgather.3 \
        MPI_Allgather_init.3 \
        MPI_Allgatherv.3 \
        MPI_Allgatherv_init.3 \
        MPI_Alloc_mem.3 \
        MPI_Allreduce.3 \
        MPI_Allreduce_init.3 \
        MPI_Alltoall.3 \
        MPI_Alltoall_init.3 \
        MPI_Alltoallv.3 \
        MPI_Alltoallv_init.3 \
        MPI_Alltoallw.3 \
        MPI_Alltoallw_init.3 \
        MPI_Attr_delete.3 \
        MPI_Attr_get.3 \
        MPI_Attr_put.3 \
        MPI_Barrier.3 \
        MPI_Barrier_init.3 \
        MPI_Bcast.3 \
        MPI_Bcast_init.3 \
        MPI_Bsend.3 \
        MPI_Bsend_init.3 \
        MPI_Buffer_attach.3 \
        MPI_Buffer_detach.3 \
        MPI_Buffer_flush.3 \
        MPI_Buffer_iflush.3 \
        MPI_Cancel.3 \
        MPI_Cart_coords.3 \
        MPI_Cart_create.3 \
        MPI_Cartdim_get.3 \
        MPI_Cart_get.3 \
        MPI_Cart_map.3 \
        MPI_Cart_rank.3 \
        MPI_Cart_shift.3 \
        MPI_Cart_sub.3 \
        MPI_Close_port.3 \
        MPI_Comm_accept.3 \
        MPI_Comm_attach_buffer.3 \
        MPI_Comm_c2f.3 \
        MPI_Comm_call_errhandler.3 \
        MPI_Comm_compare.3 \
        MPI_Comm_connect.3 \
        MPI_Comm_create.3 \
        MPI_Comm_create_errhandler.3 \
        MPI_Comm_create_from_group.3 \
        MPI_Comm_create_group.3 \
        MPI_Comm_create_keyval.3 \
        MPI_Comm_delete_attr.3 \
        MPI_Comm_detach_buffer.3 \
        MPI_Comm_disconnect.3 \
        MPI_Comm_dup.3 \
        MPI_Comm_dup_with_info.3 \
        MPI_Comm_f2c.3 \
        MPI_Comm_flush_buffer.3 \
        MPI_Comm_free.3 \
        MPI_Comm_free_keyval.3 \
        MPI_Comm_fromint.3 \
        MPI_Comm_get_attr.3 \
        MPI_Comm_get_errhandler.3 \
        MPI_Comm_get_info.3 \
        MPI_Comm_get_name.3 \
        MPI_Comm_get_parent.3 \
        MPI_Comm_group.3 \
        MPI_Comm_idup.3 \
        MPI_Comm_idup_with_info.3 \
        MPI_Comm_iflush_buffer.3 \
        MPI_Comm_join.3 \
        MPI_Comm_rank.3 \
        MPI_Comm_remote_group.3 \
        MPI_Comm_remote_size.3 \
        MPI_Comm_set_attr.3 \
        MPI_Comm_set_errhandler.3 \
        MPI_Comm_set_info.3 \
        MPI_Comm_set_name.3 \
        MPI_Comm_size.3 \
        MPI_Comm_spawn.3 \
        MPI_Comm_spawn_multiple.3 \
        MPI_Comm_split.3 \
        MPI_Comm_split_type.3 \
        MPI_Comm_test_inter.3 \
        MPI_Comm_toint.3 \
        MPI_Compare_and_swap.3 \
        MPI_Dims_create.3 \
        MPI_Dist_graph_create.3 \
        MPI_Dist_graph_create_adjacent.3 \
        MPI_Dist_graph_neighbors.3 \
        MPI_Dist_graph_neighbors_count.3 \
        MPI_Errhandler_create.3 \
        MPI_Errhandler_free.3 \
        MPI_Errhandler_fromint.3 \
        MPI_Errhandler_get.3 \
        MPI_Errhandler_set.3 \
        MPI_Errhandler_toint.3 \
        MPI_Error_class.3 \
        MPI_Error_string.3 \
        MPI_Errors.3 \
        MPI_Exscan.3 \
        MPI_Exscan_init.3 \
        MPI_F_sync_reg.3 \
        MPI_Fetch_and_op.3 \
        MPI_File_c2f.3 \
        MPI_File_call_errhandler.3 \
        MPI_File_close.3 \
        MPI_File_create_errhandler.3 \
        MPI_File_delete.3 \
        MPI_File_f2c.3 \
        MPI_File_fromint.3 \
        MPI_File_get_amode.3 \
        MPI_File_get_atomicity.3 \
        MPI_File_get_byte_offset.3 \
        MPI_File_get_errhandler.3 \
        MPI_File_get_group.3 \
        MPI_File_get_info.3 \
        MPI_File_get_position.3 \
        MPI_File_get_position_shared.3 \
        MPI_File_get_size.3 \
        MPI_File_get_type_extent.3 \
        MPI_File_get_view.3 \
        MPI_File_iread.3 \
        MPI_File_iread_all.3 \
        MPI_File_iread_at.3 \
        MPI_File_iread_at_all.3 \
        MPI_File_iread_shared.3 \
        MPI_File_iwrite.3 \
        MPI_File_iwrite_all.3 \
        MPI_File_iwrite_at.3 \
        MPI_File_iwrite_at_all.3 \
        MPI_File_iwrite_shared.3 \
        MPI_File_open.3 \
        MPI_File_preallocate.3 \
        MPI_File_read.3 \
        MPI_File_read_all.3 \
        MPI_File_read_all_begin.3 \
        MPI_File_read_all_end.3 \
        MPI_File_read_at.3 \
        MPI_File_read_at_all.3 \
        MPI_File_read_at_all_begin.3 \
        MPI_File_read_at_all_end.3 \
        MPI_File_read_ordered.3 \
        MPI_File_read_ordered_begin.3 \
        MPI_File_read_ordered_end.3 \
        MPI_File_read_shared.3 \
        MPI_File_seek.3 \
        MPI_File_seek_shared.3 \
        MPI_File_set_atomicity.3 \
        MPI_File_set_errhandler.3 \
        MPI_File_set_info.3 \
        MPI_File_set_size.3 \
        MPI_File_set_view.3 \
        MPI_File_sync.3 \
        MPI_File_toint.3 \
        MPI_File_write.3 \
        MPI_File_write_all.3 \
        MPI_File_write_all_begin.3 \
        MPI_File_write_all_end.3 \
        MPI_File_write_at.3 \
        MPI_File_write_at_all.3 \
        MPI_File_write_at_all_begin.3 \
        MPI_File_write_at_all_end.3 \
        MPI_File_write_ordered.3 \
        MPI_File_write_ordered_begin.3 \
        MPI_File_write_ordered_end.3 \
        MPI_File_write_shared.3 \
        MPI_Finalize.3 \
        MPI_Finalized.3 \
        MPI_Free_mem.3 \
        MPI_Gather.3 \
        MPI_Gather_init.3 \
        MPI_Gatherv.3 \
        MPI_Gatherv_init.3 \
        MPI_Get.3 \
        MPI_Get_accumulate.3 \
        MPI_Get_address.3 \
        MPI_Get_count.3 \
        MPI_Get_elements.3 \
        MPI_Get_elements_x.3 \
        MPI_Get_hw_resource_info.3 \
        MPI_Get_library_version.3 \
        MPI_Get_processor_name.3 \
        MPI_Get_version.3 \
        MPI_Graph_create.3 \
        MPI_Graphdims_get.3 \
        MPI_Graph_get.3 \
        MPI_Graph_map.3 \
        MPI_Graph_neighbors.3 \
        MPI_Graph_neighbors_count.3 \
        MPI_Grequest_complete.3 \
        MPI_Grequest_start.3 \
        MPI_Group_c2f.3 \
        MPI_Group_compare.3 \
        MPI_Group_difference.3 \
        MPI_Group_excl.3 \
        MPI_Group_f2c.3 \
        MPI_Group_free.3 \
        MPI_Group_fromint.3 \
        MPI_Group_from_session_pset.3 \
        MPI_Group_incl.3 \
        MPI_Group_intersection.3 \
        MPI_Group_range_excl.3 \
        MPI_Group_range_incl.3 \
        MPI_Group_rank.3 \
        MPI_Group_size.3 \
        MPI_Group_toint.3 \
        MPI_Group_translate_ranks.3 \
        MPI_Group_union.3 \
        MPI_Iallgather.3 \
        MPI_Iallgatherv.3 \
        MPI_Iallreduce.3 \
        MPI_Ialltoall.3 \
        MPI_Ialltoallv.3 \
        MPI_Ialltoallw.3 \
        MPI_Ibarrier.3 \
        MPI_Ibcast.3 \
        MPI_Ibsend.3 \
        MPI_Iexscan.3 \
        MPI_Igather.3 \
        MPI_Igatherv.3 \
        MPI_Improbe.3 \
        MPI_Imrecv.3 \
        MPI_Ineighbor_allgather.3 \
        MPI_Ineighbor_allgatherv.3 \
        MPI_Ineighbor_alltoall.3 \
        MPI_Ineighbor_alltoallv.3 \
        MPI_Ineighbor_alltoallw.3 \
        MPI_Info_c2f.3 \
        MPI_Info_create.3 \
        MPI_Info_delete.3 \
        MPI_Info_dup.3 \
        MPI_Info_env.3 \
        MPI_Info_f2c.3 \
        MPI_Info_free.3 \
        MPI_Info_fromint.3 \
        MPI_Info_get.3 \
        MPI_Info_get_nkeys.3 \
        MPI_Info_get_nthkey.3 \
        MPI_Info_get_string.3 \
        MPI_Info_get_valuelen.3 \
        MPI_Info_set.3 \
        MPI_Info_toint.3 \
        MPI_Init.3 \
        MPI_Initialized.3 \
        MPI_Init_thread.3 \
        MPI_Intercomm_create.3 \
        MPI_Intercomm_create_from_groups.3 \
        MPI_Intercomm_merge.3 \
        MPI_Iprobe.3 \
        MPI_Irecv.3 \
        MPI_Ireduce.3 \
        MPI_Ireduce_scatter.3 \
        MPI_Ireduce_scatter_block.3 \
        MPI_Irsend.3 \
        MPI_Iscan.3 \
        MPI_Iscatter.3 \
        MPI_Iscatterv.3 \
        MPI_Isend.3 \
        MPI_Isendrecv.3 \
        MPI_Isendrecv_replace.3 \
        MPI_Issend.3 \
        MPI_Is_thread_main.3 \
        MPI_Keyval_create.3 \
        MPI_Keyval_free.3 \
        MPI_Lookup_name.3 \
        MPI_Message_c2f.3 \
        MPI_Message_f2c.3 \
        MPI_Message_fromint.3 \
        MPI_Message_toint.3 \
        MPI_Mprobe.3 \
        MPI_Mrecv.3 \
        MPI_Neighbor_allgather.3 \
        MPI_Neighbor_allgather_init.3 \
        MPI_Neighbor_allgatherv.3 \
        MPI_Neighbor_allgatherv_init.3 \
        MPI_Neighbor_alltoall.3 \
        MPI_Neighbor_alltoall_init.3 \
        MPI_Neighbor_alltoallv.3 \
        MPI_Neighbor_alltoallv_init.3 \
        MPI_Neighbor_alltoallw.3 \
        MPI_Neighbor_alltoallw_init.3 \
        MPI_Op_c2f.3 \
        MPI_Op_commutative.3 \
        MPI_Op_create.3 \
        MPI_Open_port.3 \
        MPI_Op_f2c.3 \
        MPI_Op_free.3 \
        MPI_Op_fromint.3 \
        MPI_Op_toint.3 \
        MPI_Pack.3 \
        MPI_Pack_external.3 \
        MPI_Pack_external_size.3 \
        MPI_Pack_size.3 \
        MPI_Parrived.3 \
        MPI_Pcontrol.3 \
        MPI_Pready.3 \
        MPI_Pready_list.3 \
        MPI_Pready_range.3 \
        MPI_Precv_init.3 \
        MPI_Probe.3 \
        MPI_Psend_init.3 \
        MPI_Publish_name.3 \
        MPI_Put.3 \
        MPI_Query_thread.3 \
        MPI_Raccumulate.3 \
        MPI_Recv.3 \
        MPI_Recv_init.3 \
        MPI_Reduce.3 \
        MPI_Reduce_init.3 \
        MPI_Reduce_local.3 \
        MPI_Reduce_scatter.3 \
        MPI_Reduce_scatter_block.3 \
        MPI_Reduce_scatter_block_init.3 \
        MPI_Reduce_scatter_init.3 \
        MPI_Register_datarep.3 \
        MPI_Remove_error_class.3 \
        MPI_Remove_error_code.3 \
        MPI_Remove_error_string.3 \
        MPI_Request_c2f.3 \
        MPI_Request_f2c.3 \
        MPI_Request_free.3 \
        MPI_Request_fromint.3 \
        MPI_Request_get_status.3 \
        MPI_Request_get_status_all.3 \
        MPI_Request_get_status_any.3 \
        MPI_Request_get_status_some.3 \
        MPI_Request_toint.3 \
        MPI_Rget.3 \
        MPI_Rget_accumulate.3 \
        MPI_Rput.3 \
        MPI_Rsend.3 \
        MPI_Rsend_init.3 \
        MPI_Scan.3 \
        MPI_Scan_init.3 \
        MPI_Scatter.3 \
        MPI_Scatter_init.3 \
        MPI_Scatterv.3 \
        MPI_Scatterv_init.3 \
        MPI_Send.3 \
        MPI_Send_init.3 \
        MPI_Sendrecv.3 \
        MPI_Sendrecv_replace.3 \
        MPI_Session_attach_buffer.3 \
        MPI_Session_create_errhandler.3 \
        MPI_Session_detach_buffer.3 \
        MPI_Session_f2c.3 \
        MPI_Session_finalize.3 \
        MPI_Session_flush_buffer.3 \
        MPI_Session_fromint.3 \
        MPI_Session_get_info.3 \
        MPI_Session_get_nth_pset.3 \
        MPI_Session_get_num_psets.3 \
        MPI_Session_get_pset_info.3 \
        MPI_Session_iflush_buffer.3 \
        MPI_Session_init.3 \
        MPI_Session_toint.3 \
        MPI_Sizeof.3 \
        MPI_Ssend.3 \
        MPI_Ssend_init.3 \
        MPI_Start.3 \
        MPI_Startall.3 \
        MPI_Status_c2f08.3 \
        MPI_Status_c2f.3 \
        MPI_Status_f082c.3 \
        MPI_Status_f082f.3 \
        MPI_Status_f2c.3 \
        MPI_Status_f2f08.3 \
        MPI_Status_get_error.3 \
        MPI_Status_get_source.3 \
        MPI_Status_get_tag.3 \
        MPI_Status_set_cancelled.3 \
        MPI_Status_set_elements.3 \
        MPI_Status_set_elements_x.3 \
        MPI_Status_set_error.3 \
        MPI_Status_set_source.3 \
        MPI_Status_set_tag.3 \
        MPI_T.3 \
        MPI_T_Events.3 \
        MPI_T_category_changed.3 \
        MPI_T_category_get_categories.3 \
        MPI_T_category_get_cvars.3 \
        MPI_T_category_get_events.3 \
        MPI_T_category_get_index.3 \
        MPI_T_category_get_info.3 \
        MPI_T_category_get_num.3 \
        MPI_T_category_get_num_events.3 \
        MPI_T_category_get_pvars.3 \
        MPI_T_cvar_get_index.3 \
        MPI_T_cvar_get_info.3 \
        MPI_T_cvar_get_num.3 \
        MPI_T_cvar_handle_alloc.3 \
        MPI_T_cvar_handle_free.3 \
        MPI_T_cvar_read.3 \
        MPI_T_cvar_write.3 \
        MPI_T_enum_get_info.3 \
        MPI_T_enum_get_item.3 \
        MPI_T_event_callback_get_info.3 \
        MPI_T_event_callback_set_info.3 \
        MPI_T_event_copy.3 \
        MPI_T_event_get_index.3 \
        MPI_T_event_get_info.3 \
        MPI_T_event_get_num.3 \
        MPI_T_event_get_source.3 \
        MPI_T_event_get_timestamp.3 \
        MPI_T_event_handle_alloc.3 \
        MPI_T_event_handle_free.3 \
        MPI_T_event_handle_get_info.3 \
        MPI_T_event_handle_set_info.3 \
        MPI_T_event_read.3 \
        MPI_T_event_register_callback.3 \
        MPI_T_event_set_dropped_handler.3 \
        MPI_Test.3 \
        MPI_Testall.3 \
        MPI_Testany.3 \
        MPI_Test_cancelled.3 \
        MPI_Testsome.3 \
        MPI_T_finalize.3 \
        MPI_T_init_thread.3 \
        MPI_Topo_test.3 \
        MPI_T_pvar_get_index.3 \
        MPI_T_pvar_get_info.3 \
        MPI_T_pvar_get_num.3 \
        MPI_T_pvar_handle_alloc.3 \
        MPI_T_pvar_handle_free.3 \
        MPI_T_pvar_read.3 \
        MPI_T_pvar_readreset.3 \
        MPI_T_pvar_reset.3 \
        MPI_T_pvar_session_create.3 \
        MPI_T_pvar_session_free.3 \
        MPI_T_pvar_start.3 \
        MPI_T_pvar_stop.3 \
        MPI_T_pvar_write.3 \
        MPI_T_source_get_info.3 \
        MPI_T_source_get_num.3 \
        MPI_T_source_get_timestamp.3 \
        MPI_Type_c2f.3 \
        MPI_Type_commit.3 \
        MPI_Type_contiguous.3 \
        MPI_Type_create_darray.3 \
        MPI_Type_create_f90_complex.3 \
        MPI_Type_create_f90_integer.3 \
        MPI_Type_create_f90_real.3 \
        MPI_Type_create_hindexed.3 \
        MPI_Type_create_hindexed_block.3 \
        MPI_Type_create_hvector.3 \
        MPI_Type_create_indexed_block.3 \
        MPI_Type_create_keyval.3 \
        MPI_Type_create_resized.3 \
        MPI_Type_create_struct.3 \
        MPI_Type_create_subarray.3 \
        MPI_Type_delete_attr.3 \
        MPI_Type_dup.3 \
        MPI_Type_extent.3 \
        MPI_Type_f2c.3 \
        MPI_Type_free.3 \
        MPI_Type_free_keyval.3 \
        MPI_Type_fromint.3 \
        MPI_Type_get_attr.3 \
        MPI_Type_get_contents.3 \
        MPI_Type_get_envelope.3 \
        MPI_Type_get_extent.3 \
        MPI_Type_get_extent_x.3 \
        MPI_Type_get_name.3 \
        MPI_Type_get_true_extent.3 \
        MPI_Type_get_true_extent_x.3 \
        MPI_Type_get_value_index.3 \
        MPI_Type_hindexed.3 \
        MPI_Type_hvector.3 \
        MPI_Type_indexed.3 \
        MPI_Type_lb.3 \
        MPI_Type_match_size.3 \
        MPI_Type_set_attr.3 \
        MPI_Type_set_name.3 \
        MPI_Type_size.3 \
        MPI_Type_size_x.3 \
        MPI_Type_struct.3 \
        MPI_Type_toint.3 \
        MPI_Type_ub.3 \
        MPI_Type_vector.3 \
        MPI_Unpack.3 \
        MPI_Unpack_external.3 \
        MPI_Unpublish_name.3 \
        MPI_Wait.3 \
        MPI_Waitall.3 \
        MPI_Waitany.3 \
        MPI_Waitsome.3 \
        MPI_Win_allocate.3 \
        MPI_Win_allocate_shared.3 \
        MPI_Win_attach.3 \
        MPI_Win_c2f.3 \
        MPI_Win_call_errhandler.3 \
        MPI_Win_complete.3 \
        MPI_Win_create.3 \
        MPI_Win_create_dynamic.3 \
        MPI_Win_create_errhandler.3 \
        MPI_Win_create_keyval.3 \
        MPI_Win_delete_attr.3 \
        MPI_Win_detach.3 \
        MPI_Win_f2c.3 \
        MPI_Win_fence.3 \
        MPI_Win_flush.3 \
        MPI_Win_flush_all.3 \
        MPI_Win_flush_local.3 \
        MPI_Win_flush_local_all.3 \
        MPI_Win_free.3 \
        MPI_Win_free_keyval.3 \
        MPI_Win_fromint.3 \
        MPI_Win_get_attr.3 \
        MPI_Win_get_errhandler.3 \
        MPI_Win_get_group.3 \
        MPI_Win_get_info.3 \
        MPI_Win_get_name.3 \
        MPI_Win_lock.3 \
        MPI_Win_lock_all.3 \
        MPI_Win_post.3 \
        MPI_Win_set_attr.3 \
        MPI_Win_set_errhandler.3 \
        MPI_Win_set_info.3 \
        MPI_Win_set_name.3 \
        MPI_Win_shared_query.3 \
        MPI_Win_start.3 \
        MPI_Win_sync.3 \
        MPI_Win_test.3 \
        MPI_Win_toint.3 \
        MPI_Win_unlock.3 \
        MPI_Win_unlock_all.3 \
        MPI_Win_wait.3 \
        MPI_Wtick.3 \
        MPI_Wtime.3 \
        MPIX_Comm_ack_failed.3 \
        MPIX_Comm_agree.3 \
        MPIX_Comm_create_errhandler_x.3 \
        MPIX_Comm_create_keyval_x.3 \
        MPIX_Comm_get_failed.3 \
        MPIX_Comm_iagree.3 \
        MPIX_Comm_ishrink.3 \
        MPIX_Comm_is_revoked.3 \
        MPIX_Comm_revoke.3 \
        MPIX_Comm_shrink.3 \
        MPIX_File_create_errhandler_x.3 \
        MPIX_Op_create_x.3 \
        MPIX_Query_cuda_support.3 \
        MPIX_Query_rocm_support.3 \
        MPIX_Session_create_errhandler_x.3 \
        MPIX_Type_create_keyval_x.3 \
        MPIX_Win_create_errhandler_x.3 \
        MPIX_Win_create_keyval_x.3 \
        OMPI_Affinity_str.3

OMPI_MAN7 = \
        Open-MPI.7

OSHMEM_MAN1 = \
        oshmem-wrapper-compiler.1 \
        oshmem_info.1

OSHMEM_MAN3 = \
        intro_shmem.3 \
        _my_pe.3 \
        _num_pes.3 \
        OpenSHMEM.3 \
        shfree.3 \
        shmalloc.3 \
        shmem_addr_accessible.3 \
        shmem_align.3 \
        shmemalign.3 \
        shmem_alltoall32.3 \
        shmem_alltoall64.3 \
        shmem_alltoalls32.3 \
        shmem_alltoalls64.3 \
        shmem_barrier.3 \
        shmem_barrier_all.3 \
        shmem_broadcast32.3 \
        shmem_broadcast64.3 \
        shmem_char_g.3 \
        shmem_char_get.3 \
        shmem_char_get_nbi.3 \
        shmem_char_p.3 \
        shmem_char_put.3 \
        shmem_char_put_nbi.3 \
        shmem_clear_cache_inv.3 \
        shmem_clear_cache_line_inv.3 \
        shmem_clear_lock.3 \
        shmem_collect32.3 \
        shmem_collect64.3 \
        shmem_complexd_prod_to_all.3 \
        shmem_complexd_sum_to_all.3 \
        shmem_complexf_prod_to_all.3 \
        shmem_complexf_sum_to_all.3 \
        shmem_double_fetch.3 \
        shmem_double_g.3 \
        shmem_double_get.3 \
        shmem_double_get_nbi.3 \
        shmem_double_iget.3 \
        shmem_double_iput.3 \
        shmem_double_max_to_all.3 \
        shmem_double_min_to_all.3 \
        shmem_double_p.3 \
        shmem_double_prod_to_all.3 \
        shmem_double_put.3 \
        shmem_double_put_nbi.3 \
        shmem_double_set.3 \
        shmem_double_sum_to_all.3 \
        shmem_double_swap.3 \
        shmem_fcollect32.3 \
        shmem_fcollect64.3 \
        shmem_fence.3 \
        shmem_finalize.3 \
        shmem_float_fetch.3 \
        shmem_float_g.3 \
        shmem_float_get.3 \
        shmem_float_get_nbi.3 \
        shmem_float_iget.3 \
        shmem_float_iput.3 \
        shmem_float_max_to_all.3 \
        shmem_float_min_to_all.3 \
        shmem_float_p.3 \
        shmem_float_prod_to_all.3 \
        shmem_float_put.3 \
        shmem_float_put_nbi.3 \
        shmem_float_set.3 \
        shmem_float_sum_to_all.3 \
        shmem_float_swap.3 \
        shmem_free.3 \
        shmem_get128.3 \
        shmem_get128_nbi.3 \
        shmem_get16_nbi.3 \
        shmem_get32.3 \
        shmem_get32_nbi.3 \
        shmem_get64.3 \
        shmem_get64_nbi.3 \
        shmem_get8_nbi.3 \
        shmem_getmem.3 \
        shmem_getmem_nbi.3 \
        shmem_global_exit.3 \
        shmem_iget128.3 \
        shmem_iget32.3 \
        shmem_iget64.3 \
        shmem_info_get_name.3 \
        shmem_info_get_version.3 \
        shmem_init.3 \
        shmem_int_add.3 \
        shmem_int_and_to_all.3 \
        shmem_int_cswap.3 \
        shmem_int_fadd.3 \
        shmem_int_fetch.3 \
        shmem_int_finc.3 \
        shmem_int_g.3 \
        shmem_int_get.3 \
        shmem_int_get_nbi.3 \
        shmem_int_iget.3 \
        shmem_int_inc.3 \
        shmem_int_iput.3 \
        shmem_int_max_to_all.3 \
        shmem_int_min_to_all.3 \
        shmem_int_or_to_all.3 \
        shmem_int_p.3 \
        shmem_int_prod_to_all.3 \
        shmem_int_put.3 \
        shmem_int_put_nbi.3 \
        shmem_int_set.3 \
        shmem_int_sum_to_all.3 \
        shmem_int_swap.3 \
        shmem_int_wait.3 \
        shmem_int_wait_until.3 \
        shmem_int_xor_to_all.3 \
        shmem_iput128.3 \
        shmem_iput32.3 \
        shmem_iput64.3 \
        shmem_long_add.3 \
        shmem_long_and_to_all.3 \
        shmem_long_cswap.3 \
        shmem_longdouble_g.3 \
        shmem_longdouble_get.3 \
        shmem_longdouble_get_nbi.3 \
        shmem_longdouble_iget.3 \
        shmem_longdouble_iput.3 \
        shmem_longdouble_max_to_all.3 \
        shmem_longdouble_min_to_all.3 \
        shmem_longdouble_p.3 \
        shmem_longdouble_prod_to_all.3 \
        shmem_longdouble_put.3 \
        shmem_longdouble_put_nbi.3 \
        shmem_longdouble_sum_to_all.3 \
        shmem_long_fadd.3 \
        shmem_long_fetch.3 \
        shmem_long_finc.3 \
        shmem_long_g.3 \
        shmem_long_get.3 \
        shmem_long_get_nbi.3 \
        shmem_long_iget.3 \
        shmem_long_inc.3 \
        shmem_long_iput.3 \
        shmem_longlong_add.3 \
        shmem_longlong_and_to_all.3 \
        shmem_longlong_cswap.3 \
        shmem_longlong_fadd.3 \
        shmem_longlong_fetch.3 \
        shmem_longlong_finc.3 \
        shmem_longlong_g.3 \
        shmem_longlong_get.3 \
        shmem_longlong_get_nbi.3 \
        shmem_longlong_iget.3 \
        shmem_longlong_inc.3 \
        shmem_longlong_iput.3 \
        shmem_longlong_max_to_all.3 \
        shmem_longlong_min_to_all.3 \
        shmem_longlong_or_to_all.3 \
        shmem_longlong_p.3 \
        shmem_longlong_prod_to_all.3 \
        shmem_longlong_put.3 \
        shmem_longlong_put_nbi.3 \
        shmem_longlong_set.3 \
        shmem_longlong_sum_to_all.3 \
        shmem_longlong_swap.3 \
        shmem_longlong_wait.3 \
        shmem_longlong_wait_until.3 \
        shmem_longlong_xor_to_all.3 \
        shmem_long_max_to_all.3 \
        shmem_long_min_to_all.3 \
        shmem_long_or_to_all.3 \
        shmem_long_p.3 \
        shmem_long_prod_to_all.3 \
        shmem_long_put.3 \
        shmem_long_put_nbi.3 \
        shmem_long_set.3 \
        shmem_long_sum_to_all.3 \
        shmem_long_swap.3 \
        shmem_long_wait.3 \
        shmem_long_wait_until.3 \
        shmem_long_xor_to_all.3 \
        shmem_malloc.3 \
        shmem_my_pe.3 \
        shmem_n_pes.3 \
        shmem_pe_accessible.3 \
        shmem_ptr.3 \
        shmem_put128.3 \
        shmem_put128_nbi.3 \
        shmem_put16_nbi.3 \
        shmem_put32.3 \
        shmem_put32_nbi.3 \
        shmem_put64.3 \
        shmem_put64_nbi.3 \
        shmem_put8_nbi.3 \
        shmem_putmem.3 \
        shmem_putmem_nbi.3 \
        shmem_quiet.3 \
        shmem_realloc.3 \
        shmem_set_cache_inv.3 \
        shmem_set_cache_line_inv.3 \
        shmem_set_lock.3 \
        shmem_short_and_to_all.3 \
        shmem_short_g.3 \
        shmem_short_get.3 \
        shmem_short_get_nbi.3 \
        shmem_short_iget.3 \
        shmem_short_iput.3 \
        shmem_short_max_to_all.3 \
        shmem_short_min_to_all.3 \
        shmem_short_or_to_all.3 \
        shmem_short_p.3 \
        shmem_short_prod_to_all.3 \
        shmem_short_put.3 \
        shmem_short_put_nbi.3 \
        shmem_short_sum_to_all.3 \
        shmem_short_wait.3 \
        shmem_short_wait_until.3 \
        shmem_short_xor_to_all.3 \
        shmem_swap.3 \
        shmem_test_lock.3 \
        shmem_udcflush.3 \
        shmem_udcflush_line.3 \
        shmem_wait.3 \
        shmem_wait_until.3 \
        shrealloc.3 \
        start_pes.3

MAN_OUTDIR = $(OUTDIR)/man

# If we're building the docs, then we install from the just-built
# docs.  Otherwise, we install from the pre-built docs (i.e., the docs
# included in the tarball).
#
# NOTE: If we're in a git clone with a) no pre-built docs and b)
# Sphinx is not found, then both OPAL_BUILD_DOCS and OPAL_INSTALL_DOCS
# will be false, and the value of MAN_INSTALL_FROM will not not used.
if OPAL_BUILD_DOCS
MAN_INSTALL_FROM = $(MAN_OUTDIR)
HTML_INSTALL_FROM = $(OUTDIR)/html
else
MAN_INSTALL_FROM = man
HTML_INSTALL_FROM = html
endif

# For each of the man page macros below:
#
# *_RST: the .rst source files
# *_BUILT: the files in the _build/man directory
# *_INSTALL_FROM: the files in either the _build/man/ directory (if we
#   are building the Sphinx docs) or the man/ directory (if we are not
#   building the Sphinx docs, and are using the pre-built docs that
#   are included in the tarballl).
OMPI_MAN1_RST = $(OMPI_MAN1:%.1=man-openmpi/man1/%.1.rst)
OMPI_MAN1_BUILT = $(OMPI_MAN1:%.1=$(MAN_OUTDIR)/%.1)
OMPI_MAN1_INSTALL_FROM = $(OMPI_MAN1:%.1=$(MAN_INSTALL_FROM)/%.1)

OMPI_MAN3_RST = $(OMPI_MAN3:%.3=man-openmpi/man3/%.3.rst)
OMPI_MAN3_BUILT = $(OMPI_MAN3:%.3=$(MAN_OUTDIR)/%.3)
OMPI_MAN3_INSTALL_FROM = $(OMPI_MAN3:%.3=$(MAN_INSTALL_FROM)/%.3)

# Generate this file from CODE_OF_CONDUCT.md as part of the Sphinx
# docs build.
CODE_OF_CONDUCT_RST = $(builddir)/code-of-conduct.rst

# Use this one file as a sentinel for building all the Open MPI man
# page API bindings files
SENTINEL_OMPI_MAN3_BINDING = $(builddir)/man-openmpi/man3/bindings/mpi_init.rst

# Stamp file marking a completed LLM-friendly documentation generator run.
# A stamp (touched unconditionally after the generator) is used rather than a
# generated artifact: the generator only rewrites files whose content changed,
# so an artifact's mtime would not advance when only *other* artifacts changed,
# and the HTML copy step below could be skipped.  The stamp lives outside the
# llms-build/ staging tree so the generator's stale-file pruning leaves it.
SENTINEL_OMPI_LLM = $(builddir)/llms-build.stamp

OMPI_MAN7_RST = $(OMPI_MAN7:%.7=man-openmpi/man7/%.7.rst)
OMPI_MAN7_BUILT = $(OMPI_MAN7:%.7=$(MAN_OUTDIR)/%.7)
OMPI_MAN7_INSTALL_FROM = $(OMPI_MAN7:%.7=$(MAN_INSTALL_FROM)/%.7)

OSHMEM_MAN1_RST = $(OSHMEM_MAN1:%.1=man-oshmem/man1/%.1.rst)
OSHMEM_MAN1_BUILT = $(OSHMEM_MAN1:%.1=$(MAN_OUTDIR)/%.1)
OSHMEM_MAN1_INSTALL_FROM = $(OSHMEM_MAN1:%.1=$(MAN_INSTALL_FROM)/%.1)

OSHMEM_MAN3_RST = $(OSHMEM_MAN3:%.3=man-oshmem/man3/%.3.rst)
OSHMEM_MAN3_BUILT = $(OSHMEM_MAN3:%.3=$(MAN_OUTDIR)/%.3)
OSHMEM_MAN3_INSTALL_FROM = $(OSHMEM_MAN3:%.3=$(MAN_INSTALL_FROM)/%.3)

###########################################################################

# These files are not generated by Sphinx (they are redirects to
# Sphinx-generated man pages) -- they exist directly in Git.  We
# *always* want these files to be in EXTRA_DIST (so that they're in
# distribution tarballs).  We'll decide later whether we install each
# of these (e.g., if configure did not find a C++ compiler, we won't
# install mpic++.1).
OMPI_MAN1_C_REDIRECTS = \
        man-openmpi/man1/mpicc.1 \
        man-openmpi/man1/mpicc_abi.1
OMPI_MAN1_CXX_REDIRECTS = \
        man-openmpi/man1/mpicxx.1 \
        man-openmpi/man1/mpic++.1
OMPI_MAN1_FORTRAN_REDIRECTS = \
        man-openmpi/man1/mpifort.1 \
        man-openmpi/man1/mpif77.1 \
        man-openmpi/man1/mpif90.1

OSHMEM_MAN1_C_REDIRECTS = \
        man-openshmem/man1/oshcc.1 \
        man-openshmem/man1/shmemcc.1
OSHMEM_MAN1_CXX_REDIRECTS = \
        man-openshmem/man1/oshcxx.1 \
        man-openshmem/man1/oshc++.1 \
        man-openshmem/man1/shmemcxx.1 \
        man-openshmem/man1/shmemc++.1
OSHMEM_MAN1_FORTRAN_REDIRECTS = \
        man-openshmem/man1/oshfort.1 \
        man-openshmem/man1/shmemfort.1

EXTRA_DIST += \
        $(OMPI_MAN1_C_REDIRECTS) \
        $(OMPI_MAN1_CXX_REDIRECTS) \
        $(OMPI_MAN1_FORTRAN_REDIRECTS) \
        $(OSHMEM_MAN1_C_REDIRECTS) \
        $(OSHMEM_MAN1_CXX_REDIRECTS) \
        $(OSHMEM_MAN1_FORTRAN_REDIRECTS)


###########################################################################

ALL_MAN_BUILT = \
        $(OMPI_MAN1_BUILT) $(OMPI_MAN3_BUILT) $(OMPI_MAN7_BUILT) \
        $(OSHMEM_MAN1_BUILT) $(OSHMEM_MAN_3_BUILT)

# These 2 targets are used in EXTRA_DIST: we make a full copy of the
# built HTML and man docs into a separate location that is included in
# the tarball.  This gives users a fully copy of the docs included in
# distribution tarballs.
#
# Note: we name this "html-local" because otherwise Automake issues a
# warning about us overriding its default "html" target.  In our
# particular use case, the rules generated if we name this target
# "html-local" instead of "html" are effectively equivalent to when we
# name this target "html", so we might as well avoid the Automake
# warning.
html-local: $(ALL_MAN_BUILT)
	$(OMPI_V_COPYALL) rm -rf html; cp -rp $(OUTDIR)/html .

man: $(ALL_MAN_BUILT)
	$(OMPI_V_COPYALL) rm -rf man; cp -rp $(OUTDIR)/man .

# Remove the copies of the built HTML and man pages to get back to a
# clean git clone.
maintainer-clean-local:
	rm -rf html man man-openmpi/man3/bindings llms-build llms-build.stamp $(CODE_OF_CONDUCT_RST)

# If we're doing a VPATH build, we may have "html" and "man"
# directories in the build tree (e.g., if we did "make dist").  Remove
# these copies so that we can pass distcheck (of course: we never
# remove these directories from the source tree).
distclean-local:
	if test "$(srcdir)" != "$(builddir)"; then \
	    rm -rf html man; \
	fi

###########################################################################
if OPAL_BUILD_DOCS

include $(top_srcdir)/Makefile.ompi-rules

# Copy over the PRRTE RST files to this build tree.
#
# 1. If we're building with PRRTE support:
#
#    1a. If we're building the internal/bundled PRRTE, then we'll copy
#        the internal/bundled PRRTE's RST files to the build tree.
#    1b. If we're building against an external PRRTE installation that
#        has RST files in its install tree, then we'll copy that
#        external PRRTE's RST files to the build tree.
#    1c. If we're building against an external PRRTE installation that
#        does NOT have RST files in its install tree, then we'll
#        create some dummy RST files instead.
#
# 2. If we're building without PRRTE support, we'll create some dummy
# RST files instead.
#
# NOTE: We specifically list $(builddir) in the target name, just to
# ensure that "make" doesn't accidentally find this directory in the
# VPATH srcdir, and therefore not execute this rule (because Sphinx
# does not understand VPATH, and will ignore this directory in the
# VPATH srcdir).  We can have this directory in the srcdir by doing a
# VPATH build of an official distribution tarball.

# Make the 2 directories that we need: schizo-ompi-rst-content and
# prrte-rst-content.
$(builddir)/schizo-ompi-rst-content:
	$(OMPI_V_MKDIR) if test ! -d "$@"; then mkdir "$@"; fi
$(builddir)/prrte-rst-content:
	$(OMPI_V_MKDIR) if test ! -d "$@"; then mkdir "$@"; fi

# Get the schizo-ompi-cli.rst file that we need.  CAVEAT: we name it
# ".rstxt" so that Sphinx doesn't slurp it in via two different
# locations in the RST docroot (i.e., via
# /schizo-ompi-rst-content/schizo-ompi-cli.rstxt and via
# /man-openmpi/man1/mpirun.1.rst).  Sphinx *shouldn't* do this -- it
# should see the ".. include...." directive in mpirun.1.rst and *only*
# include the file once.  But somehow it's also seeing it a 2nd time.
# So -- fine.  We'll name it something other than .rst so that Sphinx
# doesn't do that.
#
# Regardless, either copy this file from the PRRTE install tree or
# make a bogus one (if we don't have one in the PRRTE install tree).
#
# Also, note: the rule to make the $(builddir)/schizo-ompi-rst-content
# directory must be in the AM_CONDITIONAL here, otherwise Automake
# complains.  Meaning: we have to have same dependency listed in both
# the "if" and the "else" blocks.  Grumble.
if OMPI_HAVE_PRRTE_RST
$(builddir)/schizo-ompi-rst-content/schizo-ompi-cli.rstxt: $(builddir)/schizo-ompi-rst-content
$(builddir)/schizo-ompi-rst-content/schizo-ompi-cli.rstxt: $(OMPI_SCHIZO_OMPI_RST_CONTENT_DIR)/*
	$(OMPI_V_SPHINX_COPYRST) \
	dir=`dirname $@`; \
	cp -rpf $(OMPI_SCHIZO_OMPI_RST_CONTENT_DIR)/* "$$dir"
else
$(builddir)/schizo-ompi-rst-content/schizo-ompi-cli.rstxt: $(builddir)/schizo-ompi-rst-content
$(builddir)/schizo-ompi-rst-content/schizo-ompi-cli.rstxt: $(srcdir)/no-prrte-content.rst.txt
	$(OMPI_V_SPHINX_COPYRST) \
	dir=`dirname $@`; if test ! -d "$$dir"; then mkdir "$$dir"; fi; \
	cp -pf $(srcdir)/no-prrte-content.rst.txt "$@"
endif

$(builddir)/man-openmpi/man3/bindings:
	$(OMPI_V_MKDIR) if test ! -d "$@"; then mkdir -p "$@"; fi

$(SENTINEL_OMPI_MAN3_BINDING): $(builddir)/man-openmpi/man3/bindings
$(SENTINEL_OMPI_MAN3_BINDING): generate-mpi-man3-bindings.py
$(SENTINEL_OMPI_MAN3_BINDING): ompi_docs_common.py
$(SENTINEL_OMPI_MAN3_BINDING): mpi-standard-apis.json
	$(OMPI_V_GEN) $(PYTHON) $(srcdir)/generate-mpi-man3-bindings.py \
		--srcdir $(srcdir) --builddir $(builddir)

# Generate the LLM-friendly artifacts into the build-tree staging
# directory.  This must run after the man3 bindings (whose generated RST
# the LLM generator include-expands) and before Sphinx (which copies the
# staging tree into the HTML output, below).
$(SENTINEL_OMPI_LLM): generate-llm-docs.py
$(SENTINEL_OMPI_LLM): ompi_docs_common.py
$(SENTINEL_OMPI_LLM): mpi-standard-apis.json
$(SENTINEL_OMPI_LLM): llms-src/openmpi-mpi-interface-guide.md
$(SENTINEL_OMPI_LLM): llms-src/openmpi-mpi-examples.md
$(SENTINEL_OMPI_LLM): llms-src/openmpi-runtime-introspection.md
$(SENTINEL_OMPI_LLM): llms-src/openmpi-release-discovery.md
$(SENTINEL_OMPI_LLM): llms-src/openmpi-mpi-api.schema.json
$(SENTINEL_OMPI_LLM): llms-src/openmpi-docs-manifest.schema.json
$(SENTINEL_OMPI_LLM): $(RST_SOURCE_FILES)
$(SENTINEL_OMPI_LLM): $(SENTINEL_OMPI_MAN3_BINDING)
	$(OMPI_V_GEN) $(PYTHON) $(srcdir)/generate-llm-docs.py \
		--srcdir $(srcdir) --builddir $(builddir)
	@touch $@

$(CODE_OF_CONDUCT_RST): $(top_srcdir)/.github/CODE_OF_CONDUCT.md
$(CODE_OF_CONDUCT_RST): generate-code-of-conduct-rst.py
	$(OMPI_V_GEN) $(PYTHON) $(srcdir)/generate-code-of-conduct-rst.py \
		--input $(top_srcdir)/.github/CODE_OF_CONDUCT.md --output $@

$(ALL_MAN_BUILT): $(builddir)/prrte-rst-content
$(ALL_MAN_BUILT): $(builddir)/schizo-ompi-rst-content/schizo-ompi-cli.rstxt
$(ALL_MAN_BUILT): $(RST_SOURCE_FILES) $(IMAGE_SOURCE_FILES)
$(ALL_MAN_BUILT): $(TEXT_SOURCE_FILES) $(SPHINX_CONFIG)
$(ALL_MAN_BUILT): $(TEMPLATE_SOURCE_FILES)
$(ALL_MAN_BUILT): $(CODE_OF_CONDUCT_RST)
$(ALL_MAN_BUILT): $(SENTINEL_OMPI_MAN3_BINDING)
$(ALL_MAN_BUILT): $(SENTINEL_OMPI_LLM)

# Render the RST source into both 1) full HTML docs and 2) nroff man
# pages.
#
# List both commands (HTML and man) in a single rule because they
# really need to be run in serial.  Specifically, if they were two
# different rules and someone ran "make -j", then both of them could
# be writing to $(OUTDIR)/doctrees simultaneously, which would be Bad.
# Use one of the man pages as a sentinel file to indicate whether all
# the HTML docs and man pages have been built.
#
# It's therefore a little bit of a lie to have the target named
# $(ALL_MAN_BUILT) *also* generate all the HTML content, but... so be
# it.
#
# Also note that Open MPI's RST includes some conditional RST (from
# PRRTE -- i.e., whether we get the source RST from the internal
# PRRTE, an external PRRTE, or whether we create RST files from
# scratch).  These conditionals mean that we have to make some changes
# to the input Sphinx RST tree before building it.  But -- by Automake
# convention -- we can't modify the source tree.  Hence, we have to
# copy over all the source RST files -- including its internal
# directory structure -- to the build tree, and then make our desired
# changes here in the build tree.  This is a bit ugly, but we could
# not think of anything better to do.
#
# NOTE: This is a little gross in that for a VPATH build, we *always*
# copy from the source tree to the build tree (if the target does not
# exist or any of the sources in the source tree -- thanks to
# make/VPATH handling -- have changed compared to the target).
# However, we're using "cp -p", so even though we're copying *all the
# sources* from the source tree to the build tree, the timestamp will
# reflect what is in the source tree.  Hence, if the source file has
# not changed, then it won't look like the file in the build tree has
# changed.  We're going to overwrite any local changes in the build
# tree, but you shouldn't be editing the build tree, anyway.  So --
# good enough.

$(ALL_MAN_BUILT):
	$(OMPI_V_SPHINX_COPYRST) if test "$(srcdir)" != "$(builddir)"; then \
	    len=`echo "$(srcdir)/" | wc -c`; \
	    for file in $(RST_SOURCE_FILES) $(IMAGE_SOURCE_FILES) $(TEXT_SOURCE_FILES) $(TEMPLATE_SOURCE_FILES) $(SPHINX_CONFIG); do \
	        dir=`dirname $$file | cut -c$$len-`; \
	        if test -z "$$dir"; then \
	            dir=.; \
	        fi; \
	        if test ! -d "$$dir"; then \
	            mkdir -p "$$dir"; \
	        fi; \
	        cp -p "$$file" "$$dir"; \
	    done; \
	fi; \
	cp -rpf "$(OMPI_PRRTE_RST_CONTENT_DIR)" "$(builddir)"; \
	copied_dir=`basename $(OMPI_PRRTE_RST_CONTENT_DIR)`; \
	chmod -R u+w "$(builddir)/$$copied_dir"
	$(OMPI_V_SPHINX_HTML) \
	    $(SPHINX_ENV) \
	    OMPI_LLM_BUILDDIR="$(builddir)" \
	    $(SPHINX_BUILD) -M html "$(builddir)" "$(OUTDIR)" $(SPHINX_OPTS)
	$(OMPI_V_SPHINX_HTML) \
	    $(SPHINX_ENV) \
	    $(SPHINX_BUILD) -M man "$(builddir)" "$(OUTDIR)" $(SPHINX_OPTS)

# A useful rule to invoke manually to ensure that all of the external
# HTML links we have are valid.  Running this rule requires
# connectivity to the general internet.
linkcheck:
	$(SPHINX_ENV) $(SPHINX_BUILD) -M linkcheck "$(builddir)" "$(OUTDIR)" $(SPHINX_OPTS)

.PHONY: linkcheck

# Since we are building the docs, we built $(OUTDIR).  Hence, we need
# to delete it during "make clean".  Note that we can't add
# directories to CLEANFILES, because Automake only (effectively) does
# "rm -f $(CLEANFILES)" (not "rm -rf ...").  So we have to delete
# directories ourselves.
#
# Also, if this is a VPATH build, then we made a copy of a bunch of
# RST source files to the build tree.  So delete all of those, too.
# Validate the generated LLM-friendly artifacts (JSON Schema, cross-field
# invariants, no unresolved RST, manifest integrity, sample sync) and confirm
# the generator is deterministic at a fixed SOURCE_DATE_EPOCH.  Runs as part of
# "make check"; depends on the LLM-docs generation sentinel so the artifacts are
# always present (a missing/failed generation now fails the check loudly rather
# than being silently skipped).
check-local: $(SENTINEL_OMPI_LLM)
	@$(PYTHON) $(srcdir)/validate-llm-docs.py \
	    --srcdir $(srcdir) --llms-dir $(builddir)/llms-build/llms \
	    --samples $(srcdir)/../specs/llms-friendly-docs/sample-records.jsonl && \
	rm -rf $(builddir)/llms-det-a $(builddir)/llms-det-b && \
	SOURCE_DATE_EPOCH=1700000000 $(PYTHON) $(srcdir)/generate-llm-docs.py \
	    --srcdir $(srcdir) --builddir $(builddir) \
	    --outdir $(builddir)/llms-det-a > /dev/null && \
	SOURCE_DATE_EPOCH=1700000000 $(PYTHON) $(srcdir)/generate-llm-docs.py \
	    --srcdir $(srcdir) --builddir $(builddir) \
	    --outdir $(builddir)/llms-det-b > /dev/null && \
	if diff -r $(builddir)/llms-det-a $(builddir)/llms-det-b > /dev/null; then \
	    echo "  CHECK LLM docs: deterministic at fixed SOURCE_DATE_EPOCH"; \
	    rm -rf $(builddir)/llms-det-a $(builddir)/llms-det-b; \
	else \
	    echo "ERROR: LLM docs are not deterministic" >&2; \
	    rm -rf $(builddir)/llms-det-a $(builddir)/llms-det-b; exit 1; \
	fi

clean-local:
	rm -rf $(OUTDIR)
	rm -rf llms-build llms-build.stamp llms-det-a llms-det-b
	rm -f $(CODE_OF_CONDUCT_RST)
	rm -rf prrte-rst-content schizo-ompi-rst-content
	rm -rf ompi-prrte-objects.inv opal-pmix-objects.inv
	if test "$(srcdir)" != "$(builddir)"; then \
	    len=`echo "$(srcdir)/" | wc -c`; \
	    for file in $(RST_SOURCE_FILES) $(IMAGE_SOURCE_FILES) $(TEXT_SOURCE_FILES) $(TEMPLATE_SOURCE_FILES) $(SPHINX_CONFIG); do \
	        dir=`dirname $$file | cut -c$$len-`; \
	        if test -z "$$dir"; then \
	            rm -rf `basename $$file`; \
	        fi; \
	        if test -n "$$dir" && test -d "$$dir"; then \
	            rm -rf "$$dir"; \
	        fi; \
	    done; \
	fi

# List all the built man pages here in the Automake BUILT_SOURCES
# macro.  This hooks into the normal Automake build mechanisms, and
# will ultimately cause the invocation of the above rule that runs
# Sphinx to build the HTML and man pages.
BUILT_SOURCES = $(CODE_OF_CONDUCT_RST) $(ALL_MAN_BUILT)

endif OPAL_BUILD_DOCS

###########################################################################
if OPAL_INSTALL_DOCS

man1_MANS = \
        $(OMPI_MAN1_INSTALL_FROM) \
        $(OMPI_MAN1_C_REDIRECTS)
if OMPI_HAVE_CXX_COMPILER
man1_MANS += $(OMPI_MAN1_CXX_REDIRECTS)
endif
if OMPI_BUILD_ANY_FORTRAN_BINDINGS
man1_MANS += $(OMPI_MAN1_FORTRAN_REDIRECTS)
endif

man3_MANS = $(OMPI_MAN3_INSTALL_FROM)
man7_MANS = $(OMPI_MAN7_INSTALL_FROM)

if PROJECT_OSHMEM
man1_MANS += \
        $(OSHMEM_MAN1_INSTALL_FROM) \
        $(OSHMEM_MAN1_C_REDIRECTS)
# There is no OSHMEM equivalent of this conditional; just use the OMPI
# conditional.
if OMPI_HAVE_CXX_COMPILER
man1_MANS += $(OSHMEM_MAN1_CXX_REDIRECTS)
endif
if OSHMEM_BUILD_FORTRAN_BINDINGS
man1_MANS += $(OSHMEM_MAN1_FORTRAN_REDIRECTS)
endif

man3_MANS += $(OSHMEM_MAN3_INSTALL_FROM)
endif

# We do not know the names of all the generated HTML files: we only
# know that the generated tree will of files be in _build/html/.
# Unfortunately, Automake's installation process only handles
# individual files -- not entire trees of files.  Hence, we use a
# "find ..." to copy the entire generated tree to the target
# directory.
#
# Note: we do not use "cp -r ..." because if the source directory is
# write-protected (e.g., during "make distcheck"), then the cp -r will
# also write-protect the target directory.  Instead, use the
# Automake-provided install macros to set desirable permissions on the
# target directories and files.
#
# Check to see if we actually built the docs.  If we did, copy from
# the _build/html tree in the builddir.  In all other cases, see if
# there's a _build/html in the source tree (e.g., if this is a build
# from a tarball that included a _build/html); if that exists, copy
# from that.
#
# NOTE: We can't use the AM_CONDITIONAL OPAL_BUILD_DOCS in the middle
# of a block that uses the shell continuation character at the end of
# each line.  Instead, we check if $(SPHINX_BUILD) is non-empty, which
# is the test used to construct OPAL_BUILD_DOCS.
install-data-hook:
	$(MKDIR_P) $(DESTDIR)$(docdir)
	topdir= ; \
	if test -n "$(SPHINX_BUILD)" && test -d $(builddir)/$(HTML_INSTALL_FROM); then \
	    topdir="$(builddir)/$(HTML_INSTALL_FROM)"; \
	elif test -d $(srcdir)/$(HTML_INSTALL_FROM); then \
	    topdir="$(srcdir)/$(HTML_INSTALL_FROM)"; \
	fi; \
	if test -n "$$topdir"; then \
	    cd $$topdir/..; \
	    find html -type d -exec $(mkinstalldirs) $(DESTDIR)$(docdir)/{} \; ; \
	    find html -type f -exec $(INSTALL_DATA) {} $(DESTDIR)$(docdir)/{} \; ; \
	fi

uninstall-hook:
	rm -rf $(DESTDIR)$(docdir)

endif OPAL_INSTALL_DOCS
