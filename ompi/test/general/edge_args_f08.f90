! -*- fortran -*-
!
! Copyright (c) 2026      Triad National Security, LLC. All rights
!                         reserved.
! $COPYRIGHT$
!
! Additional copyrights may follow
!
! $HEADER$
! SPDX-License-Identifier: BSD-3-Clause-Open-MPI
!
! Fortran (mpi_f08) unit test for edge cases of the arguments of some
! procedures generated from the templates in
! ompi/mpi/fortran/use-mpi-f08/*.c.in.  The test checks that:
!
!   - MPI_Startall with a count of 0 succeeds, and with a negative count
!     is an error of class MPI_ERR_ARG;
!   - MPI_Comm_test_inter of MPI_COMM_NULL is an error of class
!     MPI_ERR_COMM, raised on the same error handler as MPI_Comm_size of
!     MPI_COMM_NULL (the one for errors without a handle), just once;
!   - MPI_Graph_create with nnodes = 0 succeeds and gives MPI_COMM_NULL;
!   - MPI_Comm_idup gives a congruent communicator;
!   - MPI_Type_create_resized takes INTEGER(KIND=MPI_COUNT_KIND) lb and
!     extent (through MPI_Type_create_resized_c where that kind is not
!     MPI_ADDRESS_KIND);
!   - MPI_Allgatherv_init with MPI_IN_PLACE (and a valid sendtype, which
!     is then ignored) succeeds without calling an error handler;
!   - MPI_Scatterv, MPI_Scatterv_init, MPI_Iscatterv and MPI_Iscatter
!     take MPI_BOTTOM send and receive buffers, with datatypes built
!     from absolute addresses;
!   - MPI_Cart_sub of MPI_COMM_NULL, and of a communicator without a
!     Cartesian topology, calls an error handler just once (sizing
!     remain_dims must not report an error of its own);
!   - MPI_Dist_graph_neighbors takes MPI_UNWEIGHTED for both
!     sourceweights and destweights in one call, and returns the
!     weights otherwise.
!
! The bindings reject a negative count and MPI_COMM_NULL only when MPI
! parameter checking is on, as in C; with it off, they would use the
! argument.  Those checks are skipped when parameter checking is off.
!
! The program is single-process and needs no launcher.  It reports each
! failure with an ERROR line and finishes with "error stop 1" if anything
! failed, so that "make check" sees a non-zero exit status.
!
      module edge_args_f08_fns
      use mpi_f08
      implicit none
!     Calls of the error handlers of MPI_COMM_SELF and MPI_COMM_WORLD,
!     and the last error code they got
      integer :: self_calls = 0, world_calls = 0, last_code = MPI_SUCCESS
      contains

      subroutine self_handler(comm, error_code)
      type(MPI_Comm) :: comm
      integer :: error_code
      self_calls = self_calls + 1
      last_code = error_code
      end subroutine self_handler

      subroutine world_handler(comm, error_code)
      type(MPI_Comm) :: comm
      integer :: error_code
      world_calls = world_calls + 1
      last_code = error_code
      end subroutine world_handler

      end module edge_args_f08_fns

      program edge_args_f08
      use mpi_f08
      use edge_args_f08_fns
      use, intrinsic :: iso_c_binding, only: c_int
      implicit none

      interface
         function ompitest_param_check() bind(C)
         import :: c_int
         integer(c_int) :: ompitest_param_check
         end function ompitest_param_check
      end interface

      type(MPI_Errhandler) :: self_eh, world_eh
      type(MPI_Request) :: reqs(1), req
      type(MPI_Comm) :: comm
      type(MPI_Datatype) :: dtype
      integer(kind=MPI_ADDRESS_KIND) :: lb, extent
      integer :: ierr, nfail, csize, result, nself, nworld
      integer :: gindex(1), edges(1), ibuf(1)
      integer :: srcs(1), dsts(1), sw(1), dw(1)
      integer, target :: sval(1), rval(1)
      integer(kind=MPI_ADDRESS_KIND) :: saddr, raddr
      type(MPI_Datatype) :: stype, rtype
      logical :: flag, param_check

      nfail = 0
      call MPI_Init(ierr)
      if (MPI_SUCCESS /= ierr) then
         print *, "ERROR: MPI_Init returned ", ierr
         error stop 1
      endif
      param_check = 0 /= ompitest_param_check()

      call MPI_Comm_create_errhandler(self_handler, self_eh)
      call MPI_Comm_create_errhandler(world_handler, world_eh)
      call MPI_Comm_set_errhandler(MPI_COMM_SELF, self_eh)
      call MPI_Comm_set_errhandler(MPI_COMM_WORLD, world_eh)

!     MPI_Startall
      reqs = MPI_REQUEST_NULL
      call MPI_Startall(0, reqs, ierr)
      call check_ok("MPI_Startall(count = 0)")
      if (param_check) then
         call MPI_Startall(-1, reqs, ierr)
         call check_err(MPI_ERR_ARG, "MPI_Startall(count = -1)")

!        MPI_Comm_test_inter of MPI_COMM_NULL goes to the handler that
!        MPI_Comm_size of MPI_COMM_NULL uses
         call MPI_Comm_size(MPI_COMM_NULL, csize, ierr)
         nself = self_calls
         nworld = world_calls
         call check_err(MPI_ERR_COMM, "MPI_Comm_size(MPI_COMM_NULL)")
         call MPI_Comm_test_inter(MPI_COMM_NULL, flag, ierr)
         call check(nself == self_calls .and. nworld == world_calls, &
                    "MPI_Comm_test_inter(MPI_COMM_NULL): another handler")
         call check_err(MPI_ERR_COMM, &
                        "MPI_Comm_test_inter(MPI_COMM_NULL)")
      endif

!     MPI_Graph_create with no nodes
      gindex = -1
      edges = -1
      comm = MPI_COMM_SELF
      call MPI_Graph_create(MPI_COMM_SELF, 0, gindex, edges, .false., &
                            comm, ierr)
      call check_ok("MPI_Graph_create(nnodes = 0)")
      call check(MPI_COMM_NULL == comm, &
                 "MPI_Graph_create(nnodes = 0): not MPI_COMM_NULL")

!     MPI_Comm_idup
      call MPI_Comm_idup(MPI_COMM_SELF, comm, req, ierr)
      call check_ok("MPI_Comm_idup")
      call MPI_Wait(req, MPI_STATUS_IGNORE, ierr)
      call check_ok("MPI_Wait(MPI_Comm_idup)")
      call MPI_Comm_compare(MPI_COMM_SELF, comm, result, ierr)
      call check(MPI_CONGRUENT == result, "MPI_Comm_idup: not congruent")
      call MPI_Comm_free(comm, ierr)
      call check_ok("MPI_Comm_free")

!     MPI_Type_create_resized with MPI_COUNT_KIND arguments
      call MPI_Type_create_resized(MPI_INTEGER, 4_MPI_COUNT_KIND, &
                                   24_MPI_COUNT_KIND, dtype, ierr)
      call check_ok("MPI_Type_create_resized(MPI_COUNT_KIND)")
      call MPI_Type_get_extent(dtype, lb, extent, ierr)
      call check(MPI_SUCCESS == ierr .and. 4 == lb .and. 24 == extent, &
                 "MPI_Type_create_resized(MPI_COUNT_KIND): extent")
      call MPI_Type_free(dtype, ierr)

!     MPI_Allgatherv_init with MPI_IN_PLACE
      ibuf = 3
      call MPI_Allgatherv_init(MPI_IN_PLACE, 0, MPI_INTEGER, ibuf, [1], &
                               [0], MPI_INTEGER, MPI_COMM_SELF, &
                               MPI_INFO_NULL, req, ierr)
      call check_ok("MPI_Allgatherv_init(MPI_IN_PLACE)")
      call MPI_Start(req, ierr)
      call MPI_Wait(req, MPI_STATUS_IGNORE, ierr)
      call check_ok("MPI_Wait(MPI_Allgatherv_init)")
      call check(3 == ibuf(1), "MPI_Allgatherv_init(MPI_IN_PLACE): buffer")
      call MPI_Request_free(req, ierr)
      call check_ok("MPI_Request_free(MPI_Allgatherv_init)")

!     MPI_Cart_sub without a Cartesian topology
      if (param_check) then
         call MPI_Cart_sub(MPI_COMM_NULL, [.true.], comm, ierr)
         call check_err(MPI_ERR_COMM, "MPI_Cart_sub(MPI_COMM_NULL)")
      endif
      call MPI_Cart_sub(MPI_COMM_SELF, [.true.], comm, ierr)
      call check_err(MPI_ERR_TOPOLOGY, "MPI_Cart_sub(MPI_COMM_SELF)")

!     MPI_Dist_graph_neighbors with MPI_UNWEIGHTED for both weights, and
!     with weights: the process is its own source and destination
      call MPI_Dist_graph_create_adjacent(MPI_COMM_SELF, 1, [0], &
                                          MPI_UNWEIGHTED, 1, [0], &
                                          MPI_UNWEIGHTED, MPI_INFO_NULL, &
                                          .false., comm, ierr)
      call check_ok("MPI_Dist_graph_create_adjacent(MPI_UNWEIGHTED)")
      srcs = -1
      dsts = -1
      call MPI_Dist_graph_neighbors(comm, 1, srcs, MPI_UNWEIGHTED, 1, dsts, &
                                    MPI_UNWEIGHTED, ierr)
      call check_ok("MPI_Dist_graph_neighbors(MPI_UNWEIGHTED)")
      call check(0 == srcs(1) .and. 0 == dsts(1), &
                 "MPI_Dist_graph_neighbors(MPI_UNWEIGHTED): neighbors")
      call MPI_Comm_free(comm, ierr)

      call MPI_Dist_graph_create_adjacent(MPI_COMM_SELF, 1, [0], [5], 1, &
                                          [0], [7], MPI_INFO_NULL, &
                                          .false., comm, ierr)
      call check_ok("MPI_Dist_graph_create_adjacent(weights)")
      srcs = -1
      dsts = -1
      sw = -1
      dw = -1
      call MPI_Dist_graph_neighbors(comm, 1, srcs, sw, 1, dsts, dw, ierr)
      call check_ok("MPI_Dist_graph_neighbors(weights)")
      call check(0 == srcs(1) .and. 0 == dsts(1) .and. 5 == sw(1) .and. &
                 7 == dw(1), "MPI_Dist_graph_neighbors(weights): values")
      call MPI_Comm_free(comm, ierr)

!     Scatters with MPI_BOTTOM buffers: the datatypes give the absolute
!     addresses of sval and rval
      call MPI_Get_address(sval, saddr)
      call MPI_Get_address(rval, raddr)
      call MPI_Type_create_hindexed(1, [1], [saddr], MPI_INTEGER, stype)
      call MPI_Type_create_hindexed(1, [1], [raddr], MPI_INTEGER, rtype)
      call MPI_Type_commit(stype)
      call MPI_Type_commit(rtype)

      call bottom_start(41)
      call MPI_Scatterv(MPI_BOTTOM, [1], [0], stype, MPI_BOTTOM, 1, rtype, &
                        0, MPI_COMM_SELF, ierr)
      call bottom_check("MPI_Scatterv(MPI_BOTTOM)")

      call bottom_start(42)
      call MPI_Scatterv_init(MPI_BOTTOM, [1], [0], stype, MPI_BOTTOM, 1, &
                             rtype, 0, MPI_COMM_SELF, MPI_INFO_NULL, req, &
                             ierr)
      call check_ok("MPI_Scatterv_init(MPI_BOTTOM)")
      call MPI_Start(req, ierr)
      call MPI_Wait(req, MPI_STATUS_IGNORE, ierr)
      call bottom_check("MPI_Scatterv_init(MPI_BOTTOM)")
      call MPI_Request_free(req, ierr)

      call bottom_start(43)
      call MPI_Iscatterv(MPI_BOTTOM, [1], [0], stype, MPI_BOTTOM, 1, rtype, &
                         0, MPI_COMM_SELF, req, ierr)
      call check_ok("MPI_Iscatterv(MPI_BOTTOM)")
      call MPI_Wait(req, MPI_STATUS_IGNORE, ierr)
      call bottom_check("MPI_Iscatterv(MPI_BOTTOM)")

      call bottom_start(44)
      call MPI_Iscatter(MPI_BOTTOM, 1, stype, MPI_BOTTOM, 1, rtype, &
                        0, MPI_COMM_SELF, req, ierr)
      call check_ok("MPI_Iscatter(MPI_BOTTOM)")
      call MPI_Wait(req, MPI_STATUS_IGNORE, ierr)
      call bottom_check("MPI_Iscatter(MPI_BOTTOM)")

      call MPI_Type_free(stype, ierr)
      call MPI_Type_free(rtype, ierr)

      call MPI_Comm_set_errhandler(MPI_COMM_SELF, MPI_ERRORS_RETURN)
      call MPI_Comm_set_errhandler(MPI_COMM_WORLD, MPI_ERRORS_RETURN)
      call MPI_Errhandler_free(self_eh)
      call MPI_Errhandler_free(world_eh)

      call MPI_Finalize(ierr)
      if (nfail > 0) then
         print *, "ERROR: ", nfail, " check(s) failed"
         error stop 1
      endif
      print *, "PASS"

      contains

      subroutine check(ok, what)
      logical, intent(in) :: ok
      character(len=*), intent(in) :: what
      if (.not. ok) then
         print *, "ERROR: ", what, " (ierr=", ierr, ")"
         nfail = nfail + 1
      endif
      end subroutine check

!     Set up a scatter of v from sval to rval through MPI_BOTTOM
      subroutine bottom_start(v)
      integer, intent(in) :: v
      sval = v
      rval = -1
      call MPI_F_sync_reg(sval)
      call MPI_F_sync_reg(rval)
      end subroutine bottom_start

!     The scatter through MPI_BOTTOM succeeded and copied sval to rval
      subroutine bottom_check(what)
      character(len=*), intent(in) :: what
      call check_ok(what)
      call MPI_F_sync_reg(rval)
      call check(all(sval == rval), what // ": wrong value received")
      end subroutine bottom_check

!     The call succeeded without calling an error handler.
      subroutine check_ok(what)
      character(len=*), intent(in) :: what
      call check(MPI_SUCCESS == ierr, what)
      call check(0 == self_calls + world_calls, &
                 what // ": error handler called")
      self_calls = 0
      world_calls = 0
      end subroutine check_ok

!     The call returned an error of class eclass, and called an error
!     handler just once, with the same code.
      subroutine check_err(eclass, what)
      integer, intent(in) :: eclass
      character(len=*), intent(in) :: what
      integer :: rclass, ierr2
      rclass = MPI_SUCCESS
      if (MPI_SUCCESS /= ierr) call MPI_Error_class(ierr, rclass, ierr2)
      call check(eclass == rclass, what // ": wrong error class")
      call check(1 == self_calls + world_calls, &
                 what // ": error handler not called once")
      call check(ierr == last_code, &
                 what // ": error handler got another code")
      self_calls = 0
      world_calls = 0
      last_code = MPI_SUCCESS
      end subroutine check_err

      end program edge_args_f08
