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
! Fortran (use mpi) unit test for procedures with choice buffers.  When
! the compiler supports TS 29113, the use mpi interfaces of these
! procedures take TYPE(*), DIMENSION(..) buffers, and the calls go to the
! procedures generated from the templates in
! ompi/mpi/fortran/use-mpi-f08/*.c.in (api_f90_generated.F90) and to
! their own C wrappers (base/api_f90_generated.c), not to the mpif.h
! bindings or the mpi_f08 ones.  Otherwise, the calls go to the mpif.h
! bindings.  Each process communicates with itself on MPI_COMM_SELF.  The
! test checks that the data arrive, for:
!
!   - point-to-point: MPI_Send/MPI_Recv, also with array sections that
!     are not contiguous, MPI_Isend/MPI_Irecv, MPI_Sendrecv,
!     MPI_Sendrecv_replace, MPI_Bsend with MPI_Buffer_attach/detach,
!     MPI_Send_init/MPI_Recv_init, MPI_Mrecv, and MPI_BOTTOM buffers with
!     a datatype built from MPI_Get_address;
!   - collectives, blocking, nonblocking and persistent, with
!     MPI_IN_PLACE for some, and MPI_Reduce_local;
!   - MPI_Pack/MPI_Unpack and MPI_Pack_external/MPI_Unpack_external;
!   - MPI_Put, MPI_Get, MPI_Accumulate, MPI_Get_accumulate,
!     MPI_Fetch_and_op and MPI_Compare_and_swap on a window.
!
! It also checks that MPI_Wait and MPI_Test of a persistent receive that
! is truncated return the error and the status and leave the request
! handle, and that MPI_Waitany, MPI_Testany and
! MPI_Request_get_status_any of a truncated receive return the error
! with the index, the status and the request handle (these go to the
! mpif.h bindings).
!
! The program is single-process and needs no launcher.  It reports each
! failure with an ERROR line and finishes with "error stop 1" if anything
! failed, so that "make check" sees a non-zero exit status.
!
      program buffers_usempi
      use mpi
      implicit none

      integer, parameter :: n = 6
      integer :: ierr, nfail, i, cnt, pos, psize, isize, saved
      integer :: req, reqs(2), msg, dtype, win, tmp, indx
      integer :: status(MPI_STATUS_SIZE), statuses(MPI_STATUS_SIZE, 2)
      integer :: sbuf(n), rbuf(n), expect(n), one(1), res(1), cmp(1)
      integer, asynchronous :: abuf(n), bbuf(n)
      integer, target :: wbuf(n)
      character :: packbuf(256), attbuf(1024)
      integer :: types(1)
      integer(kind=MPI_ADDRESS_KIND) :: addr, wsize, xsize, xpos
      integer(kind=MPI_ADDRESS_KIND) :: disp0 = 0
      logical :: flag

      nfail = 0
      call MPI_Init(ierr)
      if (MPI_SUCCESS /= ierr) then
         print *, "ERROR: MPI_Init returned ", ierr
         error stop 1
      endif
      call MPI_Comm_set_errhandler(MPI_COMM_SELF, MPI_ERRORS_RETURN, ierr)
      call MPI_Type_size(MPI_INTEGER, isize, ierr)
      sbuf = [(10 * i, i = 1, n)]

!     ---------------------------------------------------------------
!     Point-to-point
!     ---------------------------------------------------------------
      rbuf = -1
      call MPI_Send(sbuf, n, MPI_INTEGER, 0, 1, MPI_COMM_SELF, ierr)
      call MPI_Recv(rbuf, n, MPI_INTEGER, 0, 1, MPI_COMM_SELF, status, ierr)
      call MPI_Get_count(status, MPI_INTEGER, cnt, ierr)
      call check(MPI_SUCCESS == ierr .and. all(sbuf == rbuf) .and. &
                 n == cnt .and. 1 == status(MPI_TAG), "send/recv")

!     Every other element: the buffers are not contiguous
      rbuf = -1
      call MPI_Send(sbuf(1:n:2), n / 2, MPI_INTEGER, 0, 2, MPI_COMM_SELF, &
                    ierr)
      call MPI_Recv(rbuf(2:n:2), n / 2, MPI_INTEGER, 0, 2, MPI_COMM_SELF, &
                    status, ierr)
      expect = -1
      expect(2:n:2) = sbuf(1:n:2)
      call check(MPI_SUCCESS == ierr .and. all(expect == rbuf), &
                 "send/recv of array sections")

      abuf = sbuf
      bbuf = -1
      call MPI_Irecv(bbuf, n, MPI_INTEGER, 0, 3, MPI_COMM_SELF, reqs(1), &
                     ierr)
      call MPI_Isend(abuf, n, MPI_INTEGER, 0, 3, MPI_COMM_SELF, reqs(2), &
                     ierr)
      call MPI_Waitall(2, reqs, statuses, ierr)
      call MPI_F_sync_reg(bbuf)
      call check(MPI_SUCCESS == ierr .and. all(sbuf == bbuf), &
                 "isend/irecv")

      rbuf = -1
      call MPI_Sendrecv(sbuf, n, MPI_INTEGER, 0, 4, rbuf, n, MPI_INTEGER, &
                        0, 4, MPI_COMM_SELF, status, ierr)
      call check(MPI_SUCCESS == ierr .and. all(sbuf == rbuf) .and. &
                 4 == status(MPI_TAG), "sendrecv")

      rbuf = sbuf
      call MPI_Sendrecv_replace(rbuf, n, MPI_INTEGER, 0, 5, 0, 5, &
                                MPI_COMM_SELF, status, ierr)
      call check(MPI_SUCCESS == ierr .and. all(sbuf == rbuf) .and. &
                 5 == status(MPI_TAG), "sendrecv_replace")

      call MPI_Pack_size(n, MPI_INTEGER, MPI_COMM_SELF, psize, ierr)
      call MPI_Buffer_attach(attbuf, psize + MPI_BSEND_OVERHEAD, ierr)
      call check(MPI_SUCCESS == ierr, "buffer_attach")
      rbuf = -1
      call MPI_Bsend(sbuf, n, MPI_INTEGER, 0, 6, MPI_COMM_SELF, ierr)
      call MPI_Recv(rbuf, n, MPI_INTEGER, 0, 6, MPI_COMM_SELF, status, ierr)
      call check(MPI_SUCCESS == ierr .and. all(sbuf == rbuf), "bsend")
      cnt = -1
      call MPI_Buffer_detach(attbuf, cnt, ierr)
      call check(MPI_SUCCESS == ierr .and. psize + MPI_BSEND_OVERHEAD == cnt, &
                 "buffer_detach size")

      abuf = sbuf
      call MPI_Recv_init(bbuf, n, MPI_INTEGER, 0, 7, MPI_COMM_SELF, reqs(1), &
                         ierr)
      call MPI_Send_init(abuf, n, MPI_INTEGER, 0, 7, MPI_COMM_SELF, reqs(2), &
                         ierr)
      do i = 1, 2
         bbuf = -1
         call MPI_Startall(2, reqs, ierr)
         call MPI_Waitall(2, reqs, MPI_STATUSES_IGNORE, ierr)
         call MPI_F_sync_reg(bbuf)
         call check(MPI_SUCCESS == ierr .and. all(sbuf == bbuf), &
                    "send_init/recv_init")
      end do
      call MPI_Request_free(reqs(1), ierr)
      call MPI_Request_free(reqs(2), ierr)

      rbuf = -1
      call MPI_Send(sbuf, n, MPI_INTEGER, 0, 8, MPI_COMM_SELF, ierr)
      call MPI_Mprobe(0, 8, MPI_COMM_SELF, msg, status, ierr)
      call MPI_Mrecv(rbuf, n, MPI_INTEGER, msg, status, ierr)
      call check(MPI_SUCCESS == ierr .and. all(sbuf == rbuf) .and. &
                 MPI_MESSAGE_NULL == msg, "mprobe/mrecv")

!     MPI_BOTTOM: the datatypes give the absolute addresses of the buffers
      call MPI_Get_address(sbuf, addr, ierr)
      call MPI_Type_create_hindexed(1, [n], [addr], MPI_INTEGER, dtype, ierr)
      call MPI_Type_commit(dtype, ierr)
      rbuf = -1
      call MPI_Send(MPI_BOTTOM, 1, dtype, 0, 9, MPI_COMM_SELF, ierr)
      call MPI_Recv(rbuf, n, MPI_INTEGER, 0, 9, MPI_COMM_SELF, status, ierr)
      call check(MPI_SUCCESS == ierr .and. all(sbuf == rbuf), &
                 "send from MPI_BOTTOM")
      call MPI_Type_free(dtype, ierr)
      call MPI_Get_address(rbuf, addr, ierr)
      call MPI_Type_create_hindexed(1, [n], [addr], MPI_INTEGER, dtype, ierr)
      call MPI_Type_commit(dtype, ierr)
      rbuf = -1
      call MPI_Send(sbuf, n, MPI_INTEGER, 0, 10, MPI_COMM_SELF, ierr)
      call MPI_Recv(MPI_BOTTOM, 1, dtype, 0, 10, MPI_COMM_SELF, status, ierr)
      call MPI_F_sync_reg(rbuf)
      call check(MPI_SUCCESS == ierr .and. all(sbuf == rbuf), &
                 "recv into MPI_BOTTOM")
      call MPI_Type_free(dtype, ierr)

!     ---------------------------------------------------------------
!     Collectives
!     ---------------------------------------------------------------
      rbuf = sbuf
      call MPI_Bcast(rbuf, n, MPI_INTEGER, 0, MPI_COMM_SELF, ierr)
      call check(MPI_SUCCESS == ierr .and. all(sbuf == rbuf), "bcast")

      rbuf = -1
      call MPI_Reduce(sbuf, rbuf, n, MPI_INTEGER, MPI_SUM, 0, &
                      MPI_COMM_SELF, ierr)
      call check(MPI_SUCCESS == ierr .and. all(sbuf == rbuf), "reduce")

      rbuf = -1
      call MPI_Allreduce(sbuf, rbuf, n, MPI_INTEGER, MPI_SUM, &
                         MPI_COMM_SELF, ierr)
      call check(MPI_SUCCESS == ierr .and. all(sbuf == rbuf), "allreduce")
      call MPI_Allreduce(MPI_IN_PLACE, rbuf, n, MPI_INTEGER, MPI_MAX, &
                         MPI_COMM_SELF, ierr)
      call check(MPI_SUCCESS == ierr .and. all(sbuf == rbuf), &
                 "allreduce in place")

      rbuf = -1
      call MPI_Gather(sbuf, 2, MPI_INTEGER, rbuf, 2, MPI_INTEGER, 0, &
                      MPI_COMM_SELF, ierr)
      call check(MPI_SUCCESS == ierr .and. all(sbuf(1:2) == rbuf(1:2)) &
                 .and. all(-1 == rbuf(3:n)), "gather")

      rbuf = -1
      call MPI_Gatherv(sbuf, 3, MPI_INTEGER, rbuf, [3], [1], MPI_INTEGER, &
                       0, MPI_COMM_SELF, ierr)
      call check(MPI_SUCCESS == ierr .and. all(sbuf(1:3) == rbuf(2:4)), &
                 "gatherv")

      rbuf = -1
      call MPI_Scatter(sbuf, 2, MPI_INTEGER, rbuf, 2, MPI_INTEGER, 0, &
                       MPI_COMM_SELF, ierr)
      call check(MPI_SUCCESS == ierr .and. all(sbuf(1:2) == rbuf(1:2)), &
                 "scatter")

      rbuf = -1
      call MPI_Scatterv(sbuf, [3], [2], MPI_INTEGER, rbuf, 3, MPI_INTEGER, &
                        0, MPI_COMM_SELF, ierr)
      call check(MPI_SUCCESS == ierr .and. all(sbuf(3:5) == rbuf(1:3)), &
                 "scatterv")

      rbuf = -1
      call MPI_Allgather(sbuf, n, MPI_INTEGER, rbuf, n, MPI_INTEGER, &
                         MPI_COMM_SELF, ierr)
      call check(MPI_SUCCESS == ierr .and. all(sbuf == rbuf), "allgather")

      rbuf = sbuf
      call MPI_Allgatherv(MPI_IN_PLACE, 0, MPI_DATATYPE_NULL, rbuf, [n], &
                          [0], MPI_INTEGER, MPI_COMM_SELF, ierr)
      call check(MPI_SUCCESS == ierr .and. all(sbuf == rbuf), &
                 "allgatherv in place")

      rbuf = -1
      call MPI_Alltoall(sbuf, 2, MPI_INTEGER, rbuf, 2, MPI_INTEGER, &
                        MPI_COMM_SELF, ierr)
      call check(MPI_SUCCESS == ierr .and. all(sbuf(1:2) == rbuf(1:2)), &
                 "alltoall")

      rbuf = -1
      call MPI_Alltoallv(sbuf, [2], [1], MPI_INTEGER, rbuf, [2], [3], &
                         MPI_INTEGER, MPI_COMM_SELF, ierr)
      call check(MPI_SUCCESS == ierr .and. all(sbuf(2:3) == rbuf(4:5)), &
                 "alltoallv")

!     The displacements of MPI_Alltoallw are in bytes
      rbuf = -1
      types = MPI_INTEGER
      call MPI_Alltoallw(sbuf, [2], [isize], types, rbuf, [2], [3*isize], &
                         types, MPI_COMM_SELF, ierr)
      call check(MPI_SUCCESS == ierr .and. all(sbuf(2:3) == rbuf(4:5)) &
                 .and. all(-1 == rbuf(1:3)) .and. -1 == rbuf(n), &
                 "alltoallw")

      rbuf = -1
      call MPI_Reduce_scatter_block(sbuf, rbuf, n, MPI_INTEGER, MPI_SUM, &
                                    MPI_COMM_SELF, ierr)
      call check(MPI_SUCCESS == ierr .and. all(sbuf == rbuf), &
                 "reduce_scatter_block")

      rbuf = -1
      call MPI_Reduce_scatter(sbuf, rbuf, [n], MPI_INTEGER, MPI_SUM, &
                              MPI_COMM_SELF, ierr)
      call check(MPI_SUCCESS == ierr .and. all(sbuf == rbuf), &
                 "reduce_scatter")

      rbuf = -1
      call MPI_Scan(sbuf, rbuf, n, MPI_INTEGER, MPI_SUM, MPI_COMM_SELF, ierr)
      call check(MPI_SUCCESS == ierr .and. all(sbuf == rbuf), "scan")

!     The receive buffer of MPI_Exscan is undefined on the first process
      call MPI_Exscan(sbuf, rbuf, n, MPI_INTEGER, MPI_SUM, MPI_COMM_SELF, &
                      ierr)
      call check(MPI_SUCCESS == ierr, "exscan")

      rbuf = 1
      call MPI_Reduce_local(sbuf, rbuf, n, MPI_INTEGER, MPI_SUM, ierr)
      call check(MPI_SUCCESS == ierr .and. all(sbuf + 1 == rbuf), &
                 "reduce_local")

      abuf = sbuf
      call MPI_Ibcast(abuf, n, MPI_INTEGER, 0, MPI_COMM_SELF, req, ierr)
      call MPI_Wait(req, status, ierr)
      call check(MPI_SUCCESS == ierr .and. all(sbuf == abuf), "ibcast")

      abuf = sbuf
      bbuf = -1
      call MPI_Iallreduce(abuf, bbuf, n, MPI_INTEGER, MPI_SUM, &
                          MPI_COMM_SELF, req, ierr)
      call MPI_Wait(req, status, ierr)
      call MPI_F_sync_reg(bbuf)
      call check(MPI_SUCCESS == ierr .and. all(sbuf == bbuf), "iallreduce")

      bbuf = -1
      call MPI_Igatherv(abuf, 3, MPI_INTEGER, bbuf, [3], [1], MPI_INTEGER, &
                        0, MPI_COMM_SELF, req, ierr)
      call MPI_Wait(req, status, ierr)
      call MPI_F_sync_reg(bbuf)
      call check(MPI_SUCCESS == ierr .and. all(sbuf(1:3) == bbuf(2:4)), &
                 "igatherv")

      bbuf = -1
      call MPI_Iscatterv(abuf, [3], [2], MPI_INTEGER, bbuf, 3, MPI_INTEGER, &
                         0, MPI_COMM_SELF, req, ierr)
      call MPI_Wait(req, status, ierr)
      call MPI_F_sync_reg(bbuf)
      call check(MPI_SUCCESS == ierr .and. all(sbuf(3:5) == bbuf(1:3)), &
                 "iscatterv")

      bbuf = -1
      call MPI_Allreduce_init(abuf, bbuf, n, MPI_INTEGER, MPI_SUM, &
                              MPI_COMM_SELF, MPI_INFO_NULL, req, ierr)
      call MPI_Start(req, ierr)
      call MPI_Wait(req, status, ierr)
      call MPI_F_sync_reg(bbuf)
      call check(MPI_SUCCESS == ierr .and. all(sbuf == bbuf), &
                 "allreduce_init")
      call MPI_Request_free(req, ierr)

!     ---------------------------------------------------------------
!     Pack and unpack
!     ---------------------------------------------------------------
      pos = 0
      call MPI_Pack(sbuf, n, MPI_INTEGER, packbuf, size(packbuf), pos, &
                    MPI_COMM_SELF, ierr)
      call check(MPI_SUCCESS == ierr .and. pos > 0 .and. pos <= psize, &
                 "pack")
      tmp = pos
      rbuf = -1
      pos = 0
      call MPI_Unpack(packbuf, tmp, pos, rbuf, n, MPI_INTEGER, &
                      MPI_COMM_SELF, ierr)
      call check(MPI_SUCCESS == ierr .and. all(sbuf == rbuf) .and. &
                 tmp == pos, "unpack")

      call MPI_Pack_external_size("external32", n, MPI_INTEGER, xsize, ierr)
      xpos = 0
      call MPI_Pack_external("external32", sbuf, n, MPI_INTEGER, packbuf, &
                             int(size(packbuf), MPI_ADDRESS_KIND), xpos, ierr)
      call check(MPI_SUCCESS == ierr .and. xsize == xpos, "pack_external")
      rbuf = -1
      xpos = 0
      call MPI_Unpack_external("external32", packbuf, xsize, xpos, rbuf, n, &
                               MPI_INTEGER, ierr)
      call check(MPI_SUCCESS == ierr .and. all(sbuf == rbuf) .and. &
                 xsize == xpos, "unpack_external")

!     ---------------------------------------------------------------
!     One-sided communication
!     ---------------------------------------------------------------
      wbuf = 0
      wsize = n * isize
      call MPI_Win_create(wbuf, wsize, isize, MPI_INFO_NULL, MPI_COMM_SELF, &
                          win, ierr)
      call check(MPI_SUCCESS == ierr, "win_create")
      call MPI_Win_fence(0, win, ierr)
      call MPI_Put(sbuf, n, MPI_INTEGER, 0, disp0, n, MPI_INTEGER, win, ierr)
      call MPI_Win_fence(0, win, ierr)
      call MPI_F_sync_reg(wbuf)
      call check(MPI_SUCCESS == ierr .and. all(sbuf == wbuf), "put")

      rbuf = -1
      call MPI_Get(rbuf, n, MPI_INTEGER, 0, disp0, n, MPI_INTEGER, win, ierr)
      call MPI_Win_fence(0, win, ierr)
      call check(MPI_SUCCESS == ierr .and. all(sbuf == rbuf), "get")

      call MPI_Accumulate(sbuf, n, MPI_INTEGER, 0, disp0, n, MPI_INTEGER, &
                          MPI_SUM, win, ierr)
      call MPI_Win_fence(0, win, ierr)
      call MPI_F_sync_reg(wbuf)
      call check(MPI_SUCCESS == ierr .and. all(2 * sbuf == wbuf), &
                 "accumulate")

      rbuf = -1
      call MPI_Get_accumulate(sbuf, n, MPI_INTEGER, rbuf, n, MPI_INTEGER, &
                              0, disp0, n, MPI_INTEGER, MPI_SUM, win, ierr)
      call MPI_Win_fence(0, win, ierr)
      call MPI_F_sync_reg(wbuf)
      call check(MPI_SUCCESS == ierr .and. all(2 * sbuf == rbuf) .and. &
                 all(3 * sbuf == wbuf), "get_accumulate")

      one = 1
      res = -1
      call MPI_Fetch_and_op(one, res, MPI_INTEGER, 0, disp0, MPI_SUM, win, &
                            ierr)
      call MPI_Win_fence(0, win, ierr)
      call MPI_F_sync_reg(wbuf)
      call check(MPI_SUCCESS == ierr .and. 3 * sbuf(1) == res(1) .and. &
                 3 * sbuf(1) + 1 == wbuf(1), "fetch_and_op")

      cmp = wbuf(1)
      one = 5
      res = -1
      call MPI_Compare_and_swap(one, cmp, res, MPI_INTEGER, 0, disp0, win, &
                                ierr)
      call MPI_Win_fence(0, win, ierr)
      call MPI_F_sync_reg(wbuf)
      call check(MPI_SUCCESS == ierr .and. cmp(1) == res(1) .and. &
                 5 == wbuf(1), "compare_and_swap")
      call MPI_Win_free(win, ierr)

!     ---------------------------------------------------------------
!     A persistent receive that is truncated: MPI_Wait and MPI_Test
!     return the error and the status, and leave the request handle
!     ---------------------------------------------------------------
      call MPI_Recv_init(rbuf, 1, MPI_INTEGER, 0, 11, MPI_COMM_SELF, req, &
                         ierr)
      saved = req
      call MPI_Start(req, ierr)
      call MPI_Send(sbuf, 2, MPI_INTEGER, 0, 11, MPI_COMM_SELF, ierr)
      status = -99
      call MPI_Wait(req, status, ierr)
      call check(MPI_ERR_TRUNCATE == ierr, "wait persistent truncated, error")
      call check(saved == req .and. 0 == status(MPI_SOURCE) .and. &
                 11 == status(MPI_TAG), &
                 "wait persistent truncated, request and status")

      call MPI_Start(req, ierr)
      call MPI_Send(sbuf, 2, MPI_INTEGER, 0, 11, MPI_COMM_SELF, ierr)
      status = -99
      flag = .false.
      do while (.not. flag)
         call MPI_Test(req, flag, status, ierr)
         if (MPI_SUCCESS /= ierr) exit
      end do
      call check(flag .and. MPI_ERR_TRUNCATE == ierr, &
                 "test persistent truncated, flag")
      call check(saved == req .and. 0 == status(MPI_SOURCE) .and. &
                 11 == status(MPI_TAG), &
                 "test persistent truncated, request and status")
      call MPI_Request_free(req, ierr)

!     ---------------------------------------------------------------
!     A receive that is truncated: MPI_Waitany, MPI_Testany and
!     MPI_Request_get_status_any return the error with the index and the
!     status.  The first two free the request, and the last one leaves it.
!     ---------------------------------------------------------------
      reqs(1) = MPI_REQUEST_NULL
      call MPI_Irecv(rbuf, 1, MPI_INTEGER, 0, 12, MPI_COMM_SELF, reqs(2), &
                     ierr)
      call MPI_Send(sbuf, 2, MPI_INTEGER, 0, 12, MPI_COMM_SELF, ierr)
      status = -99
      indx = -7
      call MPI_Waitany(2, reqs, indx, status, ierr)
      call check(MPI_ERR_TRUNCATE == ierr .and. 2 == indx, &
                 "waitany truncated, error and index")
      call check(MPI_REQUEST_NULL == reqs(2) .and. 12 == status(MPI_TAG), &
                 "waitany truncated, request and status")

      call MPI_Irecv(rbuf, 1, MPI_INTEGER, 0, 13, MPI_COMM_SELF, reqs(2), &
                     ierr)
      call MPI_Send(sbuf, 2, MPI_INTEGER, 0, 13, MPI_COMM_SELF, ierr)
      status = -99
      indx = -7
      flag = .false.
      do while (.not. flag)
         call MPI_Testany(2, reqs, indx, flag, status, ierr)
         if (MPI_SUCCESS /= ierr) exit
      end do
      call check(flag .and. MPI_ERR_TRUNCATE == ierr .and. 2 == indx, &
                 "testany truncated, flag, error and index")
      call check(MPI_REQUEST_NULL == reqs(2) .and. 13 == status(MPI_TAG), &
                 "testany truncated, request and status")

      call MPI_Irecv(rbuf, 1, MPI_INTEGER, 0, 14, MPI_COMM_SELF, reqs(2), &
                     ierr)
      saved = reqs(2)
      call MPI_Send(sbuf, 2, MPI_INTEGER, 0, 14, MPI_COMM_SELF, ierr)
      status = -99
      indx = -7
      flag = .false.
      do while (.not. flag)
         call MPI_Request_get_status_any(2, reqs, indx, flag, status, ierr)
         if (MPI_SUCCESS /= ierr) exit
      end do
      call check(flag .and. MPI_ERR_TRUNCATE == ierr .and. 2 == indx, &
                 "request_get_status_any truncated, flag, error and index")
      call check(saved == reqs(2) .and. 14 == status(MPI_TAG), &
                 "request_get_status_any truncated, request and status")
      call MPI_Request_free(reqs(2), ierr)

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

      end program buffers_usempi
