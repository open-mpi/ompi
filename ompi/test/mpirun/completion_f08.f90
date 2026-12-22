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
! Fortran (mpi_f08) test for the procedures that complete, or report
! on, several requests at once, generated from the templates in
! ompi/mpi/fortran/use-mpi-f08.  Each process sends to itself on
! MPI_COMM_SELF.  The test checks:
!
!   - MPI_Testsome reports the completed request with a 1-based index
!     and its status, and sets it to MPI_REQUEST_NULL; the other is left
!     alone;
!   - outcount is MPI_UNDEFINED when there are no active requests, and
!     when incount is 0;
!   - the PMPI_ name, keyword arguments, and an omitted ierror (these
!     need the explicit interface: without one, a call would be linked
!     to the mpif.h binding);
!   - MPI_Waitsome, MPI_Testsome and MPI_Request_get_status_some leave
!     the statuses beyond outcount alone;
!   - MPI_Request_get_status_all and MPI_Request_get_status_any leave
!     the statuses alone when flag is .false., and return flag = .true.
!     for no requests;
!   - when one receive is truncated, MPI_Waitall, MPI_Testall,
!     MPI_Waitsome, MPI_Testsome, MPI_Request_get_status_all and
!     MPI_Request_get_status_some return MPI_ERR_IN_STATUS together
!     with their other outputs: the statuses tell which request failed
!     (MPI_Waitsome and MPI_Testsome may return the two requests in one
!     call or in two, in either order);
!   - MPI_Test of a truncated receive returns flag = .true. with the
!     error, and frees the request;
!   - MPI_Wait of a truncated receive returns the error, frees the
!     request, and sets the status;
!   - MPI_Wait and MPI_Test of a truncated persistent receive return the
!     error and the status, and leave the request handle;
!   - MPI_Testany returns flag = .true. and index = MPI_UNDEFINED for no
!     active requests, and flag = .false. and index = MPI_UNDEFINED when
!     none has completed;
!   - MPI_Waitany, MPI_Testany and MPI_Request_get_status_any of a
!     truncated receive return the error with the index (and flag =
!     .true.) and the status; MPI_Waitany and MPI_Testany free the
!     request, and MPI_Request_get_status_any leaves it, as MPI_Waitany
!     does a persistent one.
!
! The test is local; run it with 2 processes.  Each failure is reported
! with an ERROR line, and the program finishes with "error stop 1" if
! anything failed.
!
      program completion_f08
      use mpi_f08
      implicit none

      type(MPI_Request) :: reqs(2), saved
      type(MPI_Status) :: statuses(2), status
      integer :: rbuf(2), sbuf, sbuf2(2), outcount, indices(2), indx
      integer :: ierr, nfail
      logical :: flag

      nfail = 0
      call MPI_Init(ierr)
      if (MPI_SUCCESS /= ierr) then
         print *, "ERROR: MPI_Init returned ", ierr
         error stop 1
      endif
      call MPI_Comm_set_errhandler(MPI_COMM_SELF, MPI_ERRORS_RETURN)
      call MPI_Comm_set_errhandler(MPI_COMM_WORLD, MPI_ERRORS_RETURN)

!     ---------------------------------------------------------------
!     MPI_Testsome
!     ---------------------------------------------------------------
      rbuf = -7
      call MPI_Irecv(rbuf(1), 1, MPI_INTEGER, 0, 1, MPI_COMM_SELF, reqs(1))
      call MPI_Irecv(rbuf(2), 1, MPI_INTEGER, 0, 2, MPI_COMM_SELF, reqs(2))
      saved = reqs(2)
      sbuf = 11
      call MPI_Send(sbuf, 1, MPI_INTEGER, 0, 1, MPI_COMM_SELF)
      outcount = 0
      do while (0 == outcount)
         call MPI_Testsome(2, reqs, outcount, indices, statuses, ierr)
         if (MPI_SUCCESS /= ierr) exit
      end do
      call check(MPI_SUCCESS == ierr .and. 1 == outcount .and. &
                 1 == indices(1) .and. 1 == statuses(1)%MPI_TAG .and. &
                 11 == rbuf(1), "testsome first")
      call check(MPI_REQUEST_NULL == reqs(1) .and. saved == reqs(2), &
                 "testsome first, requests")

      sbuf = 12
      call MPI_Send(sbuf, 1, MPI_INTEGER, 0, 2, MPI_COMM_SELF)
      outcount = 0
      do while (0 == outcount)
         call PMPI_Testsome(incount=2, array_of_requests=reqs, &
                            outcount=outcount, array_of_indices=indices, &
                            array_of_statuses=statuses)
      end do
      call check(1 == outcount .and. 2 == indices(1) .and. &
                 2 == statuses(1)%MPI_TAG .and. 12 == rbuf(2) .and. &
                 MPI_REQUEST_NULL == reqs(2), "PMPI testsome keywords")

      call MPI_Testsome(2, reqs, outcount, indices, MPI_STATUSES_IGNORE, ierr)
      call check(MPI_SUCCESS == ierr .and. MPI_UNDEFINED == outcount, &
                 "testsome, no active requests")
      outcount = -7
      call MPI_Testsome(0, reqs, outcount, indices, statuses, ierr)
      call check(MPI_SUCCESS == ierr .and. MPI_UNDEFINED == outcount, &
                 "testsome, incount 0")

!     ---------------------------------------------------------------
!     The statuses beyond outcount are left alone
!     ---------------------------------------------------------------
      call post(10, reqs)
      call MPI_Send(sbuf, 1, MPI_INTEGER, 0, 10, MPI_COMM_SELF)
      statuses%MPI_TAG = -7
      outcount = -7
      call MPI_Waitsome(2, reqs, outcount, indices, statuses, ierr)
      call check(MPI_SUCCESS == ierr .and. 1 == outcount .and. &
                 1 == indices(1) .and. 10 == statuses(1)%MPI_TAG, &
                 "waitsome one of two")
      call check(-7 == statuses(2)%MPI_TAG, &
                 "waitsome one of two, rest untouched")

      statuses%MPI_TAG = -7
      outcount = -7
      call MPI_Testsome(2, reqs, outcount, indices, statuses, ierr)
      call check(MPI_SUCCESS == ierr .and. 0 == outcount .and. &
                 all(-7 == statuses%MPI_TAG), "testsome none of one")

      call MPI_Send(sbuf, 1, MPI_INTEGER, 0, 11, MPI_COMM_SELF)
      reqs(1) = MPI_REQUEST_NULL
      call MPI_Irecv(rbuf(1), 1, MPI_INTEGER, 0, 12, MPI_COMM_SELF, reqs(1))
      saved = reqs(2)
      statuses%MPI_TAG = -7
      outcount = 0
      do while (0 == outcount)
         call MPI_Request_get_status_some(2, reqs, outcount, indices, &
                                          statuses, ierr)
         if (MPI_SUCCESS /= ierr) exit
      end do
      call check(MPI_SUCCESS == ierr .and. 1 == outcount .and. &
                 2 == indices(1) .and. 11 == statuses(1)%MPI_TAG, &
                 "request_get_status_some one of two")
      call check(-7 == statuses(2)%MPI_TAG .and. saved == reqs(2), &
                 "request_get_status_some one of two, rest untouched")

      statuses%MPI_TAG = -7
      flag = .true.
      call MPI_Request_get_status_all(2, reqs, flag, statuses, ierr)
      call check(MPI_SUCCESS == ierr .and. .not. flag .and. &
                 all(-7 == statuses%MPI_TAG), &
                 "request_get_status_all one of two")
      flag = .false.
      call MPI_Request_get_status_all(0, reqs, flag, statuses, ierr)
      call check(MPI_SUCCESS == ierr .and. flag, "request_get_status_all, count 0")

      status%MPI_TAG = -7
      indx = -7
      flag = .true.
      call MPI_Request_get_status_any(1, reqs(1:1), indx, flag, status, ierr)
      call check(MPI_SUCCESS == ierr .and. .not. flag .and. &
                 MPI_UNDEFINED == indx .and. -7 == status%MPI_TAG, &
                 "request_get_status_any none of one")
      call MPI_Request_get_status_any(2, reqs, indx, flag, status, ierr)
      call check(MPI_SUCCESS == ierr .and. flag .and. 2 == indx .and. &
                 11 == status%MPI_TAG, "request_get_status_any one of two")
      flag = .false.
      call MPI_Request_get_status_any(0, reqs, indx, flag, status, ierr)
      call check(MPI_SUCCESS == ierr .and. flag .and. &
                 MPI_UNDEFINED == indx, "request_get_status_any, count 0")

      call MPI_Send(sbuf, 1, MPI_INTEGER, 0, 12, MPI_COMM_SELF)
      call MPI_Waitall(2, reqs, MPI_STATUSES_IGNORE, ierr)
      call check(MPI_SUCCESS == ierr .and. all(MPI_REQUEST_NULL == reqs), &
                 "waitall the rest")

!     ---------------------------------------------------------------
!     MPI_ERR_IN_STATUS: the second receive is truncated
!     ---------------------------------------------------------------
      call post(20, reqs)
      call send_pair(20)
      statuses%MPI_ERROR = -7
      call MPI_Waitall(2, reqs, statuses, ierr)
      call check_in_status("waitall")

      call post(30, reqs)
      call send_pair(30)
      statuses%MPI_ERROR = -7
      flag = .false.
      do while (.not. flag)
         call MPI_Testall(2, reqs, flag, statuses, ierr)
         if (MPI_SUCCESS /= ierr) exit
      end do
      call check(flag, "testall MPI_ERR_IN_STATUS, flag")
      call check_in_status("testall")

      call post(40, reqs)
      call send_pair(40)
      call some_in_status(.true., "waitsome")

      call post(50, reqs)
      call send_pair(50)
      call some_in_status(.false., "testsome")

!     MPI_Request_get_status_all and _some leave the requests alone, so
!     call them until they report both requests, then complete these
      call post(70, reqs)
      call send_pair(70)
      flag = .false.
      do while (.not. flag)
         statuses%MPI_ERROR = -7
         call MPI_Request_get_status_all(2, reqs, flag, statuses, ierr)
         if (MPI_SUCCESS /= ierr) exit
      end do
      call check(flag .and. MPI_ERR_IN_STATUS == ierr, &
                 "request_get_status_all MPI_ERR_IN_STATUS, flag")
      call check(MPI_SUCCESS == statuses(1)%MPI_ERROR .and. &
                 MPI_ERR_TRUNCATE == statuses(2)%MPI_ERROR, &
                 "request_get_status_all MPI_ERR_IN_STATUS, statuses")
      call finish_pair("request_get_status_all")

      call post(80, reqs)
      call send_pair(80)
      outcount = 0
      do while (2 /= outcount)
         statuses%MPI_ERROR = -7
         outcount = -7
         call MPI_Request_get_status_some(2, reqs, outcount, indices, &
                                          statuses, ierr)
         if (MPI_SUCCESS /= ierr .and. MPI_ERR_IN_STATUS /= ierr) exit
         if (outcount < 0 .or. outcount > 2) exit
      end do
      call check(2 == outcount .and. MPI_ERR_IN_STATUS == ierr, &
                 "request_get_status_some MPI_ERR_IN_STATUS, outcount")
      if (2 == outcount) then
         call check(all([1, 2] == indices) .or. all([2, 1] == indices), &
                    "request_get_status_some MPI_ERR_IN_STATUS, indices")
         call check(all(merge(MPI_ERR_TRUNCATE, MPI_SUCCESS, 2 == indices) &
                        == statuses%MPI_ERROR), &
                    "request_get_status_some MPI_ERR_IN_STATUS, statuses")
      endif
      call finish_pair("request_get_status_some")

!     ---------------------------------------------------------------
!     MPI_Test: the request completes with an error
!     ---------------------------------------------------------------
      rbuf = -7
      call MPI_Irecv(rbuf(1), 1, MPI_INTEGER, 0, 60, MPI_COMM_SELF, reqs(1))
      sbuf2 = [21, 22]
      call MPI_Send(sbuf2, 2, MPI_INTEGER, 0, 60, MPI_COMM_SELF)
      flag = .false.
      do while (.not. flag)
         call MPI_Test(reqs(1), flag, status, ierr)
         if (MPI_SUCCESS /= ierr) exit
      end do
      call check(flag .and. MPI_ERR_TRUNCATE == ierr, "test truncated, flag")
      call check(MPI_REQUEST_NULL == reqs(1) .and. 60 == status%MPI_TAG, &
                 "test truncated, request and status")

!     ---------------------------------------------------------------
!     MPI_Wait: the request completes with an error
!     ---------------------------------------------------------------
      rbuf = -7
      call MPI_Irecv(rbuf(1), 1, MPI_INTEGER, 0, 62, MPI_COMM_SELF, reqs(1))
      call MPI_Send(sbuf2, 2, MPI_INTEGER, 0, 62, MPI_COMM_SELF)
      status%MPI_TAG = -7
      call MPI_Wait(reqs(1), status, ierr)
      call check(MPI_ERR_TRUNCATE == ierr, "wait truncated, error")
      call check(MPI_REQUEST_NULL == reqs(1) .and. 62 == status%MPI_TAG, &
                 "wait truncated, request and status")

!     A persistent request that completes with an error is not freed:
!     MPI_Wait and MPI_Test leave its handle and return its status
      call MPI_Recv_init(rbuf(1), 1, MPI_INTEGER, 0, 63, MPI_COMM_SELF, &
                         reqs(1))
      saved = reqs(1)
      call MPI_Start(reqs(1))
      call MPI_Send(sbuf2, 2, MPI_INTEGER, 0, 63, MPI_COMM_SELF)
      status%MPI_SOURCE = -99
      status%MPI_TAG = -99
      call MPI_Wait(reqs(1), status, ierr)
      call check(MPI_ERR_TRUNCATE == ierr, "wait persistent truncated, error")
      call check(saved == reqs(1) .and. 0 == status%MPI_SOURCE .and. &
                 63 == status%MPI_TAG, &
                 "wait persistent truncated, request and status")

      call MPI_Start(reqs(1))
      call MPI_Send(sbuf2, 2, MPI_INTEGER, 0, 63, MPI_COMM_SELF)
      status%MPI_SOURCE = -99
      status%MPI_TAG = -99
      flag = .false.
      do while (.not. flag)
         call MPI_Test(reqs(1), flag, status, ierr)
         if (MPI_SUCCESS /= ierr) exit
      end do
      call check(flag .and. MPI_ERR_TRUNCATE == ierr, &
                 "test persistent truncated, flag")
      call check(saved == reqs(1) .and. 0 == status%MPI_SOURCE .and. &
                 63 == status%MPI_TAG, &
                 "test persistent truncated, request and status")
      call MPI_Request_free(reqs(1))

!     ---------------------------------------------------------------
!     MPI_Testany: no active requests, and none completed
!     ---------------------------------------------------------------
      reqs = MPI_REQUEST_NULL
      flag = .false.
      indx = -7
      call MPI_Testany(2, reqs, indx, flag, status, ierr)
      call check(MPI_SUCCESS == ierr .and. flag .and. MPI_UNDEFINED == indx, &
                 "testany, no active requests")

      call MPI_Irecv(rbuf(2), 1, MPI_INTEGER, 0, 61, MPI_COMM_SELF, reqs(2))
      flag = .true.
      indx = -7
      call MPI_Testany(2, reqs, indx, flag, status, ierr)
      call check(MPI_SUCCESS == ierr .and. .not. flag .and. &
                 MPI_UNDEFINED == indx, "testany, none completed")
      sbuf = 13
      call MPI_Send(sbuf, 1, MPI_INTEGER, 0, 61, MPI_COMM_SELF)
      flag = .false.
      do while (.not. flag)
         call MPI_Testany(2, reqs, indx, flag, status, ierr)
         if (MPI_SUCCESS /= ierr) exit
      end do
      call check(MPI_SUCCESS == ierr .and. flag .and. 2 == indx .and. &
                 13 == rbuf(2) .and. MPI_REQUEST_NULL == reqs(2), &
                 "testany, one completed")

!     ---------------------------------------------------------------
!     MPI_Waitany, MPI_Testany and MPI_Request_get_status_any: the
!     request that completes fails
!     ---------------------------------------------------------------
      reqs(1) = MPI_REQUEST_NULL
      call MPI_Irecv(rbuf(2), 1, MPI_INTEGER, 0, 64, MPI_COMM_SELF, reqs(2))
      call MPI_Send(sbuf2, 2, MPI_INTEGER, 0, 64, MPI_COMM_SELF)
      status%MPI_TAG = -7
      indx = -7
      call MPI_Waitany(2, reqs, indx, status, ierr)
      call check(MPI_ERR_TRUNCATE == ierr .and. 2 == indx, &
                 "waitany truncated, error and index")
      call check(MPI_REQUEST_NULL == reqs(2) .and. 64 == status%MPI_TAG, &
                 "waitany truncated, request and status")

      call MPI_Recv_init(rbuf(2), 1, MPI_INTEGER, 0, 65, MPI_COMM_SELF, &
                         reqs(2))
      saved = reqs(2)
      call MPI_Start(reqs(2))
      call MPI_Send(sbuf2, 2, MPI_INTEGER, 0, 65, MPI_COMM_SELF)
      status%MPI_TAG = -7
      indx = -7
      call MPI_Waitany(2, reqs, indx, status, ierr)
      call check(MPI_ERR_TRUNCATE == ierr .and. 2 == indx, &
                 "waitany persistent truncated, error and index")
      call check(saved == reqs(2) .and. 65 == status%MPI_TAG, &
                 "waitany persistent truncated, request and status")
      call MPI_Request_free(reqs(2))

      call MPI_Irecv(rbuf(2), 1, MPI_INTEGER, 0, 66, MPI_COMM_SELF, reqs(2))
      call MPI_Send(sbuf2, 2, MPI_INTEGER, 0, 66, MPI_COMM_SELF)
      status%MPI_TAG = -7
      indx = -7
      flag = .false.
      do while (.not. flag)
         call MPI_Testany(2, reqs, indx, flag, status, ierr)
         if (MPI_SUCCESS /= ierr) exit
      end do
      call check(flag .and. MPI_ERR_TRUNCATE == ierr .and. 2 == indx, &
                 "testany truncated, flag, error and index")
      call check(MPI_REQUEST_NULL == reqs(2) .and. 66 == status%MPI_TAG, &
                 "testany truncated, request and status")

      call MPI_Irecv(rbuf(2), 1, MPI_INTEGER, 0, 67, MPI_COMM_SELF, reqs(2))
      saved = reqs(2)
      call MPI_Send(sbuf2, 2, MPI_INTEGER, 0, 67, MPI_COMM_SELF)
      status%MPI_TAG = -7
      indx = -7
      flag = .false.
      do while (.not. flag)
         call MPI_Request_get_status_any(2, reqs, indx, flag, status, ierr)
         if (MPI_SUCCESS /= ierr) exit
      end do
      call check(flag .and. MPI_ERR_TRUNCATE == ierr .and. 2 == indx, &
                 "request_get_status_any truncated, flag, error and index")
      call check(saved == reqs(2) .and. 67 == status%MPI_TAG, &
                 "request_get_status_any truncated, request and status")
      call MPI_Request_free(reqs(2))

      call MPI_Finalize(ierr)
      if (nfail > 0) then
         print *, "ERROR: ", nfail, " check(s) failed"
         error stop 1
      endif

      contains

      subroutine check(ok, what)
      logical, intent(in) :: ok
      character(len=*), intent(in) :: what
      if (.not. ok) then
         print *, "ERROR: ", what, " (ierr=", ierr, ")"
         nfail = nfail + 1
      endif
      end subroutine check

!     Post a receive of one INTEGER with tag t, and one with tag t+1
      subroutine post(t, r)
      integer, intent(in) :: t
      type(MPI_Request), intent(out) :: r(2)
      rbuf = -7
      call MPI_Irecv(rbuf(1), 1, MPI_INTEGER, 0, t, MPI_COMM_SELF, r(1))
      call MPI_Irecv(rbuf(2), 1, MPI_INTEGER, 0, t + 1, MPI_COMM_SELF, r(2))
      end subroutine post

!     Send one INTEGER with tag t, and two (too many) with tag t+1
      subroutine send_pair(t)
      integer, intent(in) :: t
      sbuf2 = [21, 22]
      call MPI_Send(sbuf, 1, MPI_INTEGER, 0, t, MPI_COMM_SELF)
      call MPI_Send(sbuf2, 2, MPI_INTEGER, 0, t + 1, MPI_COMM_SELF)
      end subroutine send_pair

!     Both receives have completed, and only the second one failed
      subroutine check_in_status(what)
      character(len=*), intent(in) :: what
      call check(MPI_ERR_IN_STATUS == ierr, what // " MPI_ERR_IN_STATUS")
      call check(MPI_SUCCESS == statuses(1)%MPI_ERROR .and. &
                 MPI_ERR_TRUNCATE == statuses(2)%MPI_ERROR, &
                 what // " MPI_ERR_IN_STATUS, statuses")
      call check(MPI_REQUEST_NULL == reqs(1) .and. sbuf == rbuf(1), &
                 what // " MPI_ERR_IN_STATUS, request")
      if (MPI_REQUEST_NULL /= reqs(2)) then
         call MPI_Request_free(reqs(2))
      endif
      end subroutine check_in_status

!     The receives posted by post() are still active: check that, and
!     complete them
      subroutine finish_pair(what)
      character(len=*), intent(in) :: what
      call check(MPI_REQUEST_NULL /= reqs(1) .and. &
                 MPI_REQUEST_NULL /= reqs(2), what // ", requests left alone")
      call MPI_Waitall(2, reqs, MPI_STATUSES_IGNORE, ierr)
      call check(MPI_ERR_IN_STATUS == ierr .and. sbuf == rbuf(1) .and. &
                 MPI_REQUEST_NULL == reqs(1), what // ", waitall")
      if (MPI_REQUEST_NULL /= reqs(2)) then
         call MPI_Request_free(reqs(2))
      endif
      end subroutine finish_pair

!     Complete both receives with MPI_Waitsome (if wait) or MPI_Testsome.
!     These may return the two requests in one call or in two, in either
!     order, so match each status to its request through the indices.
!     The call that returns the second (truncated) receive must return
!     MPI_ERR_IN_STATUS, and then the statuses of all the requests that it
!     returns tell which one failed.
      subroutine some_in_status(wait, what)
      logical, intent(in) :: wait
      character(len=*), intent(in) :: what
      logical :: done(2)
      integer :: k, i
      done = .false.
      do while (.not. all(done))
         statuses%MPI_ERROR = -7
         outcount = -7
         if (wait) then
            call MPI_Waitsome(2, reqs, outcount, indices, statuses, ierr)
         else
            call MPI_Testsome(2, reqs, outcount, indices, statuses, ierr)
         endif
         if ((MPI_SUCCESS /= ierr .and. MPI_ERR_IN_STATUS /= ierr) .or. &
             outcount < 0 .or. outcount > 2) then
            call check(.false., what // " MPI_ERR_IN_STATUS, outcount")
            exit
         endif
         do k = 1, outcount
            i = indices(k)
            if (i < 1 .or. i > 2) then
               call check(.false., what // " MPI_ERR_IN_STATUS, indices")
               return
            endif
            if (done(i)) then
               call check(.false., what // " MPI_ERR_IN_STATUS, index twice")
               return
            endif
            done(i) = .true.
            if (2 == i) then
               call check(MPI_ERR_IN_STATUS == ierr .and. &
                          MPI_ERR_TRUNCATE == statuses(k)%MPI_ERROR, &
                          what // " MPI_ERR_IN_STATUS, truncated status")
!              The failed request need not have been freed
               if (MPI_REQUEST_NULL /= reqs(2)) then
                  call MPI_Request_free(reqs(2))
               endif
            else
!              The MPI_ERROR field is set only with MPI_ERR_IN_STATUS
               if (MPI_ERR_IN_STATUS == ierr) then
                  call check(MPI_SUCCESS == statuses(k)%MPI_ERROR, &
                             what // " MPI_ERR_IN_STATUS, other status")
               endif
               call check(MPI_REQUEST_NULL == reqs(1) .and. &
                          sbuf == rbuf(1), &
                          what // " MPI_ERR_IN_STATUS, request")
            endif
         end do
      end do
      end subroutine some_in_status

      end program completion_f08
