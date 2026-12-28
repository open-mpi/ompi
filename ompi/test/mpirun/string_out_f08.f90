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
! Fortran (mpi_f08) test that the procedures returning a string
! blank-pad it, and write nothing past it.  The strings have the lengths
! that the mpi_f08 interfaces declare (and that the standard requires):
! MPI_MAX_PROCESSOR_NAME, MPI_MAX_OBJECT_NAME, and valuelen.  The test
! checks:
!
!   - MPI_Get_processor_name and MPI_Comm_get_name blank-pad the name
!     after its resultlen characters, to the end of the string;
!   - MPI_Info_get truncates the value to valuelen characters, and
!     writes nothing past them.
!
! The test is local; run it with 2 processes.  Each failure is reported
! with an ERROR line, and the program finishes with "error stop 1" if
! anything failed.
!
      program string_out_f08
      use mpi_f08
      implicit none

      character(len=MPI_MAX_PROCESSOR_NAME) :: pname
      character(len=MPI_MAX_OBJECT_NAME) :: cname
      character(len=12) :: buf
      type(MPI_Info) :: info
      integer :: resultlen, ierr, nfail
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
!     Blank-padded after resultlen characters
!     ---------------------------------------------------------------
      pname = repeat('X', len(pname))
      call MPI_Get_processor_name(pname, resultlen, ierr)
      call check(MPI_SUCCESS == ierr .and. resultlen > 0 .and. &
                 resultlen <= MPI_MAX_PROCESSOR_NAME, "get_processor_name")
      call check(pname(resultlen + 1:) == ' ', &
                 "get_processor_name pads the string")

      call MPI_Comm_set_name(MPI_COMM_SELF, "abc", ierr)
      cname = repeat('X', len(cname))
      call MPI_Comm_get_name(MPI_COMM_SELF, cname, resultlen, ierr)
!     The comparison pads 'abc' with blanks to the length of cname
      call check(MPI_SUCCESS == ierr .and. 3 == resultlen .and. &
                 cname == 'abc', "comm_get_name pads the string")

!     ---------------------------------------------------------------
!     Truncated to valuelen, and nothing written past it
!     ---------------------------------------------------------------
      call MPI_Info_create(info, ierr)
      call MPI_Info_set(info, "key", "0123456789", ierr)
      buf = repeat('Z', len(buf))
      flag = .false.
      call MPI_Info_get(info, "key", 4, buf(1:4), flag, ierr)
      call check(MPI_SUCCESS == ierr .and. flag, "info_get")
      call check('0123' == buf(1:4) .and. repeat('Z', 8) == buf(5:), &
                 "info_get writes only the caller's string")
      call MPI_Info_free(info, ierr)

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

      end program string_out_f08
