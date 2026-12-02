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
! Fortran ("use mpi") test of MPI_Status_f2f08 and MPI_Status_f082f,
! whose interfaces in the mpi module are generated from the templates in
! ompi/mpi/fortran/use-mpi-f08.  In the mpi module, as in mpi_f08, the
! f08_status argument is a TYPE(MPI_Status), not an INTEGER array, so
! this test does not compile if the interfaces get it wrong.  The test
! checks that a status survives the round trip.
!
! The test is local; run it with 2 processes.  Each failure is reported
! with an ERROR line, and the program finishes with "error stop 1" if
! anything failed.
!
      program status_convert_mpi
      use mpi
      implicit none

      integer :: f_status(MPI_STATUS_SIZE), f_status2(MPI_STATUS_SIZE)
      type(MPI_Status) :: f08_status
      integer :: ierr, nfail

      nfail = 0
      call MPI_Init(ierr)
      if (MPI_SUCCESS /= ierr) then
         print *, "ERROR: MPI_Init returned ", ierr
         error stop 1
      endif

      f_status = 0
      f_status(MPI_SOURCE) = 3
      f_status(MPI_TAG) = 5
      f_status(MPI_ERROR) = MPI_ERR_TRUNCATE
      call MPI_Status_f2f08(f_status, f08_status, ierr)
      call check(MPI_SUCCESS == ierr .and. 3 == f08_status%MPI_SOURCE .and. &
                 5 == f08_status%MPI_TAG .and. &
                 MPI_ERR_TRUNCATE == f08_status%MPI_ERROR, "status_f2f08")

      f_status2 = -7
      call MPI_Status_f082f(f08_status, f_status2, ierr)
      call check(MPI_SUCCESS == ierr .and. all(f_status == f_status2), &
                 "status_f082f")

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

      end program status_convert_mpi
