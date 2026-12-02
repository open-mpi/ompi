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
! Fortran (use mpi) unit test for the subroutines that the standard
! defines without an ierror argument: MPI_PCONTROL(LEVEL) and
! MPI_F_SYNC_REG(BUF).  The use mpi interfaces of both are generated from
! the templates in ompi/mpi/fortran/use-mpi-f08/*.c.in, so the test
! mostly checks that the standard calls compile against them; it also
! makes the calls.
!
! The program is single-process and needs no launcher.  It reports each
! failure with an ERROR line and finishes with "error stop 1" if anything
! failed, so that "make check" sees a non-zero exit status.

      program no_ierror_usempi
      use mpi
      implicit none

      integer :: ierr, level
      integer :: buf(4)

      call MPI_Init(ierr)
      if (MPI_SUCCESS /= ierr) then
         print *, "ERROR: MPI_Init returned ", ierr
         error stop 1
      endif

      level = 1
      call MPI_Pcontrol(level)
      call MPI_Pcontrol(0)

      buf = 7
      call MPI_F_sync_reg(buf)

      call MPI_Finalize(ierr)
      if (MPI_SUCCESS /= ierr) then
         print *, "ERROR: MPI_Finalize returned ", ierr
         error stop 1
      endif
      print *, "PASS"

      end program no_ierror_usempi
