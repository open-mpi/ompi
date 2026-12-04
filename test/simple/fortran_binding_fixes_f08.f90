! -*- f90 -*-
!
! Copyright (c) 2026      Jeffrey M. Squyres.  All rights reserved.
! $COPYRIGHT$
!
! Additional copyrights may follow
!
! $HEADER$
! SPDX-License-Identifier: BSD-3-Clause-Open-MPI
!
! Regression tests for Fortran binding bugs:
!
! - large-count (_c) wrappers must not narrow an MPI_Count to int
!   (only observable when Fortran INTEGER is wider than C int)
!
! Run with any number of processes, e.g. mpirun -np 2.
!
program fortran_binding_fixes_f08
    use mpi_f08
    implicit none
    integer, parameter :: n = 4
    integer :: rank, nprocs, ierr, i, nfail
    type(MPI_Datatype) :: big
    integer(kind=MPI_COUNT_KIND) :: bigcount, tsize

    nfail = 0
    call MPI_Init()
    call MPI_Comm_rank(MPI_COMM_WORLD, rank)
    call MPI_Comm_size(MPI_COMM_WORLD, nprocs)
    call MPI_Comm_set_errhandler(MPI_COMM_WORLD, MPI_ERRORS_RETURN)
    call MPI_Comm_set_errhandler(MPI_COMM_SELF, MPI_ERRORS_RETURN)

    ! type_contiguous with a count above INT_MAX
    bigcount = 2147483648_MPI_COUNT_KIND + 5
    call MPI_Type_contiguous(bigcount, MPI_BYTE, big, ierr)
    if (ierr /= MPI_SUCCESS) then
        nfail = nfail + 1
    else
        call MPI_Type_size(big, tsize)
        if (tsize /= bigcount) nfail = nfail + 1
        call MPI_Type_free(big)
    end if
    call report('type_contiguous_c large count', nfail)

    call MPI_Finalize()
    if (nfail /= 0) stop 1

contains
    subroutine report(name, nf)
        character(len=*), intent(in) :: name
        integer, intent(in) :: nf
        if (rank == 0) then
            if (nf == 0) then
                print '(A,A)', 'PASS: ', name
            else
                print '(A,A,A,I0)', 'FAIL: ', name, ' cumulative failures=', nf
            end if
        end if
    end subroutine report
end program fortran_binding_fixes_f08
