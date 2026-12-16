! -*- f90 -*-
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
! Routines through which Open MPI calls the mpi_f08 user callbacks that
! have TYPE(C_PTR), VALUE dummy arguments: MPI_User_function{_c} and
! MPI_Datarep_conversion_function{_c}.
!
! These interfaces are not BIND(C), and for a procedure that is not
! BIND(C) the Fortran standard does not say how a VALUE argument is
! passed.  gfortran passes the value itself, but other compilers do not:
! by default, ifx passes the address of a copy.  So C cannot call these
! callbacks directly.  Each routine here is BIND(C), so C can call it,
! and calls the callback from Fortran, so the compiler passes the
! arguments the way the callback, built by the same compiler, expects.
!
! The callback is passed in as the C_FUNPTR that the binding got from
! C_FUNLOC.

#include "ompi/mpi/fortran/configure-fortran-output.h"

subroutine ompi_f08_op_invoke(user_fn, invec, inoutvec, len, datatype) &
        BIND(C, name="ompi_f08_op_invoke")
    use, intrinsic :: iso_c_binding, only : c_funptr, c_ptr, c_f_procpointer
    use :: mpi_f08_types, only : MPI_Datatype
    use :: mpi_f08_interfaces_callbacks, only : MPI_User_function
    implicit none
    type(c_funptr), value :: user_fn
    type(c_ptr), value :: invec, inoutvec
    integer :: len
    type(MPI_Datatype) :: datatype
    procedure(MPI_User_function), pointer :: fn

    call c_f_procpointer(user_fn, fn)
    call fn(invec, inoutvec, len, datatype)
end subroutine ompi_f08_op_invoke

subroutine ompi_f08_op_invoke_c(user_fn, invec, inoutvec, len, datatype) &
        BIND(C, name="ompi_f08_op_invoke_c")
    use, intrinsic :: iso_c_binding, only : c_funptr, c_ptr, c_f_procpointer
    use :: mpi_f08_types, only : MPI_Datatype, MPI_COUNT_KIND
    use :: mpi_f08_interfaces_callbacks, only : MPI_User_function_c
    implicit none
    type(c_funptr), value :: user_fn
    type(c_ptr), value :: invec, inoutvec
    integer(kind=MPI_COUNT_KIND) :: len
    type(MPI_Datatype) :: datatype
    procedure(MPI_User_function_c), pointer :: fn

    call c_f_procpointer(user_fn, fn)
    call fn(invec, inoutvec, len, datatype)
end subroutine ompi_f08_op_invoke_c

subroutine ompi_f08_datarep_invoke(conversion_fn, userbuf, datatype, &
                                   count, filebuf, position, &
                                   extra_state, ierror) &
        BIND(C, name="ompi_f08_datarep_invoke")
    use, intrinsic :: iso_c_binding, only : c_funptr, c_ptr, c_f_procpointer
    use :: mpi_f08_types, only : MPI_Datatype, MPI_OFFSET_KIND, &
                                 MPI_ADDRESS_KIND
    use :: mpi_f08_interfaces_callbacks, only : &
           MPI_Datarep_conversion_function
    implicit none
    type(c_funptr), value :: conversion_fn
    type(c_ptr), value :: userbuf, filebuf
    type(MPI_Datatype) :: datatype
    integer :: count, ierror
    integer(kind=MPI_OFFSET_KIND) :: position
    integer(kind=MPI_ADDRESS_KIND) :: extra_state
    procedure(MPI_Datarep_conversion_function), pointer :: fn

    call c_f_procpointer(conversion_fn, fn)
    call fn(userbuf, datatype, count, filebuf, position, extra_state, ierror)
end subroutine ompi_f08_datarep_invoke

subroutine ompi_f08_datarep_invoke_c(conversion_fn, userbuf, datatype, &
                                     count, filebuf, position, &
                                     extra_state, ierror) &
        BIND(C, name="ompi_f08_datarep_invoke_c")
    use, intrinsic :: iso_c_binding, only : c_funptr, c_ptr, c_f_procpointer
    use :: mpi_f08_types, only : MPI_Datatype, MPI_COUNT_KIND, &
                                 MPI_OFFSET_KIND, MPI_ADDRESS_KIND
    use :: mpi_f08_interfaces_callbacks, only : &
           MPI_Datarep_conversion_function_c
    implicit none
    type(c_funptr), value :: conversion_fn
    type(c_ptr), value :: userbuf, filebuf
    type(MPI_Datatype) :: datatype
    integer(kind=MPI_COUNT_KIND) :: count
    integer(kind=MPI_OFFSET_KIND) :: position
    integer(kind=MPI_ADDRESS_KIND) :: extra_state
    integer :: ierror
    procedure(MPI_Datarep_conversion_function_c), pointer :: fn

    call c_f_procpointer(conversion_fn, fn)
    call fn(userbuf, datatype, count, filebuf, position, extra_state, ierror)
end subroutine ompi_f08_datarep_invoke_c
