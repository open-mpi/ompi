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
! Fortran (mpi_f08) unit test for the errors of MPI_Comm_get_attr,
! MPI_Comm_set_attr, MPI_Win_get_attr, MPI_Win_set_attr, MPI_Type_get_attr
! and MPI_Type_set_attr.
!
! These routines are generated from the templates in
! ompi/mpi/fortran/use-mpi-f08/*.c.in, which call the attribute back-end
! directly rather than the C bindings.  The test checks that, as in C:
!
!   - an invalid handle (a null handle or one out of range) is an error of
!     class MPI_ERR_COMM, MPI_ERR_WIN or MPI_ERR_TYPE rather than a crash;
!   - MPI_KEYVAL_INVALID, a freed keyval, a keyval of another kind of
!     object and a predefined keyval are errors of class MPI_ERR_KEYVAL
!     (for these the back-end returns -1 or OMPI_ERR_BAD_PARAM, which are
!     not MPI error codes);
!   - the error code returned by a delete callback that fails when an
!     attribute is replaced is returned by MPI_Comm_set_attr;
!   - every error calls the error handler just once: the handler of the
!     communicator or window, or, for a datatype or an invalid handle,
!     the handler of MPI_COMM_SELF;
!   - the calls that succeed do not call the error handler.
!
! The bindings check for invalid handles only when MPI parameter checking
! is on, as in C; with it off, they dereference the handle.  Those checks
! are skipped when parameter checking is off.
!
! The program is single-process and needs no launcher.  It reports each
! failure with an ERROR line and finishes with "error stop 1" if anything
! failed, so that "make check" sees a non-zero exit status.
!
      module attr_errors_f08_fns
      use mpi_f08
      implicit none
!     Calls of the error handlers, and the last error code they got
      integer :: ncalls = 0, last_code = MPI_SUCCESS
!     Error code returned by delete_fn, or MPI_SUCCESS
      integer :: delete_code = MPI_SUCCESS
      contains

      subroutine comm_handler(comm, error_code)
      type(MPI_Comm) :: comm
      integer :: error_code
      ncalls = ncalls + 1
      last_code = error_code
      end subroutine comm_handler

      subroutine win_handler(win, error_code)
      type(MPI_Win) :: win
      integer :: error_code
      ncalls = ncalls + 1
      last_code = error_code
      end subroutine win_handler

      subroutine delete_fn(comm, comm_keyval, attribute_val, extra_state, &
                           ierror)
      type(MPI_Comm) :: comm
      integer :: comm_keyval, ierror
      integer(kind=MPI_ADDRESS_KIND) :: attribute_val, extra_state
      ierror = delete_code
      end subroutine delete_fn

      end module attr_errors_f08_fns

      program attr_errors_f08
      use mpi_f08
      use attr_errors_f08_fns
      use, intrinsic :: iso_c_binding, only: c_int
      implicit none

      interface
         function ompitest_param_check() bind(C)
         import :: c_int
         integer(c_int) :: ompitest_param_check
         end function ompitest_param_check
      end interface

      type(MPI_Comm) :: comm, bad_comm
      type(MPI_Win) :: win, bad_win
      type(MPI_Datatype) :: dtype, bad_type
      type(MPI_Errhandler) :: comm_eh, win_eh
      integer(kind=MPI_ADDRESS_KIND) :: val
      integer :: ierr, nfail, ckey, wkey, tkey, dkey, key
      integer :: user_class, user_code
      integer :: freed_ckey, freed_wkey, freed_tkey
      integer :: buf(4)
      logical :: flag, param_check

      nfail = 0
      call MPI_Init(ierr)
      if (MPI_SUCCESS /= ierr) then
         print *, "ERROR: MPI_Init returned ", ierr
         error stop 1
      endif
      param_check = 0 /= ompitest_param_check()

!     Errors that are not associated with a communicator or window are
!     raised on MPI_COMM_SELF (on MPI_COMM_WORLD with mpi_compat_mpi3).
      call MPI_Comm_create_errhandler(comm_handler, comm_eh)
      call MPI_Win_create_errhandler(win_handler, win_eh)
      call MPI_Comm_set_errhandler(MPI_COMM_SELF, comm_eh)
      call MPI_Comm_set_errhandler(MPI_COMM_WORLD, comm_eh)

      call MPI_Comm_dup(MPI_COMM_SELF, comm)
      call MPI_Comm_set_errhandler(comm, comm_eh)
      call MPI_Win_create(buf, int(size(buf), MPI_ADDRESS_KIND) * 4, 4, &
                          MPI_INFO_NULL, MPI_COMM_SELF, win)
      call MPI_Win_set_errhandler(win, win_eh)
      call MPI_Type_contiguous(2, MPI_INTEGER, dtype)
      call MPI_Type_commit(dtype)

      call MPI_Comm_create_keyval(MPI_COMM_NULL_COPY_FN, &
                                  MPI_COMM_NULL_DELETE_FN, ckey, &
                                  0_MPI_ADDRESS_KIND)
      call MPI_Win_create_keyval(MPI_WIN_NULL_COPY_FN, &
                                 MPI_WIN_NULL_DELETE_FN, wkey, &
                                 0_MPI_ADDRESS_KIND)
      call MPI_Type_create_keyval(MPI_TYPE_NULL_COPY_FN, &
                                  MPI_TYPE_NULL_DELETE_FN, tkey, &
                                  0_MPI_ADDRESS_KIND)

!     A keyval whose delete callback returns delete_code
      call MPI_Add_error_class(user_class)
      call MPI_Add_error_code(user_class, user_code)
      call MPI_Comm_create_keyval(MPI_COMM_NULL_COPY_FN, delete_fn, dkey, &
                                  0_MPI_ADDRESS_KIND)

!     Keyvals that have been freed, and so no longer exist.  No keyval is
!     created after these, so their numbers are not reused.
      call MPI_Comm_create_keyval(MPI_COMM_NULL_COPY_FN, &
                                  MPI_COMM_NULL_DELETE_FN, freed_ckey, &
                                  0_MPI_ADDRESS_KIND)
      key = freed_ckey
      call MPI_Comm_free_keyval(key)
      call MPI_Win_create_keyval(MPI_WIN_NULL_COPY_FN, &
                                 MPI_WIN_NULL_DELETE_FN, freed_wkey, &
                                 0_MPI_ADDRESS_KIND)
      key = freed_wkey
      call MPI_Win_free_keyval(key)
      call MPI_Type_create_keyval(MPI_TYPE_NULL_COPY_FN, &
                                  MPI_TYPE_NULL_DELETE_FN, freed_tkey, &
                                  0_MPI_ADDRESS_KIND)
      key = freed_tkey
      call MPI_Type_free_keyval(key)

!     Handles that are out of range of the handle tables
      bad_comm%MPI_VAL = 123456
      bad_win%MPI_VAL = 123456
      bad_type%MPI_VAL = 123456

!     ---------------------------------------------------------------
!     Communicators
!     ---------------------------------------------------------------
      call MPI_Comm_set_attr(comm, ckey, 42_MPI_ADDRESS_KIND, ierr)
      call check_ok("MPI_Comm_set_attr")
      val = 0
      call MPI_Comm_get_attr(comm, ckey, val, flag, ierr)
      call check_ok("MPI_Comm_get_attr")
      call check(flag .and. 42 == val, "MPI_Comm_get_attr value")

      if (param_check) then
         call MPI_Comm_get_attr(MPI_COMM_NULL, ckey, val, flag, ierr)
         call check_err(MPI_ERR_COMM, "MPI_Comm_get_attr(MPI_COMM_NULL)")
         call MPI_Comm_set_attr(MPI_COMM_NULL, ckey, val, ierr)
         call check_err(MPI_ERR_COMM, "MPI_Comm_set_attr(MPI_COMM_NULL)")
         call MPI_Comm_get_attr(bad_comm, ckey, val, flag, ierr)
         call check_err(MPI_ERR_COMM, "MPI_Comm_get_attr(bad handle)")
         call MPI_Comm_set_attr(bad_comm, ckey, val, ierr)
         call check_err(MPI_ERR_COMM, "MPI_Comm_set_attr(bad handle)")
      endif

      call MPI_Comm_get_attr(comm, MPI_KEYVAL_INVALID, val, flag, ierr)
      call check_err(MPI_ERR_KEYVAL, &
                     "MPI_Comm_get_attr(MPI_KEYVAL_INVALID)")
      call MPI_Comm_set_attr(comm, MPI_KEYVAL_INVALID, val, ierr)
      call check_err(MPI_ERR_KEYVAL, &
                     "MPI_Comm_set_attr(MPI_KEYVAL_INVALID)")
      call MPI_Comm_get_attr(comm, freed_ckey, val, flag, ierr)
      call check_err(MPI_ERR_KEYVAL, "MPI_Comm_get_attr(freed keyval)")
      call MPI_Comm_set_attr(comm, freed_ckey, val, ierr)
      call check_err(MPI_ERR_KEYVAL, "MPI_Comm_set_attr(freed keyval)")
      call MPI_Comm_set_attr(comm, wkey, val, ierr)
      call check_err(MPI_ERR_KEYVAL, "MPI_Comm_set_attr(window keyval)")
      call MPI_Comm_set_attr(comm, MPI_TAG_UB, val, ierr)
      call check_err(MPI_ERR_KEYVAL, "MPI_Comm_set_attr(MPI_TAG_UB)")

!     Replacing an attribute calls the delete callback on the old value;
!     the error code that it returns is the error of MPI_Comm_set_attr.
      call MPI_Comm_set_attr(comm, dkey, 1_MPI_ADDRESS_KIND, ierr)
      call check_ok("MPI_Comm_set_attr(delete_fn keyval)")
      delete_code = user_code
      call MPI_Comm_set_attr(comm, dkey, 2_MPI_ADDRESS_KIND, ierr)
      call check(user_code == ierr, &
                 "MPI_Comm_set_attr(failing delete_fn): not its code")
      call check_err(user_class, "MPI_Comm_set_attr(failing delete_fn)")
      delete_code = MPI_SUCCESS

!     ---------------------------------------------------------------
!     Windows
!     ---------------------------------------------------------------
      call MPI_Win_set_attr(win, wkey, 43_MPI_ADDRESS_KIND, ierr)
      call check_ok("MPI_Win_set_attr")
      val = 0
      call MPI_Win_get_attr(win, wkey, val, flag, ierr)
      call check_ok("MPI_Win_get_attr")
      call check(flag .and. 43 == val, "MPI_Win_get_attr value")

      if (param_check) then
         call MPI_Win_get_attr(MPI_WIN_NULL, wkey, val, flag, ierr)
         call check_err(MPI_ERR_WIN, "MPI_Win_get_attr(MPI_WIN_NULL)")
         call MPI_Win_set_attr(MPI_WIN_NULL, wkey, val, ierr)
         call check_err(MPI_ERR_WIN, "MPI_Win_set_attr(MPI_WIN_NULL)")
         call MPI_Win_get_attr(bad_win, wkey, val, flag, ierr)
         call check_err(MPI_ERR_WIN, "MPI_Win_get_attr(bad handle)")
         call MPI_Win_set_attr(bad_win, wkey, val, ierr)
         call check_err(MPI_ERR_WIN, "MPI_Win_set_attr(bad handle)")
      endif

      call MPI_Win_get_attr(win, MPI_KEYVAL_INVALID, val, flag, ierr)
      call check_err(MPI_ERR_KEYVAL, "MPI_Win_get_attr(MPI_KEYVAL_INVALID)")
      call MPI_Win_set_attr(win, MPI_KEYVAL_INVALID, val, ierr)
      call check_err(MPI_ERR_KEYVAL, "MPI_Win_set_attr(MPI_KEYVAL_INVALID)")
      call MPI_Win_get_attr(win, freed_wkey, val, flag, ierr)
      call check_err(MPI_ERR_KEYVAL, "MPI_Win_get_attr(freed keyval)")
      call MPI_Win_set_attr(win, freed_wkey, val, ierr)
      call check_err(MPI_ERR_KEYVAL, "MPI_Win_set_attr(freed keyval)")
      call MPI_Win_set_attr(win, ckey, val, ierr)
      call check_err(MPI_ERR_KEYVAL, "MPI_Win_set_attr(comm keyval)")
      call MPI_Win_set_attr(win, MPI_WIN_BASE, val, ierr)
      call check_err(MPI_ERR_KEYVAL, "MPI_Win_set_attr(MPI_WIN_BASE)")

!     ---------------------------------------------------------------
!     Datatypes
!     ---------------------------------------------------------------
      call MPI_Type_set_attr(dtype, tkey, 44_MPI_ADDRESS_KIND, ierr)
      call check_ok("MPI_Type_set_attr")
      val = 0
      call MPI_Type_get_attr(dtype, tkey, val, flag, ierr)
      call check_ok("MPI_Type_get_attr")
      call check(flag .and. 44 == val, "MPI_Type_get_attr value")

      if (param_check) then
         call MPI_Type_get_attr(MPI_DATATYPE_NULL, tkey, val, flag, ierr)
         call check_err(MPI_ERR_TYPE, "MPI_Type_get_attr(MPI_DATATYPE_NULL)")
         call MPI_Type_set_attr(MPI_DATATYPE_NULL, tkey, val, ierr)
         call check_err(MPI_ERR_TYPE, "MPI_Type_set_attr(MPI_DATATYPE_NULL)")
         call MPI_Type_get_attr(bad_type, tkey, val, flag, ierr)
         call check_err(MPI_ERR_TYPE, "MPI_Type_get_attr(bad handle)")
         call MPI_Type_set_attr(bad_type, tkey, val, ierr)
         call check_err(MPI_ERR_TYPE, "MPI_Type_set_attr(bad handle)")
      endif

      call MPI_Type_get_attr(dtype, MPI_KEYVAL_INVALID, val, flag, ierr)
      call check_err(MPI_ERR_KEYVAL, &
                     "MPI_Type_get_attr(MPI_KEYVAL_INVALID)")
      call MPI_Type_set_attr(dtype, MPI_KEYVAL_INVALID, val, ierr)
      call check_err(MPI_ERR_KEYVAL, &
                     "MPI_Type_set_attr(MPI_KEYVAL_INVALID)")
      call MPI_Type_get_attr(dtype, freed_tkey, val, flag, ierr)
      call check_err(MPI_ERR_KEYVAL, "MPI_Type_get_attr(freed keyval)")
      call MPI_Type_set_attr(dtype, freed_tkey, val, ierr)
      call check_err(MPI_ERR_KEYVAL, "MPI_Type_set_attr(freed keyval)")
      call MPI_Type_set_attr(dtype, ckey, val, ierr)
      call check_err(MPI_ERR_KEYVAL, "MPI_Type_set_attr(comm keyval)")

!     ---------------------------------------------------------------
!     Clean up.  The handlers are still set, so an error here is
!     counted too.
!     ---------------------------------------------------------------
      call MPI_Type_free(dtype, ierr)
      call check_ok("MPI_Type_free")
      call MPI_Win_free(win, ierr)
      call check_ok("MPI_Win_free")
      call MPI_Comm_free(comm, ierr)
      call check_ok("MPI_Comm_free")
      call MPI_Comm_free_keyval(ckey)
      call MPI_Comm_free_keyval(dkey)
      call MPI_Win_free_keyval(wkey)
      call MPI_Type_free_keyval(tkey)
      call MPI_Comm_set_errhandler(MPI_COMM_SELF, MPI_ERRORS_RETURN)
      call MPI_Comm_set_errhandler(MPI_COMM_WORLD, MPI_ERRORS_RETURN)
      call MPI_Errhandler_free(comm_eh)
      call MPI_Errhandler_free(win_eh)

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

!     The call succeeded without calling an error handler.
      subroutine check_ok(what)
      character(len=*), intent(in) :: what
      call check(MPI_SUCCESS == ierr, what)
      call check(0 == ncalls, what // ": error handler called")
      ncalls = 0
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
      call check(1 == ncalls, what // ": error handler not called once")
      call check(ierr == last_code, &
                 what // ": error handler got another code")
      ncalls = 0
      last_code = MPI_SUCCESS
      end subroutine check_err

      end program attr_errors_f08
