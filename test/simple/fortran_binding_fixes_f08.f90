! -*- f90 -*-
!
! Copyright (c) 2026      Jeffrey M. Squyres.  All rights reserved.
! Copyright (c) 2026      Triad National Security, LLC. All rights
!                         reserved.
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
! - nonblocking/neighbor collectives and MPI_File_write must use the
!   derived datatype built for a non-contiguous (strided) buffer
! - a derived datatype for a strided section can describe more than
!   INT_MAX elements
! - MPI_Allgatherv_init with MPI_IN_PLACE does not free a datatype it
!   never built
! - persistent collectives keep the derived datatype built for a
!   non-contiguous buffer until the request is freed
! - MPI_Psend_init / MPI_Precv_init reject non-contiguous buffers,
!   except to/from MPI_PROC_NULL
! - attribute get/set report invalid handles and keyvals as errors
! - MPI_Startall with count 0 succeeds; a negative count is MPI_ERR_ARG
! - MPI_Graph_create with nnodes = 0 succeeds
! - a zero-count in-place MPI_Ialltoallw / MPI_Alltoallw_init (mpi_f08
!   and mpif.h) does not store the converted datatype arrays in a
!   request that cannot hold them
! - a failed MPI_Ialltoallw does not use the request it did not return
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
    integer :: j
    integer :: sbuf(2*n)
    integer, allocatable, asynchronous :: rbuf(:)
    integer, asynchronous :: vcounts(2), vdispls(2)
    type(MPI_Request) :: req
    type(MPI_Comm) :: cart
    type(MPI_File) :: fh
    integer :: dims(1)
    logical :: periods(1)
    character(len=64) :: fname
    logical :: subarrays
    character(len=1), allocatable :: hbuf(:)
    integer(kind=MPI_COUNT_KIND) :: hcount
    integer :: hstat
    integer, allocatable :: agv_counts(:), agv_displs(:)
    integer, allocatable, asynchronous :: agv_buf(:)
    type(MPI_Request) :: agv_req
    integer :: agv_k
    integer :: k
    integer :: pbuf(2*n)
    type(MPI_Comm) :: badcomm
    integer(kind=MPI_ADDRESS_KIND) :: aval
    logical :: flag
    type(MPI_Request) :: reqs(1)
    type(MPI_Comm) :: graph
    integer :: gindex(1), gedges(1)
    integer, allocatable :: aw_counts(:), aw_displs(:)
    type(MPI_Datatype), allocatable :: aw_types(:)
    integer, asynchronous :: aw_buf(1)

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

    allocate(rbuf(n * max(nprocs, 2)))
    do i = 1, 2*n
        sbuf(i) = 100*rank + i
    end do

    ! The strided-buffer cases need the descriptor-based (TS 29113)
    ! bindings; without them the compiler passes a contiguous temporary
    ! copy of the section.  Check for that directly rather than relying
    ! on MPI_SUBARRAYS_SUPPORTED.
    subarrays = sections_passed_in_place(sbuf)
    if (subarrays) then
        ! iallgather with a strided send section (elements 1,3,5,7)
        rbuf = -1
        call MPI_Iallgather(sbuf(1:2*n:2), n, MPI_INTEGER, rbuf, n, MPI_INTEGER, &
                            MPI_COMM_WORLD, req)
        call MPI_Wait(req, MPI_STATUS_IGNORE)
        do j = 0, nprocs-1
            do i = 1, n
                if (rbuf(j*n+i) /= 100*j + 2*i-1) then
                    nfail = nfail + 1
                end if
            end do
        end do
        call report('iallgather strided', nfail)

        ! ineighbor_allgather with a strided send section on a periodic ring
        dims(1) = nprocs; periods(1) = .true.
        call MPI_Cart_create(MPI_COMM_WORLD, 1, dims, periods, .false., cart)
        rbuf = -1
        call MPI_Ineighbor_allgather(sbuf(2:2*n:2), n, MPI_INTEGER, rbuf, n, MPI_INTEGER, &
                                     cart, req)
        call MPI_Wait(req, MPI_STATUS_IGNORE)
        j = mod(rank - 1 + nprocs, nprocs)
        do i = 1, n
            if (rbuf(i) /= 100*j + 2*i) nfail = nfail + 1
        end do
        call report('ineighbor_allgather strided', nfail)

        ! ineighbor_allgatherv, same layout; the ring has 2 in-neighbors
        rbuf = -1
        vcounts = n
        vdispls = [0, n]
        call MPI_Ineighbor_allgatherv(sbuf(2:2*n:2), n, MPI_INTEGER, rbuf, &
                                      vcounts, vdispls, MPI_INTEGER, cart, req)
        call MPI_Wait(req, MPI_STATUS_IGNORE)
        j = mod(rank - 1 + nprocs, nprocs)
        do i = 1, n
            if (rbuf(i) /= 100*j + 2*i) nfail = nfail + 1
        end do
        j = mod(rank + 1, nprocs)
        do i = 1, n
            if (rbuf(n+i) /= 100*j + 2*i) nfail = nfail + 1
        end do
        call report('ineighbor_allgatherv strided', nfail)
        call MPI_Comm_free(cart)

        ! file_write with a strided section, read back contiguously
        write(fname, '(A,I0)') 'fortran_binding_fixes_f08.tmp.', rank
        call MPI_File_open(MPI_COMM_SELF, fname, &
                           MPI_MODE_CREATE + MPI_MODE_RDWR + MPI_MODE_DELETE_ON_CLOSE, &
                           MPI_INFO_NULL, fh)
        call MPI_File_write(fh, sbuf(1:2*n:2), n, MPI_INTEGER, MPI_STATUS_IGNORE)
        call MPI_File_seek(fh, 0_MPI_OFFSET_KIND, MPI_SEEK_SET)
        rbuf = -1
        call MPI_File_read(fh, rbuf, n, MPI_INTEGER, MPI_STATUS_IGNORE)
        call MPI_File_close(fh)
        do i = 1, n
            if (rbuf(i) /= 100*rank + 2*i-1) nfail = nfail + 1
        end do
        call report('file_write strided', nfail)

        ! persistent allgather with a strided send section, started twice
        call MPI_Allgather_init(sbuf(1:2*n:2), n, MPI_INTEGER, rbuf, n, MPI_INTEGER, &
                                MPI_COMM_WORLD, MPI_INFO_NULL, req)
        do k = 1, 2
            rbuf = -1
            call MPI_Start(req)
            call MPI_Wait(req, MPI_STATUS_IGNORE)
            do j = 0, nprocs-1
                do i = 1, n
                    if (rbuf(j*n+i) /= 100*j + 2*i-1) nfail = nfail + 1
                end do
            end do
        end do
        call MPI_Request_free(req)
        call report('persistent allgather strided', nfail)

        ! derived datatype for a strided section of more than INT_MAX
        ! elements; MPI_PROC_NULL, so no data moves and the untouched
        ! allocation costs only address space
        hcount = 2147483648_MPI_COUNT_KIND + 2
        allocate(hbuf(2 * hcount), stat=hstat)
        if (0 == hstat) then
            call MPI_Send_init(hbuf(1:2*hcount:2), hcount, MPI_CHARACTER, &
                               MPI_PROC_NULL, 0, MPI_COMM_WORLD, req, ierr)
            if (ierr /= MPI_SUCCESS) then
                nfail = nfail + 1
            else
                call MPI_Request_free(req)
            end if
            deallocate(hbuf)
            call report('large-count strided send_init', nfail)
        else
            call skip('large-count strided send_init (allocation failed)')
        end if
    else
        call skip('strided-buffer tests (array sections are passed as copies)')
    end if

    ! partitioned init: non-contiguous buffer rejected unless MPI_PROC_NULL
    call MPI_Psend_init(sbuf(1:2*n:2), 2, 2_MPI_COUNT_KIND, MPI_INTEGER, &
                        MPI_PROC_NULL, 0, MPI_COMM_WORLD, MPI_INFO_NULL, req, ierr)
    if (ierr /= MPI_SUCCESS) then
        nfail = nfail + 1
    else
        call MPI_Request_free(req)
    end if
    call MPI_Precv_init(pbuf(1:2*n:2), 2, 2_MPI_COUNT_KIND, MPI_INTEGER, &
                        source=MPI_PROC_NULL, tag=0, comm=MPI_COMM_WORLD, &
                        info=MPI_INFO_NULL, request=req, ierror=ierr)
    if (ierr /= MPI_SUCCESS) then
        nfail = nfail + 1
    else
        call MPI_Request_free(req)
    end if
    if (subarrays) then
        call MPI_Psend_init(sbuf(1:2*n:2), 2, 2_MPI_COUNT_KIND, MPI_INTEGER, &
                            0, 0, MPI_COMM_WORLD, MPI_INFO_NULL, req, ierr)
        if (ierr == MPI_SUCCESS) then
            nfail = nfail + 1
            call MPI_Request_free(req)
        else
            call MPI_Error_class(ierr, i)
            if (i /= MPI_ERR_BUFFER) nfail = nfail + 1
        end if
    end if
    call report('psend/precv init', nfail)

    ! get/set attr on an invalid communicator handle and keyval
    badcomm%MPI_VAL = 123456
    call MPI_Comm_get_attr(badcomm, MPI_TAG_UB, aval, flag, ierr)
    call MPI_Error_class(ierr, i)
    if (i /= MPI_ERR_COMM) nfail = nfail + 1
    call MPI_Comm_set_attr(badcomm, MPI_TAG_UB, aval, ierr)
    call MPI_Error_class(ierr, i)
    if (i /= MPI_ERR_COMM) nfail = nfail + 1
    call MPI_Comm_get_attr(MPI_COMM_WORLD, MPI_KEYVAL_INVALID, aval, flag, ierr)
    call MPI_Error_class(ierr, i)
    if (i /= MPI_ERR_KEYVAL) nfail = nfail + 1
    call report('comm get/set attr invalid args', nfail)

    ! persistent allgatherv with MPI_IN_PLACE, started twice
    allocate(agv_counts(nprocs), agv_displs(nprocs), agv_buf(nprocs))
    do i = 1, nprocs
        agv_counts(i) = 1
        agv_displs(i) = i - 1
    end do
    call MPI_Allgatherv_init(MPI_IN_PLACE, 0, MPI_DATATYPE_NULL, agv_buf, agv_counts, &
                             agv_displs, MPI_INTEGER, MPI_COMM_WORLD, MPI_INFO_NULL, &
                             agv_req, ierr)
    if (ierr /= MPI_SUCCESS) then
        nfail = nfail + 1
    else
        do agv_k = 1, 2
            agv_buf = -1
            agv_buf(rank + 1) = 100 * rank + agv_k
            call MPI_Start(agv_req)
            call MPI_Wait(agv_req, MPI_STATUS_IGNORE)
            do i = 1, nprocs
                if (agv_buf(i) /= 100 * (i - 1) + agv_k) nfail = nfail + 1
            end do
        end do
        call MPI_Request_free(agv_req)
    end if
    deallocate(agv_counts, agv_displs, agv_buf)
    call report('allgatherv_init in place', nfail)

    ! startall with count 0 and a negative count
    call MPI_Startall(0, reqs, ierr)
    if (ierr /= MPI_SUCCESS) nfail = nfail + 1
    call MPI_Startall(-1, reqs, ierr)
    call MPI_Error_class(ierr, i)
    if (i /= MPI_ERR_ARG) nfail = nfail + 1
    call report('startall count 0 / -1', nfail)

    ! graph_create with no nodes
    call MPI_Graph_create(MPI_COMM_WORLD, 0, gindex, gedges, .false., graph, ierr)
    if (ierr /= MPI_SUCCESS) nfail = nfail + 1
    call report('graph_create nnodes=0', nfail)

    ! zero-count in-place alltoallw: coll/libnbc returns a request that
    ! cannot hold the converted datatype arrays (ompi_request_empty, or
    ! a persistent no-op request)
    allocate(aw_counts(nprocs), aw_displs(nprocs), aw_types(nprocs))
    aw_counts = 0
    aw_displs = 0
    aw_types = MPI_INTEGER
    call MPI_Ialltoallw(MPI_IN_PLACE, aw_counts, aw_displs, aw_types, aw_buf, &
                        aw_counts, aw_displs, aw_types, MPI_COMM_WORLD, req, ierr)
    if (ierr /= MPI_SUCCESS) then
        nfail = nfail + 1
    else
        call MPI_Wait(req, MPI_STATUS_IGNORE)
    end if
    call MPI_Alltoallw_init(MPI_IN_PLACE, aw_counts, aw_displs, aw_types, aw_buf, &
                            aw_counts, aw_displs, aw_types, MPI_COMM_WORLD, &
                            MPI_INFO_NULL, req, ierr)
    if (ierr /= MPI_SUCCESS) then
        nfail = nfail + 1
    else
        call MPI_Start(req)
        call MPI_Wait(req, MPI_STATUS_IGNORE)
        call MPI_Request_free(req)
    end if
    call alltoallw_init_in_place_mpifh(nfail)
    call report('zero-count in-place alltoallw', nfail)

    ! a failed ialltoallw returns no request, so the binding must not
    ! hand its datatype arrays to one
    aw_counts = 1
    aw_types = MPI_DATATYPE_NULL
    call MPI_Ialltoallw(MPI_IN_PLACE, aw_counts, aw_displs, aw_types, aw_buf, &
                        aw_counts, aw_displs, aw_types, MPI_COMM_WORLD, req, ierr)
    call MPI_Error_class(ierr, i)
    if (i /= MPI_ERR_TYPE) nfail = nfail + 1
    deallocate(aw_counts, aw_displs, aw_types)
    call report('ialltoallw error', nfail)

    call MPI_Finalize()
    if (nfail /= 0) stop 1

contains
    ! True if a strided section reaches the bindings in place, i.e. the
    ! address MPI sees is that of its first element, not of a copy.
    logical function sections_passed_in_place(buf)
        integer, intent(in) :: buf(:)
        integer(kind=MPI_ADDRESS_KIND) :: a_section, a_first
        call MPI_Get_address(buf(1:size(buf):2), a_section)
        call MPI_Get_address(buf(1), a_first)
        sections_passed_in_place = (a_section == a_first)
    end function sections_passed_in_place

    subroutine skip(name)
        character(len=*), intent(in) :: name
        if (rank == 0) then
            print '(A,A)', 'SKIP: ', name
        end if
    end subroutine skip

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

! The mpif.h bindings have their own MPI_ALLTOALLW_INIT wrapper.
subroutine alltoallw_init_in_place_mpifh(nfail)
    implicit none
    include 'mpif.h'
    integer, intent(inout) :: nfail
    integer :: nprocs, req, ierr
    integer, allocatable :: counts(:), displs(:), types(:)
    integer :: buf(1)

    call MPI_Comm_size(MPI_COMM_WORLD, nprocs, ierr)
    allocate(counts(nprocs), displs(nprocs), types(nprocs))
    counts = 0
    displs = 0
    types = MPI_INTEGER
    call MPI_Alltoallw_init(MPI_IN_PLACE, counts, displs, types, buf, counts, &
                            displs, types, MPI_COMM_WORLD, MPI_INFO_NULL, req, ierr)
    if (ierr /= MPI_SUCCESS) then
        nfail = nfail + 1
    else
        call MPI_Start(req, ierr)
        call MPI_Wait(req, MPI_STATUS_IGNORE, ierr)
        call MPI_Request_free(req, ierr)
    end if
    deallocate(counts, displs, types)
end subroutine alltoallw_init_in_place_mpifh
