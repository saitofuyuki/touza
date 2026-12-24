!!!_! ppp_comm.F90 - TOUZA/ppp communication
! Maintainer: SAITO Fuyuki
! Created: Mar 2 2022
#define TIME_STAMP 'Time-stamp: <2026/09/04 12:06:59 fuyuki ppp_comm.F90>'
!!!_! MANIFESTO
!
! Copyright (C) 2022-2026
!           Japan Agency for Marine-Earth Science and Technology
!
!!!_* macros
#ifndef   TEST_PPP_COMM
#  define TEST_PPP_COMM 0
#endif
!!!_@ TOUZA_Ppp_comm - MPI collective communication manager
module TOUZA_Ppp_comm
  use MPI
  use iso_fortran_env, only: int32, int64
!!!_ + default
  implicit none
  private
    ! use TOUZA_Ppp_comm,only: KTGT=>KDBL, KMTGT=>MTDBL
    ! use TOUZA_Ppp_comm,only: choice
    ! use TOUZA_Ppp_comm,only: remask_error
!!!_ + parameters
  integer,public,parameter :: KIDX=int64
  integer,public,parameter :: KTGT=8
  integer,public,parameter :: KMTGT=MPI_REAL8
  integer,public,parameter :: ERR_NOT_IMPLEMENTED = -1
  integer,public,parameter :: ERR_OUT_OF_RANGE = -2
! A context owns an isolated communicator and two independent communication buffers.
! Create/free collectively, before MPI_Finalize. Do not copy a live context or use
! it concurrently. The parent communicator must remain valid until context_free.
  type, public :: ppp_context
     private
     integer :: comm=MPI_COMM_NULL, parent=MPI_COMM_NULL
     integer :: rank=-1, nrank=0
     real(KTGT), allocatable :: send_work(:), recv_work(:)
  end type ppp_context
  public :: ppp_context_create, ppp_context_free
!!!_ + interfaces
  interface ppp_reduce_sum
     module procedure :: ppp_reduce_sum_i32, ppp_reduce_sum_i64
  end interface ppp_reduce_sum
  interface ppp_prefix_sum
     module procedure :: ppp_prefix_sum_i32, ppp_prefix_sum_i64
  end interface ppp_prefix_sum
  public :: ppp_prefix_sum
  interface choice
     module procedure :: choice_m
  end interface choice
!!!_ + interfaces
  public :: ppp_reduce_sum
!!!_ + common interfaces
contains
!!!_ + isolated communication context
  subroutine mpi_check(ierr, comm)
    integer, intent(in) :: ierr, comm
    integer :: abort_error
    if (ierr.eq.MPI_SUCCESS) return
    call MPI_Abort(comm, ierr, abort_error)
    stop 1
  end subroutine mpi_check

  subroutine reserve_work(context, n)
    type(ppp_context), intent(inout) :: context
    integer, intent(in) :: n
    integer :: stat
    if (allocated(context%send_work)) then
       if (size(context%send_work).ge.max(n,1)) return
       deallocate(context%send_work, context%recv_work)
    endif
    allocate(context%send_work(0:max(n,1)-1), context%recv_work(0:max(n,1)-1), stat=stat)
    if (stat.ne.0) call mpi_check(ERR_OUT_OF_RANGE, context%comm)
  end subroutine reserve_work

  subroutine ppp_context_create(ierr, context, icomm, n)
    integer, intent(out) :: ierr
    type(ppp_context), intent(inout) :: context
    integer, intent(in) :: icomm
    integer, intent(in), optional :: n ! Optional initial buffer capacity; outside timed regions.
    ierr = ERR_OUT_OF_RANGE
    if (context%comm.ne.MPI_COMM_NULL.or.icomm.eq.MPI_COMM_NULL) return
    if (present(n)) then
       if (n.lt.0) return
    endif
    call MPI_Comm_dup(icomm, context%comm, ierr)
    call mpi_check(ierr, icomm)
    context%parent = icomm
    call MPI_Comm_rank(context%comm, context%rank, ierr)
    call mpi_check(ierr, context%comm)
    call MPI_Comm_size(context%comm, context%nrank, ierr)
    call mpi_check(ierr, context%comm)
    if (present(n)) call reserve_work(context, n)
  end subroutine ppp_context_create

  subroutine ppp_context_free(ierr, context)
    integer, intent(out) :: ierr
    type(ppp_context), intent(inout) :: context
    ierr = MPI_SUCCESS
    if (context%comm.ne.MPI_COMM_NULL) then
       call MPI_Comm_free(context%comm, ierr)
       call mpi_check(ierr, context%parent)
    endif
    if (allocated(context%send_work)) deallocate(context%send_work)
    if (allocated(context%recv_work)) deallocate(context%recv_work)
    context%parent = MPI_COMM_NULL
    context%rank = -1
    context%nrank = 0
  end subroutine ppp_context_free

!!!_ + public entry points
! ofs is a nonnegative, monotone prefix sum starting at zero, identical on all
! ranks. n/root/communicator and use of context must agree collectively.
! The fixed global pairwise tree is independent of the contiguous partition.
! Do not use reassociation/fast-math if bitwise reproducibility is required.
  subroutine ppp_reduce_sum_i32(ierr, xo, buf, ofs, xi, n, icomm, irank, nrank, iking, context)
    integer, intent(out) :: ierr
    integer, intent(in) :: n, icomm, irank, nrank
    integer, intent(in), optional :: iking
    real(KTGT), intent(inout) :: xo(0:*)
    real(KTGT), intent(out) :: buf(0:n-1,0:*)
    integer(int32), intent(inout) :: ofs(0:*)
    real(KTGT), intent(in) :: xi(0:n-1,0:*)
    type(ppp_context), asynchronous, intent(inout), optional :: context
    integer(KIDX) :: wide_ofs(0:max(nrank,0))
    ierr = ERR_OUT_OF_RANGE
    if (nrank.le.0) return
    wide_ofs = int(ofs(0:nrank),KIDX)
    call ppp_reduce_sum_i64(ierr, xo, buf, wide_ofs, xi, n, icomm, irank, nrank, iking, context)
    ofs(0:nrank) = int(wide_ofs,int32)
  end subroutine ppp_reduce_sum_i32

  subroutine ppp_reduce_sum_i64(ierr, xo, buf, ofs, xi, n, icomm, irank, nrank, iking, context)
    integer, intent(out) :: ierr
    integer, intent(in) :: n, icomm, irank, nrank
    integer, intent(in), optional :: iking
    real(KTGT), intent(inout) :: xo(0:*)
    real(KTGT), intent(out) :: buf(0:n-1,0:*)
    integer(KIDX), intent(inout) :: ofs(0:*)
    real(KTGT), intent(in) :: xi(0:n-1,0:*)
    type(ppp_context), asynchronous, intent(inout), optional :: context
    type(ppp_context), asynchronous :: temporary
    integer :: r, free_error
    ierr = ERR_OUT_OF_RANGE
    if (n.lt.0.or.nrank.le.0.or.irank.lt.0.or.irank.ge.nrank) return
    if (present(iking)) then
       if (iking.ge.nrank) return
    endif
    if (ofs(0).ne.0) return
    do r=0,nrank-1
       if (ofs(r+1).lt.ofs(r)) return
    enddo
    if (present(context)) then
       if (context%comm.eq.MPI_COMM_NULL.or.context%parent.ne.icomm) return
       if (context%rank.ne.irank.or.context%nrank.ne.nrank) return
       call reserve_work(context, n)
       call reduce_private(ierr, xo, buf, ofs, xi, n, context%comm, irank, nrank, iking, &
            context%send_work, context%recv_work)
    else
       call ppp_context_create(ierr, temporary, icomm, n)
       if (ierr.ne.MPI_SUCCESS) return
       if (temporary%rank.ne.irank.or.temporary%nrank.ne.nrank) then
          ierr = ERR_OUT_OF_RANGE
       else
          call reduce_private(ierr, xo, buf, ofs, xi, n, temporary%comm, irank, nrank, iking, &
               temporary%send_work, temporary%recv_work)
       endif
       call ppp_context_free(free_error, temporary)
    endif
  end subroutine ppp_reduce_sum_i64

! Per-element prefixes of the global sequence, partitioned contiguously by ofs.
! Each inclusive prefix uses the same pairwise tree as ppp_reduce_sum on that
! prefix. Exclusive (default) shifts inclusive by one, with global element 0 = +0.
! n, ofs, inclusive and context usage must agree collectively. xi and xo must
! not overlap. ofs/xi are preserved. Avoid reassociation/fast-math.
  subroutine ppp_prefix_sum_i32(ierr, xo, ofs, xi, n, icomm, irank, nrank, inclusive, context)
    integer, intent(out) :: ierr
    integer, intent(in) :: n, icomm, irank, nrank
    integer(int32), intent(in) :: ofs(0:*)
    real(KTGT), intent(inout) :: xo(0:n-1,0:*)
    real(KTGT), intent(in) :: xi(0:n-1,0:*)
    logical, intent(in), optional :: inclusive
    type(ppp_context), asynchronous, intent(inout), optional :: context
    integer(KIDX) :: wide_ofs(0:max(nrank,0))
    ierr = ERR_OUT_OF_RANGE
    if (nrank.le.0) return
    wide_ofs = int(ofs(0:nrank),KIDX)
    call ppp_prefix_sum_i64(ierr, xo, wide_ofs, xi, n, icomm, irank, nrank, inclusive, context)
  end subroutine ppp_prefix_sum_i32

  subroutine ppp_prefix_sum_i64(ierr, xo, ofs, xi, n, icomm, irank, nrank, inclusive, context)
    integer, intent(out) :: ierr
    integer, intent(in) :: n, icomm, irank, nrank
    integer(KIDX), intent(in) :: ofs(0:*)
    real(KTGT), intent(inout) :: xo(0:n-1,0:*)
    real(KTGT), intent(in) :: xi(0:n-1,0:*)
    logical, intent(in), optional :: inclusive
    type(ppp_context), asynchronous, intent(inout), optional :: context
    type(ppp_context), asynchronous :: temporary
    integer :: r, free_error
    logical :: incl
    ierr = ERR_OUT_OF_RANGE
    if (n.lt.0.or.nrank.le.0.or.irank.lt.0.or.irank.ge.nrank) return
    if (ofs(0).ne.0) return
    do r=0,nrank-1
       if (ofs(r+1).lt.ofs(r)) return
    enddo
    incl = .false.
    if (present(inclusive)) incl = inclusive
    if (present(context)) then
       if (context%comm.eq.MPI_COMM_NULL.or.context%parent.ne.icomm) return
       if (context%rank.ne.irank.or.context%nrank.ne.nrank) return
       call reserve_work(context, n)
       call prefix_private(ierr, xo, ofs, xi, n, context%comm, irank, nrank, incl, &
            context%send_work, context%recv_work)
    else
       call ppp_context_create(ierr, temporary, icomm, n)
       if (ierr.ne.MPI_SUCCESS) return
       if (temporary%rank.ne.irank.or.temporary%nrank.ne.nrank) then
          ierr = ERR_OUT_OF_RANGE
       else
          call prefix_private(ierr, xo, ofs, xi, n, temporary%comm, irank, nrank, incl, &
               temporary%send_work, temporary%recv_work)
       endif
       call ppp_context_free(free_error, temporary)
    endif
  end subroutine ppp_prefix_sum_i64

  integer function prefix_owner(ofs, nrank, g) result(owner)
    integer, intent(in) :: nrank
    integer(KIDX), intent(in) :: ofs(0:*), g
    integer :: lo, hi, mid
    lo = 0
    hi = nrank-1
    do while (lo.lt.hi)
       mid = lo+(hi-lo)/2
       if (ofs(mid+1).le.g) then
          lo = mid+1
       else
          hi = mid
       endif
    enddo
    owner = lo
  end function prefix_owner

  subroutine prefix_private(ierr, xo, ofs, xi, n, icomm, irank, nrank, incl, send_work, recv_work)
    integer, intent(out) :: ierr
    integer, intent(in) :: n, icomm, irank, nrank
    logical, intent(in) :: incl
    integer(KIDX), intent(in) :: ofs(0:*)
    real(KTGT), intent(inout) :: xo(0:n-1,0:*)
    real(KTGT), intent(in) :: xi(0:n-1,0:*)
    real(KTGT), asynchronous, contiguous, intent(inout) :: send_work(0:), recv_work(0:)
    integer(KIDX) :: b, e, m, t, d, g, boundary, width, j
    integer :: level, peer, count, requests(nrank)
    logical :: receiving, sending
    integer, parameter :: tag_prefix=2, tag_shift=3

    ierr = MPI_SUCCESS
    b = ofs(irank); e = ofs(irank+1); m = e-b; t = ofs(nrank)
    if (m.eq.0) return
    if (n.gt.0) xo(:,0:m-1) = xi(:,0:m-1)
    d = 1_KIDX
    level = 0
    do while (d.lt.t)
       ! Sklansky stage: every right-half prefix adds the completed left half.
       ! Only a leading partial right half needs a remote value. If this rank
       ! owns a left-half endpoint, all remote consumers use that same value.
       count = 0
       receiving = btest(b,level)
       sending = .false.
       if (receiving) then
          boundary = b-mod(b,d)-1
          peer = prefix_owner(ofs,nrank,boundary)
          count = count+1
          call MPI_Irecv(recv_work(0:n-1),n,KMTGT,peer,tag_prefix,icomm,requests(count),ierr)
          call mpi_check(ierr,icomm)
       endif
       if (e.lt.t.and.btest(e,level)) then
          boundary = e-mod(e,d)-1
          if (boundary.ge.b) then
             if (n.gt.0) send_work(0:n-1) = xo(:,boundary-b)
             do peer=irank+1,nrank-1
                if (ofs(peer)/d.ne.e/d) exit
                if (ofs(peer+1).eq.ofs(peer)) cycle
                sending = .true.
                count = count+1
                call MPI_Isend(send_work(0:n-1),n,KMTGT,peer,tag_prefix,icomm,requests(count),ierr)
                call mpi_check(ierr,icomm)
             enddo
          endif
       endif
       ! Post all receives/sends before waiting (also safe for rendezvous MPI).
       call MPI_Waitall(count,requests,MPI_STATUSES_IGNORE,ierr)
       call mpi_check(ierr,icomm)
       if (.not.MPI_ASYNC_PROTECTS_NONBLOCKING) then
          if (receiving) call MPI_F_SYNC_REG(recv_work)
          if (sending) call MPI_F_SYNC_REG(send_work)
       endif
       if (n.gt.0) then
          g = b
          do while (g.lt.e)
             width = min(d-mod(g,d),e-g)
             if (btest(g,level)) then
                boundary = g-mod(g,d)-1
                if (boundary.lt.b) then
                   do j=g-b,g-b+width-1
                      xo(:,j) = recv_work(0:n-1)+xo(:,j)
                   enddo
                else
                   send_work(0:n-1) = xo(:,boundary-b)
                   do j=g-b,g-b+width-1
                      xo(:,j) = send_work(0:n-1)+xo(:,j)
                   enddo
                endif
             endif
             g = g+width
          enddo
       endif
       ! No 2*d or padded endpoint arithmetic: safe even for INT64_MAX terms.
       if (d.gt.t/2) exit
       d = d*2
       level = level+1
    enddo
    if (incl) return

    ! Shift the inclusive results by one global element, skipping empty ranks.
    count = 0
    receiving = b.gt.0
    sending = e.lt.t
    if (receiving) then
       peer = prefix_owner(ofs,nrank,b-1)
       count = count+1
       call MPI_Irecv(recv_work(0:n-1),n,KMTGT,peer,tag_shift,icomm,requests(count),ierr)
       call mpi_check(ierr,icomm)
    else
       recv_work(0:n-1) = 0.0_KTGT
    endif
    if (sending) then
       if (n.gt.0) send_work(0:n-1) = xo(:,m-1)
       peer = prefix_owner(ofs,nrank,e)
       count = count+1
       call MPI_Isend(send_work(0:n-1),n,KMTGT,peer,tag_shift,icomm,requests(count),ierr)
       call mpi_check(ierr,icomm)
    endif
    call MPI_Waitall(count,requests,MPI_STATUSES_IGNORE,ierr)
    call mpi_check(ierr,icomm)
    if (.not.MPI_ASYNC_PROTECTS_NONBLOCKING) then
       if (receiving) call MPI_F_SYNC_REG(recv_work)
       if (sending) call MPI_F_SYNC_REG(send_work)
    endif
    if (n.gt.0) then
       do j=m-1,1_KIDX,-1_KIDX
          xo(:,j) = xo(:,j-1)
       enddo
       xo(:,0) = recv_work(0:n-1)
    endif
  end subroutine prefix_private

!!!_ + reduce
!!!_  & ppp_reduce_sum - order-proof sum
  subroutine reduce_private &
       & (ierr, xo, buf,   ofs, &
       &  xi,   n,  icomm, irank, nrank, iking, send_work, recv_work)
    implicit none
    integer,        intent(out)         :: ierr
    real(kind=KTGT),intent(inout)       :: xo(0:*)          ! [0:n-1] (intentionally INOUT for non-touch case)
    real(kind=KTGT),intent(out)         :: buf(0:n-1, 0:*)  ! [0:n-1, 0:m+1] computational workspace
    integer(KIDX),  intent(inout)       :: ofs(0:*)         ! {.... m .... }
    real(kind=KTGT),intent(in)          :: xi(0:n-1, 0:*)   ! [0:n-1, 0:m-1]
    integer,        intent(in)          :: n                ! target array length
    integer,        intent(in)          :: irank
    integer,        intent(in)          :: nrank
    integer,        intent(in)          :: icomm
    integer,        intent(in),optional :: iking    ! broadcast if not present or negative

    real(KTGT), asynchronous, contiguous, intent(inout) :: send_work(0:), recv_work(0:)

    ! [Note]
    !  - <iking> must be identical among the ranks
    !  - <ofs> must be identical initially among the ranks, to be modified in the procedure
    !  - Any MPI error call MPI_Abort.  Other errors are left for user controls

    integer jsw
    integer(KIDX) b, e, t, c, jg, jl
    integer(KIDX) d, s
    integer irr, irs, jrprim, iktmp

    integer jerrs, jerrr
    integer ireqs, ireqr
    integer istts(MPI_STATUS_SIZE), isttr(MPI_STATUS_SIZE)
    integer tag

    logical bsend
    integer krecv
    integer,parameter :: sw_skip = 0
    integer,parameter :: sw_recv = 1
    integer,parameter :: sw_copy = 2

    integer,parameter :: tag_reduce = 0
    integer,parameter :: tag_result = 1

    ! buf keeps the two alternating computational blocks. send_work and
    ! recv_work are separate contiguous variables, untouched until MPI_Wait.
    ! ASYNCHRONOUS plus MPI_F_SYNC_REG (when required by the MPI binding)
    ! protects compiler ordering without communicating temporary array copies.

#define __REDUCE(A,B) (A) + (B)

    ierr = 0
    iktmp = choice(-1, iking)
    if (iktmp.ge.nrank) then
       ierr = ERR_OUT_OF_RANGE
       return
    endif
    t = ofs(nrank)
    if (t.eq.0) then
       if (iktmp.lt.0) then
          xo(0:n-1) = 0.0_KTGT
       else if (iktmp.eq.irank) then
          xo(0:n-1) = 0.0_KTGT
       endif
       return
    endif
    ! search primary rank to have element 0
    do jrprim = 0, nrank - 1
       if (ofs(jrprim+1) - ofs(jrprim).gt.0) exit
    enddo
    b = ofs(irank)
    e = ofs(irank + 1)
    c = (e - b) / 2_KIDX + mod(e - b, 2_KIDX)
    ! initial
    jsw = 0
    if (e.gt.b) then
       ! send-left check
       if (mod(b, 2_KIDX).eq.0) then
          bsend = .false.
       else
          bsend = .true.
          irr = rank_search(ofs, irank, -1)
          tag = tag_reduce
          send_work(0:n-1) = xi(0:n-1, 0)
          call MPI_Isend(send_work(0:n-1), n, KMTGT, irr, tag, icomm, ireqs, jerrs)
          call mpi_check(jerrs, icomm)
          b = b + 1
       endif
       ! recieve-right check
       if (mod(e, 2_KIDX).eq.0) then
          krecv = sw_skip
       else
          if (e.eq.t) then
             krecv = sw_copy
          else
             krecv = sw_recv
             irs = rank_search(ofs, irank, +1)
             tag = tag_reduce
             call MPI_Irecv(recv_work(0:n-1), n, KMTGT, irs, tag, icomm, ireqr, jerrr)
             call mpi_check(jerrr, icomm)
          endif
          e = e - 1
       endif
       s = 0
       d = 0
       if (n.gt.0) then
          do jg = b, e - 1, 2_KIDX
          jl = jg - ofs(irank)
          buf(0:n-1, d + jl / 2) = __REDUCE(xi(0:n-1, s + jl), xi(0:n-1, s + jl + 1))
          enddo
       endif
       if (bsend) then
          call MPI_Wait(ireqs, istts, jerrs)
          call mpi_check(jerrs, icomm)
          if (.not.MPI_ASYNC_PROTECTS_NONBLOCKING) call MPI_F_SYNC_REG(send_work)
          if (ierr.eq.0) ierr = jerrs
       endif
       if (krecv.eq.sw_recv) then
          if (jerrr.eq.0) then
             call MPI_Wait(ireqr, isttr, jerrr)
             call mpi_check(jerrr, icomm)
             if (.not.MPI_ASYNC_PROTECTS_NONBLOCKING) call MPI_F_SYNC_REG(recv_work)
             if (jerrr.eq.0) then
                jl = e - ofs(irank)
                buf(0:n-1, d + jl / 2) = __REDUCE(xi(0:n-1, s + jl), recv_work(0:n-1))
             endif
          endif
          if (ierr.eq.0) ierr = jerrr
       else if (krecv.eq.sw_copy) then
          jl = e - ofs(irank)
          buf(0:n-1, d + jl / 2) = xi(0:n-1, s + jl)
       endif
       s = c * jsw
       ofs(0:nrank) = ofs(0:nrank) / 2_KIDX + mod(ofs(0:nrank), 2_KIDX)
    endif
    do
       if (ierr.ne.0) exit
       b = ofs(irank)
       e = ofs(irank + 1)
       if (e.eq.b) exit
       t = ofs(nrank)
       if (t.eq.1) exit
       ! send-left check
       ! s set at previous turn
       d = c * (1 - jsw)
       if (mod(b, 2_KIDX).eq.0) then
          bsend = .false.
       else
          bsend = .true.
          irr = rank_search(ofs, irank, -1)
          tag = tag_reduce
          send_work(0:n-1) = buf(0:n-1, s)
          call MPI_Isend(send_work(0:n-1), n, KMTGT, irr, tag, icomm, ireqs, jerrs)
          call mpi_check(jerrs, icomm)
          b = b + 1
       endif
       ! recieve-right check
       if (mod(e, 2_KIDX).eq.0) then
          krecv = sw_skip
       else
          if (e.eq.t) then
             krecv = sw_copy
          else
             krecv = sw_recv
             irs = rank_search(ofs, irank, +1)
             tag = tag_reduce
             call MPI_Irecv(recv_work(0:n-1), n, KMTGT, irs, tag, icomm, ireqr, jerrr)
             call mpi_check(jerrr, icomm)
          endif
          e = e - 1
       endif
       if (n.gt.0) then
          do jg = b, e - 1, 2_KIDX
          jl = jg - ofs(irank)
          buf(0:n-1, d + jl / 2) = __REDUCE(buf(0:n-1, s + jl), buf(0:n-1, s + jl + 1))
          enddo
       endif
       if (bsend) then
          call MPI_Wait(ireqs, istts, jerrs)
          call mpi_check(jerrs, icomm)
          if (.not.MPI_ASYNC_PROTECTS_NONBLOCKING) call MPI_F_SYNC_REG(send_work)
          if (ierr.eq.0) ierr = jerrs
       endif
       if (krecv.eq.sw_recv) then
          if (jerrr.eq.0) then
             call MPI_Wait(ireqr, isttr, jerrr)
             call mpi_check(jerrr, icomm)
             if (.not.MPI_ASYNC_PROTECTS_NONBLOCKING) call MPI_F_SYNC_REG(recv_work)
             if (jerrr.eq.0) then
                jl = e - ofs(irank)
                buf(0:n-1, d + jl / 2) = __REDUCE(buf(0:n-1, s + jl), recv_work(0:n-1))
             endif
          endif
          if (ierr.eq.0) ierr = jerrr
       else if (krecv.eq.sw_copy) then
          jl = e - ofs(irank)
          buf(0:n-1, d + jl / 2) = buf(0:n-1, s + jl)
       endif
       jsw = 1 - jsw
       s = d
       ofs(0:nrank) = ofs(0:nrank) / 2_KIDX + mod(ofs(0:nrank), 2_KIDX)
    enddo
    if (ierr.eq.0) then
       s = jsw * c
       if (iktmp.ge.0) then
          if (iktmp.eq.jrprim) then
             if (irank.eq.jrprim) xo(0:n-1) = buf(0:n-1, s)
          else if (irank.eq.jrprim) then
             tag = tag_result
             call MPI_Send(buf(0:n-1, s), n, KMTGT, iktmp, tag, icomm, ierr)
          else if (irank.eq.iktmp) then
             tag = tag_result
             call MPI_Recv(xo, n, KMTGT, jrprim, tag, icomm, isttr, ierr)
          endif
       else
          if (irank.eq.jrprim) xo(0:n-1) = buf(0:n-1, s)
          call MPI_Bcast(xo, n, KMTGT, jrprim, icomm, ierr)
       endif
    endif
    if (ierr.ne.0) then
       call MPI_abort(icomm, ierr, jerrs)
       stop
    endif
#undef __REDUCE
  end subroutine reduce_private
!!!_  - rank_search
  integer function rank_search(ofs, irank, dir) result(r)
    implicit none
    integer(KIDX),intent(in) :: ofs(0:*)
    integer,intent(in) :: irank, dir       ! dir must be +1 or -1
    r = irank + dir
    do
       if (ofs(r + 1) - ofs(r).gt.0) exit
       r = r + dir
    enddo
  end function rank_search
!!!_  - choice
  PURE &
  function choice_m(d, a) result(r)
    implicit none
    integer,parameter :: KTGT = KIND(0)
    integer(kind=KTGT)                     :: r
    integer(kind=KTGT),intent(in)          :: d
    integer(kind=KTGT),intent(in),optional :: a
    if (present(a)) then
       r = a
    else
       r = d
    endif
    return
  end function choice_m
!!!_ + end TOUZA_Ppp_comm
end module TOUZA_Ppp_comm
!!!_@ test_ppp_comm - test program
#if TEST_PPP_COMM
program test_ppp_comm
  use MPI
  use TOUZA_Ppp_comm
  implicit none

  integer ierr
  integer jarg
  integer icw, irw, nrw

  ierr = 0
  jarg = 0

  call MPI_Init(ierr)

  icw = MPI_COMM_WORLD
  call MPI_Comm_rank(icw, irw, ierr)
  call MPI_Comm_size(icw, nrw, ierr)
  call batch_test_reduce(ierr, icw, irw, nrw)
  call MPI_Finalize(ierr)

  stop
contains
  subroutine batch_test_reduce(ierr, icomm, irank, nrank)
    implicit none
    integer,intent(out) :: ierr
    integer,intent(in)  :: icomm, irank, nrank
    integer,parameter :: n = 3
    integer,parameter :: lx = 20, lp = 20
    real(kind=KTGT) :: xi(0:n-1, 0:lx)
    real(kind=KTGT) :: buf(0:n-1, 0:lx+1)
    real(kind=KTGT) :: xo(0:n-1)
    real(kind=KTGT) :: ref(0:n-1)
    real(kind=KTGT) :: xr(0:n-1), dm(0:n-1)
    integer ofs(0:lp)
    integer mx, mm
    integer jp, jg, jl, jv
    integer iking

    ierr = 0
    iking = nrank - 1
    ofs(:) = 0
    buf(:,:) = -HUGE(0.0_KTGT)
    if (nrank.eq.6) then
       ofs(1:nrank) = (/3, 4, 3, 2, 4, 1/)
    else if (nrank.eq.5) then
       ofs(1:nrank) = (/3, 4, 3, 2, 5/)
    else if (nrank.eq.4) then
       ofs(1:nrank) = (/3, 4, 3, 2/)
    else if (nrank.eq.3) then
       ofs(1:nrank) = (/5, 2, 5/)
    else if (nrank.eq.2) then
       ofs(1:nrank) = (/2, 10/)
    else if (nrank.eq.1) then
       ofs(1:nrank) = (/1/)
    else
       ierr = -1
       return
    endif
    do jp = 1, nrank
       ofs(jp) = ofs(jp - 1) + ofs(jp)
    enddo
    mx = ofs(irank+1) - ofs(irank)
    mm = maxval(ofs(1:nrank) - ofs(0:nrank-1))
    write(*, *) 'reduce: offset = ', ofs(0:nrank), mx, mm
    do jg = ofs(irank), ofs(irank+1) - 1
       jl = jg - ofs(irank)
       xi(0, jl) = real(jg+1, kind=KTGT)
       xi(1, jl) = (-1.0_KTGT)**jg / (real((jg + 1), kind=KTGT) ** 2)
       xi(2, jl) = sqrt(real(jg+1, kind=KTGT)) * (-10.0_KTGT) ** (-jg)
       write(*, *) 'reduce: array = ', jg, xi(0:2, jl)
    enddo
    ref(:) = 0.0_KTGT
    do jg = 0, ofs(nrank) - 1
       ref(0) = ref(0) + real(jg+1, kind=KTGT)
       ref(1) = ref(1) + (-1.0_KTGT)**jg / (real((jg + 1), kind=KTGT) ** 2)
       ref(2) = ref(2) + sqrt(real(jg+1, kind=KTGT)) * (-10.0_KTGT) ** (-jg)
    enddo
    dm(0:n-1) = 0.0_KTGT
    do jg = ofs(irank), ofs(irank+1) - 1
       jv = jg - ofs(irank)
       dm(0:n-1) = dm(0:n-1) + xi(0:n-1, jv)
    enddo
    call MPI_Reduce(dm, xr, n, KMTGT, MPI_SUM, iking, icomm, ierr)
    call ppp_reduce_sum &
       & (ierr, xo, buf,   ofs, &
       &  xi,   n,  icomm, irank, nrank, iking)
    write(*, *) 'reduce: offset update = ', ofs(0:nrank)
    if (irank.eq.iking) then
       do jv = 0, n - 1
          write(*, *) 'reduce: sum', jv, ' = ', xo(jv), ref(jv), xr(jv)
          ! write(*, *) 'reduce: sum', jv, ' = ', xo(jv), ref(jv)
       enddo
    endif
  end subroutine batch_test_reduce
end program test_ppp_comm
#endif /* TEST_PPP_COMM */
!!!_! FOOTER
!!!_ + Local variables
! Local Variables:
! End:
