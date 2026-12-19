!> Instantaneous unit hydrographs (IUH) for flow routing.
!>
!> WetSpa routes water from each cell with the first-passage-time solution of the
!> diffusive wave equation, parameterised by the mean travel time T0 and its
!> standard deviation delta (both in hours, prepared by GIS preprocessing):
!>
!>   u(t) = 1 / (delta * sqrt(2 pi t^3 / T0^3)) * exp(-(t - T0)^2 / (2 delta^2 t / T0))
!>
!> Cell IUHs route surface runoff and interflow to the catchment outlet
!> (T0_h/delta_h grids) or to the subbasin river (T0_s/delta_s). River IUHs, one per
!> stream link, route subbasin outflow and groundwater flow to the outlet. Hourly
!> ordinates are truncated, normalised and summed to the model time step.
!>
!> The algorithm follows legacy/WetSpa_Module.f90 (subroutine IUH). With
!> `legacy = .true.` it also reproduces the legacy quirks: working buffers that were
!> not cleared between cells, search bounds carried over from the previous cell,
!> and ordinates rounded to 4 decimals by the intermediate UH_*.txt files.
module wetspa_iuh
  use wetspa_kinds, only: sp, dp, i8
  use wetspa_io, only: fail
  implicit none
  private

  public :: uh_set_t, iuh_ordinate, iuh_cdf, iuh_mass_end, build_cell_uh, build_river_uh

  real(dp), parameter :: MIN_ARG = real(0.01_sp, dp)
  real(dp), parameter :: KEEP_MIN = real(0.001_sp, dp)   !< ordinates below are dropped
  real(dp), parameter :: EDGE_MIN = real(0.0005_sp, dp)  !< defines start/end of a cell IUH
  real(dp), parameter :: MASS_CUT = 0.999_dp             !< corrected mode: IUH ends at this volume

  !> A set of unit hydrographs in model time steps, stored contiguously.
  type :: uh_set_t
    integer :: n = 0
    integer, allocatable :: kmin(:), kmax(:)  !< first/last ordinate (time-step lag)
    integer(i8), allocatable :: offset(:)     !< position of ordinate kmin in `values`
    real(dp), allocatable :: values(:)
    integer :: max_lag = 0
  contains
    procedure :: ordinate => uh_ordinate
  end type uh_set_t

contains

  !> Ordinate `k` of unit hydrograph `i`.
  pure real(dp) function uh_ordinate(self, i, k)
    class(uh_set_t), intent(in) :: self
    integer, intent(in) :: i, k
    uh_ordinate = self%values(self%offset(i) + (k - self%kmin(i)))
  end function uh_ordinate

  !> IUH ordinate at time `ti` (h) for mean travel time `t00` and deviation `delta0`.
  pure real(dp) function iuh_ordinate(delta0, t00, ti)
    real(dp), intent(in) :: delta0, t00, ti
    real(dp) :: h1, h2
    ! 2*3.1416 was evaluated in single precision in the legacy code.
    h1 = 1.0_dp/(delta0*sqrt(real(2*3.1416_sp, dp)*ti**3/t00**3))
    h2 = (ti - t00)**2/(2.0_dp*delta0**2*ti/t00)
    iuh_ordinate = h1*exp(0.0_dp - h2)
  end function iuh_ordinate

  !> Volume of the IUH arrived by time `t` (h): the IUH is an inverse Gaussian
  !> distribution with mean t0 and variance delta**2 (lambda = t0**3/delta**2), whose
  !> cumulative distribution is
  !>   F(t) = Phi(sqrt(lambda/t)(t/t0 - 1)) + exp(2 lambda/t0) Phi(-sqrt(lambda/t)(t/t0 + 1)).
  !> The second term is evaluated with erfc_scaled so that it cannot overflow.
  pure real(dp) function iuh_cdf(delta0, t00, t)
    real(dp), intent(in) :: delta0, t00, t
    real(dp), parameter :: SQRT2 = sqrt(2.0_dp)
    real(dp) :: rl, a, b
    if (t <= 0.0_dp) then
      iuh_cdf = 0.0_dp; return
    end if
    rl = t00*sqrt(t00/t)/delta0            ! sqrt(lambda/t)
    a = rl*(t/t00 - 1.0_dp)
    b = rl*(t/t00 + 1.0_dp)
    iuh_cdf = 0.5_dp*erfc(-a/SQRT2) &
      + 0.5_dp*erfc_scaled(b/SQRT2)*exp(2.0_dp*(t00/delta0)**2 - 0.5_dp*b*b)
    iuh_cdf = min(1.0_dp, max(0.0_dp, iuh_cdf))
  end function iuh_cdf

  !> Last hourly ordinate of a cell IUH in corrected mode: the first hour m at which
  !> MASS_CUT of the volume has arrived by m + 1/2 (ordinate m stands for the hour
  !> around m). No cap: long travel times keep their tail.
  pure integer function iuh_mass_end(delta0, t00) result(m)
    real(dp), intent(in) :: delta0, t00
    integer :: lo, hi, step, mid
    integer, parameter :: LIMIT = 10000000
    hi = max(1, ceiling(t00)); lo = 0; step = max(1, ceiling(delta0))
    do while (iuh_cdf(delta0, t00, hi + 0.5_dp) < MASS_CUT .and. hi < LIMIT)
      lo = hi; hi = min(LIMIT, hi + step); step = 2*step
    end do
    do while (hi - lo > 1)              ! cdf(lo + 1/2) < MASS_CUT <= cdf(hi + 1/2)
      mid = (lo + hi)/2
      if (iuh_cdf(delta0, t00, mid + 0.5_dp) < MASS_CUT) then
        lo = mid
      else
        hi = mid
      end if
    end do
    m = max(1, hi)
  end function iuh_mass_end

  !> Value as written by the legacy F6.4 format and read back.
  real(dp) function f64_roundtrip(x) result(y)
    real(dp), intent(in) :: x
    character(len=16) :: buf
    write (buf, '(f6.4)') x
    read (buf, *) y
  end function f64_roundtrip

  !> Unit hydrograph `i` of `set` from the hourly sum `row(0:top)` of several cell
  !> IUHs (river: the river cells of a link; subbasin: the cells of a subbasin, each
  !> weighted by its runoff coefficient), divided by `divisor`.
  !>
  !> With `cut` (river IUHs, and subbasin IUHs in legacy mode) the legacy rules apply:
  !> ordinates below KEEP_MIN are left out of the sum and the hydrograph ends at the
  !> first ordinate below KEEP_MIN after its start. In legacy mode `mint` and `maxt`
  !> keep the values of the previous call when no start or end is found, as the
  !> legacy code did. Without `cut` the whole hydrograph is kept and scaled to 1.
  subroutine finish_mean_uh(row, top, divisor, dt, legacy, cut, mint, maxt, set, i, pos, agg)
    real(dp), intent(inout) :: row(0:)
    integer, intent(in) :: top, dt, i
    real(dp), intent(in) :: divisor
    logical, intent(in) :: legacy, cut
    integer, intent(inout) :: mint, maxt
    type(uh_set_t), intent(inout) :: set
    integer(i8), intent(inout) :: pos
    real(dp), intent(inout) :: agg(0:)
    real(dp) :: uh_sum
    integer :: j, k, l

    if (cut) then
      uh_sum = 0.0_dp
      do j = 0, top
        row(j) = row(j)/divisor
        if (row(j) >= KEEP_MIN) uh_sum = uh_sum + row(j)
      end do
      if (.not. legacy) mint = 0
      do j = 0, top
        if (row(j) > KEEP_MIN) then
          mint = j; exit
        end if
      end do
      if (.not. legacy) maxt = top
      do j = mint, top
        row(j) = row(j)/uh_sum
        if (row(j) < KEEP_MIN) then
          maxt = max(mint + 1, j - 1); exit
        end if
      end do
    else
      uh_sum = sum(row(0:top))
      if (uh_sum <= 0.0_dp) then
        row(0) = 1.0_dp; uh_sum = 1.0_dp
      end if
      row(0:top) = row(0:top)/uh_sum
      mint = 0; maxt = 0
      do j = 0, top
        if (row(j) > 0.0_dp) then
          mint = j; exit
        end if
      end do
      do j = top, mint, -1
        if (row(j) > 0.0_dp) then
          maxt = j; exit
        end if
      end do
    end if

    agg = 0.0_dp
    if (dt > 1) then
      uh_sum = 0.0_dp
      do k = 0, maxt/dt
        do l = 1, dt
          agg(k) = agg(k) + row(k*dt + l - 1)
        end do
        uh_sum = uh_sum + agg(k)
      end do
      mint = 0
      maxt = maxt/dt
      do k = mint, maxt
        agg(k) = agg(k)/uh_sum
      end do
    else
      do j = mint, maxt
        agg(j) = row(j)
      end do
      if (.not. legacy) agg(mint:maxt) = agg(mint:maxt)/sum(agg(mint:maxt))
    end if
    call append_uh(set, i, mint, maxt, agg, legacy, pos)
  end subroutine finish_mean_uh

  subroutine append_uh(set, i, kmin, kmax, vals, legacy, pos)
    type(uh_set_t), intent(inout) :: set
    integer, intent(in) :: i, kmin, kmax
    real(dp), intent(in) :: vals(0:)
    logical, intent(in) :: legacy
    integer(i8), intent(inout) :: pos
    real(dp), allocatable :: tmp(:)
    integer :: k
    integer(i8) :: need
    need = pos + int(kmax - kmin + 1, i8)
    if (need > size(set%values, kind=i8)) then
      allocate (tmp(max(need, 2*size(set%values, kind=i8))))
      tmp(1:pos) = set%values(1:pos)
      call move_alloc(tmp, set%values)
    end if
    set%kmin(i) = kmin
    set%kmax(i) = kmax
    set%offset(i) = pos + 1
    do k = kmin, kmax
      pos = pos + 1
      if (legacy) then
        set%values(pos) = f64_roundtrip(vals(k))
      else
        set%values(pos) = vals(k)
      end if
    end do
    set%max_lag = max(set%max_lag, kmax)
  end subroutine append_uh

  !> Cell unit hydrographs, one per active cell, in row-major cell order.
  !>
  !> With `sub_uh` it also builds one hydrograph per subbasin for the semi-distributed
  !> model: the mean of the hourly cell IUHs of the subbasin's cells, each weighted by
  !> `weight` (the runoff coefficient), as the legacy IUH program did for UH_Sub_*.txt.
  subroutine build_cell_uh(active, t0, delta, dt, nlink, legacy, uh, sub, weight, nsubs, sub_uh)
    logical, intent(in) :: active(:, :)      !< cells that get an IUH
    real(dp), intent(in) :: t0(:, :), delta(:, :)   !< hours
    integer, intent(in) :: dt                !< model time step (h), >= 1
    integer, intent(in) :: nlink             !< number of river cells: caps the IUH length (legacy only)
    logical, intent(in) :: legacy
    type(uh_set_t), intent(out) :: uh
    integer, intent(in), optional :: sub(:, :)        !< subbasin of each cell
    real(dp), intent(in), optional :: weight(:, :)    !< weight of each cell in its subbasin IUH
    integer, intent(in), optional :: nsubs
    type(uh_set_t), intent(out), optional :: sub_uh

    real(dp), allocatable :: buf(:), agg(:), acc(:, :), wsum(:)
    integer :: nrows, ncols, i, j, m, k, l, mint, maxt, min_t0, max_t0, nc, length, top, touched
    integer :: ns, maxt_sub
    integer(i8) :: pos_sub
    logical :: want_sub
    real(dp) :: sum_uh, uh_sum
    integer(i8) :: pos

    nrows = size(active, 1); ncols = size(active, 2)
    uh%n = count(active)
    allocate (uh%kmin(uh%n), uh%kmax(uh%n), uh%offset(uh%n), uh%values(max(16, 4*uh%n)))

    ! Buffer long enough for the longest IUH plus the aggregation overrun.
    length = 1
    do j = 1, ncols
      do i = 1, nrows
        if (.not. active(i, j)) cycle
        if (legacy) then
          length = max(length, min(int(t0(i, j) + 5*delta(i, j) + 0.5_dp), max(nlink, 1)))
        else
          length = max(length, iuh_mass_end(max(MIN_ARG, delta(i, j)), max(MIN_ARG, t0(i, j))))
        end if
      end do
    end do
    top = length + 2*dt + 2
    allocate (buf(0:top), agg(0:top))
    buf = 0.0_dp; agg = 0.0_dp
    want_sub = present(sub_uh)
    if (want_sub) then
      if (.not. (present(sub) .and. present(weight) .and. present(nsubs))) &
        call fail('build_cell_uh: sub_uh needs sub, weight and nsubs')
      allocate (acc(0:top, nsubs), wsum(nsubs), source=0.0_dp)
      maxt_sub = 0
    end if

    nc = 0; pos = 0; min_t0 = 0; max_t0 = 0; touched = 0
    do i = 1, nrows
      do j = 1, ncols
        if (.not. active(i, j)) cycle
        nc = nc + 1
        if (.not. legacy) then
          buf(0:touched) = 0.0_dp
          agg(0:touched) = 0.0_dp
          min_t0 = -1; max_t0 = -1
        end if
        mint = int(max(0.0_dp, t0(i, j) - 3*delta(i, j)) + 0.5_dp)
        if (legacy) then
          ! Window t0 + 5 delta, capped at the number of river cells (defect 9).
          maxt = min(int(t0(i, j) + 5*delta(i, j) + 0.5_dp), nlink)
        else
          ! Corrected (#2): no cap; end where MASS_CUT of the volume has arrived.
          maxt = iuh_mass_end(max(MIN_ARG, delta(i, j)), max(MIN_ARG, t0(i, j)))
        end if
        maxt = max(maxt, 1)
        mint = min(mint, maxt)
        sum_uh = 0.0_dp
        do m = mint, maxt
          buf(m) = iuh_ordinate(max(MIN_ARG, delta(i, j)), max(MIN_ARG, t0(i, j)), max(MIN_ARG, real(m, dp)))
          sum_uh = sum_uh + buf(m)
        end do
        if (sum_uh == 0.0_dp) then
          buf(0) = 1.0_dp
          mint = 0; maxt = 1
        else
          do m = mint, maxt
            buf(m) = buf(m)/sum_uh
            ! Legacy dropped small ordinates, which cut off the tail of broad IUHs.
            if ((legacy .and. buf(m) < KEEP_MIN) .or. buf(m) > 1.0_dp) buf(m) = 0.0_dp
          end do
        end if
        ! Actual start and end of the hydrograph.
        do m = mint, maxt
          if (buf(m) > EDGE_MIN) then
            min_t0 = m; exit
          end if
        end do
        if (min_t0 < 0) min_t0 = mint
        mint = min_t0
        if (legacy) then
          do m = mint, maxt
            if (buf(m) < EDGE_MIN) then
              max_t0 = m - 1; exit
            end if
          end do
          if (max_t0 < 0) max_t0 = maxt
          maxt = max(mint, max_t0)
        end if

        if (want_sub) then
          ns = sub(i, j)
          if (ns < 1 .or. ns > nsubs) call fail('build_cell_uh: cell outside the subbasins 1..nsubs')
          acc(mint:maxt, ns) = acc(mint:maxt, ns) + buf(mint:maxt)*weight(i, j)
          wsum(ns) = wsum(ns) + weight(i, j)
          maxt_sub = max(maxt_sub, maxt)
        end if

        if (dt > 1) then
          uh_sum = 0.0_dp
          do k = 0, maxt/dt
            do l = 1, dt
              agg(k) = agg(k) + buf(k*dt + l - 1)
            end do
            uh_sum = uh_sum + agg(k)
          end do
          do k = 0, maxt/dt
            agg(k) = agg(k)/uh_sum
          end do
          call append_uh(uh, nc, 0, maxt/dt, agg, legacy, pos)
          ! Legacy reused minT0/maxT0 for the aggregated range, and they carry over into
          ! the next cell's start and end search when it finds none: a cell whose
          ! ordinates all stay above the edge threshold is then cut at maxt/dt hours.
          ! The daily cell IUH hides it, the subbasin IUH (hourly sums) does not.
          min_t0 = 0; max_t0 = maxt/dt
        else
          do l = mint, maxt
            agg(l) = buf(l)
          end do
          ! Truncation drops a little volume; legacy kept it lost for hourly steps.
          if (.not. legacy) agg(mint:maxt) = agg(mint:maxt)/sum(agg(mint:maxt))
          call append_uh(uh, nc, mint, maxt, agg, legacy, pos)
        end if
        touched = min(top, max(maxt + dt, (maxt/max(dt, 1) + 1)*dt))
      end do
    end do

    if (want_sub) then
      sub_uh%n = nsubs
      allocate (sub_uh%kmin(nsubs), sub_uh%kmax(nsubs), sub_uh%offset(nsubs), sub_uh%values(max(16, 64*nsubs)))
      pos_sub = 0
      ! Legacy: the first subbasin starts from the last cell's start and end.
      do ns = 1, nsubs
        if (wsum(ns) <= 0.0_dp) call fail('a subbasin has no cell with a runoff coefficient > 0 '// &
                                          'to weight its unit hydrograph')
        call finish_mean_uh(acc(:, ns), maxt_sub, wsum(ns), dt, legacy, legacy, mint, maxt, &
          sub_uh, ns, pos_sub, agg)
      end do
    end if
  end subroutine build_cell_uh

  !> River unit hydrographs, one per stream link 1..nlinks (link id = subbasin id).
  subroutine build_river_uh(link, t0, delta, nlinks, dt, legacy, uh, selected)
    integer, intent(in) :: link(:, :)          !< stream link id, <= 0 outside the river network
    real(dp), intent(in) :: t0(:, :), delta(:, :)
    integer, intent(in) :: nlinks, dt
    logical, intent(in) :: legacy
    type(uh_set_t), intent(out) :: uh
    !> Build only these links (the others get an empty hydrograph); default: all
    logical, intent(in), optional :: selected(:)

    real(dp), allocatable :: buf(:), river(:, :), agg(:)
    integer, allocatable :: ncell(:)
    integer :: nrows, ncols, i, j, m, ns, mint, maxt, min_t0, max_t0, maxt_river, top, rowcols
    real(dp) :: sum_uh
    integer(i8) :: pos
    character(len=128) :: msg

    nrows = size(link, 1); ncols = size(link, 2)
    rowcols = nrows*ncols
    uh%n = nlinks
    allocate (uh%kmin(nlinks), uh%kmax(nlinks), uh%offset(nlinks), uh%values(max(16, 64*nlinks)))

    top = 1
    do j = 1, ncols
      do i = 1, nrows
        if (link(i, j) > 0) then
          if (present(selected)) then
            if (.not. selected(link(i, j))) cycle
          end if
          top = max(top, min(int(t0(i, j) + 5*delta(i, j) + 0.5_dp), rowcols))
        end if
      end do
    end do
    top = top + 2*dt + 2
    allocate (buf(0:top), river(nlinks, 0:top), agg(0:top), ncell(nlinks))
    buf = 0.0_dp; river = 0.0_dp; ncell = 0

    maxt_river = 0; mint = 0; maxt = 0; min_t0 = 0; max_t0 = 0
    do i = 1, nrows
      do j = 1, ncols
        ns = link(i, j)
        if (ns <= 0) cycle
        if (ns > nlinks) then
          write (msg, '(a,i0,a,i0,a)') 'link.asc has link id ', ns, ' but only ', nlinks, ' subbasins'
          call fail(msg)
        end if
        if (present(selected)) then
          if (.not. selected(ns)) cycle
        end if
        if (.not. legacy) then
          min_t0 = -1; max_t0 = -1
        end if
        mint = int(max(0.0_dp, t0(i, j) - 3*delta(i, j)) + 0.5_dp)
        maxt = min(int(t0(i, j) + 5*delta(i, j) + 0.5_dp), rowcols)
        maxt = max(maxt, 1)
        sum_uh = 0.0_dp
        do m = mint, maxt
          buf(m) = iuh_ordinate(max(MIN_ARG, delta(i, j)), max(MIN_ARG, t0(i, j)), max(MIN_ARG, real(m, dp)))
          sum_uh = sum_uh + buf(m)
        end do
        if (sum_uh == 0.0_dp) then
          buf(0) = 1.0_dp
          mint = 0; maxt = 1
        else
          do m = mint, maxt
            buf(m) = buf(m)/sum_uh
            if (buf(m) < KEEP_MIN .or. buf(m) > 1.0_dp) buf(m) = 0.0_dp
          end do
        end if
        do m = mint, maxt
          if (buf(m) > EDGE_MIN) then
            min_t0 = m; exit
          end if
        end do
        if (min_t0 < 0) min_t0 = mint
        mint = min_t0
        do m = mint, maxt
          if (buf(m) < EDGE_MIN) then
            max_t0 = m - 1; exit
          end if
        end do
        if (max_t0 < 0) max_t0 = maxt
        maxt = max(mint, max_t0)
        maxt_river = max(maxt_river, maxt)
        do m = mint, maxt
          river(ns, m) = river(ns, m) + buf(m)
        end do
        ncell(ns) = ncell(ns) + 1
      end do
    end do

    pos = 0
    do i = 1, nlinks
      if (present(selected)) then
        if (.not. selected(i)) then
          agg(0) = 0.0_dp
          call append_uh(uh, i, 0, 0, agg, legacy, pos)
          cycle
        end if
      end if
      if (ncell(i) == 0) then
        write (msg, '(a,i0,a)') 'subbasin ', i, ' has no river cells in link.asc'
        call fail(msg)
      end if
      call finish_mean_uh(river(i, :), maxt_river, real(ncell(i), dp), dt, legacy, .true., &
        mint, maxt, uh, i, pos, agg)
    end do
  end subroutine build_river_uh

end module wetspa_iuh
