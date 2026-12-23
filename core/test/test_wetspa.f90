!> Unit tests for the WetSpa core. Run with `ctest` or `fpm test`.
program test_wetspa
  use wetspa_kinds, only: dp
  use wetspa_processes
  use wetspa_iuh
  use wetspa_calendar
  use wetspa_network
  implicit none
  integer :: failures = 0, checks = 0

  call test_interception_capacity()
  call test_water_balance_closes()
  call test_runoff_never_exceeds_net_rain()
  call test_no_percolation_below_field_capacity()
  call test_drainage_stops_at_field_capacity()
  call test_saturation_excess()
  call test_antecedent_below_threshold_is_original()
  call test_antecedent_high_intensity()
  call test_antecedent_reset_after_dry_period()
  call test_antecedent_water_balance()
  call test_snow_accumulates_below_threshold()
  call test_iuh_shape()
  call test_cell_uh_normalised()
  call test_subbasin_uh()
  call test_river_uh_normalised()
  call test_calendar()
  call test_iuh_cdf()
  call test_cell_uh_no_cap()
  call test_impervious_order_independent()
  call test_brooks_corey_exponent()
  call test_river_network()
  call test_gauge_uh_selection()

  write (*, '(i0,a,i0,a)') checks - failures, ' of ', checks, ' checks passed'
  if (failures > 0) error stop 1

contains

  subroutine check(cond, name)
    logical, intent(in) :: cond
    character(*), intent(in) :: name
    checks = checks + 1
    if (.not. cond) then
      failures = failures + 1
      write (*, '(a)') 'FAIL: '//name
    end if
  end subroutine check

  function loam() result(p)
    type(cell_params_t) :: p
    p = cell_params_t(runoff_co=0.3_dp, field_capacity=150.0_dp, porosity=250.0_dp, wilting=60.0_dp, &
      residual=20.0_dp, conductivity=10.0_dp*24, pore_index=4.0_dp, depression=2.0_dp, interc_min=0.5_dp, &
      interc_max=2.0_dp, slope=0.05_dp, k_imp=0.0_dp)
  end function loam

  subroutine test_interception_capacity()
    real(dp) :: lo, hi
    integer :: d
    lo = huge(1.0_dp); hi = -huge(1.0_dp)
    do d = 1, 365
      lo = min(lo, interception_capacity(0.5_dp, 2.0_dp, d))
      hi = max(hi, interception_capacity(0.5_dp, 2.0_dp, d))
    end do
    call check(lo >= 0.5_dp - 1e-9_dp .and. hi <= 2.0_dp + 1e-6_dp, 'interception capacity within [min, max]')
    call check(interception_capacity(0.5_dp, 2.0_dp, 179) > interception_capacity(0.5_dp, 2.0_dp, 360), &
      'interception capacity peaks in summer')
  end subroutine test_interception_capacity

  !> storage change = rain - actual ET - runoff - percolation - interflow
  subroutine test_water_balance_closes()
    type(global_params_t) :: gp
    type(cell_params_t) :: p
    type(cell_state_t) :: st
    type(cell_fluxes_t) :: fx
    type(nan_memory_t) :: memo
    real(dp) :: s0, s1, rain, out, err_max
    integer :: i
    gp = global_params_t(ki=2.0_dp, k_run=3.0_dp, p_max=100.0_dp)
    p = loam()
    st = cell_state_t(soil_moisture=140.0_dp)
    err_max = 0.0_dp
    do i = 1, 400
      rain = merge(25.0_dp*mod(i, 7), 0.0_dp, mod(i, 3) == 0)
      s0 = st%interception + st%depression + st%soil_moisture
      call cell_step(gp, p, 24.0_dp, mod(i, 365) + 1, rain, 3.0_dp, 10.0_dp, st, fx, .false., memo)
      s1 = st%interception + st%depression + st%soil_moisture
      out = fx%actual_et + fx%surface_runoff + fx%percolation + fx%interflow
      err_max = max(err_max, abs((s1 - s0) - (rain - out)))
    end do
    call check(err_max < 1.0e-9_dp, 'cell water balance closes')
  end subroutine test_water_balance_closes

  !> Gross rain just above p_max, net rain below it, on dry soil.
  subroutine test_runoff_never_exceeds_net_rain()
    type(global_params_t) :: gp
    type(cell_params_t) :: p
    type(cell_state_t) :: st
    type(cell_fluxes_t) :: fx
    type(nan_memory_t) :: memo
    real(dp) :: ratio, lowest
    integer :: i, j
    ratio = 0.0_dp; lowest = huge(1.0_dp)
    p = loam(); p%depression = 0.0_dp
    do i = 1, 25
      gp = global_params_t(ki=2.0_dp, k_run=real(i, dp), p_max=10.0_dp)
      do j = 1, 60
        st = cell_state_t(soil_moisture=p%residual + 0.01_dp)
        call cell_step(gp, p, 24.0_dp, 179, 8.0_dp + 0.1_dp*j, 0.0_dp, 10.0_dp, st, fx, .false., memo)
        if (fx%net_rain > 0.0_dp) ratio = max(ratio, fx%surface_runoff/fx%net_rain)
        lowest = min(lowest, st%soil_moisture)
      end do
    end do
    call check(ratio <= 1.0_dp, 'surface runoff never exceeds net rain')
    call check(lowest >= 0.0_dp, 'soil moisture stays positive on a rain day above p_max')
  end subroutine test_runoff_never_exceeds_net_rain

  function antecedent(m7, m8) result(gp)
    real(dp), intent(in) :: m7, m8
    type(global_params_t) :: gp
    gp = global_params_t(ki=2.0_dp, k_run=3.0_dp, p_max=100.0_dp)
    gp%antecedent_runoff = .true.; gp%m7 = m7; gp%m8 = m8; gp%cpe_reset_hours = 24.0_dp
  end function antecedent

  subroutine test_brooks_corey_exponent()
    ! Silt loam 5.0 and clay 12.1 in the soil table (1/B): exponents 3 + 2/B.
    call check(all(abs(brooks_corey_exponent([5.0_dp, 12.1_dp]) - [13.0_dp, 27.2_dp]) < 1.0e-12_dp), &
               'Brooks-Corey exponent is 3 + 2/B')
  end subroutine test_brooks_corey_exponent

  subroutine test_antecedent_below_threshold_is_original()
    type(global_params_t) :: g0, g1
    type(cell_state_t) :: s0, s1
    type(cell_fluxes_t) :: f0, f1
    type(nan_memory_t) :: m0, m1
    real(dp) :: rain, diff
    integer :: i
    g0 = global_params_t(ki=2.0_dp, k_run=3.0_dp, p_max=100.0_dp)
    g1 = antecedent(1.0e9_dp, 5.0_dp)   ! threshold never reached
    s0 = cell_state_t(soil_moisture=140.0_dp); s1 = s0
    diff = 0.0_dp
    do i = 1, 200
      rain = merge(30.0_dp*mod(i, 5), 0.0_dp, mod(i, 2) == 0)
      call cell_step(g0, loam(), 24.0_dp, 100, rain, 3.0_dp, 10.0_dp, s0, f0, .false., m0)
      call cell_step(g1, loam(), 24.0_dp, 100, rain, 3.0_dp, 10.0_dp, s1, f1, .false., m1)
      diff = max(diff, abs(f0%surface_runoff - f1%surface_runoff), abs(s0%soil_moisture - s1%soil_moisture))
    end do
    call check(diff == 0.0_dp, 'antecedent scheme below m7 equals the original scheme')
  end subroutine test_antecedent_below_threshold_is_original

  subroutine test_antecedent_high_intensity()
    type(global_params_t) :: gp
    type(cell_params_t) :: p
    type(cell_state_t) :: st, st0
    type(cell_fluxes_t) :: fx, fx0
    type(nan_memory_t) :: memo
    p = loam(); p%depression = 0.0_dp
    gp = antecedent(10.0_dp, 5.0_dp)
    st = cell_state_t(soil_moisture=150.0_dp, cpe=50.0_dp); st0 = st
    ! 240 mm in 24 h = 10 mm/h: C = 1 - exp(-10/5)
    call cell_step(gp, p, 24.0_dp, 100, 240.0_dp, 0.0_dp, 10.0_dp, st, fx, .false., memo)
    call check(abs(fx%surface_runoff/fx%net_rain - (1.0_dp - exp(-2.0_dp))) < 1e-12_dp, &
               'antecedent runoff coefficient 1 - exp(-PI/m8)')
    call check(st%cpe > 50.0_dp, 'CPe accumulates rainfall excess')
    call cell_step(global_params_t(ki=2.0_dp, k_run=3.0_dp, p_max=100.0_dp), p, 24.0_dp, 100, 240.0_dp, &
                   0.0_dp, 10.0_dp, st0, fx0, .false., memo)
    call check(fx%surface_runoff > fx0%surface_runoff, 'antecedent scheme exceeds the potential-coefficient ceiling')
  end subroutine test_antecedent_high_intensity

  subroutine test_antecedent_reset_after_dry_period()
    type(global_params_t) :: gp
    type(cell_state_t) :: st
    type(cell_fluxes_t) :: fx
    type(nan_memory_t) :: memo
    integer :: i
    gp = antecedent(10.0_dp, 5.0_dp)
    st = cell_state_t(soil_moisture=140.0_dp, cpe=50.0_dp)
    do i = 1, 23
      call cell_step(gp, loam(), 1.0_dp, 100, 0.0_dp, 0.1_dp, 10.0_dp, st, fx, .false., memo)
    end do
    call check(st%cpe == 50.0_dp, 'CPe kept during the first 23 dry hours')
    call cell_step(gp, loam(), 1.0_dp, 100, 0.0_dp, 0.1_dp, 10.0_dp, st, fx, .false., memo)
    call check(st%cpe == 0.0_dp, 'CPe emptied after cpe_reset_hours dry hours')
    st%cpe = 50.0_dp; st%dry_hours = 0.0_dp
    do i = 1, 30
      call cell_step(gp, loam(), 1.0_dp, 100, merge(0.5_dp, 0.0_dp, mod(i, 20) == 0), 0.1_dp, 10.0_dp, &
                     st, fx, .false., memo)
    end do
    call check(st%cpe >= 50.0_dp, 'rain restarts the dry-period count')
  end subroutine test_antecedent_reset_after_dry_period

  subroutine test_antecedent_water_balance()
    type(global_params_t) :: gp
    type(cell_state_t) :: st
    type(cell_fluxes_t) :: fx
    type(nan_memory_t) :: memo
    real(dp) :: s0, s1, rain, out, err_max
    integer :: i
    gp = antecedent(5.0_dp, 4.0_dp)
    st = cell_state_t(soil_moisture=140.0_dp)
    err_max = 0.0_dp
    do i = 1, 400
      rain = merge(25.0_dp*mod(i, 7), 0.0_dp, mod(i, 3) == 0)
      s0 = st%interception + st%depression + st%soil_moisture
      call cell_step(gp, loam(), 24.0_dp, mod(i, 365) + 1, rain, 3.0_dp, 10.0_dp, st, fx, .false., memo)
      s1 = st%interception + st%depression + st%soil_moisture
      out = fx%actual_et + fx%surface_runoff + fx%percolation + fx%interflow
      err_max = max(err_max, abs((s1 - s0) - (rain - out)))
    end do
    call check(err_max < 1.0e-9_dp, 'water balance closes with the antecedent scheme')
  end subroutine test_antecedent_water_balance

  !> Two tributaries (links 1 and 2) join a main river (link 3) that leaves at the
  !> bottom. Layout (rows top to bottom), with t0 decreasing towards (5,3):
  !>   1 . 2
  !>   1 . 2
  !>   3 3 3
  !>   . 3 .
  !>   . 3 .
  subroutine make_tree(link, t0)
    integer, intent(out) :: link(5, 3)
    real(dp), intent(out) :: t0(5, 3)
    integer :: i, j
    link = 0
    link(1:2, 1) = 1; link(1:2, 3) = 2; link(3, :) = 3; link(4:5, 2) = 3
    do j = 1, 3
      do i = 1, 5
        t0(i, j) = 10.0_dp*(5 - i) + 4.0_dp*abs(j - 2) + 1.0_dp
      end do
    end do
  end subroutine make_tree

  subroutine test_river_network()
    integer :: link(5, 3)
    real(dp) :: t0(5, 3)
    type(river_network_t) :: net
    call make_tree(link, t0)
    call build_network(link, t0, 3, net)
    call check(all(net%downstream == [3, 3, 0]), 'network: tributaries drain into the main river')
    call check(net%outlet_row(3) == 5 .and. net%outlet_col(3) == 2, 'network: outlet cell of the main river')
    call check(net%drains_to(1, 3) .and. net%drains_to(2, 3) .and. net%drains_to(3, 3), 'network: all drain to 3')
    call check(.not. net%drains_to(1, 2) .and. .not. net%drains_to(3, 1), 'network: no false connections')
  end subroutine test_river_network

  subroutine test_gauge_uh_selection()
    integer :: link(5, 3)
    real(dp) :: t0(5, 3), dl(5, 3)
    type(uh_set_t) :: uh
    integer :: k
    real(dp) :: s
    call make_tree(link, t0)
    dl = 0.3_dp*t0
    call build_river_uh(link, t0, dl, 3, 1, .false., uh, [.true., .false., .true.])
    call check(uh%n == 3 .and. uh%kmin(2) == 0 .and. uh%kmax(2) == 0 .and. uh%ordinate(2, 0) == 0.0_dp, &
               'gauge UH: unselected link is empty')
    s = 0.0_dp
    do k = uh%kmin(1), uh%kmax(1)
      s = s + uh%ordinate(1, k)
    end do
    call check(abs(s - 1.0_dp) < 1e-9_dp, 'gauge UH: selected link sums to 1')
  end subroutine test_gauge_uh_selection

  subroutine test_no_percolation_below_field_capacity()
    type(cell_state_t) :: st
    type(cell_fluxes_t) :: fx
    type(nan_memory_t) :: memo
    st = cell_state_t(soil_moisture=100.0_dp)
    call cell_step(global_params_t(), loam(), 24.0_dp, 100, 0.0_dp, 2.0_dp, 10.0_dp, st, fx, .false., memo)
    call check(fx%percolation == 0.0_dp .and. fx%interflow == 0.0_dp, 'no percolation/interflow below field capacity')
    call check(fx%evap_soil > 0.0_dp .and. fx%evap_soil < 2.0_dp, 'soil evaporation reduced below field capacity')
  end subroutine test_no_percolation_below_field_capacity

  subroutine test_drainage_stops_at_field_capacity()
    ! A very permeable, steep, wet cell over a long step: drainage alone would empty it.
    type(cell_state_t) :: st
    type(cell_fluxes_t) :: fx
    type(nan_memory_t) :: memo
    type(cell_params_t) :: p
    type(global_params_t) :: gp
    p = loam(); p%conductivity = 500.0_dp; p%slope = 0.3_dp
    gp = global_params_t(); gp%ki = 8.0_dp
    st = cell_state_t(soil_moisture=200.0_dp)
    call cell_step(gp, p, 24.0_dp, 100, 0.0_dp, 3.0_dp, 10.0_dp, st, fx, .false., memo)
    call check(abs(st%soil_moisture - p%field_capacity) < 1e-9_dp, 'drainage stops at field capacity')
    call check(fx%percolation > 0.0_dp .and. fx%interflow >= 0.0_dp, 'drainage split into percolation and interflow')
  end subroutine test_drainage_stops_at_field_capacity

  subroutine test_saturation_excess()
    type(cell_state_t) :: st
    type(cell_fluxes_t) :: fx
    type(nan_memory_t) :: memo
    type(cell_params_t) :: p
    p = loam(); p%depression = 0.0_dp
    st = cell_state_t(soil_moisture=240.0_dp)   ! > 0.9 * porosity
    call cell_step(global_params_t(), p, 24.0_dp, 100, 30.0_dp, 0.0_dp, 10.0_dp, st, fx, .false., memo)
    call check(abs(fx%surface_runoff - fx%net_rain) < 1e-12_dp .and. fx%infiltration == 0.0_dp, &
      'all net rain runs off on saturated soil')
  end subroutine test_saturation_excess

  subroutine test_snow_accumulates_below_threshold()
    type(cell_state_t) :: st
    type(cell_fluxes_t) :: fx
    type(nan_memory_t) :: memo
    type(global_params_t) :: gp
    gp = global_params_t(t0=0.0_dp, k_snow=3.0_dp, k_rain=0.01_dp)
    st = cell_state_t(soil_moisture=140.0_dp)
    call cell_step(gp, loam(), 24.0_dp, 10, 12.0_dp, 1.0_dp, -5.0_dp, st, fx, .false., memo)
    call check(abs(st%snow - 12.0_dp) < 1e-12_dp .and. fx%surface_runoff == 0.0_dp, 'precipitation stored as snow')
    call cell_step(gp, loam(), 24.0_dp, 11, 0.0_dp, 1.0_dp, 2.0_dp, st, fx, .false., memo)
    call check(abs(fx%snowmelt - 6.0_dp) < 1e-12_dp .and. abs(st%snow - 6.0_dp) < 1e-12_dp, 'degree-day snowmelt')
    st%snow = 0.0_dp
    call cell_step(gp, loam(), 24.0_dp, 12, 0.0_dp, 1.0_dp, 2.0_dp, st, fx, .false., memo)
    call check(fx%snowmelt == 0.0_dp, 'no melt without snow (legacy carried the last melt over)')
  end subroutine test_snow_accumulates_below_threshold

  subroutine test_iuh_shape()
    real(dp) :: total, peak_t, peak, u
    integer :: m
    total = 0.0_dp; peak = 0.0_dp; peak_t = 0.0_dp
    do m = 1, 2000
      u = iuh_ordinate(3.0_dp, 10.0_dp, real(m, dp)*0.05_dp)
      total = total + u*0.05_dp
      if (u > peak) then
        peak = u; peak_t = m*0.05_dp
      end if
    end do
    call check(abs(total - 1.0_dp) < 0.01_dp, 'IUH integrates to 1')
    call check(peak_t > 4.0_dp .and. peak_t < 10.0_dp, 'IUH peaks before the mean travel time')
  end subroutine test_iuh_shape

  subroutine test_cell_uh_normalised()
    logical :: active(2, 3)
    real(dp) :: t0(2, 3), dl(2, 3), s
    type(uh_set_t) :: uh
    integer :: i, k
    active = .true.; active(2, 3) = .false.
    t0 = reshape([2.0_dp, 5.0_dp, 9.0_dp, 30.0_dp, 60.0_dp, -1.0_dp], [2, 3])
    dl = 0.6_dp*t0
    do i = 1, 2
      call build_cell_uh(active, t0, dl, merge(1, 24, i == 1), 1000, .false., uh)
      call check(uh%n == 5, 'one cell IUH per active cell')
      do k = 1, uh%n
        s = sum(uh%values(uh%offset(k):uh%offset(k) + uh%kmax(k) - uh%kmin(k)))
        call check(abs(s - 1.0_dp) < 2.0e-3_dp, 'cell IUH sums to 1')
      end do
    end do
  end subroutine test_cell_uh_normalised

  !> Subbasin IUH (semi-distributed model): the weighted mean of its cell IUHs,
  !> normalised; one cell with all the weight gives that cell's IUH.
  subroutine test_subbasin_uh()
    logical :: active(2, 3)
    real(dp) :: t0(2, 3), dl(2, 3), w(2, 3), s
    integer :: sub(2, 3), i, k, dt
    type(uh_set_t) :: uh, suh
    active = .true.
    t0 = reshape([2.0_dp, 5.0_dp, 9.0_dp, 30.0_dp, 60.0_dp, 12.0_dp], [2, 3])
    dl = 0.6_dp*t0
    sub = reshape([1, 1, 2, 2, 2, 2], [2, 3])
    w = reshape([1.0_dp, 0.0_dp, 0.3_dp, 0.5_dp, 0.2_dp, 0.4_dp], [2, 3])
    do i = 1, 2
      dt = merge(1, 24, i == 1)
      call build_cell_uh(active, t0, dl, dt, 1000, .false., uh, sub=sub, weight=w, nsubs=2, sub_uh=suh)
      call check(suh%n == 2, 'one IUH per subbasin')
      do k = 1, 2
        s = sum(suh%values(suh%offset(k):suh%offset(k) + suh%kmax(k) - suh%kmin(k)))
        call check(abs(s - 1.0_dp) < 1.0e-9_dp, 'subbasin IUH sums to 1')
      end do
      ! subbasin 1: only cell (1,1) has weight
      call check(suh%kmin(1) >= uh%kmin(1) .and. suh%kmax(1) <= uh%kmax(1), 'subbasin IUH within its cell IUH')
      call check(maxval(abs(suh%values(suh%offset(1):suh%offset(1) + suh%kmax(1) - suh%kmin(1)) - &
        uh%values(uh%offset(1) + suh%kmin(1) - uh%kmin(1):uh%offset(1) + suh%kmax(1) - uh%kmin(1)))) < 2.0e-3_dp, &
        'single-weight subbasin IUH equals the cell IUH')
      ! subbasin 2 is slower than the fast cell (1,2)... and peaks after subbasin 1
      call check(suh%kmax(2) > suh%kmax(1), 'slower subbasin has the longer IUH')
    end do
  end subroutine test_subbasin_uh

  subroutine test_river_uh_normalised()
    integer :: link(2, 2)
    real(dp) :: t0(2, 2), dl(2, 2), s
    type(uh_set_t) :: uh
    integer :: k
    link = reshape([1, 1, 2, -1], [2, 2])
    t0 = reshape([3.0_dp, 4.0_dp, 8.0_dp, 0.0_dp], [2, 2])
    dl = 0.5_dp*t0
    call build_river_uh(link, t0, dl, 2, 1, .false., uh)
    call check(uh%n == 2, 'one river IUH per link')
    do k = 1, uh%n
      s = sum(uh%values(uh%offset(k):uh%offset(k) + uh%kmax(k) - uh%kmin(k)))
      call check(s > 0.95_dp .and. s < 1.0001_dp, 'river IUH sums to ~1')
    end do
  end subroutine test_river_uh_normalised

  subroutine test_iuh_cdf()
    real(dp) :: area, f
    integer :: m, e
    ! CDF against numerical integration of the IUH (t0 = 10 h, delta = 3 h)
    area = 0.0_dp
    do m = 1, 300
      area = area + 0.05_dp*iuh_ordinate(3.0_dp, 10.0_dp, (m - 0.5_dp)*0.05_dp)
    end do
    call check(abs(iuh_cdf(3.0_dp, 10.0_dp, 15.0_dp) - area) < 2.0e-3_dp, 'IUH CDF matches the integral')
    call check(iuh_cdf(3.0_dp, 10.0_dp, 200.0_dp) > 0.999999_dp, 'IUH CDF tends to 1')
    ! very peaked IUH: no overflow in exp(2 lambda / t0)
    f = iuh_cdf(1.0_dp, 500.0_dp, 500.0_dp)
    call check(f > 0.45_dp .and. f < 0.55_dp, 'IUH CDF finite for a peaked IUH')
    ! the cut is the first hour with 99.9 % of the volume
    e = iuh_mass_end(20.0_dp, 48.0_dp)
    call check(iuh_cdf(20.0_dp, 48.0_dp, e + 0.5_dp) >= 0.999_dp .and. &
               iuh_cdf(20.0_dp, 48.0_dp, e - 0.5_dp) < 0.999_dp, 'IUH mass cut at 99.9 %')
  end subroutine test_iuh_cdf

  subroutine test_cell_uh_no_cap()
    logical :: active(1, 1)
    real(dp) :: t0(1, 1), dl(1, 1), s, mean
    type(uh_set_t) :: uh
    integer :: k
    active = .true.; t0 = 48.0_dp; dl = 20.0_dp
    ! legacy: capped at the number of river cells (3)
    call build_cell_uh(active, t0, dl, 1, 3, .true., uh)
    call check(uh%kmax(1) <= 3, 'legacy cell IUH capped at the river cells')
    ! corrected: full tail, volume 1, mean travel time kept
    call build_cell_uh(active, t0, dl, 1, 3, .false., uh)
    call check(uh%kmax(1) == iuh_mass_end(20.0_dp, 48.0_dp), 'corrected cell IUH not capped')
    s = 0.0_dp; mean = 0.0_dp
    do k = uh%kmin(1), uh%kmax(1)
      s = s + uh%ordinate(1, k); mean = mean + k*uh%ordinate(1, k)
    end do
    call check(abs(s - 1.0_dp) < 1.0e-9_dp, 'corrected cell IUH conserves volume')
    call check(abs(mean - 48.0_dp) < 1.0_dp, 'corrected cell IUH keeps the mean travel time')
    ! daily steps: same volume
    call build_cell_uh(active, t0, dl, 24, 3, .false., uh)
    s = sum(uh%values(uh%offset(1):uh%offset(1) + uh%kmax(1) - uh%kmin(1)))
    call check(abs(s - 1.0_dp) < 1.0e-9_dp .and. uh%kmax(1) >= 4, 'corrected daily cell IUH keeps its tail')
  end subroutine test_cell_uh_no_cap

  subroutine test_impervious_order_independent()
    ! Two urban cells with different runoff coefficients, a non-urban cell, and one
    ! cell with an imperviousness value.
    real(dp) :: runoff(2, 2), dep(2, 2), cond(2, 2), imax(2, 2), imperv(2, 2), k(2, 2), kf(2, 2)
    runoff = reshape([0.9_dp, 0.6_dp, 0.3_dp, 0.5_dp], [2, 2])
    dep = 0.05_dp; cond = 3.5_dp
    imax = reshape([0.0_dp, 0.0_dp, 0.5_dp, 0.5_dp], [2, 2])
    imperv = -1.0_dp
    call impervious_grid(runoff, dep, cond, imax, imperv, .false., k)
    call impervious_grid(runoff(2:1:-1, :), dep, cond, imax(2:1:-1, :), imperv, .false., kf)
    call check(all(abs(kf(2:1:-1, :) - k) < 1.0e-12_dp), 'corrected k_imp independent of cell order')
    call check(k(2, 1) < k(1, 1) .and. k(1, 2) == 0.0_dp, 'corrected k_imp per cell, urban cells only')
    call impervious_grid(runoff, dep, cond, imax, imperv, .true., k)
    call impervious_grid(runoff(2:1:-1, :), dep, cond, imax(2:1:-1, :), imperv, .true., kf)
    call check(any(abs(kf(2:1:-1, :) - k) > 1.0e-6_dp), 'legacy k_imp depends on cell order')
    imperv(1, 2) = 0.4_dp
    call impervious_grid(runoff, dep, cond, imax, imperv, .false., k)
    call check(k(1, 2) == 0.4_dp, 'imperviousness grid sets k_imp')
  end subroutine test_impervious_order_independent

  subroutine test_calendar()
    type(legacy_calendar_t) :: cal
    call check(day_of_year(2001, 3, 1) == 60, 'doy 1 March non-leap')
    call check(day_of_year(2000, 3, 1) == 61, 'doy 1 March 2000')
    call check(day_of_year(1900, 3, 1) == 60, '1900 is not a leap year')
    call check(cal%doy(2000, 3, 1) == 61, 'legacy calendar leap year')
    call check(cal%doy(2001, 3, 1) == 61, 'legacy calendar keeps 29 February after a leap year')
  end subroutine test_calendar

end program test_wetspa
