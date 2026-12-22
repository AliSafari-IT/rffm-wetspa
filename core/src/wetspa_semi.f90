!> Semi-distributed WetSpa: one lumped store per subbasin (#3).
!>
!> Corrected mode builds the semi-distributed model in wetspa_model as the distributed
!> model on an aggregated grid: every subbasin becomes one cell with the mean
!> parameters of its cells, forcing weighted by its Thiessen polygons and a subbasin
!> IUH. Processes, groundwater and routing are then those of the distributed model,
!> so parameters calibrated with either variant mean the same.
!>
!> Legacy-compatible mode reproduces the legacy semi-distributed chain exactly:
!>   Mean_SP.f90                       subbasin means of the parameter grids (Mean_SP.txt)
!>   RelDir_VMM_Subbasins_P_PET_T.f90  subbasin P, PET and T (Subbasin_*.txt)
!>   WetSpa_Module.f90, IUH            subbasin IUHs (UH_Sub_h/s.txt; see wetspa_iuh)
!>   WetSpa_SemiDist.f90               the model
!> including their single-precision arithmetic and the rounding of the intermediate
!> text files. This module holds those legacy parts.
module wetspa_semi
  use wetspa_kinds, only: sp, dp
  use wetspa_io, only: fail
  use wetspa_processes, only: global_params_t, interception_capacity
  implicit none
  private

  public :: semi_legacy_t, semi_legacy_state_t, semi_legacy_flux_t
  public :: legacy_mean_parameters, legacy_semi_setup, station_weights, subbasin_series
  public :: semi_legacy_step

  !> Mean_SP.txt columns, in file order.
  integer, parameter, public :: MSP_RUNOFF = 1, MSP_SLOPE = 2, MSP_COND = 3, MSP_POROSITY = 4, &
    MSP_FIELDCAP = 5, MSP_POREINDEX = 6, MSP_WILTING = 7, MSP_RESIDUAL = 8, MSP_INTERC_MAX = 9, &
    MSP_INTERC_MIN = 10, MSP_DEPRESSION = 11, MSP_ROOTDEPTH = 12, MSP_IMP = 13, MSP_AREA = 14, MSP_N = 14
  !> Their F formats in Mean_SP.f90.
  character(len=8), parameter :: MSP_FMT(MSP_N) = [character(len=8) :: '(f11.4)', '(f10.4)', &
    '(f12.4)', '(f11.4)', '(f9.4)', '(f10.4)', '(f10.4)', '(f11.4)', '(f10.4)', '(f11.4)', &
    '(f11.4)', '(f10.3)', '(f10.4)', '(f12.4)']

  !> Subbasin parameters as WetSpa_SemiDist.f90 holds them after its unit conversions.
  type :: semi_legacy_t
    integer :: n = 0
    real(dp), allocatable :: runoff_co(:), slope(:), conductivity(:), porosity(:), field_capacity(:), &
      pore_index(:), wilting(:), residual(:), interc_max(:), interc_min(:), depression(:), imp(:), &
      area(:), weight(:), ki_sub(:), kg_sub(:), init_ss(:)
  end type semi_legacy_t

  type :: semi_legacy_state_t
    real(dp) :: ss = 0.0_dp, sint = 0.0_dp, sdep = 0.0_dp, gt = 0.0_dp, snow = 0.0_dp
  end type semi_legacy_state_t

  type :: semi_legacy_flux_t
    real(dp) :: interc = 0.0_dp, infil = 0.0_dp, ei = 0.0_dp, ed = 0.0_dp, es = 0.0_dp, eg = 0.0_dp
    real(dp) :: perco = 0.0_dp, rs = 0.0_dp, ri = 0.0_dp, rg = 0.0_dp, qg = 0.0_dp
  end type semi_legacy_flux_t

contains

  !> A single-precision value written with an F format and read back, as the legacy
  !> programs passed values through their text files.
  real(dp) function rounded(x, fmt) result(y)
    real(sp), intent(in) :: x
    character(*), intent(in) :: fmt
    character(len=32) :: buf
    integer :: ios
    write (buf, fmt) x
    read (buf, *, iostat=ios) y
    if (ios /= 0) call fail('legacy semi-distributed: value too large for its file format: '//trim(buf))
  end function rounded

  !> Mean_SP.f90: plain means of the parameter grids over the cells of each subbasin
  !> (watershed and runoff coefficient >= 0), in single precision. The impervious
  !> fraction is the share of urban cells (runoff coefficient < 1, Interc_max < 0.01)
  !> times one catchment-wide value from the urban cell with the smallest runoff
  !> coefficient. Area in km2. Values are rounded as written to Mean_SP.txt.
  subroutine legacy_mean_parameters(ws, runoff, slope, cond, por, fc, pidx, wilt, res, imax, imin, dep, &
                                    root, cellsize, nsubs, msp, ncell)
    real(dp), intent(in) :: ws(:, :), runoff(:, :), slope(:, :), cond(:, :), por(:, :), fc(:, :), &
      pidx(:, :), wilt(:, :), res(:, :), imax(:, :), imin(:, :), dep(:, :), root(:, :)
    real(dp), intent(in) :: cellsize
    integer, intent(in) :: nsubs
    real(dp), intent(out) :: msp(nsubs, MSP_N)
    integer, intent(out) :: ncell(nsubs)
    real(sp) :: mean(nsubs, 12), imp(nsubs), k_imp, kc, cg, area, v(12)
    integer :: i, j, s, k, nsize

    mean = 0.0_sp; imp = 0.0_sp; ncell = 0
    k_imp = 1.0_sp; kc = 0.0_sp
    do i = 1, size(ws, 1)
      do j = 1, size(ws, 2)
        if (ws(i, j) < 0.0_dp .or. runoff(i, j) < 0.0_dp) cycle
        s = nint(ws(i, j))
        if (s < 1 .or. s > nsubs) cycle      ! subbasin 0 made the legacy program crash
        ncell(s) = ncell(s) + 1
        v = real([runoff(i, j), slope(i, j), cond(i, j), por(i, j), fc(i, j), pidx(i, j), wilt(i, j), &
                  res(i, j), imax(i, j), imin(i, j), dep(i, j), root(i, j)], sp)
        do k = 1, 12
          mean(s, k) = mean(s, k) + v(k)
        end do
        if (v(1) < 1.0_sp .and. v(9) < 0.01_sp) then
          imp(s) = imp(s) + 1.0_sp
          if (v(1) < k_imp) then
            k_imp = v(1); kc = v(3)
          end if
        end if
      end do
    end do
    if (kc > 100.0_sp) then
      cg = 0.14_sp
    else if (kc > 50.0_sp) then
      cg = 0.18_sp
    else if (kc > 20.0_sp) then
      cg = 0.21_sp
    else if (kc > 10.0_sp) then
      cg = 0.24_sp
    else if (kc > 5.0_sp) then
      cg = 0.28_sp
    else if (kc > 4.0_sp) then
      cg = 0.31_sp
    else if (kc > 3.0_sp) then
      cg = 0.34_sp
    else if (kc > 2.0_sp) then
      cg = 0.38_sp
    else if (kc > 1.3_sp) then
      cg = 0.41_sp
    else if (kc > 1.0_sp) then
      cg = 0.44_sp
    else if (kc > 0.5_sp) then
      cg = 0.48_sp
    else
      cg = 0.51_sp
    end if
    k_imp = int((k_imp - cg)/(1.0_sp - cg)*100)/100.0_sp
    nsize = int(cellsize)
    area = real(nsize*nsize, sp)/1000000.0_sp
    do s = 1, nsubs
      if (ncell(s) == 0) call fail('legacy semi-distributed: a subbasin has no cells')
      do k = 1, 12
        mean(s, k) = mean(s, k)/ncell(s)
        msp(s, k) = rounded(mean(s, k), trim(MSP_FMT(k)))
      end do
      imp(s) = imp(s)/ncell(s)*k_imp
      msp(s, MSP_IMP) = rounded(imp(s), trim(MSP_FMT(MSP_IMP)))
      msp(s, MSP_AREA) = rounded(area*ncell(s), trim(MSP_FMT(MSP_AREA)))
    end do
  end subroutine legacy_mean_parameters

  !> WetSpa_SemiDist.f90: unit conversions of Mean_SP.txt, subbasin weights and the
  !> slope-scaled interflow and groundwater coefficients, initial soil moisture.
  !> `moist_sum` is the sum (not the mean, as in the legacy code) of moisture.asc over
  !> each subbasin, used when k_ss < 0.
  subroutine legacy_semi_setup(gp, dt, msp, cellsize, moist_sum, sl)
    type(global_params_t), intent(in) :: gp
    real(dp), intent(in) :: dt
    real(dp), intent(in) :: msp(:, :)
    real(dp), intent(in) :: cellsize
    real(dp), intent(in) :: moist_sum(:)
    type(semi_legacy_t), intent(out) :: sl
    real(dp) :: root, area_tot, slope_tot
    integer :: i, n, nsize

    n = size(msp, 1); sl%n = n
    allocate (sl%runoff_co(n), sl%slope(n), sl%conductivity(n), sl%porosity(n), sl%field_capacity(n), &
      sl%pore_index(n), sl%wilting(n), sl%residual(n), sl%interc_max(n), sl%interc_min(n), &
      sl%depression(n), sl%imp(n), sl%area(n), sl%weight(n), sl%ki_sub(n), sl%kg_sub(n), sl%init_ss(n))
    nsize = int(cellsize)
    area_tot = 0.0_dp; slope_tot = 0.0_dp
    do i = 1, n
      root = msp(i, MSP_ROOTDEPTH)
      sl%runoff_co(i) = msp(i, MSP_RUNOFF)
      sl%area(i) = max(real(real(nsize*nsize, sp), dp), msp(i, MSP_AREA)*1000000.0_dp)
      sl%field_capacity(i) = msp(i, MSP_FIELDCAP)*root*1000.0_dp
      sl%porosity(i) = msp(i, MSP_POROSITY)*root*1000.0_dp
      sl%depression(i) = max(real(0.01_sp, dp), msp(i, MSP_DEPRESSION))
      sl%wilting(i) = msp(i, MSP_WILTING)*root*1000.0_dp
      sl%residual(i) = msp(i, MSP_RESIDUAL)*root*1000.0_dp
      sl%conductivity(i) = msp(i, MSP_COND)*dt
      sl%pore_index(i) = msp(i, MSP_POREINDEX)
      sl%interc_max(i) = msp(i, MSP_INTERC_MAX)
      sl%interc_min(i) = msp(i, MSP_INTERC_MIN)
      sl%imp(i) = msp(i, MSP_IMP)
      sl%slope(i) = msp(i, MSP_SLOPE)/100.0_dp
      slope_tot = slope_tot + sl%slope(i)*sl%area(i)
      area_tot = area_tot + sl%area(i)
    end do
    slope_tot = slope_tot/area_tot
    do i = 1, n
      sl%weight(i) = sl%area(i)/area_tot
      sl%kg_sub(i) = gp%kg*(sl%slope(i)/slope_tot)**gp%gws_exp
      sl%ki_sub(i) = gp%ki*(sl%slope(i)/slope_tot)**2.0_dp
      if (gp%k_ss > 0.0_dp) then
        sl%init_ss(i) = sl%field_capacity(i)*gp%k_ss
      else
        sl%init_ss(i) = moist_sum(i)*(0.0_dp - gp%k_ss)
      end if
      if (sl%init_ss(i) > sl%porosity(i)) sl%init_ss(i) = sl%porosity(i)
    end do
  end subroutine legacy_semi_setup

  !> Fraction of each subbasin's cells in each station's Thiessen polygon: w(s, k).
  !> Only cells with `valid` count. Legacy: as RelDir_VMM_Subbasins_P_PET_T.f90, an
  !> integer count divided by a single-precision cell count.
  subroutine station_weights(ws, station, valid, nsubs, nstations, legacy, w)
    real(dp), intent(in) :: ws(:, :), station(:, :)
    logical, intent(in) :: valid(:, :)
    integer, intent(in) :: nsubs, nstations
    logical, intent(in) :: legacy
    real(dp), intent(out) :: w(nsubs, nstations)
    integer, allocatable :: cnt(:, :)      ! large with a forcing grid: kept off the stack
    integer :: ncell(nsubs), i, j, s, k
    allocate (cnt(nsubs, nstations), source=0)
    ncell = 0
    do i = 1, size(ws, 1)
      do j = 1, size(ws, 2)
        if (.not. valid(i, j)) cycle
        s = nint(ws(i, j)); k = nint(station(i, j))
        if (s < 1 .or. s > nsubs) cycle
        ncell(s) = ncell(s) + 1
        if (k >= 1 .and. k <= nstations) cnt(s, k) = cnt(s, k) + 1
      end do
    end do
    do s = 1, nsubs
      if (ncell(s) == 0) call fail('semi-distributed: a subbasin has no cell with Thiessen station codes')
      do k = 1, nstations
        if (legacy) then
          w(s, k) = real(cnt(s, k)/real(ncell(s), sp), dp)
        else
          w(s, k) = real(cnt(s, k), dp)/real(ncell(s), dp)
        end if
      end do
    end do
  end subroutine station_weights

  !> Subbasin series from station series: out(s, t) = sum_k w(s, k)*v(k, t). Legacy:
  !> single precision, negative values set to zero after each station (`clamp`), and
  !> rounded with `fmt` as written to Subbasin_*.txt.
  subroutine subbasin_series(v, w, legacy, clamp, fmt, out)
    real(dp), intent(in) :: v(:, 0:), w(:, :)
    logical, intent(in) :: legacy, clamp
    character(*), intent(in) :: fmt
    real(dp), intent(out) :: out(:, 0:)
    real(sp) :: acc
    integer :: s, k, t
    do t = 0, ubound(v, 2)
      do s = 1, size(w, 1)
        if (legacy) then
          acc = 0.0_sp
          do k = 1, size(w, 2)
            acc = acc + real(v(k, t), sp)*real(w(s, k), sp)
            if (clamp .and. acc < 0.0_sp) acc = 0.0_sp
          end do
          out(s, t) = rounded(acc, fmt)
        else
          out(s, t) = dot_product(w(s, :), v(:, t))
          if (clamp) out(s, t) = max(0.0_dp, out(s, t))
        end if
      end do
    end do
  end subroutine subbasin_series

  !> One time step of one subbasin, as in WetSpa_SemiDist.f90 (subroutine SEMIMODEL).
  !> Single-precision literals of the legacy code are kept as such.
  subroutine semi_legacy_step(sl, i, gp, dt, doy, rain, pet_station, temp, st, fx)
    type(semi_legacy_t), intent(in) :: sl
    integer, intent(in) :: i              !< subbasin
    type(global_params_t), intent(in) :: gp
    real(dp), intent(in) :: dt            !< hours
    integer, intent(in) :: doy
    real(dp), intent(in) :: rain, pet_station, temp
    type(semi_legacy_state_t), intent(inout) :: st
    type(semi_legacy_flux_t), intent(out) :: fx
    real(dp) :: pet, sm, netp, cp, v_run, crain, depre, sdep1, cap_i, temp0, temp1, temp2
    logical :: frozen

    pet = pet_station*gp%k_ep
    sm = 0.0_dp; netp = 0.0_dp; frozen = .false.

    ! ---- snow ---------------------------------------------------------------
    if (gp%k_snow >= 0.0_dp) then
      if (temp <= gp%t0) then
        st%snow = st%snow + rain
        st%sint = 0.0_dp
        st%sdep = 0.0_dp
        frozen = .true.
      else if (st%snow > 0.0_dp) then
        sm = min(gp%k_snow*(temp - gp%t0)*dt/24 + gp%k_rain*rain*(temp - gp%t0)*dt/24, st%snow)
        st%snow = st%snow - sm
      end if
    end if

    if (.not. frozen) then
      ! ---- interception ---------------------------------------------------------
      if (rain > 0.0_dp .or. st%sint > 0.0_dp) then
        cap_i = interception_capacity(sl%interc_min(i), sl%interc_max(i), doy)
        if (pet < st%sint) then
          fx%ei = pet
        else
          fx%ei = st%sint
        end if
        if (rain <= cap_i - st%sint) then
          fx%interc = rain
        else
          fx%interc = max(0.0_dp, cap_i - st%sint)
        end if
        st%sint = max(0.0_dp, st%sint + fx%interc - fx%ei)
        netp = rain - fx%interc
      else
        st%sint = 0.0_dp
      end if

      ! ---- rainfall excess and infiltration ----------------------------------------
      netp = netp + sm
      if (netp > 0.0_dp) then
        if (netp >= gp%p_max) then
          cp = 1.0_dp
        else
          cp = gp%k_run - (gp%k_run - 1.0_dp)*rain/gp%p_max
        end if
        v_run = min(1.0_dp, sl%imp(i) + (sl%runoff_co(i) - sl%imp(i))*(st%ss/sl%porosity(i))**cp)
        fx%rs = netp*v_run
        fx%infil = netp*(1 - v_run)
        if (st%ss > real(0.9_sp, dp)*sl%porosity(i)) then
          fx%rs = netp
          fx%infil = 0.0_dp
        end if
      end if

      ! ---- depression and overland flow --------------------------------------------
      if (fx%rs > 0.0_dp) then
        if ((pet - fx%ei) < st%sdep) then
          fx%ed = pet - fx%ei
        else
          fx%ed = st%sdep
        end if
        sdep1 = st%sdep
        crain = fx%rs - sl%depression(i)*log(real(1.0001_sp, dp) - st%sdep/sl%depression(i))
        depre = fx%rs*exp(0.0_dp - crain/sl%depression(i))
        st%sdep = max(0.0_dp, st%sdep + depre - fx%ed)
        if (st%sdep >= sl%depression(i)) then
          depre = sl%depression(i) - sdep1
          st%sdep = sl%depression(i)
        end if
        fx%rs = fx%rs - depre
      else if (st%sdep > 0.0_dp) then
        if ((pet - fx%ei) < st%sdep) then
          fx%ed = pet - fx%ei
        else
          fx%ed = st%sdep
        end if
        v_run = sl%runoff_co(i)*st%ss/sl%porosity(i)
        fx%infil = max(0.0_dp, (st%sdep - fx%ed)*(1 - v_run))
        st%sdep = st%sdep - fx%ed - fx%infil
        fx%rs = 0.0_dp
      else
        st%sdep = 0.0_dp
        fx%rs = 0.0_dp
      end if

      ! ---- evapotranspiration from soil -------------------------------------------
      if (st%ss > sl%residual(i)) then
        if (st%ss < sl%field_capacity(i)) then
          fx%es = (pet - fx%ei - fx%ed)*((st%ss - sl%wilting(i))/(sl%field_capacity(i) - sl%wilting(i)))
        else
          fx%es = max(0.0_dp, pet - fx%ei - fx%ed)
        end if
      end if
      if (sl%imp(i) > 0.0_dp) fx%es = fx%es*(1 - sl%imp(i))

      ! ---- groundwater recharge and interflow --------------------------------------
      temp0 = max(0.0_dp, st%ss - fx%es - sl%residual(i))
      temp1 = sl%porosity(i) - sl%residual(i)
      if ((st%ss - fx%es) > sl%field_capacity(i)) then
        fx%perco = sl%conductivity(i)*(temp0/temp1)**sl%pore_index(i)
      end if
      temp2 = max(0.0_dp, st%ss - fx%es - fx%perco - sl%residual(i))
      if ((st%ss - fx%es - fx%perco) > sl%field_capacity(i)) then
        fx%ri = sl%ki_sub(i)*sl%slope(i)*sl%conductivity(i)*(temp2/temp1)**sl%pore_index(i)
      end if
    end if

    ! ---- groundwater reservoir (linear) -------------------------------------------
    fx%rg = sl%kg_sub(i)*st%gt**1.0_dp
    fx%qg = fx%rg*sl%area(i)/1000.0_dp/dt/3600.0_dp
    fx%eg = (pet - fx%ei - fx%ed - fx%es)*st%gt/gp%g_max
    st%gt = max(0.0_dp, st%gt + fx%perco - fx%rg - fx%eg)

    ! ---- soil water balance ---------------------------------------------------------
    st%ss = max(0.0_dp, st%ss + fx%infil - fx%es - fx%perco - fx%ri)
  end subroutine semi_legacy_step

end module wetspa_semi
