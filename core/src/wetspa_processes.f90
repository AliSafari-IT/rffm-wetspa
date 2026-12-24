!> Cell-scale hydrological processes of the WetSpa model.
!>
!> Each grid cell is a set of storages (snow, interception, depression, root-zone
!> soil moisture) updated once per time step. The order of processes, the
!> equations and the numerical constants are those of the calibrated legacy model
!> (legacy/WetSpa_Module.f90, subroutine WetSpa_Distributed_Model), so results stay
!> comparable with published WetSpa studies.
!>
!> Units: water depths in mm per time step, temperature in degC, conductivity in
!> mm per time step (already multiplied by the time step), slope in m/m.
module wetspa_processes
  use wetspa_kinds, only: sp, dp, PI_LEGACY
  use, intrinsic :: ieee_arithmetic, only: ieee_is_nan
  implicit none
  private

  public :: global_params_t, cell_params_t, cell_state_t, cell_fluxes_t, nan_memory_t
  public :: cell_step, interception_capacity, impervious_fraction, impervious_grid
  public :: brooks_corey_exponent

  !> Numerical constants of the legacy model. They were single-precision literals
  !> in the original code; the promoted values are kept on purpose.
  real(dp), parameter :: SATURATION_FRACTION = real(0.9_sp, dp)  !< SM/porosity above which all net rain runs off
  real(dp), parameter :: FULL_RUNOFF_COEFF = real(0.99_sp, dp)     !< runoff coefficient treated as fully impervious
  real(dp), parameter :: URBAN_INTERC_MAX = real(0.01_sp, dp)      !< Interc_max below which a cell is urban / bare
  real(dp), parameter :: URBAN_ET_FACTOR = real(0.3_sp, dp)        !< soil evaporation reduction for urban cells
  real(dp), parameter :: SEASON_EXPONENT = real(1.35_sp, dp)
  real(dp), parameter :: SEASON_SCALE = real(2.55_sp, dp)

  !> Global (catchment-wide) calibration parameters.
  type :: global_params_t
    real(dp) :: ki = 1.0_dp        !< interflow scaling factor (-)
    real(dp) :: kg = 0.01_dp       !< groundwater recession coefficient (1/time step)
    real(dp) :: k_ss = 1.0_dp      !< initial soil moisture as fraction of field capacity; <0 reads moisture grid
    real(dp) :: k_ep = 1.0_dp      !< PET correction (plant) coefficient (-)
    real(dp) :: g0 = 10.0_dp       !< initial groundwater storage (mm)
    real(dp) :: g_max = 400.0_dp   !< maximum groundwater storage (mm)
    real(dp) :: t0 = 0.0_dp        !< snowmelt temperature threshold (degC)
    real(dp) :: k_snow = -1.0_dp   !< degree-day coefficient (mm/degC/day); <0 disables snow
    real(dp) :: k_rain = 0.0_dp    !< rain-on-snow melt coefficient (1/degC/day)
    real(dp) :: k_run = 1.0_dp     !< runoff-coefficient exponent at low rainfall intensity (-)
    real(dp) :: p_max = 100.0_dp   !< rainfall intensity at which the exponent reaches 1 (mm/time step)
    real(dp) :: gws_exp = 1.0_dp   !< groundwater outflow exponent (1 = linear reservoir)
    !> High-flow runoff scheme (Safari, 2012, Eq. 4.14; Safari & De Smedt, 2014, Eq. 3):
    !> once the antecedent effective rainfall CPe exceeds m7, the runoff coefficient of a
    !> pervious cell is 1 - exp(-PI/m8), PI being the rainfall intensity (mm/h).
    logical :: antecedent_runoff = .false.
    real(dp) :: m7 = -1.0_dp              !< CPe threshold (mm)
    real(dp) :: m8 = -1.0_dp              !< rainfall-intensity scaling (mm/h)
    real(dp) :: cpe_reset_hours = 24.0_dp !< CPe is emptied after this many hours without rain
  end type global_params_t

  !> Static parameters of one grid cell (already converted to model units).
  type :: cell_params_t
    real(dp) :: runoff_co = 0.0_dp       !< potential runoff coefficient (-)
    real(dp) :: field_capacity = 0.0_dp  !< mm in root zone
    real(dp) :: porosity = 0.0_dp        !< mm in root zone
    real(dp) :: wilting = 0.0_dp         !< mm in root zone
    real(dp) :: residual = 0.0_dp        !< mm in root zone
    real(dp) :: conductivity = 0.0_dp    !< mm per time step
    real(dp) :: pore_index = 0.0_dp      !< exponent of the unsaturated conductivity (-)
    real(dp) :: depression = 0.0_dp      !< depression storage capacity (mm)
    real(dp) :: interc_min = 0.0_dp      !< minimum interception capacity (mm)
    real(dp) :: interc_max = 0.0_dp      !< maximum interception capacity (mm)
    real(dp) :: slope = 0.0_dp           !< m/m
    real(dp) :: k_imp = 0.0_dp           !< impervious fraction for urban cells (-)
  end type cell_params_t

  !> Dynamic storages of one grid cell.
  type :: cell_state_t
    real(dp) :: snow = 0.0_dp
    real(dp) :: interception = 0.0_dp
    real(dp) :: depression = 0.0_dp
    real(dp) :: soil_moisture = 0.0_dp
    real(dp) :: cpe = 0.0_dp        !< antecedent effective rainfall (mm), antecedent runoff scheme
    real(dp) :: dry_hours = 0.0_dp  !< hours since it last rained, antecedent runoff scheme
  end type cell_state_t

  !> Fluxes of one grid cell over one time step (mm).
  type :: cell_fluxes_t
    real(dp) :: snowmelt = 0.0_dp
    real(dp) :: interception = 0.0_dp      !< rain added to interception storage
    real(dp) :: evap_interception = 0.0_dp
    real(dp) :: net_rain = 0.0_dp
    real(dp) :: surface_runoff = 0.0_dp    !< overland flow leaving the cell
    real(dp) :: infiltration = 0.0_dp
    real(dp) :: evap_depression = 0.0_dp
    real(dp) :: depression_fill = 0.0_dp
    real(dp) :: evap_soil = 0.0_dp
    real(dp) :: percolation = 0.0_dp       !< recharge to groundwater
    real(dp) :: interflow = 0.0_dp
    real(dp) :: actual_et = 0.0_dp         !< interception + depression + soil evaporation
    logical :: frozen = .false.            !< temperature at or below t0: precipitation stored as snow
  end type cell_fluxes_t

  !> Values the legacy model carried over from the previous cell or time step
  !> through shared variables. Used only in legacy-compatible mode, to reproduce
  !> the original results exactly (see WetSpa docs: legacy-review.md).
  type :: nan_memory_t
    real(dp) :: percolation = 0.0_dp  !< last percolation value: replaced a NaN percolation
    real(dp) :: snowmelt = 0.0_dp     !< last snowmelt: re-applied when T > T0 and no snow is left
    integer :: count = 0              !< number of NaN replacements
  end type nan_memory_t

contains

  !> Exponent 3 + 2/B of the unsaturated conductivity (Safari, 2012, Eq. 3.6) from the
  !> value p of the WetSpa soil table. p equals the parameter b of Cosby et al. (1984)
  !> for every texture class, which is 1/B, so the exponent is 3 + 2p.
  pure elemental function brooks_corey_exponent(p) result(exponent)
    real(dp), intent(in) :: p
    real(dp) :: exponent
    exponent = 3.0_dp + 2.0_dp*p
  end function brooks_corey_exponent

  !> Seasonal interception capacity (mm) for day of year `doy`.
  pure elemental function interception_capacity(interc_min, interc_max, doy) result(cap)
    real(dp), intent(in) :: interc_min, interc_max
    integer, intent(in) :: doy
    real(dp) :: cap, season
    season = (1.0_dp + sin(2.0_dp*PI_LEGACY*(real(doy, dp) - 87.0_dp)/365.0_dp))**SEASON_EXPONENT
    cap = interc_min + (interc_max - interc_min)*season/SEASON_SCALE
  end function interception_capacity

  !> Impervious fraction of a cell, from the legacy look-up of the soil-dependent
  !> runoff coefficient `cg` by saturated conductivity `kc` (mm/h).
  pure function impervious_fraction(k_imp, kc) result(fraction)
    real(dp), intent(in) :: k_imp  !< runoff coefficient of the cell (legacy: running maximum over cells)
    real(dp), intent(in) :: kc
    real(dp) :: fraction, cg
    if (kc > 100.0_dp) then
      cg = real(0.14_sp, dp)
    else if (kc > 50.0_dp) then
      cg = real(0.18_sp, dp)
    else if (kc > 20.0_dp) then
      cg = real(0.21_sp, dp)
    else if (kc > 10.0_dp) then
      cg = real(0.24_sp, dp)
    else if (kc > 5.0_dp) then
      cg = real(0.28_sp, dp)
    else if (kc > 4.0_dp) then
      cg = real(0.31_sp, dp)
    else if (kc > 3.0_dp) then
      cg = real(0.34_sp, dp)
    else if (kc > 2.0_dp) then
      cg = real(0.38_sp, dp)
    else if (kc > 1.3_dp) then
      cg = real(0.41_sp, dp)
    else if (kc > 1.0_dp) then
      cg = real(0.44_sp, dp)
    else if (kc > 0.5_dp) then
      cg = real(0.48_sp, dp)
    else
      cg = real(0.51_sp, dp)
    end if
    fraction = int((k_imp - cg)/(1.0_dp - cg)*100.0_dp)/100.0_dp
    fraction = max(0.0_dp, fraction)
  end function impervious_fraction

  !> Impervious fraction k_imp of every cell, before unit conversions.
  !>
  !> Legacy (`legacy = .true.`): for cells with a runoff coefficient and depression
  !> storage < 0.1, from the running maximum of the runoff coefficient over the cells
  !> read so far in row-major order, so the result depends on cell order (defect 20).
  !> Corrected (#2): per cell. The imperviousness grid where it holds a value (>= 0),
  !> else, for urban cells, from the cell's own runoff coefficient (land-use table).
  pure subroutine impervious_grid(runoff, depression, conductivity, interc_max, imperv, legacy, k_imp)
    real(dp), intent(in) :: runoff(:, :), depression(:, :), conductivity(:, :), interc_max(:, :)
    real(dp), intent(in) :: imperv(:, :)   !< fraction 0-1; < 0 where not given
    logical, intent(in) :: legacy
    real(dp), intent(out) :: k_imp(:, :)
    real(dp) :: running
    integer :: i, j
    k_imp = 0.0_dp; running = 0.0_dp
    do i = 1, size(runoff, 1)
      do j = 1, size(runoff, 2)
        if (legacy) then
          if (runoff(i, j) > 0.0_dp .and. depression(i, j) < real(0.1_sp, dp)) then
            running = max(running, runoff(i, j))
            k_imp(i, j) = impervious_fraction(running, conductivity(i, j))
          end if
        else if (imperv(i, j) >= 0.0_dp) then
          k_imp(i, j) = imperv(i, j)
        else if (runoff(i, j) > 0.0_dp .and. depression(i, j) < real(0.1_sp, dp) &
                 .and. interc_max(i, j) < URBAN_INTERC_MAX) then
          k_imp(i, j) = impervious_fraction(runoff(i, j), conductivity(i, j))
        end if
      end do
    end do
  end subroutine impervious_grid

  !> Advance one cell by one time step.
  !>
  !> Order: snow accumulation/melt, interception, rainfall excess and infiltration,
  !> depression storage, soil evaporation, percolation, interflow, soil water balance.
  subroutine cell_step(gp, cp, dt_hours, doy, rain, pet_station, temp, st, fx, legacy, memo)
    type(global_params_t), intent(in) :: gp
    type(cell_params_t), intent(in) :: cp
    real(dp), intent(in) :: dt_hours
    integer, intent(in) :: doy          !< day of year (interception seasonality)
    real(dp), intent(in) :: rain        !< mm
    real(dp), intent(in) :: pet_station !< station PET (mm), before the k_ep correction
    real(dp), intent(in) :: temp        !< degC (ignored when snow is disabled)
    type(cell_state_t), intent(inout) :: st
    type(cell_fluxes_t), intent(out) :: fx
    logical, intent(in) :: legacy   !< reproduce legacy carry-over quirks instead of the corrected behaviour
    type(nan_memory_t), intent(inout) :: memo

    real(dp) :: pet, cap_i, cp_exp, v_run, crain, s_dep1, temp1, temp2, base, infil_dep
    real(dp) :: cpe_prev

    pet = pet_station*gp%k_ep

    ! ---- antecedent effective rainfall: emptied after a dry period ---------------
    cpe_prev = st%cpe
    if (gp%antecedent_runoff) then
      if (rain > 0.0_dp) then
        st%dry_hours = 0.0_dp
      else
        st%dry_hours = st%dry_hours + dt_hours
        if (st%dry_hours >= gp%cpe_reset_hours) st%cpe = 0.0_dp
      end if
    end if

    ! ---- snow ---------------------------------------------------------------
    if (gp%k_snow >= 0.0_dp) then
      if (temp <= gp%t0) then
        ! Below the threshold all precipitation is stored as snow and every other
        ! process is switched off for this step; storages on the ground are reset.
        fx%frozen = .true.
        st%snow = st%snow + rain
        st%interception = 0.0_dp
        st%depression = 0.0_dp
        memo%snowmelt = 0.0_dp
        memo%percolation = 0.0_dp
        call soil_balance()
        return
      else if (st%snow > 0.0_dp) then
        fx%snowmelt = gp%k_snow*(temp - gp%t0)*dt_hours/24.0_dp &
                      + gp%k_rain*rain*(temp - gp%t0)*dt_hours/24.0_dp
        fx%snowmelt = min(fx%snowmelt, st%snow)
        st%snow = max(0.0_dp, st%snow - fx%snowmelt)
        memo%snowmelt = fx%snowmelt
      else if (legacy) then
        ! Legacy bug: the melt variable was not reset here, so the last melt value
        ! (from any cell) kept being added to net rain.
        fx%snowmelt = memo%snowmelt
      end if
    end if

    ! ---- interception -----------------------------------------------------------
    if (rain > 0.0_dp .or. st%interception > 0.0_dp) then
      cap_i = interception_capacity(cp%interc_min, cp%interc_max, doy)
      fx%evap_interception = min(pet, st%interception)
      if (rain <= cap_i - st%interception) then
        fx%interception = rain
      else
        fx%interception = cap_i - st%interception
      end if
      st%interception = st%interception + fx%interception - fx%evap_interception
      if (.not. legacy .and. st%interception < 0.0_dp) then
        ! The capacity shrank below the storage (seasonality) and evaporation took the
        ! rest: evaporate only what is there. Legacy let the storage go negative.
        fx%evap_interception = fx%evap_interception + st%interception
        st%interception = 0.0_dp
      end if
      fx%net_rain = rain - fx%interception
    else
      st%interception = 0.0_dp
    end if

    ! ---- rainfall excess and infiltration --------------------------------------
    fx%net_rain = fx%net_rain + fx%snowmelt
    if (fx%net_rain > 0.0_dp) then
      if (fx%net_rain >= gp%p_max) then
        cp_exp = 1.0_dp
      else
        ! Note: intensity uses gross rain, as in the legacy model.
        cp_exp = gp%k_run - (gp%k_run - 1.0_dp)*rain/gp%p_max
        ! Safari (2012), Eq. 3.3: alpha = max[1, m1 + (1 - m1) P/m2]. Without the max, a step
        ! with gross rain above p_max and net rain below it had an exponent below 1, even
        ! below 0, and dry soil then gave far more runoff than rain.
        if (.not. legacy) cp_exp = max(1.0_dp, cp_exp)
      end if
      if (cp%runoff_co > FULL_RUNOFF_COEFF .or. cp%porosity <= 0.0_dp) then
        v_run = 1.0_dp   ! impervious, or no soil store (water bodies, rock)
      else if (st%soil_moisture < 0.0_dp) then
        ! Only reachable in legacy mode (unbounded drainage): the legacy code raised a
        ! negative number to a real power (NaN), and MAX(0, NaN) gave 0. Written out here
        ! so that no NaN is produced.
        v_run = 0.0_dp
      else if (cp%interc_max < URBAN_INTERC_MAX .or. (.not. legacy .and. cp%k_imp > 0.0_dp)) then
        ! Corrected mode: any cell with an impervious fraction (e.g. from an
        ! imperviousness grid), not only urban cells.
        v_run = cp%k_imp + (cp%runoff_co - cp%k_imp)*(st%soil_moisture/cp%porosity)**cp_exp
        v_run = max(0.0_dp, v_run)
      else
        v_run = cp%runoff_co*(st%soil_moisture/cp%porosity)**cp_exp
        v_run = max(0.0_dp, v_run)
      end if
      ! High-flow scheme for pervious cells, once the previous step's CPe exceeds m7.
      if (gp%antecedent_runoff .and. cpe_prev > gp%m7 .and. cp%porosity > 0.0_dp &
          .and. st%soil_moisture >= 0.0_dp .and. cp%runoff_co <= FULL_RUNOFF_COEFF) then
        v_run = 1.0_dp - exp(-(rain/dt_hours)/gp%m8)
      end if
      fx%surface_runoff = fx%net_rain*v_run
      fx%infiltration = fx%net_rain*(1.0_dp - v_run)
      if (st%soil_moisture > SATURATION_FRACTION*cp%porosity) then
        fx%surface_runoff = fx%net_rain   ! saturation overland flow
        fx%infiltration = 0.0_dp
      end if
      ! CPe: rainfall on the surface minus interception, evaporation and infiltration.
      if (gp%antecedent_runoff) st%cpe = st%cpe + fx%surface_runoff
    end if

    ! ---- depression storage and overland flow -----------------------------------
    if (fx%surface_runoff > 0.0_dp .and. cp%depression > 0.0_dp) then
      fx%evap_depression = min(pet - fx%evap_interception, st%depression)
      s_dep1 = st%depression
      crain = fx%surface_runoff - cp%depression*log(1.0_dp - st%depression/cp%depression)
      fx%depression_fill = fx%surface_runoff*exp(0.0_dp - crain/cp%depression)
      st%depression = max(0.0_dp, st%depression + fx%depression_fill - fx%evap_depression)
      if (st%depression >= cp%depression) then
        if (legacy) then
          ! Legacy: the evaporation of this step is not taken from the full storage.
          fx%depression_fill = cp%depression - s_dep1
        else
          fx%depression_fill = cp%depression - s_dep1 + fx%evap_depression
        end if
        st%depression = cp%depression
      end if
      fx%surface_runoff = max(0.0_dp, fx%surface_runoff - fx%depression_fill)
    else if (st%depression > 0.0_dp) then
      if (pet - fx%evap_interception < st%depression) then
        fx%evap_depression = pet - fx%evap_interception
      else
        fx%evap_depression = st%depression
      end if
      if (cp%porosity > 0.0_dp) then
        v_run = cp%runoff_co*st%soil_moisture/cp%porosity
      else
        v_run = 1.0_dp
      end if
      ! Water left in depressions infiltrates.
      infil_dep = max(0.0_dp, (st%depression - fx%evap_depression)*(1.0_dp - v_run))
      if (legacy) then
        fx%infiltration = infil_dep     ! legacy: replaces the infiltration of net rain
      else
        fx%infiltration = fx%infiltration + infil_dep
      end if
      fx%depression_fill = 0.0_dp
      st%depression = st%depression - fx%evap_depression - infil_dep
      fx%surface_runoff = 0.0_dp
    else
      st%depression = 0.0_dp
      ! Legacy: without depression capacity the rainfall excess was dropped.
      if (legacy) fx%surface_runoff = 0.0_dp
    end if

    ! ---- soil evaporation and transpiration -------------------------------------
    if (st%soil_moisture > cp%residual) then
      if (st%soil_moisture < cp%field_capacity) then
        fx%evap_soil = (pet - fx%evap_interception - fx%evap_depression) &
                       *((st%soil_moisture - cp%wilting)/(cp%field_capacity - cp%wilting))
        ! Below the wilting point the legacy formula gives negative evaporation.
        if (.not. legacy) fx%evap_soil = max(0.0_dp, fx%evap_soil)
      else
        fx%evap_soil = max(0.0_dp, pet - fx%evap_interception - fx%evap_depression)
      end if
    end if
    if (cp%interc_max < URBAN_INTERC_MAX) then
      fx%evap_soil = fx%evap_soil*URBAN_ET_FACTOR
    else if (.not. legacy .and. cp%k_imp > 0.0_dp) then
      ! Only the pervious part evaporates soil water: cells with an imperviousness
      ! grid, and semi-distributed subbasins (mean k_imp, as WetSpa_SemiDist.f90).
      fx%evap_soil = fx%evap_soil*(1.0_dp - cp%k_imp)
    end if
    ! Legacy: evaporation was not limited by the water available above the residual content.
    if (.not. legacy) fx%evap_soil = min(fx%evap_soil, max(0.0_dp, st%soil_moisture - cp%residual))

    ! ---- percolation (groundwater recharge) -----------------------------------
    temp1 = cp%porosity - fx%evap_soil - cp%residual
    if (st%soil_moisture - fx%evap_soil > cp%field_capacity) then
      base = (st%soil_moisture - fx%evap_soil - cp%residual)/temp1
      if (.not. legacy) base = max(0.0_dp, base)
      ! A negative base gave NaN in the legacy code, then replaced by its NaN guard.
      if (base >= 0.0_dp) fx%percolation = cp%conductivity*base**cp%pore_index
      if (base < 0.0_dp .or. ieee_is_nan(fx%percolation)) then
        memo%count = memo%count + 1
        fx%percolation = memo%percolation   ! legacy: previous percolation value
      end if
      ! Legacy: drainage was not limited, so with long steps or permeable soils it could
      ! take the soil below field capacity, even below zero.
      if (.not. legacy) fx%percolation = min(fx%percolation, &
                                             st%soil_moisture - fx%evap_soil - cp%field_capacity)
    end if
    memo%percolation = fx%percolation

    ! ---- interflow --------------------------------------------------------------
    ! Interflow starts after percolation and stops below field capacity.
    temp2 = st%soil_moisture - fx%evap_soil - fx%percolation - cp%residual
    if (st%soil_moisture - fx%evap_soil - fx%percolation > cp%field_capacity) then
      base = temp2/temp1
      if (.not. legacy) base = max(0.0_dp, base)
      if (base >= 0.0_dp) fx%interflow = gp%ki*cp%slope*cp%conductivity*base**cp%pore_index
      if (base < 0.0_dp .or. ieee_is_nan(fx%interflow)) then
        memo%count = memo%count + 1
        fx%interflow = temp2                ! legacy: replaced by the drainable water
      end if
      if (.not. legacy) fx%interflow = min(fx%interflow, st%soil_moisture - fx%evap_soil &
                                           - fx%percolation - cp%field_capacity)
    end if

    call soil_balance()

  contains

    subroutine soil_balance()
      st%soil_moisture = st%soil_moisture + fx%infiltration - fx%evap_soil - fx%percolation - fx%interflow
      fx%actual_et = fx%evap_interception + fx%evap_depression + fx%evap_soil
    end subroutine soil_balance

  end subroutine cell_step

end module wetspa_processes
