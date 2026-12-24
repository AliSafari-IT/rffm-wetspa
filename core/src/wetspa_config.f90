!> Run configuration, read from a Fortran namelist file.
!>
!> Example (every option: WetSpa docs, io-spec.md):
!>
!>   &run
!>     grid_dir = 'grids', precip_file = 'P.txt', pet_file = 'PET.txt',
!>     output_dir = 'out', dt_hours = 24, routing = 'river', model = 'distributed'
!>   /
!>   &parameters
!>     ki = 1.545, kg = 0.0131, k_ss = 1.019, k_ep = 1.182, g0 = 8.66, g_max = 390.3,
!>     k_run = 2.31, p_max = 500.0
!>   /
!>   &maps
!>     map_var(1) = 'runoff', map_start(1) = 1999010100, map_end(1) = 2009123100
!>   /
!>   &gauges
!>     gauge_name(1) = 'tahlequah', gauge_subbasin(1) = 7, gauge_obs_file(1) = 'Q_talo2.txt'
!>   /
module wetspa_config
  use wetspa_kinds, only: dp, i8, MAX_PATH
  use wetspa_processes, only: global_params_t
  use wetspa_io, only: fail, file_exists
  implicit none
  private

  public :: config_t, map_request_t, gauge_t, read_config, MAP_NAMES, MAX_MAPS, MAX_GAUGES

  integer, parameter :: MAX_MAPS = 100
  integer, parameter :: MAX_GAUGES = 200
  character(len=18), parameter :: MAP_NAMES(5) = [character(len=18) :: &
    'runoff', 'interflow', 'recharge', 'moisture', 'evapotranspiration']

  !> One requested spatial output: a map of `var` accumulated over a period.
  type :: map_request_t
    integer :: var = 0             !< index into MAP_NAMES
    real(dp) :: t_start = 0.0_dp   !< YYYYMMDDHH (inclusive)
    real(dp) :: t_end = 0.0_dp
    integer :: seq = 0             !< sequence number per variable (file suffix)
  end type map_request_t

  !> A discharge gauge at the outlet of a subbasin (stream link).
  type :: gauge_t
    character(len=32) :: name = ''
    integer :: subbasin = 0
    character(len=MAX_PATH) :: obs_file = ''   !< observed discharge (m3/s), optional
  end type gauge_t

  type :: config_t
    character(len=MAX_PATH) :: grid_dir = '.'
    character(len=MAX_PATH) :: precip_file = ''
    character(len=MAX_PATH) :: pet_file = ''
    character(len=MAX_PATH) :: temp_file = ''
    !> Gridded forcing (wetspa_gridded), each instead of the values of the station table and
    !> its Thiessen grid. precip_file still gives the time steps.
    character(len=MAX_PATH) :: precip_grid_file = ''
    character(len=MAX_PATH) :: pet_grid_file = ''
    character(len=MAX_PATH) :: temp_grid_file = ''
    character(len=MAX_PATH) :: obs_discharge_file = ''
    character(len=MAX_PATH) :: output_dir = 'output'
    character(len=128) :: title = 'wetspa'
    real(dp) :: dt_hours = 24.0_dp
    integer :: dt = 24
    !> 'outlet': cell IUH straight to the catchment outlet (T0_h, delta_h; legacy choice 1)
    !> 'river' : cell IUH to the subbasin river, then river IUH (T0_s, delta_s; legacy choice 2)
    character(len=16) :: routing = 'river'
    !> 'distributed': every grid cell is simulated (fully distributed WetSpa)
    !> 'semi'       : one lumped store per subbasin, with subbasin-mean parameters and
    !>                forcing and a subbasin IUH (semi-distributed WetSpa, #3)
    character(len=16) :: model = 'distributed'
    !> 'original'  : runoff coefficient C*(SM/porosity)**alpha
    !> 'antecedent': high-flow scheme with parameters m7, m8 (WetSpa docs: science-roadmap.md, package 6)
    character(len=16) :: runoff_scheme = 'original'
    !> Exponent of the unsaturated conductivity Ks*((SM-res)/(porosity-res))**exponent:
    !> 'table'       : the value p of the poreindex grid, as the legacy model
    !> 'brooks_corey': 3 + 2/B with p = 1/B, thesis Eq. 3.6 (WetSpa docs: dmip2.md)
    character(len=16) :: drainage_exponent = 'table'
    logical :: legacy_compat = .false.
    logical :: quiet = .false.
    logical :: write_uh = .false.   !< write the unit hydrographs (uh_cell.txt, uh_river.txt)
    type(global_params_t) :: params
    integer :: nmaps = 0
    type(map_request_t) :: maps(MAX_MAPS)
    integer :: ngauges = 0
    type(gauge_t) :: gauges(MAX_GAUGES)
  end type config_t

contains

  subroutine read_config(path, cfg)
    character(*), intent(in) :: path
    type(config_t), intent(out) :: cfg

    character(len=MAX_PATH) :: grid_dir, precip_file, pet_file, temp_file, obs_discharge_file, output_dir
    character(len=MAX_PATH) :: precip_grid_file, pet_grid_file, temp_grid_file
    character(len=128) :: title
    character(len=16) :: routing, runoff_scheme, drainage_exponent, model
    real(dp) :: dt_hours
    logical :: legacy_compat, quiet, write_uh
    real(dp) :: ki, kg, k_ss, k_ep, g0, g_max, t0, k_snow, k_rain, k_run, p_max, gws_exp
    real(dp) :: m7, m8, cpe_reset_hours
    character(len=24) :: map_var(MAX_MAPS)
    integer(i8) :: map_start(MAX_MAPS), map_end(MAX_MAPS)
    character(len=32) :: gauge_name(MAX_GAUGES)
    integer :: gauge_subbasin(MAX_GAUGES)
    character(len=MAX_PATH), allocatable :: gauge_obs_file(:)   ! large: kept off the stack
    integer :: unit, ios, i, k, nseq(5)
    character(len=256) :: msg

    namelist /run/ title, grid_dir, precip_file, pet_file, temp_file, obs_discharge_file, &
      output_dir, dt_hours, routing, runoff_scheme, model, legacy_compat, quiet, write_uh, &
      precip_grid_file, pet_grid_file, temp_grid_file, drainage_exponent
    namelist /parameters/ ki, kg, k_ss, k_ep, g0, g_max, t0, k_snow, k_rain, k_run, p_max, gws_exp, &
      m7, m8, cpe_reset_hours
    namelist /maps/ map_var, map_start, map_end
    namelist /gauges/ gauge_name, gauge_subbasin, gauge_obs_file

    if (.not. file_exists(path)) call fail('configuration file not found: '//trim(path))
    open (newunit=unit, file=trim(path), status='old', action='read')

    title = cfg%title; grid_dir = cfg%grid_dir; precip_file = ''; pet_file = ''; temp_file = ''
    precip_grid_file = ''; pet_grid_file = ''; temp_grid_file = ''
    obs_discharge_file = ''; output_dir = cfg%output_dir; dt_hours = cfg%dt_hours
    routing = cfg%routing; runoff_scheme = cfg%runoff_scheme; model = cfg%model
    drainage_exponent = cfg%drainage_exponent
    legacy_compat = .false.; quiet = .false.; write_uh = .false.
    read (unit, nml=run, iostat=ios, iomsg=msg)
    if (ios /= 0) call fail('in &run of '//trim(path)//': '//trim(msg))

    associate (p => cfg%params)
      ki = p%ki; kg = p%kg; k_ss = p%k_ss; k_ep = p%k_ep; g0 = p%g0; g_max = p%g_max
      t0 = p%t0; k_snow = p%k_snow; k_rain = p%k_rain; k_run = p%k_run; p_max = p%p_max
      gws_exp = p%gws_exp; m7 = p%m7; m8 = p%m8; cpe_reset_hours = p%cpe_reset_hours
    end associate
    rewind (unit)
    read (unit, nml=parameters, iostat=ios, iomsg=msg)
    if (ios /= 0) call fail('in &parameters of '//trim(path)//': '//trim(msg))

    map_var = ''; map_start = 0; map_end = 0
    rewind (unit)
    read (unit, nml=maps, iostat=ios, iomsg=msg)
    if (ios > 0) call fail('in &maps of '//trim(path)//': '//trim(msg))

    allocate (gauge_obs_file(MAX_GAUGES))
    gauge_name = ''; gauge_subbasin = 0; gauge_obs_file = ''
    rewind (unit)
    read (unit, nml=gauges, iostat=ios, iomsg=msg)
    if (ios > 0) call fail('in &gauges of '//trim(path)//': '//trim(msg))
    close (unit)

    cfg%title = title; cfg%grid_dir = grid_dir; cfg%precip_file = precip_file
    cfg%pet_file = pet_file; cfg%temp_file = temp_file; cfg%obs_discharge_file = obs_discharge_file
    cfg%output_dir = output_dir; cfg%dt_hours = dt_hours; cfg%routing = routing
    cfg%legacy_compat = legacy_compat; cfg%quiet = quiet; cfg%write_uh = write_uh
    cfg%precip_grid_file = precip_grid_file; cfg%pet_grid_file = pet_grid_file
    cfg%temp_grid_file = temp_grid_file
    cfg%runoff_scheme = runoff_scheme
    cfg%drainage_exponent = drainage_exponent
    cfg%model = model
    cfg%params = global_params_t(ki, kg, k_ss, k_ep, g0, g_max, t0, k_snow, k_rain, k_run, p_max, gws_exp, &
      runoff_scheme == 'antecedent', m7, m8, cpe_reset_hours)

    ! ---- validation -------------------------------------------------------------
    if (len_trim(precip_file) == 0) call fail('&run: precip_file is required')
    if (len_trim(pet_file) == 0 .and. len_trim(pet_grid_file) == 0) &
      call fail('&run: pet_file or pet_grid_file is required')
    if (legacy_compat .and. len_trim(precip_grid_file)+len_trim(pet_grid_file)+len_trim(temp_grid_file) > 0) &
      call fail('&run: gridded forcing cannot be used with legacy_compat')
    if (dt_hours < 1.0_dp .or. abs(dt_hours - nint(dt_hours)) > 1.0e-9_dp) &
      call fail('&run: dt_hours must be a whole number of hours >= 1')
    cfg%dt = nint(dt_hours)
    if (routing /= 'outlet' .and. routing /= 'river') call fail("&run: routing must be 'outlet' or 'river'")
    if (model /= 'distributed' .and. model /= 'semi') call fail("&run: model must be 'distributed' or 'semi'")
    if (k_snow >= 0.0_dp .and. len_trim(temp_file) == 0 .and. len_trim(temp_grid_file) == 0) &
      call fail('&run: temp_file or temp_grid_file is required when k_snow >= 0 (snow enabled)')
    if (p_max <= 0.0_dp) call fail('&parameters: p_max must be > 0')
    if (g_max <= 0.0_dp) call fail('&parameters: g_max must be > 0')
    if (runoff_scheme /= 'original' .and. runoff_scheme /= 'antecedent') &
      call fail("&run: runoff_scheme must be 'original' or 'antecedent'")
    if (drainage_exponent /= 'table' .and. drainage_exponent /= 'brooks_corey') &
      call fail("&run: drainage_exponent must be 'table' or 'brooks_corey'")
    if (drainage_exponent == 'brooks_corey' .and. legacy_compat) &
      call fail("&run: drainage_exponent = 'brooks_corey' cannot be used with legacy_compat")
    if (runoff_scheme == 'antecedent') then
      if (legacy_compat) call fail("&run: runoff_scheme = 'antecedent' cannot be used with legacy_compat")
      if (m7 < 0.0_dp) call fail('&parameters: m7 >= 0 is required with the antecedent runoff scheme')
      if (m8 <= 0.0_dp) call fail('&parameters: m8 > 0 is required with the antecedent runoff scheme')
      if (cpe_reset_hours <= 0.0_dp) call fail('&parameters: cpe_reset_hours must be > 0')
    end if

    nseq = 0
    do i = 1, MAX_MAPS
      if (len_trim(map_var(i)) == 0) cycle
      k = findloc(MAP_NAMES, trim(map_var(i)), dim=1)
      if (k == 0) call fail('&maps: unknown map_var "'//trim(map_var(i))// &
        '" (use runoff, interflow, recharge, moisture or evapotranspiration)')
      if (map_end(i) < map_start(i)) call fail('&maps: map_end before map_start')
      cfg%nmaps = cfg%nmaps + 1
      nseq(k) = nseq(k) + 1
      cfg%maps(cfg%nmaps) = map_request_t(k, real(map_start(i), dp), real(map_end(i), dp), nseq(k))
    end do
    do i = 1, MAX_GAUGES
      if (len_trim(gauge_name(i)) == 0 .and. gauge_subbasin(i) == 0) cycle
      if (len_trim(gauge_name(i)) == 0) call fail('&gauges: every gauge needs a gauge_name')
      if (verify(trim(gauge_name(i)), &
          'abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_') /= 0) &
        call fail('&gauges: gauge_name "'//trim(gauge_name(i))//'" may contain only letters, digits and _')
      if (gauge_subbasin(i) < 1) call fail('&gauges: gauge "'//trim(gauge_name(i))//'" needs gauge_subbasin >= 1')
      do k = 1, cfg%ngauges
        if (cfg%gauges(k)%name == gauge_name(i)) call fail('&gauges: duplicate gauge_name "'//trim(gauge_name(i))//'"')
      end do
      cfg%ngauges = cfg%ngauges + 1
      cfg%gauges(cfg%ngauges) = gauge_t(gauge_name(i), gauge_subbasin(i), gauge_obs_file(i))
    end do
    if (cfg%ngauges > 0 .and. routing /= 'river') &
      call fail("&gauges: gauges need routing = 'river' (runoff is then kept per subbasin)")
    if (model == 'semi' .and. legacy_compat .and. (cfg%ngauges > 0 .or. cfg%nmaps > 0)) &
      call fail("the semi-distributed model with legacy_compat has no gauges or maps")
  end subroutine read_config

end module wetspa_config
