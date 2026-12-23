!> Fully distributed WetSpa model: loads inputs, runs every grid cell through time,
!> routes runoff to the outlet and writes the outputs.
!>
!> Data flow
!>   grids (soil, land use, topography, Thiessen polygons)  ->  per-cell parameters
!>   station series (P, PET, T) via Thiessen codes,
!>     or forcing grids (wetspa_gridded)                     ->  per-cell forcing
!>   cell processes (wetspa_processes)                       ->  surface runoff, interflow, recharge
!>   cell IUH (wetspa_iuh)                                   ->  QS, QI at outlet / subbasin river
!>   subbasin groundwater reservoirs                         ->  QG
!>   river IUH                                               ->  QS, QI, QG at the outlet
!>   gauge IUH (river network, travel times to each gauge)   ->  QS, QI, QG at each gauge
module wetspa_model
  use, intrinsic :: iso_fortran_env, only: output_unit
  use wetspa_kinds, only: sp, dp, MAX_PATH
  use wetspa_config, only: config_t, MAP_NAMES
  use wetspa_processes, only: cell_params_t, cell_state_t, cell_fluxes_t, nan_memory_t, cell_step, &
    impervious_grid, brooks_corey_exponent
  use wetspa_iuh, only: uh_set_t, build_cell_uh, build_river_uh
  use wetspa_semi, only: semi_legacy_t, semi_legacy_state_t, semi_legacy_flux_t, legacy_mean_parameters, &
    legacy_semi_setup, station_weights, subbasin_series, semi_legacy_step, MSP_N
  use wetspa_network, only: river_network_t, build_network
  use wetspa_io
  use wetspa_gridded, only: gridded_t, open_gridded, locate_cells, number_used_cells, read_gridded
  use wetspa_calendar, only: day_of_year, legacy_calendar_t
  implicit none
  private
  public :: run_model, model_version

  character(len=*), parameter :: model_version = '2.0.0'

  !> Model inputs on the active cells, packed in row-major cell order.
  type :: cells_t
    integer :: n = 0
    integer, allocatable :: row(:), col(:), sub(:), ip(:), ie(:), it(:), uh(:)
    type(cell_params_t), allocatable :: par(:)
    logical, allocatable :: converted(:)   !< counted in its subbasin (legacy rule)
    real(dp), allocatable :: init_sm(:)     !< initial soil moisture from moisture.asc (k_ss < 0)
    real(dp), allocatable :: w(:)           !< grid cells represented (1; semi: cells of the subbasin)
    integer, allocatable :: grid_sub(:, :)  !< semi: subbasin of each active grid cell, for the maps
  end type cells_t

  !> Inputs of the semi-distributed model (model = 'semi').
  type :: semi_inputs_t
    logical :: on = .false.
    real(dp), allocatable :: wp(:, :), we(:, :), wt(:, :)   !< station weights per subbasin
    type(semi_legacy_t) :: legacy                           !< legacy-compatible mode only
  end type semi_inputs_t

  !> Gridded forcing in use; variables that are not `on` come from station tables.
  type :: forcing_grids_t
    type(gridded_t) :: p, e, t
  end type forcing_grids_t

  type :: forcing_t
    integer :: nsteps = 0                            !< Nr; step 0 is a warm-up step without forcing
    integer, allocatable :: year(:), month(:), day(:), doy(:)
    real(dp), allocatable :: hour(:), stamp(:)       !< stamp = YYYYMMDDHH
    real(dp), allocatable :: p(:, :), e(:, :), t(:, :), qobs(:)
    real(dp), allocatable :: qobs_g(:, :)            !< observed discharge per gauge (0:nr, ngauges)
    logical :: has_temp = .false., has_obs = .false.
    logical, allocatable :: has_obs_g(:)
  end type forcing_t

  !> Routing from the subbasins to the gauges.
  type :: gauges_t
    type(river_network_t) :: net
    type(uh_set_t), allocatable :: uh(:)        !< per gauge: one hydrograph per upstream subbasin
    logical, allocatable :: upstream(:, :)      !< (nsubs, ngauges): subbasin drains through the gauge
    real(dp), allocatable :: area_km2(:)
  end type gauges_t

contains

  subroutine run_model(cfg)
    type(config_t), intent(in) :: cfg

    type(grid_header_t) :: hdr
    type(cells_t) :: cells
    type(forcing_t) :: f
    type(uh_set_t) :: cell_uh, river_uh
    type(gauges_t) :: gauges
    type(semi_inputs_t) :: semi
    type(forcing_grids_t) :: grids
    logical, allocatable :: mask(:, :)
    integer :: nsubs, n_iuh_cells, nr, unit
    integer :: count0, count1, rate
    real(dp) :: area, n_avg
    integer, allocatable :: cell_sub(:)
    real(dp), allocatable :: kg_sub(:)
    ! time series (0:nr)
    real(dp), allocatable :: rain_h(:), temp_h(:), interc_h(:), infil_h(:), et_h(:), perc_h(:), &
      rs_h(:), ri_h(:), rg_h(:), gt_h(:), sm_h(:), qs(:), qi(:), qg(:)
    ! gauge series (0:nr, ngauges)
    real(dp), allocatable :: qs_g(:, :), qi_g(:, :), qg_g(:, :)
    ! subbasin series (0:nr, nsubs)
    real(dp), allocatable :: perc_s(:, :), pet_s(:, :), et_s(:, :), qs_s(:, :), qi_s(:, :)
    real(dp), allocatable :: maps(:, :, :)
    integer, allocatable :: nsm(:)
    type(nan_memory_t) :: memo
    character(len=256) :: msg

    call system_clock(count0, rate)
    call execute_command_line('mkdir -p "'//trim(cfg%output_dir)//'"')
    call say('WetSpa '//model_version//' - '//trim(cfg%title))

    call load_cells(cfg, hdr, cells, mask, nsubs, cell_sub, kg_sub, n_iuh_cells, cell_uh, river_uh, gauges, semi, &
      grids)
    area = hdr%cellsize*hdr%cellsize
    if (cfg%legacy_compat) then
      area = real(int(hdr%cellsize)*int(hdr%cellsize), dp)   ! legacy read the cell size as an integer
    end if
    ! Divisor for catchment-average series: the legacy model used the number of IUH cells.
    if (cfg%legacy_compat) then
      n_avg = real(n_iuh_cells, dp)
    else
      n_avg = sum(cells%w)
    end if

    if (cfg%write_uh) then
      call write_uh_file(join_path(cfg%output_dir, 'uh_cell.txt'), cell_uh)
      call write_uh_file(join_path(cfg%output_dir, 'uh_river.txt'), river_uh)
    end if
    call load_forcing(cfg, cells, semi, grids, f)
    nr = f%nsteps
    call say_grid('precipitation', grids%p)
    call say_grid('PET', grids%e)
    call say_grid('temperature', grids%t)
    if (semi%on) then
      write (msg, '(a,i0,a,i0,a)') 'semi-distributed: ', nsubs, ' subbasins, time steps: ', nr, ' '
    else
      write (msg, '(a,i0,a,i0,a,i0,a)') 'cells: ', cells%n, ', subbasins: ', nsubs, ', time steps: ', nr
    end if
    call say(msg)

    allocate (rain_h(0:nr), temp_h(0:nr), interc_h(0:nr), infil_h(0:nr), et_h(0:nr), perc_h(0:nr), &
      rs_h(0:nr), ri_h(0:nr), rg_h(0:nr), gt_h(0:nr), sm_h(0:nr), qs(0:nr), qi(0:nr), qg(0:nr), source=0.0_dp)
    allocate (perc_s(0:nr, nsubs), pet_s(0:nr, nsubs), et_s(0:nr, nsubs), qs_s(0:nr, nsubs), &
      qi_s(0:nr, nsubs), source=0.0_dp)
    allocate (maps(hdr%nrows, hdr%ncols, max(cfg%nmaps, 1)), source=0.0_dp)
    allocate (nsm(max(cfg%nmaps, 1)), source=0)
    allocate (qs_g(0:nr, cfg%ngauges), qi_g(0:nr, cfg%ngauges), qg_g(0:nr, cfg%ngauges), source=0.0_dp)

    if (semi%on .and. cfg%legacy_compat) then
      call simulate_semi_legacy()
    else
      call simulate_cells()
      call groundwater_and_routing()
    end if
    call say('writing the results')
    call write_outputs()

    call system_clock(count1)
    open (newunit=unit, file=trim(join_path(cfg%output_dir, 'run.json')), status='replace')
    write (unit, '(a)') '{'
    write (unit, '(3a)') '  "model": "wetspa", "version": "', model_version, '",'
    write (unit, '(3a)') '  "title": "', trim(cfg%title), '",'
    write (unit, '(a,i0,a,i0,a,i0,a)') '  "cells": ', nint(sum(cells%w)), ', "subbasins": ', nsubs, ', "time_steps": ', nr, ','
    write (unit, '(3a)') '  "variant": "', trim(cfg%model), '",'
    write (unit, '(a,i0,5a)') '  "dt_hours": ', cfg%dt, ', "routing": "', trim(cfg%routing), &
      '", "runoff_scheme": "', trim(cfg%runoff_scheme), '",'
    write (unit, '(3a)') '  "drainage_exponent": "', trim(cfg%drainage_exponent), '",'
    write (unit, '(3a,i0,a)') '  "legacy_compat": ', trim(merge('true ', 'false', cfg%legacy_compat)), &
      ', "nan_replacements": ', memo%count, ','
    write (unit, '(3a)') '  "flow_possible": ', trim(merge('true ', 'false', flow_possible())), ','
    call write_network_json(unit)
    write (unit, '(a,f12.3)') '  "runtime_seconds": ', real(count1 - count0, dp)/real(rate, dp)
    write (unit, '(a)') '}'
    close (unit)
    write (msg, '(a,f10.1,a)') 'done in ', real(count1 - count0, dp)/real(rate, dp), ' s'
    msg = 'done in '//trim(adjustl(msg(9:)))
    call say(msg)

  contains

    subroutine say(text)
      character(*), intent(in) :: text
      if (cfg%quiet) return
      write (output_unit, '(a)') 'wetspa: '//trim(text)
      flush (output_unit)    ! a file is written in blocks, and `run --progress` follows it
    end subroutine say

    subroutine say_grid(name, g)
      character(*), intent(in) :: name
      type(gridded_t), intent(in) :: g
      if (.not. g%on) return
      write (msg, '(2a,i0,a,i0,a,i0,a)') name, ' from a grid of ', g%nrows, ' x ', g%ncols, ' cells, ', &
        size(g%cell), ' of them over the catchment'
      call say(msg)
    end subroutine say_grid

    !> Time loop for every cell; fills the catchment and subbasin series.
    subroutine simulate_cells()
      type(cell_state_t) :: st
      type(cell_fluxes_t) :: fx
      real(dp), allocatable :: q_cell_s(:), q_cell_i(:)
      real(dp) :: pet, temp
      integer :: c, i, k, nt, ws, u, m, snow_month, progress_next, done
      character(len=64) :: line

      allocate (q_cell_s(0:nr), q_cell_i(0:nr))
      snow_month = 0
      if (nr >= 1) snow_month = f%month(1)
      do m = 1, cfg%nmaps
        if (MAP_NAMES(cfg%maps(m)%var) == 'moisture') then
          nsm(m) = count(f%stamp(0:nr) >= cfg%maps(m)%t_start .and. f%stamp(0:nr) <= cfg%maps(m)%t_end)
        end if
      end do

      progress_next = 1
      do c = 1, cells%n
        done = int(100.0_dp*c/cells%n)
        if (done >= progress_next) then
          write (line, '(a,i0,a)') 'simulating cells: ', done, '%'
          call say(line)
          progress_next = done + 1
        end if

        associate (p => cells%par(c))
          ! initial state
          st = cell_state_t()
          select case (snow_month)
          case (11); st%snow = 15.0_dp
          case (12); st%snow = 25.0_dp
          case (1);  st%snow = 35.0_dp
          case (2);  st%snow = 45.0_dp
          end select
          st%soil_moisture = initial_moisture(c)

          q_cell_s = 0.0_dp; q_cell_i = 0.0_dp
          ws = cells%sub(c)
          u = cells%uh(c)
          do i = 0, nr
            pet = f%e(cells%ie(c), i)
            temp = 0.0_dp
            if (f%has_temp) temp = f%t(cells%it(c), i)
            if (f%p(cells%ip(c), i) < 0.0_dp) then
              write (msg, '(a,i0)') 'negative precipitation at time step ', i
              call fail(msg)
            end if
            call cell_step(cfg%params, p, cfg%dt_hours, f%doy(i), f%p(cells%ip(c), i), pet, temp, &
              st, fx, cfg%legacy_compat, memo)

            ! route surface runoff and interflow with the cell IUH (one step delay)
            if (fx%surface_runoff > 0.0_dp) then
              do k = cell_uh%kmin(u), cell_uh%kmax(u)
                nt = k + i + 1
                if (nt <= nr) q_cell_s(nt) = q_cell_s(nt) + fx%surface_runoff/1000.0_dp &
                  *cell_uh%ordinate(u, k)*area*cells%w(c)/cfg%dt_hours/3600.0_dp
              end do
            end if
            if (fx%interflow > 0.0_dp) then
              do k = cell_uh%kmin(u), cell_uh%kmax(u)
                nt = k + i + 1
                if (nt <= nr) q_cell_i(nt) = q_cell_i(nt) + fx%interflow/1000.0_dp &
                  *cell_uh%ordinate(u, k)*area*cells%w(c)/cfg%dt_hours/3600.0_dp
              end do
            end if
            ! Legacy bug: on frozen steps the routed flow arriving at step i was skipped
            ! (a GOTO jumped over this accumulation), losing water in transit.
            if (.not. (cfg%legacy_compat .and. fx%frozen)) then
              if (cfg%routing == 'outlet') then
                qs(i) = qs(i) + q_cell_s(i)
                qi(i) = qi(i) + q_cell_i(i)
              else
                qs_s(i, ws) = qs_s(i, ws) + q_cell_s(i)
                qi_s(i, ws) = qi_s(i, ws) + q_cell_i(i)
              end if
            end if

            ! catchment averages (mm); w = grid cells this cell stands for
            associate (w => cells%w(c))
              rain_h(i) = rain_h(i) + f%p(cells%ip(c), i)*w/n_avg
              if (f%has_temp) temp_h(i) = temp_h(i) + temp*w/n_avg
              interc_h(i) = interc_h(i) + fx%interception*w/n_avg
              sm_h(i) = sm_h(i) + st%soil_moisture*w/n_avg
              infil_h(i) = infil_h(i) + fx%infiltration*w/n_avg
              et_h(i) = et_h(i) + fx%actual_et*w/n_avg
              rs_h(i) = rs_h(i) + fx%surface_runoff*w/n_avg
              ri_h(i) = ri_h(i) + fx%interflow*w/n_avg
              ! subbasin averages (mm) feeding the groundwater reservoirs
              perc_s(i, ws) = perc_s(i, ws) + fx%percolation*w/cell_sub(ws)
              pet_s(i, ws) = pet_s(i, ws) + pet*cfg%params%k_ep*w/cell_sub(ws)
              et_s(i, ws) = et_s(i, ws) + fx%actual_et*w/cell_sub(ws)
            end associate

            do m = 1, cfg%nmaps
              if (f%stamp(i) < cfg%maps(m)%t_start .or. f%stamp(i) > cfg%maps(m)%t_end) cycle
              associate (v => maps(cells%row(c), cells%col(c), m))
                select case (cfg%maps(m)%var)
                case (1); v = v + fx%surface_runoff
                case (2); v = v + fx%interflow
                case (3); v = v + fx%percolation
                case (4); v = v + st%soil_moisture
                case (5); v = v + fx%actual_et
                end select
              end associate
            end do
          end do
          do m = 1, cfg%nmaps
            if (cfg%maps(m)%var == 4 .and. nsm(m) > 0) then
              associate (v => maps(cells%row(c), cells%col(c), m))
                if (p%porosity > 0.0_dp .or. cfg%legacy_compat) then
                  v = v/nsm(m)/p%porosity    ! mean relative saturation
                else
                  v = 0.0_dp                 ! no soil store
                end if
              end associate
            end if
          end do
        end associate
      end do
      if (memo%count > 0) then
        write (msg, '(i0,a)') memo%count, ' NaN fluxes replaced (parameters outside their feasible range?)'
        call say(msg)
      end if
    end subroutine simulate_cells

    !> Legacy-compatible semi-distributed model (WetSpa_SemiDist.f90): subbasin by
    !> subbasin, with its groundwater reservoir inside the time loop.
    subroutine simulate_semi_legacy()
      type(semi_legacy_state_t) :: st
      type(semi_legacy_flux_t) :: fx
      real(dp), allocatable :: qs_sub(:), qi_sub(:), qg_sub(:), qsr_sub(:), qir_sub(:)
      real(dp) :: temp, wgt
      integer :: s, j, k, nt

      allocate (qs_sub(0:nr), qi_sub(0:nr), qg_sub(0:nr), qsr_sub(0:nr), qir_sub(0:nr))
      associate (sl => semi%legacy)
        do s = 1, nsubs
          st = semi_legacy_state_t(ss=sl%init_ss(s), gt=cfg%params%g0)
          qs_sub = 0.0_dp; qi_sub = 0.0_dp; qg_sub = 0.0_dp; qsr_sub = 0.0_dp; qir_sub = 0.0_dp
          wgt = sl%weight(s)
          do j = 1, nr
            temp = 0.0_dp
            if (f%has_temp) temp = f%t(s, j)
            call semi_legacy_step(sl, s, cfg%params, cfg%dt_hours, f%doy(j), f%p(s, j), f%e(s, j), temp, st, fx)

            rain_h(j) = rain_h(j) + f%p(s, j)*wgt
            if (f%has_temp) temp_h(j) = temp_h(j) + temp*wgt
            interc_h(j) = interc_h(j) + fx%interc*wgt
            sm_h(j) = sm_h(j) + st%ss*wgt
            infil_h(j) = infil_h(j) + fx%infil*wgt
            et_h(j) = et_h(j) + (fx%ei + fx%ed + fx%es + fx%eg)*wgt
            perc_h(j) = perc_h(j) + fx%perco*wgt
            rs_h(j) = rs_h(j) + fx%rs*wgt
            ri_h(j) = ri_h(j) + fx%ri*wgt
            rg_h(j) = rg_h(j) + fx%rg*wgt
            gt_h(j) = gt_h(j) + st%gt*wgt

            ! subbasin IUH (one step delay), groundwater through the river IUH
            if (fx%rs > 0.0_dp) then
              do k = cell_uh%kmin(s), cell_uh%kmax(s)
                nt = k + j + 1
                if (nt > nr) exit
                qs_sub(nt) = qs_sub(nt) + fx%rs/1000.0_dp*cell_uh%ordinate(s, k)*sl%area(s)/cfg%dt_hours/3600.0_dp
              end do
            end if
            if (fx%ri > 0.0_dp) then
              do k = cell_uh%kmin(s), cell_uh%kmax(s)
                nt = k + j + 1
                if (nt > nr) exit
                qi_sub(nt) = qi_sub(nt) + fx%ri/1000.0_dp*cell_uh%ordinate(s, k)*sl%area(s)/cfg%dt_hours/3600.0_dp
              end do
            end if
            do k = river_uh%kmin(s), river_uh%kmax(s)
              nt = k + j
              if (nt > nr) exit
              qg_sub(nt) = qg_sub(nt) + fx%qg*river_uh%ordinate(s, k)
            end do
            if (cfg%routing == 'river') then
              do k = river_uh%kmin(s), river_uh%kmax(s)
                nt = k + j
                if (nt > nr) exit
                qsr_sub(nt) = qsr_sub(nt) + qs_sub(j)*river_uh%ordinate(s, k)
                qir_sub(nt) = qir_sub(nt) + qi_sub(j)*river_uh%ordinate(s, k)
              end do
              qs(j) = qs(j) + qsr_sub(j)
              qi(j) = qi(j) + qir_sub(j)
            else
              qs(j) = qs(j) + qs_sub(j)
              qi(j) = qi(j) + qi_sub(j)
            end if
            qg(j) = qg(j) + qg_sub(j)
          end do
        end do
      end associate
    end subroutine simulate_semi_legacy

    real(dp) function initial_moisture(c) result(sm)
      integer, intent(in) :: c
      associate (p => cells%par(c))
        if (cfg%params%k_ss < 0.0_dp) then
          sm = cells%init_sm(c)
        else if (p%field_capacity > 0.0_dp) then
          sm = max(0.0_dp, p%field_capacity*cfg%params%k_ss)
        else if (cfg%legacy_compat) then
          sm = -999.0_dp
        else
          sm = 0.0_dp
        end if
      end associate
    end function initial_moisture

    !> Subbasin groundwater reservoirs and river routing to the outlet.
    subroutine groundwater_and_routing()
      real(dp), allocatable :: gt_s(:, :), v_eg(:)
      real(dp) :: v_rg, qg_s, eg_max, stamp, base
      integer :: i, j, k, nt, m, c, g

      allocate (gt_s(0:nr, nsubs), v_eg(nsubs), source=0.0_dp)
      gt_s(0, :) = cfg%params%g0
      do i = 1, nr
        eg_max = 0.0_dp
        do j = 1, nsubs
          base = gt_s(i - 1, j)
          if (.not. cfg%legacy_compat) base = max(0.0_dp, base)
          v_rg = kg_sub(j)*base**cfg%params%gws_exp
          if (.not. cfg%legacy_compat) v_rg = min(v_rg, base)   ! no more than there is
          qg_s = v_rg*cell_sub(j)*area/1000.0_dp/cfg%dt_hours/3600.0_dp
          v_eg(j) = (pet_s(i, j) - et_s(i, j))*gt_s(i - 1, j)/cfg%params%g_max
          ! Evaporation takes only what is left. Without these limits the storage went below
          ! zero, and with a small g_max and gws_exp > 1 it grew without end.
          if (.not. cfg%legacy_compat) v_eg(j) = max(0.0_dp, min(v_eg(j), base - v_rg))
          gt_s(i, j) = gt_s(i - 1, j) + perc_s(i, j) - v_rg - v_eg(j)
          perc_h(i) = perc_h(i) + perc_s(i, j)*cell_sub(j)/n_avg
          rg_h(i) = rg_h(i) + v_rg*cell_sub(j)/n_avg
          gt_h(i) = gt_h(i) + gt_s(i, j)*cell_sub(j)/n_avg
          if (v_eg(j) > 0.0_dp) then
            et_h(i) = et_h(i) + v_eg(j)*cell_sub(j)/n_avg
            eg_max = max(eg_max, v_eg(j))
          end if
          do k = river_uh%kmin(j), river_uh%kmax(j)
            nt = k + i
            if (nt <= nr) qg(nt) = qg(nt) + qg_s*river_uh%ordinate(j, k)
          end do
          do g = 1, cfg%ngauges
            if (.not. gauges%upstream(j, g)) cycle
            associate (uh => gauges%uh(g))
              do k = uh%kmin(j), uh%kmax(j)
                nt = k + i
                if (nt > nr) exit
                qg_g(nt, g) = qg_g(nt, g) + qg_s*uh%ordinate(j, k)
                qs_g(nt, g) = qs_g(nt, g) + qs_s(i, j)*uh%ordinate(j, k)
                qi_g(nt, g) = qi_g(nt, g) + qi_s(i, j)*uh%ordinate(j, k)
              end do
            end associate
          end do
          if (cfg%routing == 'river') then
            do k = river_uh%kmin(j), river_uh%kmax(j)
              nt = k + i
              if (nt <= nr) then
                qs(nt) = qs(nt) + qs_s(i, j)*river_uh%ordinate(j, k)
                qi(nt) = qi(nt) + qi_s(i, j)*river_uh%ordinate(j, k)
              end if
            end do
          end if
        end do
        ! evaporation from groundwater on the ET maps
        ! (legacy compared the period with the last time step instead of step i)
        stamp = merge(f%stamp(nr), f%stamp(i), cfg%legacy_compat)
        if (eg_max > 0.0_dp) then
          do m = 1, cfg%nmaps
            if (cfg%maps(m)%var /= 5) cycle
            if (stamp < cfg%maps(m)%t_start .or. stamp > cfg%maps(m)%t_end) cycle
            do c = 1, cells%n
              maps(cells%row(c), cells%col(c), m) = maps(cells%row(c), cells%col(c), m) + v_eg(cells%sub(c))
            end do
          end do
        end if
      end do
    end subroutine groundwater_and_routing

    subroutine write_outputs()
      integer :: u1, u2, i, m, g
      character(len=MAX_PATH) :: path
      character(len=24) :: ts
      character(len=8) :: suffix

      call open_new(u1, join_path(cfg%output_dir, 'discharge.csv'))
      write (u1, '(a)', advance='no') 'time,rain_mm,qs_m3s,qi_m3s,qg_m3s,q_m3s'
      if (f%has_obs) write (u1, '(a)', advance='no') ',q_obs_m3s'
      if (f%has_temp) write (u1, '(a)', advance='no') ',temp_c'
      write (u1, '(a)') ''
      call open_new(u2, join_path(cfg%output_dir, 'balance.csv'))
      write (u2, '(a)', advance='no') 'time,rain_mm,interception_mm,soil_moisture_mm,infiltration_mm,et_mm,' // &
        'percolation_mm,surface_runoff_mm,interflow_mm,groundwater_flow_mm,total_runoff_mm,groundwater_storage_mm'
      if (f%has_temp) write (u2, '(a)', advance='no') ',temp_c'
      write (u2, '(a)') ''
      do i = 1, nr
        ts = timestamp(i)
        write (u1, '(a,5(",",es22.14e3))', advance='no') trim(ts), rain_h(i), qs(i), qi(i), qg(i), &
          qs(i) + qi(i) + qg(i)
        if (f%has_obs) write (u1, '(",",es22.14e3)', advance='no') f%qobs(i)
        if (f%has_temp) write (u1, '(",",es22.14e3)', advance='no') temp_h(i)
        write (u1, '(a)') ''
        write (u2, '(a,11(",",es22.14e3))', advance='no') trim(ts), rain_h(i), interc_h(i), sm_h(i), &
          infil_h(i), et_h(i), perc_h(i), rs_h(i), ri_h(i), rg_h(i), rs_h(i) + ri_h(i) + rg_h(i), gt_h(i)
        if (f%has_temp) write (u2, '(",",es22.14e3)', advance='no') temp_h(i)
        write (u2, '(a)') ''
      end do
      close (u1); close (u2)

      if (cfg%ngauges > 0) then
        call open_new(u1, join_path(cfg%output_dir, 'gauges.csv'))
        write (u1, '(a)', advance='no') 'time'
        do g = 1, cfg%ngauges
          associate (nm => cfg%gauges(g)%name)
            write (u1, '(*(a))', advance='no') ',', trim(nm), '_qs_m3s,', trim(nm), '_qi_m3s,', &
              trim(nm), '_qg_m3s,', trim(nm), '_q_m3s'
            if (f%has_obs_g(g)) write (u1, '(3a)', advance='no') ',', trim(nm), '_q_obs_m3s'
          end associate
        end do
        write (u1, '(a)') ''
        do i = 1, nr
          write (u1, '(a)', advance='no') trim(timestamp(i))
          do g = 1, cfg%ngauges
            write (u1, '(4(",",es22.14e3))', advance='no') qs_g(i, g), qi_g(i, g), qg_g(i, g), &
              qs_g(i, g) + qi_g(i, g) + qg_g(i, g)
            if (f%has_obs_g(g)) write (u1, '(",",es22.14e3)', advance='no') f%qobs_g(i, g)
          end do
          write (u1, '(a)') ''
        end do
        close (u1)
      end if

      if (cfg%nmaps > 0) call execute_command_line('mkdir -p "'//trim(join_path(cfg%output_dir, 'maps'))//'"')
      if (allocated(cells%grid_sub) .and. cfg%nmaps > 0) then
        ! semi: every grid cell gets the value of its subbasin (kept at one cell of it)
        do g = 1, size(cells%grid_sub, 2)
          do i = 1, size(cells%grid_sub, 1)
            if (cells%grid_sub(i, g) > 0) maps(i, g, 1:cfg%nmaps) = &
              maps(cells%row(cells%grid_sub(i, g)), cells%col(cells%grid_sub(i, g)), 1:cfg%nmaps)
          end do
        end do
      end if
      do m = 1, cfg%nmaps
        write (suffix, '(i0)') cfg%maps(m)%seq
        path = join_path(join_path(cfg%output_dir, 'maps'), trim(MAP_NAMES(cfg%maps(m)%var))//'_'//trim(suffix)//'.asc')
        call write_grid(path, hdr, maps(:, :, m), mask)
      end do
    end subroutine write_outputs

    !> False when far more water left the catchment than fell as rain and could be in the
    !> stores at the start, or when a flow is not a number: the parameters do not fit.
    logical function flow_possible()
      real(dp), parameter :: MAX_STORED = 3000.0_dp   ! mm: soil, groundwater and snow
      real(dp) :: left
      left = sum(rs_h(1:nr) + ri_h(1:nr) + rg_h(1:nr))
      flow_possible = left <= sum(rain_h(1:nr)) + MAX_STORED .and. sum(abs(qs + qi + qg)) <= huge(1.0_dp)
    end function flow_possible

    !> River network and gauges in run.json.
    subroutine write_network_json(unit)
      integer, intent(in) :: unit
      integer :: g, j
      logical :: first
      character(len=24) :: num
      if (cfg%ngauges == 0) return
      write (unit, '(a)', advance='no') '  "downstream_subbasin": ['
      do j = 1, nsubs
        write (unit, '(a,i0)', advance='no') trim(merge(', ', '  ', j > 1)), gauges%net%downstream(j)
      end do
      write (unit, '(a)') '],'
      write (unit, '(a)') '  "gauges": ['
      do g = 1, cfg%ngauges
        write (num, '(f16.4)') gauges%area_km2(g)   ! f16.4 keeps the leading zero JSON needs
        write (unit, '(3a,i0,3a)', advance='no') '    {"name": "', trim(cfg%gauges(g)%name), &
          '", "subbasin": ', cfg%gauges(g)%subbasin, ', "area_km2": ', trim(adjustl(num)), &
          ', "upstream_subbasins": ['
        first = .true.
        do j = 1, nsubs
          if (.not. gauges%upstream(j, g)) cycle
          if (.not. first) write (unit, '(a)', advance='no') ', '
          write (unit, '(i0)', advance='no') j
          first = .false.
        end do
        write (unit, '(a)') ']}'//trim(merge(', ', '  ', g < cfg%ngauges))
      end do
      write (unit, '(a)') '  ],'
    end subroutine write_network_json

    character(len=24) function timestamp(i)
      integer, intent(in) :: i
      integer :: hh, mm
      hh = int(f%hour(i))
      mm = nint((f%hour(i) - hh)*60.0_dp)
      write (timestamp, '(i4.4,"-",i2.2,"-",i2.2,"T",i2.2,":",i2.2)') f%year(i), f%month(i), f%day(i), hh, mm
    end function timestamp

  end subroutine run_model

  !> Unit hydrographs as text: `kmin kmax ordinates...`, one line per hydrograph.
  subroutine write_uh_file(path, uh)
    character(*), intent(in) :: path
    type(uh_set_t), intent(in) :: uh
    integer :: unit, i, k
    call open_new(unit, path)
    do i = 1, uh%n
      write (unit, '(i0,1x,i0,*(1x,es14.7))') uh%kmin(i), uh%kmax(i), &
        (uh%ordinate(i, k), k=uh%kmin(i), uh%kmax(i))
    end do
    close (unit)
  end subroutine write_uh_file

  !-----------------------------------------------------------------------------------
  !> Read the grids, convert parameters to model units, select the active cells and
  !> build the unit hydrographs.
  subroutine load_cells(cfg, hdr, cells, mask, nsubs, cell_sub, kg_sub, n_iuh_cells, cell_uh, river_uh, gauges, semi, &
                        grids)
    type(config_t), intent(in) :: cfg
    type(grid_header_t), intent(out) :: hdr
    type(cells_t), intent(out) :: cells
    logical, allocatable, intent(out) :: mask(:, :)
    integer, intent(out) :: nsubs, n_iuh_cells
    integer, allocatable, intent(out) :: cell_sub(:)
    real(dp), allocatable, intent(out) :: kg_sub(:)
    type(uh_set_t), intent(out) :: cell_uh, river_uh
    type(gauges_t), intent(out) :: gauges
    type(semi_inputs_t), intent(out) :: semi
    type(forcing_grids_t), intent(out) :: grids

    real(dp), allocatable :: ws(:, :), runoff(:, :), fc(:, :), por(:, :), cond(:, :), pidx(:, :), dep(:, :), &
      imax(:, :), imin(:, :), res(:, :), root(:, :), slope(:, :), wilt(:, :), tp(:, :), te(:, :), tt(:, :), &
      link(:, :), t0(:, :), dl(:, :), t0h(:, :), dlh(:, :), moist(:, :), imperv(:, :)
    type(grid_header_t) :: h
    logical, allocatable :: iuh_active(:, :), converted(:, :)
    integer, allocatable :: iuh_index(:, :)
    real(dp), allocatable :: slope_sub(:), k_imp_cell(:, :), msp(:, :), moist_sum(:)
    integer, allocatable :: msp_cells(:)
    type(uh_set_t) :: sub_uh
    real(dp) :: slope_tot
    integer :: i, j, c, nlink
    character(len=MAX_PATH) :: d
    character(len=256) :: msg
    logical :: snow

    d = cfg%grid_dir
    snow = cfg%params%k_snow >= 0.0_dp
    call read_grid(find_grid(d, [character(16) :: 'watershed', 'Watershed'], .true.), hdr, ws)
    call read_grid(find_grid(d, [character(16) :: 'runoff_co', 'Runoff_Co'], .true.), h, runoff, hdr)
    call read_grid(find_grid(d, [character(16) :: 'fieldcap', 'FieldCap'], .true.), h, fc, hdr)
    call read_grid(find_grid(d, [character(16) :: 'porosity', 'Porosity'], .true.), h, por, hdr)
    call read_grid(find_grid(d, [character(16) :: 'conductivity', 'Conductivity'], .true.), h, cond, hdr)
    call read_grid(find_grid(d, [character(16) :: 'poreindex', 'PoreIndex', 'Poreindex'], .true.), h, pidx, hdr)
    call read_grid(find_grid(d, [character(16) :: 'depression', 'Depression'], .true.), h, dep, hdr)
    call read_grid(find_grid(d, [character(16) :: 'interc_max', 'Interc_max', 'Interc_Max'], .true.), h, imax, hdr)
    call read_grid(find_grid(d, [character(16) :: 'interc_min', 'Interc_min', 'Interc_Min'], .true.), h, imin, hdr)
    call read_grid(find_grid(d, [character(16) :: 'residual', 'Residual'], .true.), h, res, hdr)
    call read_grid(find_grid(d, [character(16) :: 'rootdepth', 'RootDepth', 'Rootdepth'], .true.), h, root, hdr)
    call read_grid(find_grid(d, [character(16) :: 'slope', 'Slope'], .true.), h, slope, hdr)
    call read_grid(find_grid(d, [character(16) :: 'wiltingpoint', 'WiltingPoint', 'Wiltingpoint'], .true.), &
      h, wilt, hdr)
    call source_codes(cfg%precip_grid_file, [character(16) :: 'thiessen_p', 'Thiessen_P'], grids%p, tp)
    call source_codes(cfg%pet_grid_file, [character(16) :: 'thiessen_e', 'Thiessen_E'], grids%e, te)
    if (snow) call source_codes(cfg%temp_grid_file, [character(16) :: 'thiessen_t', 'Thiessen_T'], grids%t, tt)
    call read_grid(find_grid(d, [character(16) :: 'link', 'Link'], .true.), h, link, hdr)
    call read_grid(find_grid(d, [character(16) :: 't0_h', 'T0_h', 'T0_H'], .true.), h, t0h, hdr)
    call read_grid(find_grid(d, [character(16) :: 'delta_h', 'Delta_h', 'Delta_H'], .true.), h, dlh, hdr)
    if (cfg%routing == 'river') then
      call read_grid(find_grid(d, [character(16) :: 't0_s', 'T0_s', 'T0_S'], .true.), h, t0, hdr)
      call read_grid(find_grid(d, [character(16) :: 'delta_s', 'Delta_s', 'Delta_S'], .true.), h, dl, hdr)
    else
      t0 = t0h; dl = dlh
    end if
    if (cfg%params%k_ss < 0.0_dp) &
      call read_grid(find_grid(d, [character(16) :: 'moisture', 'Moisture'], .true.), h, moist, hdr)
    ! Optional impervious fraction (0-1) per cell; corrected mode only.
    if (.not. cfg%legacy_compat .and. &
        len_trim(find_grid(d, [character(16) :: 'imperviousness', 'Imperviousness'], .false.)) > 0) then
      call read_grid(find_grid(d, [character(16) :: 'imperviousness', 'Imperviousness'], .true.), h, imperv, hdr)
      where (imperv < 0.0_dp .or. imperv == h%nodata) imperv = -1.0_dp
      if (any(imperv > 1.0_dp)) call fail('imperviousness.asc must hold fractions 0-1 (not percent)')
    end if

    nsubs = nint(maxval(ws))
    if (nsubs < 1) call fail('watershed.asc has no subbasin ids > 0')
    nlink = count(link > 0.0_dp)

    semi%on = cfg%model == 'semi'
    if (semi%on .and. cfg%legacy_compat) then
      ! Mean_SP.f90 works on the grids before any unit conversion.
      allocate (msp(nsubs, MSP_N), moist_sum(nsubs), source=0.0_dp)
      allocate (msp_cells(nsubs))
      call legacy_mean_parameters(ws, runoff, slope, cond, por, fc, pidx, wilt, res, imax, imin, dep, root, &
        hdr%cellsize, nsubs, msp, msp_cells)
      if (cfg%params%k_ss < 0.0_dp) then
        do j = 1, hdr%ncols
          do i = 1, hdr%nrows
            if (ws(i, j) > 0.0_dp .and. moist(i, j) > 0.0_dp) &
              moist_sum(nint(ws(i, j))) = moist_sum(nint(ws(i, j))) + moist(i, j)
          end do
        end do
      end if
    end if

    ! ---- unit conversions (legacy rules) -------------------------------------------
    ! Soil water contents become mm over the root depth, conductivity mm per time step,
    ! slope m/m. Only cells inside a subbasin with a root zone and a runoff coefficient
    ! are converted and counted in their subbasin.
    allocate (converted(hdr%nrows, hdr%ncols), source=.false.)
    if (.not. allocated(imperv)) allocate (imperv(hdr%nrows, hdr%ncols), source=-1.0_dp)
    allocate (k_imp_cell(hdr%nrows, hdr%ncols))
    call impervious_grid(runoff, dep, cond, imax, imperv, cfg%legacy_compat, k_imp_cell)
    ! Every cell, also those without a root zone: subbasin means (semi) include them.
    if (cfg%drainage_exponent == 'brooks_corey') then
      where (pidx >= 0.0_dp) pidx = brooks_corey_exponent(pidx)
    end if
    allocate (slope_sub(nsubs), cell_sub(nsubs), kg_sub(nsubs))
    slope_sub = 0.0_dp; cell_sub = 0; slope_tot = 0.0_dp
    do i = 1, hdr%nrows
      do j = 1, hdr%ncols
        if (ws(i, j) > 0.0_dp .and. root(i, j) > 0.0_dp .and. runoff(i, j) > 0.0_dp) then
          converted(i, j) = .true.
          fc(i, j) = fc(i, j)*root(i, j)*1000.0_dp
          por(i, j) = por(i, j)*root(i, j)*1000.0_dp
          wilt(i, j) = wilt(i, j)*root(i, j)*1000.0_dp
          res(i, j) = res(i, j)*root(i, j)*1000.0_dp
          cond(i, j) = cond(i, j)*cfg%dt_hours
          slope(i, j) = slope(i, j)/100.0_dp
          slope_tot = slope_tot + slope(i, j)
          slope_sub(nint(ws(i, j))) = slope_sub(nint(ws(i, j))) + slope(i, j)
          cell_sub(nint(ws(i, j))) = cell_sub(nint(ws(i, j))) + 1
        end if
      end do
    end do

    ! ---- unit hydrographs ----------------------------------------------------------
    iuh_active = ws > 0.0_dp .and. runoff >= 0.0_dp .and. t0 >= 0.0_dp
    n_iuh_cells = count(iuh_active)
    if (semi%on) then
      ! subbasin IUHs: cell IUHs weighted by runoff coefficient (legacy UH_Sub_h/s.txt)
      call build_cell_uh(iuh_active, t0, dl, cfg%dt, nlink, cfg%legacy_compat, cell_uh, &
        sub=nint(ws), weight=runoff, nsubs=nsubs, sub_uh=sub_uh)
    else
      call build_cell_uh(iuh_active, t0, dl, cfg%dt, nlink, cfg%legacy_compat, cell_uh)
    end if
    call build_river_uh(nint(link), t0h, dlh, nsubs, cfg%dt, cfg%legacy_compat, river_uh)
    allocate (iuh_index(hdr%nrows, hdr%ncols), source=0)
    c = 0
    do i = 1, hdr%nrows
      do j = 1, hdr%ncols
        if (iuh_active(i, j)) then
          c = c + 1; iuh_index(i, j) = c
        end if
      end do
    end do

    ! ---- active cells ----------------------------------------------------------------
    mask = ws > 0.0_dp .and. runoff >= 0.0_dp .and. tp >= 0.0_dp .and. slope >= 0.0_dp .and. &
      por >= 0.0_dp .and. root >= 0.0_dp .and. cond >= 0.0_dp .and. res >= 0.0_dp .and. pidx >= 0.0_dp
    cells%n = count(mask)
    if (cells%n == 0) call fail('no active cells: check watershed.asc and the parameter grids')
    if (grids%p%on) call number_used_cells(grids%p, mask, tp)
    if (grids%e%on) call number_used_cells(grids%e, mask, te)
    if (grids%t%on) call number_used_cells(grids%t, mask, tt)
    allocate (cells%w(cells%n), source=1.0_dp)
    allocate (cells%row(cells%n), cells%col(cells%n), cells%sub(cells%n), cells%ip(cells%n), &
      cells%ie(cells%n), cells%it(cells%n), cells%uh(cells%n), cells%par(cells%n), cells%converted(cells%n))
    if (cfg%params%k_ss < 0.0_dp) allocate (cells%init_sm(cells%n))
    c = 0
    do i = 1, hdr%nrows
      do j = 1, hdr%ncols
        if (.not. mask(i, j)) cycle
        c = c + 1
        if (iuh_index(i, j) == 0) then
          write (msg, '(a,i0,a,i0,a)') 'cell (row ', i, ', col ', j, &
            ') is active but has no travel time (t0 grid): grids are inconsistent'
          call fail(msg)
        end if
        cells%row(c) = i; cells%col(c) = j
        cells%sub(c) = nint(ws(i, j))
        cells%ip(c) = nint(tp(i, j)); cells%ie(c) = nint(te(i, j)); cells%it(c) = 1
        if (snow) cells%it(c) = nint(tt(i, j))
        cells%uh(c) = iuh_index(i, j)
        cells%converted(c) = converted(i, j)
        if (.not. cfg%legacy_compat .and. .not. converted(i, j)) then
          ! No root zone (water body, rock, sealed surface): no soil store. Legacy kept
          ! these cells' volumetric fractions, mixing them with depths in mm.
          fc(i, j) = 0.0_dp; por(i, j) = 0.0_dp; wilt(i, j) = 0.0_dp; res(i, j) = 0.0_dp
        end if
        cells%par(c) = cell_params_t(runoff_co=runoff(i, j), field_capacity=fc(i, j), porosity=por(i, j), &
          wilting=wilt(i, j), residual=res(i, j), conductivity=cond(i, j), pore_index=pidx(i, j), &
          depression=dep(i, j), interc_min=imin(i, j), interc_max=imax(i, j), slope=slope(i, j), &
          k_imp=k_imp_cell(i, j))
        if (cfg%params%k_ss < 0.0_dp) then
          if (por(i, j) > 0.0_dp .and. moist(i, j) > 0.0_dp) then
            cells%init_sm(c) = moist(i, j)*por(i, j)
          else
            cells%init_sm(c) = merge(-999.0_dp, 0.0_dp, cfg%legacy_compat)
          end if
        end if
        call check_code(cells%ip(c), grids%p)
        call check_code(cells%ie(c), grids%e)
        call check_code(cells%it(c), grids%t)
      end do
    end do

    do i = 1, nsubs
      if (cell_sub(i) == 0) then
        write (msg, '(a,i0,a)') 'subbasin ', i, ' has no cells with root depth and runoff coefficient > 0'
        call fail(msg)
      end if
    end do
    slope_tot = slope_tot/real(merge(n_iuh_cells, cells%n, cfg%legacy_compat), dp)
    do i = 1, nsubs
      slope_sub(i) = slope_sub(i)/cell_sub(i)
      kg_sub(i) = cfg%params%kg*slope_sub(i)/slope_tot   ! steeper subbasins drain faster
    end do

    if (semi%on) call make_semi()
    if (cfg%ngauges > 0) call build_gauges()

  contains

    !> Where each cell takes a forcing variable from: its Thiessen station or, with a
    !> forcing grid, its cell of that grid.
    subroutine source_codes(grid_file, thiessen, g, code)
      character(*), intent(in) :: grid_file, thiessen(:)
      type(gridded_t), intent(inout) :: g
      real(dp), allocatable, intent(out) :: code(:, :)
      if (len_trim(grid_file) > 0) then
        call open_gridded(trim(grid_file), g)
        call locate_cells(g, hdr, code)
      else
        call read_grid(find_grid(d, thiessen, .true.), h, code, hdr)
      end if
    end subroutine source_codes

    subroutine check_code(code, g)
      integer, intent(in) :: code
      type(gridded_t), intent(in) :: g
      if (code >= 1) return
      if (g%on) then
        write (msg, '(a,i0,a,i0,a)') 'cell (row ', i, ', col ', j, ') lies outside the forcing grid '
        call fail(trim(msg)//' '//trim(g%path)//' (are both in the same coordinates?)')
      end if
      write (msg, '(a,i0,a,i0,a)') 'cell (row ', i, ', col ', j, ') has no Thiessen station code'
      call fail(msg)
    end subroutine check_code

    !> Semi-distributed model: one cell per subbasin, with the subbasin IUH and
    !> station weights for subbasin forcing.
    subroutine make_semi()
      type(cells_t) :: agg
      real(dp), allocatable :: sm_sum(:)
      logical, allocatable :: valid(:, :)
      integer :: np, ne, nt
      integer :: cs

      if (cfg%legacy_compat) then
        ! RelDir_VMM_Subbasins_P_PET_T.f90: cells with subbasin, P and PET station codes
        valid = ws > 0.0_dp .and. tp > 0.0_dp .and. te > 0.0_dp
        np = nint(maxval(tp, mask=ws > 0.0_dp)); ne = nint(maxval(te, mask=ws > 0.0_dp)); nt = 1
        if (snow) nt = nint(maxval(tt, mask=ws > 0.0_dp))
        call legacy_semi_setup(cfg%params, cfg%dt_hours, msp, hdr%cellsize, moist_sum, semi%legacy)
      else
        valid = mask
        np = maxval(cells%ip); ne = maxval(cells%ie); nt = maxval(cells%it)
      end if
      allocate (semi%wp(nsubs, np), semi%we(nsubs, ne), semi%wt(nsubs, nt))
      call station_weights(ws, tp, valid, nsubs, np, cfg%legacy_compat, semi%wp)
      call station_weights(ws, te, valid, nsubs, ne, cfg%legacy_compat, semi%we)
      if (snow) then
        call station_weights(ws, tt, valid, nsubs, nt, cfg%legacy_compat, semi%wt)
      else
        semi%wt = 1.0_dp
      end if

      ! one cell per subbasin: mean parameters of its cells (corrected mode; the legacy
      ! model keeps its own parameters in semi%legacy)
      agg%n = nsubs
      allocate (agg%row(nsubs), agg%col(nsubs), agg%sub(nsubs), agg%ip(nsubs), agg%ie(nsubs), agg%it(nsubs), &
        agg%uh(nsubs), source=0)
      allocate (agg%par(nsubs), agg%converted(nsubs), agg%w(nsubs))
      allocate (sm_sum(nsubs), source=0.0_dp)
      if (cfg%params%k_ss < 0.0_dp) allocate (agg%init_sm(nsubs))
      agg%par = cell_params_t()
      agg%w = 0.0_dp
      do cs = cells%n, 1, -1      ! backwards, so that row/col end at the first cell
        associate (s => cells%sub(cs), a => agg%par(cells%sub(cs)), p => cells%par(cs))
          agg%row(s) = cells%row(cs); agg%col(s) = cells%col(cs)
          agg%w(s) = agg%w(s) + 1.0_dp
          a%runoff_co = a%runoff_co + p%runoff_co
          a%field_capacity = a%field_capacity + p%field_capacity
          a%porosity = a%porosity + p%porosity
          a%wilting = a%wilting + p%wilting
          a%residual = a%residual + p%residual
          a%conductivity = a%conductivity + p%conductivity
          a%pore_index = a%pore_index + p%pore_index
          a%depression = a%depression + p%depression
          a%interc_min = a%interc_min + p%interc_min
          a%interc_max = a%interc_max + p%interc_max
          a%slope = a%slope + p%slope
          a%k_imp = a%k_imp + p%k_imp
          if (cfg%params%k_ss < 0.0_dp) sm_sum(s) = sm_sum(s) + max(0.0_dp, cells%init_sm(cs))
        end associate
      end do
      do cs = 1, nsubs
        if (agg%w(cs) <= 0.0_dp) then
          write (msg, '(a,i0,a)') 'subbasin ', cs, ' has no active cells'
          call fail(msg)
        end if
        associate (a => agg%par(cs), n => agg%w(cs))
          a%runoff_co = a%runoff_co/n; a%field_capacity = a%field_capacity/n; a%porosity = a%porosity/n
          a%wilting = a%wilting/n; a%residual = a%residual/n; a%conductivity = a%conductivity/n
          a%pore_index = a%pore_index/n; a%depression = a%depression/n; a%interc_min = a%interc_min/n
          a%interc_max = a%interc_max/n; a%slope = a%slope/n; a%k_imp = a%k_imp/n
        end associate
        if (cfg%params%k_ss < 0.0_dp) agg%init_sm(cs) = sm_sum(cs)/agg%w(cs)
        agg%sub(cs) = cs; agg%ip(cs) = cs; agg%ie(cs) = cs; agg%it(cs) = cs; agg%uh(cs) = cs
        agg%converted(cs) = .true.
      end do
      allocate (agg%grid_sub(hdr%nrows, hdr%ncols), source=0)
      do cs = 1, cells%n
        agg%grid_sub(cells%row(cs), cells%col(cs)) = cells%sub(cs)
      end do
      cells = agg
      cell_uh = sub_uh
    end subroutine make_semi

    !> Unit hydrographs from every upstream subbasin to each gauge. Travel times to a
    !> gauge are those to the catchment outlet minus those of the gauge cell: the mean
    !> (t0) and the variance (delta**2) both accumulate along the flow path.
    subroutine build_gauges()
      real(dp), allocatable :: t0g(:, :), dlg(:, :)
      integer :: g, s, r0, c0, k
      allocate (gauges%uh(cfg%ngauges), gauges%upstream(nsubs, cfg%ngauges), gauges%area_km2(cfg%ngauges))
      call build_network(nint(link), t0h, nsubs, gauges%net)
      do g = 1, cfg%ngauges
        s = cfg%gauges(g)%subbasin
        if (s > nsubs) then
          write (msg, '(3a,i0,a,i0,a)') 'gauge "', trim(cfg%gauges(g)%name), '" is on subbasin ', s, &
            ' but there are only ', nsubs, ' subbasins'
          call fail(msg)
        end if
        r0 = gauges%net%outlet_row(s); c0 = gauges%net%outlet_col(s)
        gauges%upstream(:, g) = [(gauges%net%drains_to(k, s), k=1, nsubs)]
        t0g = max(0.0_dp, t0h - t0h(r0, c0))
        dlg = sqrt(max(0.0_dp, dlh**2 - dlh(r0, c0)**2))
        call build_river_uh(nint(link), t0g, dlg, nsubs, cfg%dt, .false., gauges%uh(g), gauges%upstream(:, g))
        gauges%area_km2(g) = sum(cell_sub, mask=gauges%upstream(:, g))*hdr%cellsize**2/1.0e6_dp
      end do
    end subroutine build_gauges

  end subroutine load_cells

  !> Read precipitation, PET, temperature and observed discharge.
  subroutine load_forcing(cfg, cells, semi, grids, f)
    type(config_t), intent(in) :: cfg
    type(cells_t), intent(in) :: cells
    type(semi_inputs_t), intent(in) :: semi
    type(forcing_grids_t), intent(in) :: grids
    type(forcing_t), intent(out) :: f
    type(station_series_t) :: s
    type(legacy_calendar_t) :: cal
    integer :: nr, i, np, ne, nt

    if (semi%on) then
      np = size(semi%wp, 2); ne = size(semi%we, 2); nt = size(semi%wt, 2)
    else
      np = maxval(cells%ip); ne = maxval(cells%ie); nt = maxval(cells%it)
    end if
    ! With gridded precipitation the table only gives the time steps.
    if (grids%p%on) np = 0
    call read_station_series(cfg%precip_file, np, s)
    nr = s%nsteps
    f%nsteps = nr
    allocate (f%year(0:nr), f%month(0:nr), f%day(0:nr), f%doy(0:nr), f%hour(0:nr), f%stamp(0:nr))
    allocate (f%qobs(0:nr), source=0.0_dp)
    ! step 0 is a warm-up step without forcing, dated 1900-01-01 as in the legacy model
    f%year(0) = 1900; f%month(0) = 1; f%day(0) = 1; f%hour(0) = 0.0_dp; f%doy(0) = 0
    f%year(1:) = s%year; f%month(1:) = s%month; f%day(1:) = s%day; f%hour(1:) = s%hour
    ! The legacy rounding of the subbasin series is that of Subbasin_P.txt (F9.3),
    ! Subbasin_pET.txt (F9.4) and Subbasin_T.txt (F9.2).
    call cell_series(grids%p, semi%wp, .true., '(f9.3)', f%p)
    if (.not. grids%e%on) call read_station_series(cfg%pet_file, ne, s, nr)
    call cell_series(grids%e, semi%we, .true., '(f9.4)', f%e)
    if (cfg%params%k_snow >= 0.0_dp) then
      if (.not. grids%t%on) call read_station_series(cfg%temp_file, nt, s, nr)
      call cell_series(grids%t, semi%wt, .false., '(f9.2)', f%t)
      f%has_temp = .true.
    else
      allocate (f%t(maxval(cells%it), 0:nr), source=0.0_dp)
    end if
    if (len_trim(cfg%obs_discharge_file) > 0) then
      call read_station_series(cfg%obs_discharge_file, 1, s, nr)
      f%qobs(1:) = s%values(1, :)
      f%has_obs = .true.
    end if
    allocate (f%qobs_g(0:nr, cfg%ngauges), source=-999.0_dp)
    allocate (f%has_obs_g(cfg%ngauges), source=.false.)
    do i = 1, cfg%ngauges
      if (len_trim(cfg%gauges(i)%obs_file) == 0) cycle
      call read_station_series(cfg%gauges(i)%obs_file, 1, s, nr)
      f%qobs_g(1:, i) = s%values(1, :)
      f%has_obs_g(i) = .true.
    end do
    do i = 0, nr
      f%stamp(i) = f%year(i)*1000000.0_dp + f%month(i)*10000.0_dp + f%day(i)*100.0_dp + f%hour(i)
      if (i == 0) cycle
      if (cfg%legacy_compat) then
        f%doy(i) = cal%doy(f%year(i), f%month(i), f%day(i))
      else
        f%doy(i) = day_of_year(f%year(i), f%month(i), f%day(i))
      end if
    end do

  contains

    !> The series the cells point to, from the forcing grid `g` or the station table `s`:
    !> one per grid cell or station, and for the semi-distributed model one per subbasin,
    !> weighted with `w`. Step 0 is zero. `clamp`: no negative subbasin values.
    subroutine cell_series(g, w, clamp, fmt, out)
      type(gridded_t), intent(in) :: g
      real(dp), allocatable, intent(in) :: w(:, :)
      logical, intent(in) :: clamp
      character(*), intent(in) :: fmt
      real(dp), allocatable, intent(out) :: out(:, :)
      real(dp), allocatable :: station(:, :)
      integer :: stat
      if (g%on) then
        allocate (out(merge(cells%n, size(g%cell), semi%on), 0:nr), source=0.0_dp, stat=stat)
        if (stat /= 0) call fail('not enough memory for the values of '//trim(g%path))
        if (semi%on) then
          call read_gridded(g, nr, out, clamp, w)
        else
          call read_gridded(g, nr, out, clamp)
        end if
        return
      end if
      allocate (station(s%nstations, 0:nr), source=0.0_dp)
      station(:, 1:) = s%values
      if (semi%on) then
        allocate (out(cells%n, 0:nr))
        call subbasin_series(station, w, cfg%legacy_compat, clamp, fmt, out)
      else
        call move_alloc(station, out)
      end if
    end subroutine cell_series

  end subroutine load_forcing

end module wetspa_model
