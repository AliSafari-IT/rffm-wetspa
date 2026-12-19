!> File input/output: ESRI ASCII grids, station time-series tables and CSV outputs.
module wetspa_io
  use wetspa_kinds, only: dp, MAX_PATH, NODATA
  implicit none
  private

  public :: grid_header_t, read_grid_header, read_grid, write_grid, find_grid
  public :: station_series_t, read_station_series, count_data_lines
  public :: file_exists, fail, open_new, join_path

  !> ESRI ASCII grid header.
  type :: grid_header_t
    integer :: ncols = 0
    integer :: nrows = 0
    real(dp) :: xll = 0.0_dp
    real(dp) :: yll = 0.0_dp
    real(dp) :: cellsize = 0.0_dp
    real(dp) :: nodata = NODATA
    logical :: center = .false.   !< xllcenter/yllcenter instead of corner
    integer :: header_lines = 0
  end type grid_header_t

  !> Station table: one row per time step, one column per station.
  type :: station_series_t
    integer :: nsteps = 0
    integer :: nstations = 0
    integer, allocatable :: year(:), month(:), day(:)
    real(dp), allocatable :: hour(:)
    real(dp), allocatable :: values(:, :)   !< (nstations, nsteps)
  end type station_series_t

contains

  !> Stop with a message on standard error and a non-zero exit code.
  subroutine fail(msg)
    use, intrinsic :: iso_fortran_env, only: error_unit
    character(*), intent(in) :: msg
    write (error_unit, '(a)') 'wetspa: error: '//trim(msg)
    error stop 2
  end subroutine fail

  logical function file_exists(path)
    character(*), intent(in) :: path
    inquire (file=trim(path), exist=file_exists)
  end function file_exists

  function join_path(dir, name) result(path)
    character(*), intent(in) :: dir, name
    character(len=MAX_PATH) :: path
    integer :: n
    n = len_trim(dir)
    if (n == 0) then
      path = name
    else if (dir(n:n) == '/') then
      path = dir(1:n)//name
    else
      path = dir(1:n)//'/'//name
    end if
  end function join_path

  !> Open a new (replaced) formatted file for writing.
  subroutine open_new(unit, path)
    integer, intent(out) :: unit
    character(*), intent(in) :: path
    integer :: ios
    open (newunit=unit, file=trim(path), status='replace', action='write', iostat=ios)
    if (ios /= 0) call fail('cannot write '//trim(path))
  end subroutine open_new

  !> Locate a grid in `dir`, trying `<name>.asc` and the alternative spellings
  !> used by legacy WetSpa projects (case differences, e.g. FieldCap.asc).
  function find_grid(dir, names, required) result(path)
    character(*), intent(in) :: dir
    character(*), intent(in) :: names(:)
    logical, intent(in) :: required
    character(len=MAX_PATH) :: path
    integer :: i
    do i = 1, size(names)
      path = join_path(dir, trim(names(i))//'.asc')
      if (file_exists(path)) return
    end do
    path = ''
    if (required) call fail('grid '//trim(names(1))//'.asc not found in '//trim(dir))
  end function find_grid

  !> Read the header of an ESRI ASCII grid; leaves the unit positioned at the data.
  subroutine read_grid_header(unit, path, hdr)
    integer, intent(in) :: unit
    character(*), intent(in) :: path
    type(grid_header_t), intent(out) :: hdr
    character(len=64) :: key
    character(len=256) :: line
    real(dp) :: val
    integer :: ios, i
    hdr%header_lines = 0
    do i = 1, 6
      read (unit, '(a)', iostat=ios) line
      if (ios /= 0) call fail('truncated grid header in '//trim(path))
      read (line, *, iostat=ios) key, val
      if (ios /= 0) then
        backspace (unit)
        exit
      end if
      call lower(key)
      select case (trim(key))
      case ('ncols')
        hdr%ncols = nint(val)
      case ('nrows')
        hdr%nrows = nint(val)
      case ('xllcorner')
        hdr%xll = val
      case ('xllcenter')
        hdr%xll = val; hdr%center = .true.
      case ('yllcorner')
        hdr%yll = val
      case ('yllcenter')
        hdr%yll = val; hdr%center = .true.
      case ('cellsize')
        hdr%cellsize = val
      case ('nodata_value')
        hdr%nodata = val
      case default
        backspace (unit)
        exit
      end select
      hdr%header_lines = hdr%header_lines + 1
    end do
    if (hdr%ncols <= 0 .or. hdr%nrows <= 0 .or. hdr%cellsize <= 0.0_dp) &
      call fail('invalid grid header in '//trim(path))
  end subroutine read_grid_header

  !> Read a whole grid. Checks that it matches `ref` when given.
  subroutine read_grid(path, hdr, values, ref)
    character(*), intent(in) :: path
    type(grid_header_t), intent(out) :: hdr
    real(dp), allocatable, intent(out) :: values(:, :)   !< (nrows, ncols), row 1 = north
    type(grid_header_t), intent(in), optional :: ref
    integer :: unit, ios, i, j
    open (newunit=unit, file=trim(path), status='old', action='read', iostat=ios)
    if (ios /= 0) call fail('cannot open '//trim(path))
    call read_grid_header(unit, path, hdr)
    if (present(ref)) then
      if (hdr%ncols /= ref%ncols .or. hdr%nrows /= ref%nrows) &
        call fail('grid '//trim(path)//' does not have the same size as watershed.asc')
    end if
    allocate (values(hdr%nrows, hdr%ncols))
    do i = 1, hdr%nrows
      read (unit, *, iostat=ios) (values(i, j), j=1, hdr%ncols)
      if (ios /= 0) call fail('cannot read row of '//trim(path))
    end do
    close (unit)
  end subroutine read_grid

  !> Write a grid; cells where `mask` is false get NODATA.
  subroutine write_grid(path, hdr, values, mask)
    character(*), intent(in) :: path
    type(grid_header_t), intent(in) :: hdr
    real(dp), intent(in) :: values(:, :)
    logical, intent(in) :: mask(:, :)
    integer :: unit, i, j
    character(len=32) :: fmt
    call open_new(unit, path)
    write (unit, '(a,i0)') 'ncols         ', hdr%ncols
    write (unit, '(a,i0)') 'nrows         ', hdr%nrows
    if (hdr%center) then
      write (unit, '(a,f0.6)') 'xllcenter     ', hdr%xll
      write (unit, '(a,f0.6)') 'yllcenter     ', hdr%yll
    else
      write (unit, '(a,f0.6)') 'xllcorner     ', hdr%xll
      write (unit, '(a,f0.6)') 'yllcorner     ', hdr%yll
    end if
    write (unit, '(a,g0)') 'cellsize      ', hdr%cellsize
    write (unit, '(a,f0.1)') 'NODATA_value  ', NODATA
    write (fmt, '(a,i0,a)') '(', hdr%ncols, '(1x,g0.6))'
    do i = 1, hdr%nrows
      write (unit, fmt) (merge(values(i, j), NODATA, mask(i, j)), j=1, hdr%ncols)
    end do
    close (unit)
  end subroutine write_grid

  !> Number of non-empty lines after the first (header) line.
  integer function count_data_lines(path) result(n)
    character(*), intent(in) :: path
    integer :: unit, ios
    character(len=16) :: buf
    open (newunit=unit, file=trim(path), status='old', action='read', iostat=ios)
    if (ios /= 0) call fail('cannot open '//trim(path))
    read (unit, '(a)', iostat=ios) buf
    n = 0
    do
      read (unit, '(a)', iostat=ios) buf
      if (ios /= 0) exit
      if (len_trim(buf) > 0) n = n + 1
    end do
    close (unit)
  end function count_data_lines

  !> Read a station table: header line, then `year month day hour v1 ... vN`.
  !> Only the first `nstations` columns are read. Tabs and spaces both work.
  subroutine read_station_series(path, nstations, series, nsteps)
    character(*), intent(in) :: path
    integer, intent(in) :: nstations
    type(station_series_t), intent(out) :: series
    integer, intent(in), optional :: nsteps  !< read only this many rows
    integer :: unit, ios, i, j, n
    character(len=8192) :: line
    n = count_data_lines(path)
    if (present(nsteps)) then
      if (n < nsteps) call fail(trim(path)//' has fewer rows than the precipitation file')
      n = nsteps
    end if
    series%nsteps = n
    series%nstations = nstations
    allocate (series%year(n), series%month(n), series%day(n), series%hour(n))
    allocate (series%values(nstations, n))
    open (newunit=unit, file=trim(path), status='old', action='read', iostat=ios)
    read (unit, '(a)') line
    i = 0
    do while (i < n)
      read (unit, '(a)', iostat=ios) line
      if (ios /= 0) call fail('unexpected end of '//trim(path))
      if (len_trim(line) == 0) cycle
      i = i + 1
      read (line, *, iostat=ios) series%year(i), series%month(i), series%day(i), series%hour(i), &
        (series%values(j, i), j=1, nstations)
      if (ios /= 0) then
        write (line, '(a,i0,a,i0,a)') 'row ', i, ' of '//trim(path)//' needs ', nstations, &
          ' station columns after year, month, day and hour'
        call fail(line)
      end if
    end do
    close (unit)
  end subroutine read_station_series

  subroutine lower(s)
    character(*), intent(inout) :: s
    integer :: i, c
    do i = 1, len_trim(s)
      c = iachar(s(i:i))
      if (c >= iachar('A') .and. c <= iachar('Z')) s(i:i) = achar(c + 32)
    end do
  end subroutine lower

end module wetspa_io
