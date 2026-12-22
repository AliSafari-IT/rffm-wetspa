!> Gridded forcing: time-varying rainfall, PET and temperature grids (#7).
!>
!> One file per variable, as rffm-data-pipeline writes it: ESRI band-sequential,
!> `<name>.bsq` with its header `<name>.hdr`, little-endian 32-bit floats, one band per
!> model step, north row first.
!>
!> The forcing grid need not be the model grid. Every model cell takes the value of the
!> forcing cell its centre lies in, so a coarse product (radar, HRAP, NWP) can be used
!> on its own grid, in the coordinates of the model grids. Only the forcing cells below
!> active model cells are kept; they take the place of the stations, and the index of
!> the forcing cell that of the Thiessen code. The rest of the model does not know the
!> difference, and this module is the only one that knows the file format.
module wetspa_gridded
  use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
  use wetspa_kinds, only: sp, dp, i8, MAX_PATH, NODATA
  use wetspa_io, only: fail, file_exists, grid_header_t
  implicit none
  private

  public :: gridded_t, open_gridded, locate_cells, number_used_cells, read_gridded

  type :: gridded_t
    logical :: on = .false.
    character(len=MAX_PATH) :: path = ''
    integer :: nrows = 0, ncols = 0, nbands = 0
    integer(i8) :: skip = 0                  !< bytes before the first band
    real(dp) :: ulx = 0.0_dp, uly = 0.0_dp   !< centre of the upper left cell
    real(dp) :: xdim = 0.0_dp, ydim = 0.0_dp
    real(dp) :: nodata = NODATA
    !> Forcing cells in use, as (row - 1)*ncols + col
    integer, allocatable :: cell(:)
  end type gridded_t

contains

  !> Read and check the header of the gridded forcing file `path`.
  subroutine open_gridded(path, g)
    character(*), intent(in) :: path
    type(gridded_t), intent(out) :: g
    character(len=MAX_PATH) :: hdr
    character(len=256) :: line, msg
    character(len=64) :: key, val
    character(len=16) :: layout, pixeltype, byteorder
    integer :: unit, ios, nbits
    logical :: has_ulx, has_uly
    integer(i8) :: bytes, expected

    g%on = .true.
    g%path = path
    if (.not. file_exists(path)) call fail('gridded forcing file not found: '//trim(path))
    hdr = header_path(path)
    if (.not. file_exists(hdr)) call fail('header of '//trim(path)//' not found: '//trim(hdr))

    layout = ''; pixeltype = ''; byteorder = 'I'; nbits = 0
    has_ulx = .false.; has_uly = .false.
    open (newunit=unit, file=trim(hdr), status='old', action='read', iostat=ios)
    if (ios /= 0) call fail('cannot open '//trim(hdr))
    do
      read (unit, '(a)', iostat=ios) line
      if (ios /= 0) exit
      read (line, *, iostat=ios) key, val
      if (ios /= 0) cycle               ! blank line or a key without a value
      call upper(key)
      ios = 0
      select case (trim(key))
      case ('NROWS'); read (val, *, iostat=ios) g%nrows
      case ('NCOLS'); read (val, *, iostat=ios) g%ncols
      case ('NBANDS'); read (val, *, iostat=ios) g%nbands
      case ('NBITS'); read (val, *, iostat=ios) nbits
      case ('SKIPBYTES'); read (val, *, iostat=ios) g%skip
      case ('ULXMAP'); read (val, *, iostat=ios) g%ulx; has_ulx = .true.
      case ('ULYMAP'); read (val, *, iostat=ios) g%uly; has_uly = .true.
      case ('XDIM'); read (val, *, iostat=ios) g%xdim
      case ('YDIM'); read (val, *, iostat=ios) g%ydim
      case ('NODATA', 'NODATA_VALUE'); read (val, *, iostat=ios) g%nodata
      case ('LAYOUT'); call upper(val); layout = val(1:16)
      case ('PIXELTYPE'); call upper(val); pixeltype = val(1:16)
      case ('BYTEORDER'); call upper(val); byteorder = val(1:16)
      end select
      if (ios /= 0) call fail('cannot read '//trim(key)//' in '//trim(hdr))
    end do
    close (unit)

    if (layout /= 'BSQ' .or. pixeltype /= 'FLOAT' .or. nbits /= 32) &
      call fail(trim(hdr)//': gridded forcing must have LAYOUT BSQ, PIXELTYPE FLOAT and NBITS 32')
    if (byteorder /= 'I' .and. byteorder /= 'LSBFIRST') &
      call fail(trim(hdr)//': gridded forcing must be little-endian (BYTEORDER I)')
    if (g%nrows < 1 .or. g%ncols < 1 .or. g%nbands < 1) &
      call fail(trim(hdr)//': NROWS, NCOLS and NBANDS must be at least 1')
    if (.not. (has_ulx .and. has_uly) .or. g%xdim <= 0.0_dp .or. g%ydim <= 0.0_dp) &
      call fail(trim(hdr)//': ULXMAP, ULYMAP, XDIM and YDIM are required, to place the grid on the model')
    inquire (file=trim(path), size=bytes)
    expected = g%skip + 4_i8*g%nrows*g%ncols*g%nbands
    if (bytes /= expected) then
      write (msg, '(a,i0,a,i0,a)') ' has ', bytes, ' bytes, its header describes ', expected, ' (incomplete file?)'
      call fail(trim(path)//trim(msg))
    end if
  end subroutine open_gridded

  !> The forcing cell under the centre of every model cell, as (row - 1)*ncols + col;
  !> 0 outside the forcing grid.
  subroutine locate_cells(g, hdr, code)
    type(gridded_t), intent(in) :: g
    type(grid_header_t), intent(in) :: hdr
    real(dp), allocatable, intent(out) :: code(:, :)
    real(dp) :: half, x, y
    integer :: i, j, r, c
    allocate (code(hdr%nrows, hdr%ncols), source=0.0_dp)
    half = merge(0.0_dp, 0.5_dp, hdr%center)
    do j = 1, hdr%ncols
      x = hdr%xll + (j - 1 + half)*hdr%cellsize
      c = floor((x - g%ulx)/g%xdim + 0.5_dp) + 1
      if (c < 1 .or. c > g%ncols) cycle
      do i = 1, hdr%nrows
        y = hdr%yll + (hdr%nrows - i + half)*hdr%cellsize
        r = floor((g%uly - y)/g%ydim + 0.5_dp) + 1
        if (r < 1 .or. r > g%nrows) cycle
        code(i, j) = real(r - 1, dp)*g%ncols + c
      end do
    end do
  end subroutine locate_cells

  !> Number the forcing cells under the model cells of `mask` 1..n, keep them in
  !> `g%cell`, and replace the positions in `code` by these numbers.
  subroutine number_used_cells(g, mask, code)
    type(gridded_t), intent(inout) :: g
    logical, intent(in) :: mask(:, :)
    real(dp), intent(inout) :: code(:, :)
    integer, allocatable :: number(:)
    integer :: i, j, k, n
    allocate (number(0:g%nrows*g%ncols), source=0)
    do j = 1, size(code, 2)
      do i = 1, size(code, 1)
        if (mask(i, j)) number(nint(code(i, j))) = 1
      end do
    end do
    number(0) = 0
    n = 0
    do k = 1, ubound(number, 1)
      if (number(k) == 0) cycle
      n = n + 1
      number(k) = n
    end do
    g%cell = pack([(k, k=1, ubound(number, 1))], number(1:) > 0)
    do j = 1, size(code, 2)
      do i = 1, size(code, 1)
        code(i, j) = merge(number(nint(code(i, j))), 0, mask(i, j))
      end do
    end do
  end subroutine number_used_cells

  !> Read bands 1..nsteps into `values(:, 1:nsteps)`, one row per used forcing cell or,
  !> with `weights` (rows, used cells), one row per weighted mean. A used cell without a
  !> value is an error, and so is a negative one with `nonnegative`.
  subroutine read_gridded(g, nsteps, values, nonnegative, weights)
    type(gridded_t), intent(in) :: g
    integer, intent(in) :: nsteps
    real(dp), intent(inout) :: values(:, 0:)
    logical, intent(in) :: nonnegative
    real(dp), intent(in), optional :: weights(:, :)
    real(sp), allocatable :: band(:)
    real(dp), allocatable :: v(:)
    character(len=256) :: msg
    integer :: unit, ios, t, k

    if (g%nbands /= nsteps) then
      write (msg, '(a,i0,a,i0,a)') ' has ', g%nbands, ' bands, the precipitation table has ', nsteps, ' time steps'
      call fail(trim(g%path)//trim(msg))
    end if
    allocate (band(g%nrows*g%ncols), v(size(g%cell)))
    open (newunit=unit, file=trim(g%path), status='old', action='read', access='stream', &
      form='unformatted', iostat=ios)
    if (ios /= 0) call fail('cannot open '//trim(g%path))
    do t = 1, nsteps
      read (unit, pos=g%skip + 4_i8*(t - 1)*size(band) + 1, iostat=ios) band
      if (ios /= 0) call fail('cannot read '//trim(g%path))
      do k = 1, size(g%cell)
        associate (x => band(g%cell(k)))
          if (.not. ieee_is_finite(x)) call bad_value('no value')
          if (x == real(g%nodata, sp)) call bad_value('no value')
          if (nonnegative .and. x < 0.0_sp) call bad_value('a negative value')
          v(k) = real(x, dp)
        end associate
      end do
      if (present(weights)) then
        values(:, t) = matmul(weights, v)
      else
        values(:, t) = v
      end if
    end do
    close (unit)

  contains

    subroutine bad_value(what)
      character(*), intent(in) :: what
      write (msg, '(3a,i0,a,i0,a,i0)') ' has ', what, ' in band ', t, ', row ', (g%cell(k) - 1)/g%ncols + 1, &
        ', column ', mod(g%cell(k) - 1, g%ncols) + 1
      call fail(trim(g%path)//trim(msg)//', which lies under the catchment')
    end subroutine bad_value

  end subroutine read_gridded

  !> `dir/P.bsq` -> `dir/P.hdr`
  function header_path(path) result(hdr)
    character(*), intent(in) :: path
    character(len=MAX_PATH) :: hdr
    integer :: dot
    dot = index(path, '.', back=.true.)
    if (dot <= index(path, '/', back=.true.)) dot = len_trim(path) + 1
    hdr = path(1:dot - 1)//'.hdr'
  end function header_path

  subroutine upper(s)
    character(*), intent(inout) :: s
    integer :: i, c
    do i = 1, len_trim(s)
      c = iachar(s(i:i))
      if (c >= iachar('a') .and. c <= iachar('z')) s(i:i) = achar(c - 32)
    end do
  end subroutine upper

end module wetspa_gridded
