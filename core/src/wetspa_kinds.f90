!> Kind parameters and shared constants for the WetSpa core.
module wetspa_kinds
  use, intrinsic :: iso_fortran_env, only: real32, real64, int32, int64
  implicit none
  private

  public :: sp, dp, i4, i8
  public :: NODATA, PI_LEGACY, MAX_PATH

  integer, parameter :: sp = real32
  integer, parameter :: dp = real64
  integer, parameter :: i4 = int32
  integer, parameter :: i8 = int64

  !> No-data value written to output grids.
  real(dp), parameter :: NODATA = -9999.0_dp

  !> The calibrated legacy model used a single-precision literal for pi
  !> (3.14159265359 assigned to a real(8) variable). Keeping it preserves
  !> results identical to the published model.
  real(dp), parameter :: PI_LEGACY = real(3.14159265359_sp, dp)

  integer, parameter :: MAX_PATH = 1024
end module wetspa_kinds
