!> Day-of-year computation (drives the seasonal interception capacity).
module wetspa_calendar
  implicit none
  private
  public :: day_of_year, legacy_calendar_t

  integer, parameter :: DAYS(12) = [31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31]

  !> Legacy rule: years divisible by 4 are leap years, and once a leap year has been
  !> seen February keeps 29 days for every later year of the run.
  type :: legacy_calendar_t
    integer :: feb = 28
    integer :: last_year = -huge(1)
  contains
    procedure :: doy => legacy_doy
  end type legacy_calendar_t

contains

  !> Gregorian day of year.
  pure integer function day_of_year(year, month, day)
    integer, intent(in) :: year, month, day
    integer :: m
    day_of_year = day
    do m = 1, month - 1
      day_of_year = day_of_year + DAYS(m)
    end do
    if (month > 2 .and. is_leap(year)) day_of_year = day_of_year + 1
  end function day_of_year

  pure logical function is_leap(year)
    integer, intent(in) :: year
    is_leap = (mod(year, 4) == 0 .and. mod(year, 100) /= 0) .or. mod(year, 400) == 0
  end function is_leap

  integer function legacy_doy(self, year, month, day)
    class(legacy_calendar_t), intent(inout) :: self
    integer, intent(in) :: year, month, day
    integer :: m
    if (year /= self%last_year) then
      if (year >= 1900 .and. mod(year - 1900, 4) == 0) self%feb = 29
      self%last_year = year
    end if
    legacy_doy = day
    do m = 1, month - 1
      if (m == 2) then
        legacy_doy = legacy_doy + self%feb
      else
        legacy_doy = legacy_doy + DAYS(m)
      end if
    end do
  end function legacy_doy

end module wetspa_calendar
