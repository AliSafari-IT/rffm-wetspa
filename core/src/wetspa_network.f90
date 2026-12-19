!> River network topology: which subbasin (stream link) drains into which.
!>
!> No flow-direction grid is needed. The outlet of a link is its river cell with the
!> shortest travel time to the catchment outlet (t0_h). The link drains into the link
!> of the neighbouring river cell (8 neighbours) of another link with the shortest
!> travel time below that of the outlet cell. Travel times decrease monotonically
!> along every flow path, so this follows the flow at confluences. A link without
!> such a neighbour drains out of the catchment.
module wetspa_network
  use wetspa_kinds, only: dp
  use wetspa_io, only: fail
  implicit none
  private

  public :: river_network_t, build_network

  type :: river_network_t
    integer :: n = 0
    integer, allocatable :: outlet_row(:), outlet_col(:)  !< outlet cell of each link
    integer, allocatable :: downstream(:)                 !< receiving link, 0 = leaves the catchment
  contains
    procedure :: drains_to => network_drains_to
  end type river_network_t

contains

  subroutine build_network(link, t0, nlinks, net)
    integer, intent(in) :: link(:, :)    !< link id per cell, <= 0 off the river network
    real(dp), intent(in) :: t0(:, :)     !< mean travel time to the catchment outlet (h)
    integer, intent(in) :: nlinks
    type(river_network_t), intent(out) :: net

    integer :: i, j, l, di, dj, ni, nj, steps, k
    real(dp) :: best
    character(len=160) :: msg

    net%n = nlinks
    allocate (net%outlet_row(nlinks), net%outlet_col(nlinks), net%downstream(nlinks), source=0)

    do j = 1, size(link, 2)
      do i = 1, size(link, 1)
        l = link(i, j)
        if (l <= 0) cycle
        if (l > nlinks) then
          write (msg, '(a,i0,a,i0,a)') 'link.asc has link id ', l, ' but only ', nlinks, ' subbasins'
          call fail(msg)
        end if
        if (net%outlet_row(l) == 0) then
          net%outlet_row(l) = i; net%outlet_col(l) = j
        else if (t0(i, j) < t0(net%outlet_row(l), net%outlet_col(l))) then
          net%outlet_row(l) = i; net%outlet_col(l) = j
        end if
      end do
    end do

    do l = 1, nlinks
      if (net%outlet_row(l) == 0) then
        write (msg, '(a,i0,a)') 'subbasin ', l, ' has no river cells in link.asc'
        call fail(msg)
      end if
      i = net%outlet_row(l); j = net%outlet_col(l)
      best = t0(i, j)
      do dj = -1, 1
        do di = -1, 1
          ni = i + di; nj = j + dj
          if (ni < 1 .or. nj < 1 .or. ni > size(link, 1) .or. nj > size(link, 2)) cycle
          k = link(ni, nj)
          if (k <= 0 .or. k == l) cycle
          if (t0(ni, nj) < best) then
            best = t0(ni, nj)
            net%downstream(l) = k
          end if
        end do
      end do
    end do

    ! every path must leave the catchment
    do l = 1, nlinks
      k = l
      do steps = 1, nlinks + 1
        k = net%downstream(k)
        if (k == 0) exit
      end do
      if (k /= 0) then
        write (msg, '(a,i0,a)') 'river network has a cycle through link ', l, &
          ': check that t0_h decreases downstream along link.asc'
        call fail(msg)
      end if
    end do
  end subroutine build_network

  !> True if link `a` drains through link `b` (a link drains through itself).
  pure logical function network_drains_to(self, a, b) result(yes)
    class(river_network_t), intent(in) :: self
    integer, intent(in) :: a, b
    integer :: k, steps
    yes = .false.
    k = a
    do steps = 1, self%n + 1
      if (k == b) then
        yes = .true.
        return
      end if
      if (k == 0) return
      k = self%downstream(k)
    end do
  end function network_drains_to

end module wetspa_network
