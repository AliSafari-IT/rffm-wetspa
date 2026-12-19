PROGRAM DrawGraph

USE GraphMod

 

IMPLICIT NONE

INTEGER, PARAMETER :: NPts = 80

INTEGER I

REAL, PARAMETER    :: Pi   = 3.1415927

REAL dt, T

REAL X(NPts), Y(NPts)

 

T = 0

dt = Pi / 20.0

 

DO I = 1, NPts

  Y(I) = EXP(-0.05 * T) * SIN(T)

  X(I) = T

  T = T + dt

END DO

 

CALL SetWindow( 0.0, 4 * Pi, -1.0, 1.0 )        ! real arguments

CALL Grapher( X, Y, "#", "Damped Oscillations" )

 

END PROGRAM DrawGraph

MODULE GraphMod

IMPLICIT NONE

INTEGER, PRIVATE, PARAMETER :: MaxRow = 20

INTEGER, PRIVATE, PARAMETER :: MaxCol = 75

REAL, PRIVATE :: XL, XR, YD, YU    ! first, last, down, up: global

 

CONTAINS

 

SUBROUTINE Grapher( X, Y, Symbol, Title )

! General graphing routine: arguments described in text

  INTEGER I, J

  REAL, INTENT(IN):: X(:), Y(:)

  CHARACTER(*), INTENT(IN) :: Symbol, Title      ! assumed length

  CHARACTER(1) Point( MaxRow, MaxCol )

  CHARACTER(10) MyFormat

 

  WRITE( MyFormat, '("("I2, "A1)")' ) MaxCol       ! internal file

  Point = " "                              ! all blanks initially

  ! really should check whether axes lie in range

  Point( 1:MaxRow, XScale(0.0) ) = ":"       ! y-axis

  Point( YScale(0.0), 1:MaxCol ) = "-"       ! x-axis

 

  DO I = 1, SIZE( X )

    Point( YScale(Y(I)), XScale(X(I)) ) = Symbol    ! Y is "row"

  END DO

 

  PRINT '(A80 /)', Title

  PRINT MyFormat, ((Point(I,J), J = 1, MaxCol), &

                                I = 1, MaxRow) ! by rows

END SUBROUTINE Grapher

 

SUBROUTINE SetWindow( Xmin, Xmax, Ymin, Ymax )

! Imports grapher limits to be available as globals

  REAL Xmin, Xmax, Ymin, Ymax

    XL = Xmin

    XR = Xmax

    YU = Ymax

    YD = Ymin

END SUBROUTINE SetWindow

 

FUNCTION XScale( X )

! Scales x-coordinate to a column on the screen

  INTEGER XScale

  REAL X

    XScale = NINT( (X - XL) * (MaxCol - 1) / (XR - XL) + 1 )

END FUNCTION XScale

 

FUNCTION YScale( Y )

! Scales y-coordinate to a row on the screen

  INTEGER YScale

  REAL Y

    YScale = NINT( (Y - YU) * (MaxRow - 1) / (YD - YU) + 1 )

END FUNCTION YScale

END MODULE GraphMod