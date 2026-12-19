! File VersionID:
!   $Id: WetSpa_v2.f90 v2 2018-06-28 Ali_SAFARI $
! ----------------------------------------------------------------------
      program WetSpa_v2
! ----------------------------------------------------------------------

!     WetSpa_v2 modules for data communication
      use WetSpa_variables
      implicit none

!     Initialization of all variables in Module Variables
      call WetSpa_Initialize

CALL Execute_Command_Line ("CLS")
WRITE (*,*) 	
Print *, Repeat(char(219), 78)
Print *

PRINT*,"            Calculating mean spatial parameters for each subbasin"
PRINT*,""
PRINT*, ' '
PRINT*, ' Last up-date: Jun. 2018'
PRINT*, ' Compiled by MinGW/GFortran v5.0.3'
PRINT*, ' '
Print *, Repeat(char(219), 78)
WRITE (*,*) 	
Print*, 'Study area: ',WatershedName
WRITE (*,*) 	

CALL CPU_TIME(finish)
RunTime= finish-start

If (RunTime<60.001) Then	
	write(*, 10001) RunTime
Elseif (RunTime>60.001 .and. RunTime<3600.01) Then
	write(*, 10002) RunTime/60.0
Else
	write(*, 10003) RunTime/3600.0
Endif
10001	FORMAT('Run-time was ', F4.1," seconds.")
10002	FORMAT('Run-time was ', F5.2," minutes.")
10003	FORMAT('Run-time was ', F10.2," hours.")
PRINT*, ' '
	WRITE (*, 10004) date, time
10004	FORMAT("Program started on: ", a," at: ",a)
PRINT*, ' '
PRINT*, CHAR(7)
PRINT*, CHAR(7)

END PROGRAM
