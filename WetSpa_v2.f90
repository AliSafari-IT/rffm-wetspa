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

      Subroutine WetSpa_initialize
! --- Initialize all variables (except crop) in subroutine Variables

      use WetSpa_variables
      implicit none 

Nsubs=0
mmm=0

CALL CPU_TIME(start)
CALL GETCWD(CWD)
Len_CWD=Len(Trim(CWD))
Len_WetSpa=Len_CWD-13
WetSpa_WrkDir=CWD(1:Len_WetSpa)
! using keyword arguments
CALL DATE_AND_TIME(date,time,zone,values)
CALL DATE_AND_TIME(DATE=date,ZONE=zone)
CALL DATE_AND_TIME(TIME=time)
CALL DATE_AND_TIME(VALUES=values)

OPEN (10, FILE=Trim(WetSpa_WrkDir)//'\Model\Input\Simulation_Periods.txt',STATUS='old')
	READ (10,*) HELP,WatershedName
CLOSE (10)

OPEN (10,FILE=TRIM(WetSpa_WrkDir)//'\Arcview\ASCii\Watershed.asc',STATUS='old')

read (10,*) help,ncols
read (10,*) help,nrows
Close(10)

      return
      end subroutine
