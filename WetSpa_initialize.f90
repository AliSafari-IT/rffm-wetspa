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
