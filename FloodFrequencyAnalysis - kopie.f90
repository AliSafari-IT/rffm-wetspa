				PROGRAM Flood_Frequency_Analysis 
! 					Flood Frequency Analysis 
!========================================================================!
INTEGER, ALLOCATABLE, DIMENSION(:,:,:) :: OUTPUT,tt
REAL, allocatable :: CELL_SUB(:),Slope_Sub(:),UH(:,:),UH_River(:,:)
REAL, allocatable :: Runoff_Co(:),FieldCap(:),Porosity(:),Conductivity(:)
REAL, allocatable :: Poreindex(:),Depression(:),Interc_Max(:),Interc_Min(:)
REAL, allocatable :: Residual(:),Rootdepth(:),Slope(:),Wiltingpoint(:)
REAL, allocatable :: Elevation(:),P(:,:),PET(:,:),T(:,:),Moisture(:)
REAL, allocatable :: OUT_RS(:,:),OUT_RI(:,:),OUT_RG(:,:),OUT_SM(:,:)
REAL, allocatable :: OUT_ET(:,:),S_INT(:),S_DEP(:),QG_s(:,:),Hour_Quarter(:)
REAL, allocatable :: Rain_h(:),TEMP(:),Interc_h(:),Infil_h(:),ET_H(:),Perco_h(:),RS_H(:)
REAL, allocatable :: RG_H(:),GT_H(:),QS(:),QI(:),QG(:),sm_h(:),RI_H(:),ET(:)
REAL, allocatable :: Perco_S(:,:),PET_S(:,:),ET_S(:,:),QS_S(:,:),QI_S(:,:)
REAL, allocatable :: Kg_Sub(:),Ki_Sub(:),V_EG(:),GT_S(:,:),NSM(:),Snow(:),Qs_cell(:),Qi_cell(:)
REAL, allocatable :: Qm_Max(:)
INTEGER, allocatable :: Thiessen_p(:),Thiessen_E(:),Thiessen_T(:),Watershed(:)
INTEGER, allocatable :: UH_Min(:),UH_MAX(:),UHR_MAX(:),UHR_Min(:)
INTEGER, allocatable :: Year(:),Month(:),Day(:),Hour(:),Annual(:)

INTEGER :: RowCol,PPP,tt0,NRows,NCols,NSP_max,ND0,kkk,MMM,Period
REAL	:: ki,Kg			!Interflow scaling facter and baseflow recession coefficient
REAL	:: K_ss,K_ep		!intial soil moisture vs field capacity and plant coefficient
REAL	:: g0,g_Max			!initial and maximum groundwater storage
REAL	:: K_IMP,kc,cg		!impervious percentage for urban Areas
REAL	:: K_Snow,K_Rain	!TEMPerature and Rainfall coefficient for Snow melt
REAL	:: K_run	!Rainfall intensity adjusting coefficient for runoff coefficient	 
REAL	:: P_max	!maximum Rainfall intensity used for calculating runoff coefficient
REAL	:: T0		!TEMPerature shreshold for calculating Snowmelt
REAL	:: Percentage,V_RG,v_Rain,v_Perco,V_ES,v_RI,V_ED,C_max,C_min
REAL	:: v_Depre,v_RS,v_run,v_Infil,v_cRain,s_dep1,V_EI,v_PET,HELP0
REAL 	:: T1,T2,T3,T4,TimeLeft,Runtime,Q_tot,Qm

INTEGER 		:: np,ModelCalls_nr,TimePassed
INTEGER			:: Len_CWD,Len_WetSpa,nRPT,nCell,Start_Year,End_Year,Year_value
CHARACTER(len=512) 	:: CWD,WetSpa_WrkDir,FloodAnalysis
CHARACTER(LEN=13) :: HELP1(6), HELP2(6), HELP	!HELP variables
CHARACTER (LEN=10) :: HELP3
CHARACTER :: name1*1				!file names for spatial OUTPUT
CHARACTER :: name2*2			!file names for spatial OUTPUT
CHARACTER :: name3*3		!file names for spatial OUTPUT
CHARACTER :: name4*4	!file names for spatial OUTPUT
CHARACTER(len=*), PARAMETER :: fmt_huge='999999'
CHARACTER(len=10), ALLOCATABLE 	:: WGParName(:) 	!WetSpa Global Parameter names 
DOUBLE PRECISION, ALLOCATABLE	:: Pi,WetSpaGParVal(:),SUM_Sqrd_Residuals	!WetSpa Global Parameter Values 
CHARACTER (len=82)			 	:: WatershedName
CHARACTER(8)		:: DATE,Date_Value
CHARACTER(6)		:: TIME
CHARACTER(5)		:: ZONE
CHARACTER(4)		:: CHARACTER_Year
CHARACTER(2)		:: CHARACTER_Month,CHARACTER_Day
INTEGER,DIMENSION(8) :: VALUES
logical :: exist,IsThere
real    Annual_max_flows(1000)		!annual flows to be sorted
real    MAX_VALUE					!Maximum value of table
integer Count(1)					!Current value of system clock

 !========================================================================!
call date_and_time(date,time,zone,values)
call date_and_time(DATE=date,ZONE=zone)
call date_and_time(TIME=time)
call date_and_time(VALUES=values)

CALL CPU_TIME(T1)
CALL GETCWD(CWD)
Len_CWD=Len(Trim(CWD))
Len_WetSpa=Len_CWD-13
WetSpa_WrkDir=CWD(1:Len_WetSpa)
nRPT=Len(TRIM(WetSpa_WrkDir)//'\Model\Input\Q.txt')

OPEN (10, FILE=Trim(WetSpa_WrkDir)//'\Model\Input\Simulation_Periods.txt',STATUS='old')
	READ (10,*) HELP,WatershedName
CLOSE (10)

Call Execute_Command_Line ("CLS")
WRITE (*,*) 	
WRITE (*,*) 	
WRITE (*,*) 	

Print *, Repeat(char(219), 78)
Print *
Print '(30x,A)', 'Flood Frequency Analysis '
Print *,''	
Write(*, '("Catchment: ",A)') Trim(WatershedName)	! Progress bar  1
Print *
Print *, Repeat(char(219), 78)

WRITE (*,*) 	
WRITE (*,*) 'This program calculates:'
WRITE (*,*) ' A) the maximum discharge for each year.'
WRITE (*,*) ' B) ranking the maximum yearly discharges.'


FloodAnalysis=TRIM(WetSpa_WrkDir)//'\Model\Output\FloodAnalysis_'//TRIM(WatershedName)//'.txt'
OPEN (10,FILE=TRIM(FloodAnalysis),STATUS='unknown')
OPEN (20, FILE=TRIM(WetSpa_WrkDir)//'\Model\Input\Q.txt',STATUS="old",ACTION="read")
READ (20,*)
NR=0
Do 
	READ (20,*,END=1000) Year_value
	Nr=Nr+1
	If (Nr==1) Start_Year=Year_value
	End_Year=Year_value
ENDDO
1000	Period = End_Year - Start_Year
WRITE (10,*)
WRITE (10,'(21x,A)') 'Flood Frequency Analysis'
WRITE (10,*)
WRITE (10,'(1x,A)') 'A) Calculating the maximum discharge for each year. '
WRITE (10,'(2x,A)') 'Study area -->', Trim(WatershedName)
WRITE (10,'(2x,A,1x,i4,A,1x,i4)') 'Period of record:', Start_Year, ' to ', End_Year
WRITE (10,*) 'Input file:'
WRITE (10,*) TRIM(WetSpa_WrkDir)//'\Model\Input\Q.txt'
WRITE (10,*) Repeat('»', nRPT)
write (10,'(" #Row   Year               Q_Max(m³/s)")')
WRITE (10,*) Repeat('-', nRPT)

Allocate (Year(Nr),Qm_Max(0:Period),Annual(0:Period))

Rewind (20)
READ (20,*)
READ (20,*) Year(1),help,help,help,Qm

Do i= 0, Period
	Qm_Max(i)=0.0
	Annual(i)=-999
ENDDO

Nr_Years=0
Do i=2,NR
	READ(20,*) Year(i),help,help,help,Qm
	IF(Year(i) /= Year(i-1))	THEN
		Nr_Years=Nr_Years+1
		Annual(Nr_Years)=Year(i)
		Qm_Max(Nr_Years)=Max(Qm_Max(Nr_Years),Qm)
	ELSE
		Annual(Nr_Years)=Year(i)
		Qm_Max(Nr_Years)=Max(Qm_Max(Nr_Years),Qm)
	ENDIF
ENDDO

CALL To_Write(Period,Qm_Max,Annual)

WRITE (10,*) Repeat('»', nRPT)
!***************************************************
!* Sorting an array with straight insertion method *
!* ----------------------------------------------- *
!* REFERENCE:                                      *
!* "NUMERICAL RECIPES By W.H. Press, B.P. Flannery,*
!*  S.A. Teukolsky and W.T. Vetterling, Cambridge  *
!*  University Press, 1986" [BIBLI 08].            *
!* ----------------------------------------------- *
 
call PIKSRT(Period,Qm_Max,Annual)   !call sorting subroutine
WRITE (10,*)
WRITE (10,'(1x,A)') 'B) Ranking the maximum yearly discharges '
write (10,'(" Rank   Year         Ranked Max Streamflow(m³/s)")')
WRITE (10,*) Repeat('-', nRPT)
call To_Write(Period,Qm_Max,Annual)
WRITE (10,*) Repeat('»', nRPT)

CLOSE(10)
CLOSE(20)
PRINT*
Print *, Repeat(CHAR(220), 78)
PRINT*, CHAR(7)
Stop
END

!*****************************************************
!* Sorts an array ARR of length N in ascending order *
!* by straight insertion.                            *
!* ------------------------------------------------- *
!* INPUTS:                                           *
!*	    N	  size of table ARR                  *
!*          ARR	  table to be sorted                 *
!* OUTPUT:                                           *
!*	    ARR   table sorted in ascending order    *
!*                                                   *
!* NOTE: Straight insertion is a N² routine and      *
!*       should only be used for relatively small    *
!*       arrays (N<100).                             *
!*****************************************************         
SUBROUTINE PIKSRT(Period,Qm_Max,Annual)
 integer Period,Annual(0:Period),b
 real Qm_Max(0:Period),a
  do j=1, Period
    a=Qm_Max(j)
	b=Annual(j)
    do i=j-1,0,-1
      if (Qm_Max(i)<=a) goto 10
      Qm_Max(i+1)=Qm_Max(i)
	  Annual(i+1)=Annual(i)
    end do
	i=-1
10  Qm_Max(i+1)=a
	Annual(i+1)=b
  end do
  return
END

!write table of size N to standard output
SUBROUTINE To_Write(Period,Qm_Max,Annual)
integer Period,Annual(0:Period)
real Qm_Max(0:Period)
  Do i=0, Period
	WRITE(10,'(1x,i4,3x,i4,14x,f10.4)') i+1,Annual(i), Qm_Max(i)
  ENDDO
  return
END

