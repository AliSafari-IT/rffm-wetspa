			PROGRAM Flood_Frequency_Analysis 
! 		           Flood Frequency Analysis 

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
REAL 	:: T1,T2,T3,T4,TimeLeft,Runtime,Q_tot,Qm,Log_Q_sum1, Frequency_Factor, Design_Flood

INTEGER 		:: np,ModelCALLs_nr,TimePassed,Title_Length
INTEGER			:: Len_CWD,Len_WetSpa,nRPT,nCell,Start_Year,End_Year,Year_value
CHARACTER(len=512) 	:: CWD,WetSpa_WrkDir,FloodAnalysis,Title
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
CALL date_and_time(date,time,zone,values)
CALL date_and_time(DATE=date,ZONE=zone)
CALL date_and_time(TIME=time)
CALL date_and_time(VALUES=values)

CALL CPU_TIME(T1)
CALL GETCWD(CWD)
Len_CWD=Len(Trim(CWD))
Len_WetSpa=Len_CWD-13
WetSpa_WrkDir=CWD(1:Len_WetSpa)
nRPT=155

OPEN (10, FILE=Trim(WetSpa_WrkDir)//'\Model\Input\Simulation_Periods.txt',STATUS='old')
	READ (10,*) HELP,WatershedName
CLOSE (10)

CALL Execute_Command_Line ("CLS")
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
WRITE (*,*) 'This program:'
WRITE (*,*) ' A) obtaines the maximum observed/simulated discharge for each year.'
WRITE (*,*) ' B) sorts the observed/simulated annual peak flows in decreasing order.'
WRITE (*,*) ' C) calculates flood frequency using LOG-Pearson Analysis III.'
WRITE (*,*)
WRITE (*,*) '** Flood frequency analyses are used to predict design floods for sites along a river. The technique involves using observed annual peak flow'
WRITE (*,*) ' discharge data to calculate statistical information such as mean values, standard deviations, skewness, and recurrence intervals. These '
WRITE (*,*) 'statistical data are then used to construct frequency distributions, which are graphs and tables that tell the likelihood of various discharges '
WRITE (*,*) 'as a function of recurrence interval or exceedence probability.'


FloodAnalysis=TRIM(WetSpa_WrkDir)//'\Model\Output\FloodAnalysis'//Trim(WatershedName)//'.txt'
OPEN (10,FILE=TRIM(FloodAnalysis),STATUS='unknown')
OPEN (20, FILE=TRIM(WetSpa_WrkDir)//'\Model\Input\Q.txt',STATUS="old",ACTION="read")
OPEN (30, FILE=TRIM(WetSpa_WrkDir)//'\Model\OUTPUT\Q_tot.txt',STATUS="old",ACTION="read")
READ (20,*)
Do i=1,6
	READ (30,*)
ENDDO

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
WRITE (10,'(1x,A)') 'A) Obtaining the maximum observed discharge for each year. '
WRITE (10,'(2x,A)') 'Study area -->', Trim(WatershedName)
WRITE (10,'(2x,A,1x,i4,A,1x,i4)') 'Period of record:', Start_Year, ' to ', End_Year
WRITE (10,*) 'Input files:'
WRITE (10,*) TRIM(WetSpa_WrkDir)//'\Model\Input\Q.txt'
WRITE (10,*) TRIM(WetSpa_WrkDir)//'\Model\OUTPUT\Q_tot.txt'
WRITE (10,*) Repeat('»', nRPT)
Title="#Row Year   Q_Max(m³/s)   Log10(Q_Max) [Log10(Peaks)-MeanLogs]^2 [Log10(Peaks)-MeanLogs]^3"
Title_Length=Len(Trim(Title))
WRITE (10,*) Title
WRITE (10,*) Repeat('-', Title_Length)

Allocate (Year(Nr),Qm_Max(0:Period),Annual(0:Period))

Do i= 0, Period
	Qm_Max(i)=0.0
	Annual(i)=-999
ENDDO
!***************************************************
!        for observed time series
!***************************************************

Rewind (20)
READ (20,*)
READ (20,*) Year(1),help,help,help,Qm

Qm_Max(0)=Qm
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
 
CALL PIKSRT(Period,Qm_Max,Annual)   !CALL sorting subroutine
WRITE (10,*)
WRITE (10,'(1x,A)') 'B) Sorting the maximum yearly discharges in decreasing order'
Title="#Row Year Ranked_Peaks(m³/s) Log10(Q_Max) [Log10(Peaks)-MeanLogs]^2 [Log10(Peaks)-MeanLogs]^3 Return_Period Exceedence_Probability"
Title_Length=Len(Trim(Title))
WRITE (10,*) Title
WRITE (10,*) Repeat('-', Title_Length)
CALL To_Write_Ranks(Period,Qm_Max,Annual)
WRITE (10,*) Repeat('-', int(nRPT/2))
CLOSE(20)

!***************************************************
!        for Simulated time series
!***************************************************
READ (30,*) Year(1),help,help,help,help,help,help,help,Qm
Do i= 0, Period
	Qm_Max(i)=0.0
	Annual(i)=-999
ENDDO

Qm_Max(0)=Qm
Nr_Years=0

Do i=2,NR
	READ(30,*) Year(i),help,help,help,help,help,help,help,Qm
	IF(Year(i) /= Year(i-1))	THEN
		Nr_Years=Nr_Years+1
		Annual(Nr_Years)=Year(i)
		Qm_Max(Nr_Years)=Max(Qm_Max(Nr_Years),Qm)
	ELSE
		Annual(Nr_Years)=Year(i)
		Qm_Max(Nr_Years)=Max(Qm_Max(Nr_Years),Qm)
	ENDIF
ENDDO

WRITE (10,*)
WRITE (10,'(1x,A)') 'C) Obtaining the maximum simulated discharge for each year. '
WRITE (10,*) Repeat('»', nRPT)
Title="#Row Year   Q_Max(m³/s)   Log10(Q_Max) [Log10(Peaks)-MeanLogs]^2 [Log10(Peaks)-MeanLogs]^3"
Title_Length=Len(Trim(Title))
WRITE (10,*) Title
WRITE (10,*) Repeat('-', Title_Length)

CALL To_Write(Period,Qm_Max,Annual)

WRITE (10,*) Repeat('»', nRPT)
 
CALL PIKSRT(Period,Qm_Max,Annual)   !CALL sorting subroutine

WRITE (10,*)
WRITE (10,'(1x,A)') 'D) Sorting the maximum yearly simulated discharges in decreasing order'
Title="#Row Year Ranked_Peaks(m³/s) Log10(Q_Max) [Log10(Peaks)-MeanLogs]^2 [Log10(Peaks)-MeanLogs]^3 Return_Period Exceedence_Probability"
Title_Length=Len(Trim(Title))
WRITE (10,*) Title
WRITE (10,*) Repeat('-', Title_Length)
CALL To_Write_Ranks(Period,Qm_Max,Annual)
WRITE (10,*) Repeat('»', nRPT)
WRITE (10,*)

CLOSE(10)
CLOSE(30)
PRINT*
Print *, Repeat(CHAR(220), 78)
PRINT*, CHAR(7)
Stop
END

!*****************************************************
!* Sorts an array ARR of length N in descending order *
!* by straight insertion.                            *
!* ----------------------------------------------- *
!* REFERENCE:                                      *
!* "NUMERICAL RECIPES By W.H. Press, B.P. Flannery,*
!*  S.A. Teukolsky and W.T. Vetterling, Cambridge  *
!*  University Press, 1986" [BIBLI 08].            *
!* ----------------------------------------------- *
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
      if (Qm_Max(i)>=a) goto 10
      Qm_Max(i+1)=Qm_Max(i)
	  Annual(i+1)=Annual(i)
    end do
	i=-1
10  Qm_Max(i+1)=a
	Annual(i+1)=b
  end do
  return
END

!----------------------------------------------------------------------
!write table of size N to standard output
SUBROUTINE To_Write(Period,Qm_Max,Annual)
!----------------------------------------------------------------------
integer Period,Annual(0:Period),n
real Qm_Max(0:Period),Sum_Log_Q_Diff_Sqrd2,Sum_Log_Q_Diff_Sqrd3,Log_Q_mean,Variance,Skew
Log_Q_mean=0.0
Sum_Log_Q_Diff_Sqrd2=0.0
Sum_Log_Q_Diff_Sqrd3=0.0
n=0
Do i=0, Period
	Log_Q_mean=Log_Q_mean+Log10(Qm_Max(i))
	n=n+1
ENDDO
Log_Q_mean=Log_Q_mean/Period

  Do i=0, Period
	Sum_Log_Q_Diff_Sqrd2=Sum_Log_Q_Diff_Sqrd2+(Log10(Qm_Max(i))-Log_Q_mean)**2.0
	Sum_Log_Q_Diff_Sqrd3=Sum_Log_Q_Diff_Sqrd3+(Log10(Qm_Max(i))-Log_Q_mean)**3.0
	WRITE(10,'(1x,i4,1x,i4,3x,f9.4,6x,f10.6,11x,f8.6,15x,f10.6)') i+1,Annual(i),Qm_Max(i),Log10(Qm_Max(i)),(Log10(Qm_Max(i))-Log_Q_mean)**2.0,(Log10(Qm_Max(i))-Log_Q_mean)**3.0
  ENDDO
  WRITE (10,*)
  Variance=Sum_Log_Q_Diff_Sqrd2/(n-1.0)
  Skew=n*Sum_Log_Q_Diff_Sqrd3/((n-1.0)*(n-2.0)*(Variance**0.5)**3.0)
  Write(10,'(1x,A42,1x,f12.6)') "Mean [Log10(Qm_Max(annual)]^1)=",Log_Q_mean/n
  Write(10,'(1x,A42,1x,f12.6)') "Sum [Log10(Qm_Max(annual)-Log_Q_mean]^2)=",Sum_Log_Q_Diff_Sqrd2
  Write(10,'(1x,A42,1x,f12.6)') "Sum [Log10(Qm_Max(annual)-Log_Q_mean]^3)=",Sum_Log_Q_Diff_Sqrd3
  Write(10,'(1x,A42,1x,f12.6)') "Variance=",Variance
  Write(10,'(1x,A42,1x,f12.6)') "Standard deviation= ",Variance**0.5
  Write(10,'(1x,A42,1x,f12.6)') "Skew=",Skew
  return
END
!----------------------------------------------------------------------
!write table of size N to standard output
SUBROUTINE To_Write_Ranks(Period,Qm_Max,Annual)
!----------------------------------------------------------------------
integer Period,Annual(0:Period),n
real Qm_Max(0:Period),Sum_Log_Q_Diff_Sqrd2,Sum_Log_Q_Diff_Sqrd3,Log_Q_mean,Tr,Variance,Skew
nRPT=155

Log_Q_mean=0.0
Sum_Log_Q_Diff_Sqrd2=0.0
Sum_Log_Q_Diff_Sqrd3=0.0
n=0
Do i=0, Period
	Log_Q_mean=Log_Q_mean+Log10(Qm_Max(i))
	n=n+1
ENDDO
Log_Q_mean=Log_Q_mean/n

  Do i=0, Period
	Sum_Log_Q_Diff_Sqrd2=Sum_Log_Q_Diff_Sqrd2+(Log10(Qm_Max(i))-Log_Q_mean)**2.0
	Sum_Log_Q_Diff_Sqrd3=Sum_Log_Q_Diff_Sqrd3+(Log10(Qm_Max(i))-Log_Q_mean)**3.0
	Tr=(n+1.0)/(i+1.0)
	WRITE(10,'(1x,i4,1x,i4,3x,f9.4,6x,f10.6,11x,f8.6,15x,f10.6,11x,f10.3,8x,f10.3)') i+1,Annual(i),&
	Qm_Max(i),Log10(Qm_Max(i)),(Log10(Qm_Max(i))-Log_Q_mean)**2.0,&
	(Log10(Qm_Max(i))-Log_Q_mean)**3.0,Tr,1.0/Tr
  ENDDO
 WRITE (10,*)
 Variance=Sum_Log_Q_Diff_Sqrd2/(n-1.0)
  Skew=n*Sum_Log_Q_Diff_Sqrd3/((n-1.0)*(n-2.0)*(Variance**0.5)**3.0)
  Write(10,'(1x,A42,1x,f12.6)') "Mean [Log10(Qm_Max(annual)]^1)=",Log_Q_mean/n
  Write(10,'(1x,A42,1x,f12.6)') "Sum [Log10(Qm_Max(annual)-Log_Q_mean]^2)=",Sum_Log_Q_Diff_Sqrd2
  Write(10,'(1x,A42,1x,f12.6)') "Sum [Log10(Qm_Max(annual)-Log_Q_mean]^3)=",Sum_Log_Q_Diff_Sqrd3
  Write(10,'(1x,A42,1x,f12.6)') "Variance=",Variance
  Write(10,'(1x,A42,1x,f12.6)') "Standard deviation= ",Variance**0.5
  Write(10,'(1x,A42,1x,f12.6)') "Skew=",Skew

! Frequency Factors K for Gamma and log-Pearson Type III Distributions (Haan, 1977, Table 7.7)								
!  Tr=2		K = -3E-16Skew2 - 0.1464Skew - 8E-16			R² = 0.9954
!  Tr=5		K = -0.0356Skew2 - 0.04Skew + 0.8393			R² = 0.9969
!  Tr=10	K = -0.0419Skew2 + 0.0977Skew + 1.2745			R² = 0.9945
!  Tr=25	K = -0.0089Skew3 - 0.0326Skew2 + 0.3495Skew + 1.7361	R² = 0.9995
!  Tr=50	K = -0.0141Skew3 - 0.0174Skew2 + 0.5391Skew + 2.0347	R² = 0.9997
!  Tr=100	K = -0.0192Skew3 + 0.003Skew2 + 0.7322Skew + 2.3044	R² = 0.9998
!  Tr=200	K = -0.0243Skew3 + 0.0272Skew2 + 0.9272Skew + 2.5533	R² = 0.9999

! *** K= Frequency factor;  Cs= Skew coefficient
WRITE (10,*) Repeat('»', nRPT)
WRITE (10,'(1x,A)') '  Flood frequency calculations using LOG-Pearson Analysis III'
write (10,'("       #Return_Period                    Discharge(m³/s)")')
WRITE (10,*) Repeat('-', 60)
Frequency_Factor = -0.0191*Skew**3 + 0.0031*Skew**2 + 0.732*Skew - 2.3042	! 1.0101 years
Design_Flood=n**(Log_Q_mean + (Frequency_Factor*Variance**0.5))
Write(10,'(6x,A12,20x,f12.3)') "1.0101 years",Design_Flood
Frequency_Factor = .0041*Skew**3-7e-16*Skew**2-.1692*Skew+2e-14	! 2 years
Design_Flood=n**(Log_Q_mean + (Frequency_Factor*Variance**0.5))
Write(10,'(8x,A10,20x,f12.3)') "  2 years",Design_Flood
Frequency_Factor = -0.0356*Skew**2 - 0.04*Skew + 0.8393	! 5 years
Design_Flood=n**(Log_Q_mean + (Frequency_Factor*Variance**0.5))
Write(10,'(8x,A10,20x,f12.3)') "  5 years",Design_Flood
Frequency_Factor = -0.0419*Skew**2 + 0.0977*Skew + 1.2745	! 10 years
Design_Flood=n**(Log_Q_mean + (Frequency_Factor*Variance**0.5))
Write(10,'(8x,A10,20x,f12.3)') " 10 years",Design_Flood
Frequency_Factor = -0.0089*Skew**3 - 0.0326*Skew**2 + 0.3495*Skew + 1.7361	! 25 years
Design_Flood=n**(Log_Q_mean + (Frequency_Factor*Variance**0.5))
Write(10,'(8x,A10,20x,f12.3)') " 25 years",Design_Flood
Frequency_Factor = -0.0141*Skew**3 - 0.0174*Skew**2 + 0.5391*Skew + 2.0347	! 50 years
Design_Flood=n**(Log_Q_mean + (Frequency_Factor*Variance**0.5))
Write(10,'(8x,A10,20x,f12.3)') " 50 years",Design_Flood
Frequency_Factor = -0.0192*Skew**3 + 0.003*Skew**2 + 0.7322*Skew + 2.3044	! 100 years
Design_Flood=n**(Log_Q_mean + (Frequency_Factor*Variance**0.5))
Write(10,'(8x,A10,20x,f12.3)') "100 years",Design_Flood
Frequency_Factor = -0.0243*Skew**3 + 0.0272*Skew**2 + 0.9272*Skew + 2.5533	! 200 years
Design_Flood=n**(Log_Q_mean + (Frequency_Factor*Variance**0.5))
Write(10,'(8x,A10,20x,f12.3)') "200 years",Design_Flood

return
END

