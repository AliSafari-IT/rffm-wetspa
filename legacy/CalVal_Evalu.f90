
                PROGRAM Calval_Evaluation

!---------------------------------------------------------------------
!
!  This program computes the evaluation statistics given the input
!  files: Q.TXT, Q_tot.TXT, Watershed.ASC, Balance.TXT and 
!  SimInfo.txt. The latter contains the begin and end dates
!  of the CALIBRATION and VALIDATION periods as a formatTED text.
!
!  Evaluates the model performance for both the calibration and the
!  validation periods. Output files are stored in the subdirectory 
!  ..\WetSpa\Model\Output as follows:
!  1. Evaluation_CAL_WatershedName.TXT for the Calibration Period
!  2. Evaluation_VAL_WatershedName.TXT for the Validation Period
!
!
!  The program is written by Ali Safari (asafarim@gmail.com).
!  Date: 12/June/2018, Brussels, Belgium.
!
!---------------------------------------------------------------------
Integer	:: Nt0,Nt1,Nt2,Nq,Nt,Nb,LP, N_Cal, N_Val ! LP longest period of time in time series, N_Cal, N_Val:Length of Cal and Val period, respectively.
Integer	:: Timesteps,EventNr,Tobs,Tsim,TimeDif,DateValue
Integer	:: Q_StartTime,WB_StartTime	! Start Time of observed discharge and water balance time series
Integer	:: Evalu_StartTime,Evalu_EndTime,T_before,T_after
Integer	:: EndHydrograph,ObsPeakTime,SimPeakTime,z,zz,zzz
Integer	:: md1,mm1,my1,mh1,md2,mm2,my2,mh2,ly1,ly2,Lm1,lm2,Ld1,Ld2,lh1,lh2
Integer	:: wm_d1,wm_m1,wm_y1,wm_h1,wm_d2,wm_m2,wm_y2,wm_h2,Ldate1,Ldate2
Integer	:: Cal_Ld1,Cal_Lm1,Cal_ly1,Cal_lh1,Cal_Ld2,Cal_lm2,Cal_ly2,Cal_lh2
Integer	:: aa,bb,cc,dd,ee,ff,gg,hh,ii
integer*8	:: Ldate,Ldate1_Cal,Ldate2_Cal, Ldate1_Val,Ldate2_Val	! start and end of calibration and validation periods
integer, parameter	::	dp=kind(0.0d0)

REAL	:: ki_sub,kg_tot,k_ss,K_Ep,g0,g_Max,T0,g01,g_Max1
REAL	:: K_Snow,k_rain,k_run,P_Max,P_Max1,Rainfall
REAL	:: T_Pm1, T_Em1, T_Qmh1, T_Qm1, Qpo, Qps, PeakDif
REAL	:: Mqs, MQc, M_Correl, RMSE_mmh, ABS_Error, MAE, RMSE,MeanObservedFlow
REAL	:: MSE_mmh, MSE,MAX_stdev, MIN_stdev, Inter1, Inter2, Inter_value, Qpeak
REAL	::FlowCondition(10)

INTEGER, ALLOCATABLE			:: WATERSHED(:,:)
INTEGER, ALLOCATABLE			:: Year(:),Month(:),Day(:)
INTEGER, ALLOCATABLE			:: Year_Q(:),Month_Q(:),Day_Q(:)
INTEGER, ALLOCATABLE			:: Year_Bal(:),Month_Bal(:),Day_Bal(:)
INTEGER, ALLOCATABLE			:: Year_Cal_Q(:),Month_Cal_Q(:),Day_Cal_Q(:)
INTEGER, ALLOCATABLE			:: Year_Val_Q(:),Month_Val_Q(:),Day_Val_Q(:)
INTEGER, ALLOCATABLE			:: Year_Cal_Bal(:),Month_Cal_Bal(:),Day_Cal_Bal(:)
INTEGER, ALLOCATABLE			:: Year_Val_Bal(:),Month_Val_Bal(:),Day_Val_Bal(:)
REAL, ALLOCATABLE				::Hour(:),Hour_Bal(:),Hour_Cal_Q(:),Hour_Val_Q(:),Hour_Cal_Bal(:),Hour_Val_Bal(:),Hour_Q(:)
REAL, ALLOCATABLE				:: Qm(:),Qc(:),Qm_mmh(:),Qc_mmh(:)
REAL, ALLOCATABLE				:: Qm_Cal(:),Qc_Cal(:),Qm_mmh_Cal(:), Qc_mmh_Cal(:)
REAL, ALLOCATABLE				:: Qm_Val(:),Qc_Val(:),Qm_mmh_Val(:), Qc_mmh_Val(:)

REAL, ALLOCATABLE				:: Rain(:),Pm(:),Em(:),RS(:),RI(:),RG(:),RT(:)
REAL, ALLOCATABLE				:: Grounwater_Storage(:),Interc(:),SM(:),Infil(:),EC(:),Perco(:)
REAL, ALLOCATABLE				:: Rain_Bal(:),Pm_Cal(:),Em_Cal(:),PET_Bal(:),Pm_Bal(:),Em_Bal(:),rs_Bal(:),ri_Bal(:),rg_Bal(:)
REAL, ALLOCATABLE				:: rt_Bal(:),Grounwater_Storage_Bal(:),Interc_Bal(:),sm_Bal(:),Infil_Bal(:),EC_Bal(:),Perco_Bal(:)
REAL, ALLOCATABLE				:: Rain_Cal(:),EC_Cal(:),Pm_Cal_Bal(:),Em_Cal_Bal(:),RS_Cal(:),RI_Cal(:),RG_Cal(:)
REAL, ALLOCATABLE				:: RT_Cal(:),Grounwater_Storage_Cal(:),Interc_Cal(:),SM_Cal(:),Infil_Cal(:),EC_Cal_Bal(:),Perco_Cal(:)
REAL, ALLOCATABLE				:: Rain_Val(:),Pm_Val(:),Em_Val(:),RS_Val(:),RI_Val(:),RG_Val(:)
REAL, ALLOCATABLE				:: RT_Val(:),Grounwater_Storage_Val(:),Interc_Val(:),SM_Val(:),Infil_Val(:),EC_Val(:),Perco_Val(:)
DOUBLE PRECISION, ALLOCATABLE	:: WetSpaGParVal(:)	!WetSpa Global Parameter Values 
INTEGER							:: Len_CWD,Len_WetSpa,n_Par,Len_GP_Line,Length
 CHARACTER(len=255) 			:: CWD,WetSpa_WrkDir,GP_headline,Net_Line,headline
 CHARACTER(len=512) 			:: MetaData_M2,Mean_Spatial_Parameters,&
Mean_aerial_Precipitation,IUH_Subbasin_h,filename
CHARACTER(len=10), ALLOCATABLE 	:: WGParName(:) 	!WetSpa Global Parameter names 
Character*1000					:: Line
CHARACTER (len=82)			 	:: help,WatershedName,zzzz,kkkk
CHARACTER(8)  					:: date
CHARACTER(10) 					:: time
CHARACTER(5)  					:: zone,str
CHARACTER(len=*), PARAMETER		:: fmt_huge='999999'
 CHARACTER (len=512)	:: Mean_Execuable,IUH_Execuable,Model1_Execuable,&
Model2_Execuable, Evalu_Execuable,Thiessen_Execuable
 CHARACTER*1		:: Karakter(0:10000)
INTEGER, DIMENSION(8) 			:: values
logical :: exist,IsThere,simperiod_exist
!========================================================================!
call Date_And_Time(Date,Time,Zone,Values)
call Date_And_Time(Date=Date,Zone=Zone)
call Date_And_Time(Time=Time)
call Date_And_Time(Values=Values)

call GETCWD(CWD)
Len_CWD=Len(Trim(CWD))
Len_WetSpa=Len_CWD-14
WetSpa_WrkDir=CWD(1:Len_WetSpa)

write (*,*) 	
write (*,*) 	
write (*,*) 	
print*, Repeat(char(219), 78)
print*
print*
print*, Repeat(char(255), 14),'Comprehensive WetSpa Model Performance Evaluation'
print*, Repeat(char(255), 15),'for both the calibration and validation periods'
print*
write (*,*) 	
print*, ' Last up-date: July 2018'
print*, ' Compiled by MinGW/GFortran v4.8.1'
print*, Repeat(char(219), 78)
write (*,*) 	
! ==========>  Reading WatershedName, start and end date/time of the calibration and validation periods
10 	inquire (file=Trim(WetSpa_WrkDir)//'\Model\Input\SimInfo.txt',&
exist=simperiod_exist)
if (simperiod_exist) THEN
	Open(10, file=Trim(WetSpa_WrkDir)//'\Model\Input\SimInfo.txt',&
	status='old',action='read')
		read (10,*) help,WatershedName
		read (10,*)
		read (10,*)
		read (10,*) help,Ldate1_Cal,help,Ldate2_Cal
		read (10,*)
		read (10,*) help,Ldate1_Val,help,Ldate2_Val
		read (10,*)
		read (10,*)
		read (10,*) Lchoice
		read (10,*)
		read (10,*)
		read (10,*) Help,Mean_Execuable
		read (10,*) Help,IUH_Execuable
		read (10,*) Help,Thiessen_Execuable
		read (10,*) Help,Model1_Execuable
		read (10,*) Help,Model2_Execuable
		read (10,*) Help,Evalu_Execuable
	close (10)
else
	Write (*,*) 	
	Write (*,*)
	Write (*,*) "For the very first model run you need to provide the information below, which"
	Write (*,*) "are recorded in a file saved in ..\Model\Input\SimInfo.txt"
	Write (*,*)
	Write(*,'(a)') "What is the catchment name:"
	Write(*,'(2a)',advance='no') " (use '_' instead of space between words)? "
	read(*,'(a)')  WatershedName
	Open(10, file=Trim(WetSpa_WrkDir)//'\Model\Input\SimInfo.txt',&
	STATUS='new',Action='Write')
	Write(10,'(2A)') "Catchment: ",WatershedName
	Write (10,'(A)') "******************** WetSpa Simulation Periods *********************"
	Write (10,'(A)') "1. Calibration period (Time Format: YYYYMMDDHH):"
	Write (*,'(A)') "******************** WetSpa Simulation Periods *********************"
50	Write (*,'(A)') "With this format YYYYMMDDHH, enter the start of the calibration period:"
	read(*,'(i10)')  Ldate1_Cal
	if(Ldate1_Cal<1900010100) Goto 50
51	Write (*,'(A)') "With the same format, enter the end time of the calibration period:"
	read(*,'(i10)')  Ldate2_Cal
	if(Ldate2_Cal<1900010100) Goto 51
	Write (10,'(A,i10,A,i10)') "From: ", Ldate1_Cal,"	To: ",Ldate2_Cal
52	Write (*,'(A)') "For the validation period, enter the start time:"
	read(*,'(i10)')  Ldate1_Val
	if(Ldate1_Val<1900010100) Goto 52
53	Write (*,'(A)') "and the end time of the validation period:"
	read(*,'(i10)')  Ldate2_Val
	if(Ldate2_Val<1900010100) Goto 53
	Write (10,'(A)') "2. Validation period (Time Format: YYYYMMDDHH):"
	Write (10,'(A,i10,A,i10)') "From: ", Ldate1_Val,"	To: ",Ldate2_Val
	Write (10,'(A)') Repeat("*",94)
54	Write (*,'(A)') "Choose the distributed modelling mode:"
	Write (*,'(A)') " 1: Cells -> Basin Outlet "
	Write (*,'(A/i1)',advance='no') " 2: Cells -> Main River ->  Basin Outlet "
	read(*,'(i1)')  Lchoice
	if(Lchoice>2 .or. Lchoice<1) Goto 54
	Write (10,'(A)') "Distributed modelling choice (1: Cells ->  Basin Outlet,  2: Cells ->  Main River ->  Basin Outlet)"
	Write (10,'(1x,i1)') Lchoice
	Write (10,'(A)') Repeat("_",99)
	Write (10,'(A)') "WetSpa Model executable files:"
	Print*
	Write (*,'(A)') " WetSpa Model executable files:"
55	Write (*,'(A/i1)',advance='no') "1. What is the filename of the ''mean'' program for obtaining Mean of Spatial" 
	Write (*,'(A/i1)',advance='no') "Parameters (e.g., Mean.exe): "
	READ(*,'(A)') Mean_Execuable
	filename=TRIM(WetSpa_WrkDir)//'\Model\Program\'//Trim(Mean_Execuable)
	Inquire(FILE=TRIM(filename), EXIST=IsThere) 
	IF(IsThere) then
		Write (10,'(2A)') "1. ", Trim(Mean_Execuable)
	else
		Print*
		Print*, "'",Trim(filename),"'"
		Print*, "Such file doesn''t exist. Enter a valid file name again!"
		Print*
		 Goto  55
	Endif
56	Write (*,'(A/i1)',advance='no') "2. What is the filename of the ''IUH'' program for obtaining IUH hydrographs" 
	Write (*,'(A/i1)',advance='no') "(e.g., IUH.exe): "
	READ(*,'(A)') IUH_Execuable
	filename=TRIM(WetSpa_WrkDir)//'\Model\Program\'//Trim(IUH_Execuable)
	Print*
	Inquire(FILE=TRIM(filename), EXIST=IsThere) 
	IF(IsThere) then
		Write (10,'(2A)') "2. ", Trim(IUH_Execuable)
	else
		Print*
		Print*, "'",Trim(filename),"'"
		Print*
		Print*
		Print*
		Print*, "Such file doesn''t exist. Enter a valid file name again!"
		Print*
		 Goto  56
	Endif
57	Write (*,'(A/i1)',advance='no') "3. What is the filename of the Thiessen program for obtaining mean aerial" 
	Write (*,'(A/i1)') "precipitation, potential evapotranspiration & temperature (e.g., Thiessen.exe):"
	READ(*,'(A)') Thiessen_Execuable
	filename=TRIM(WetSpa_WrkDir)//'\Model\Program\'//Trim(Thiessen_Execuable)
	Print*
	Inquire(FILE=TRIM(filename), EXIST=IsThere) 
	IF(IsThere) then
		Write (10,'(2A)') "3. ", Trim(Thiessen_Execuable)
	else
		Print*
		Print*
		Print*
		Print*, "'",Trim(filename),"'"
		Print*, "Such file doesn''t exist. Enter a valid file name again!"
		Print*
		 Goto  57
	Endif
58	Write (*,'(A/i1)',advance='no') "4. What is the filename of the semi distributed WetSpa Model" 
	Write (*,'(A/i1)',advance='no') "(e.g., Model1.exe): "
	READ(*,'(A)') Model1_Execuable
	filename=TRIM(WetSpa_WrkDir)//'\Model\Program\'//Trim(Model1_Execuable)
	Print*
	Inquire(FILE=TRIM(filename), EXIST=IsThere) 
	IF(IsThere) then
		Write (10,'(2A)') "4. ", Trim(Model1_Execuable)
	else
		Print*
		Print*
		Print*
		Print*, "'",Trim(filename),"'"
		Print*, "Such file doesn''t exist. Enter a valid file name again!"
		Print*
		 Goto  58
	Endif
59	Write (*,'(A/i1)',advance='no') "5. What is the filename of the fully distributed WetSpa Model" 
	Write (*,'(A/i1)',advance='no') "(e.g., Model2.exe): "
	READ(*,'(A)') Model2_Execuable
	filename=TRIM(WetSpa_WrkDir)//'\Model\Program\'//Trim(Model2_Execuable)
	Print*
	Inquire(FILE=TRIM(filename), EXIST=IsThere) 
	IF(IsThere) then
		Write (10,'(2A)') "5. ", Trim(Model2_Execuable)
	else
		Print*
		Print*
		Print*
		Print*, "'",Trim(filename),"'"
		Print*, "Such file doesn''t exist. Enter a valid file name again!"
		Print*
		 Goto  59
	Endif
60	Write (*,'(A/i1)',advance='no') "6. What is the filename of the model evaluation program" 
	Write (*,'(A/i1)',advance='no') "(e.g., Evaluation.exe): "
	READ(*,'(A)') Evalu_Execuable
	filename=TRIM(WetSpa_WrkDir)//'\Model\Program\'//Trim(Evalu_Execuable)
	Print*
	Inquire(FILE=TRIM(filename), EXIST=IsThere) 
	IF(IsThere) then
		Write (10,'(2A)') "6. ", Trim(Evalu_Execuable)
	else
		Print*
		Print*
		Print*
		Print*, "'",Trim(filename),"'"
		Print*, "Such file doesn''t exist. Enter a valid file name again!"
		Print*
		 Goto  60
	Endif
	Write (10,'(A)') Repeat("_",99)
	close (10)
	Goto 10
endif
write (*,*) 	
write (*,*) 	
print*, char(219), ' Results for the calibration period:'
write (*,*) 	
print*,  char(16), ' ..\Model\Output\Evaluation_CAL_'//TRIM(WatershedName)//'.TXT '
write (*,*) 	
write (*,*) 	
open (777, FILE=Trim(WetSpa_WrkDir)//'\Model\Output\Evaluation_CAL_'//TRIM(WatershedName)//'.TXT')
write (777,*)
write (777,*) '         ******** Comprehensive WetSpa Model Performance Evaluation for the CALIBRATION period ********'
write (777,*)
	
! ==========>    	Counting number of cells within watershed area
open (10,FILE=Trim(WetSpa_WrkDir)//'\ArcView\ASCII\watershed.asc',STATUS='old')
	read (10,*) help, NCols	!number of columns
	read (10,*) help, NRows	!number of rows
	do i=1,2
		read (10,*)
	enddo
	read (10,*) help, NSIZE	!Cell size
	read (10,*)
	Cell=0.0
	
	allocate	(Watershed(NRows, NCols))
	
	do i=1,NRows
		read (10,*) (Watershed(i,j),j=1,NCols)
		do j=1,NCols
			if (Watershed(i,j)>0) THEN
				Cell = Cell + 1.0
			endif 
		enddo			
	enddo
	Total_Area = Cell * (NSIZE * NSIZE) / 1000000.0			!watershed area
	write (777,101) Trim(WatershedName),Total_Area
101	format ("Catchment: ",A," and its area=",F12.4," (km²)")
	write (777,*)
close (10)
! ------------------------------------------------
Nq=0		!Length of discharge time series
Nb=0		!Length of Balance time series

open (10, FILE=Trim(WetSpa_WrkDir)//'\Model\Input\Q.txt',STATUS='old')
open (20, FILE=Trim(WetSpa_WrkDir)//'\Model\Output\Balance.txt',STATUS='old')

DO
	read (10,*,END=102)
	Nq=Nq+1
enddo
102	Continue
Nq=Nq-6

DO
	read (20,*,END=103)
	Nb=Nb+1
enddo
103	Nb=Nb-6
close (10)
close (20)

Nt=MIN(Nq,Nb)
LP = Max(Nq,Nb)	! LP: longest period of time in time series

!   =================== Allocating Memories =======================!
!========================================================================!
allocate	(Year(0:LP),Month(0:LP),Day(0:LP),Hour(0:LP))
allocate	(Year_Q(0:LP),Month_Q(0:LP),Day_Q(0:LP),Hour_Q(0:LP))
allocate	(Year_Cal_Q(LP),Month_Cal_Q(LP),Day_Cal_Q(LP),Hour_Cal_Q(LP))
allocate	(Year_Val_Q(LP),Month_Val_Q(LP),Day_Val_Q(LP),Hour_Val_Q(LP))
allocate	(Year_Bal(LP),Month_Bal(LP),Day_Bal(LP),Hour_Bal(LP))
allocate	(Year_Cal_Bal(LP),Month_Cal_Bal(LP),Day_Cal_Bal(LP),Hour_Cal_Bal(LP))
allocate	(Year_Val_Bal(LP),Month_Val_Bal(LP),Day_Val_Bal(LP),Hour_Val_Bal(LP))

allocate	(Qm(0:LP),Qc(0:LP),Qm_mmh(0:LP),Qc_mmh(0:LP),Qm_Cal(0:LP),Qc_Cal(0:LP),Qm_mmh_Cal(0:LP),Qc_mmh_Cal(0:LP),&
			Qm_Val(0:LP),Qc_Val(0:LP),Qm_mmh_Val(0:LP),Qc_mmh_Val(0:LP))

allocate	(Rain_Bal(0:LP),PET_Bal(0:LP),Pm_Bal(0:LP),Em_Bal(0:LP),rs_Bal(0:LP),ri_Bal(0:LP),rg_Bal(0:LP))
allocate	(rt_Bal(0:LP),Grounwater_Storage_Bal(0:LP),Interc_Bal(0:LP),sm_Bal(0:LP),Infil_Bal(0:LP),EC_Bal(0:LP),Perco_Bal(0:LP))
allocate	(Rain_Cal(0:LP),EC_Cal(0:LP),Pm_Cal(0:LP),Em_Cal(0:LP),RS_Cal(0:LP),RI_Cal(0:LP),RG_Cal(0:LP))
allocate	(RT_Cal(0:LP),Grounwater_Storage_Cal(0:LP),Interc_Cal(0:LP),SM_Cal(0:LP),Infil_Cal(0:LP),EC_Cal_Bal(0:LP),Perco_Cal(0:LP))
allocate	(Rain_Val(0:LP),EC_Val(0:LP),Pm_Val(0:LP),Em_Val(0:LP),RS_Val(0:LP),RI_Val(0:LP),RG_Val(0:LP))
allocate	(RT_Val(0:LP),Grounwater_Storage_Val(0:LP),Interc_Val(0:LP),SM_Val(0:LP),Infil_Val(0:LP),Perco_Val(0:LP))

allocate	(Rain(0:LP),EC(0:LP),Pm(0:LP),Em(0:LP),RS(0:LP),RI(0:LP),RG(0:LP),RT(0:LP))
allocate	(Grounwater_Storage(0:LP),Interc(0:LP),SM(0:LP),Infil(0:LP),Perco(0:LP))
!========================================================================!
!		WetSpa global parameters & modeling timestep
!========================================================================!
open (10,FILE=Trim(WetSpa_WrkDir)//'\Model\Input\Input.txt',STATUS='old')
DO i=1,3
	If (i==1) READ (10,*)
	If (i==2) READ (10,*) Dt	! Modeling time step
	If (i==3) READ (10,'(a)') Line
ENDDO
Length=Len_trim(Line)
Karakter(0)=' '
Do i=1,Length
	Karakter(i)=Line(i:i)
	If (Karakter(i)==Char(9)) Karakter(i)=' '
Enddo
n_Par=1 
Do i=0,Length
	If (Karakter(i) .NE. ' ') then 
		If(Karakter(i+1) .EQ. ' ') THEN
			n_Par=n_Par+1
		endif 
	endif
enddo 
Rewind (10)
DO i=1,2
	READ (10,*)
ENDDO
allocate	(WGParName(n_Par),WetSpaGParVal(n_Par))
read (10,*) (WGParName(i),i=1,n_Par)
read (10,*) (WetSpaGParVal(j),j=1,n_Par)
close (10)

write (777,*) "» WetSpa Global Model Parameter Values «"
	do i=1,n_Par
		write (777,'(A7,I3,A2,A7,A1,F12.6)') '       ', i,'» ',WGParName(i),'=',WetSpaGParVal(i)
	enddo
write (777,*) repeat("»", int(6.5*n_Par)), repeat("«", int(6.5*n_Par))

! ==========>   Reading measured & calculated discharge and water balance data
!=================================================================================!
open (10, FILE=Trim(WetSpa_WrkDir)//'\Model\Input\Q.txt',STATUS='old')
open (20, FILE=Trim(WetSpa_WrkDir)//'\Model\Output\Balance.txt',STATUS='old')
open (30, FILE=Trim(WetSpa_WrkDir)//'\Model\Output\Q_tot.txt',STATUS='old')

read(10,*)
do i=1,6
	read(20,*)
	read(30,*)
enddo

do i=0,1
	Year(i)=0
	Month(i)=0
	Day(i)=0
	Hour(i)=0
	Qm(i)=0.0
	Qm_Cal(i)=0.0
	Qm_Val(i)=0.0
	Qc(i)=0.0
	Qc_Cal(i)=0.0
	Qc_Val(i)=0.0
	Rain_Cal(i)=0.0
	Interc_Cal(i)=0.0
	SM_Cal(i)=0.0
	Infil_Cal(i)=0.0
	Perco_Cal(i)=0.0
	RS_Cal(i)=0.0
	RI_Cal(i)=0.0
	RG_Cal(i)=0.0
	RT_Cal(i)=0.0
	Grounwater_Storage_Cal(i)=0.0
	Pm_Cal(i)=0.0
	Em_Cal(i)=0.0
	EC_Cal(i)=0.0
	Pm_Val(i)=0.0
	Em_Val(i)=0.0
	EC_Val(i)=0.0
	Rain_Val(i)=0.0
	Interc_Val(i)=0.0
	SM_Val(i)=0.0
	Infil_Val(i)=0.0
	Perco_Val(i)=0.0
	RS_Val(i)=0.0
	RI_Val(i)=0.0
	RG_Val(i)=0.0
	RT_Val(i)=0.0
	Grounwater_Storage_Val(i)=0.0
enddo
N_Cal=0
N_Val=0
do i=1, Nq
	read (10,*) Year_Q(i), Month_Q(i), Day_Q(i), Hour_Q(i),Qm(i)
	Ldate=Year_Q(i)*1000000+Month_Q(i)*10000+Day_Q(i)*100+Hour_Q(i)
	Q_StartTime=Year_Q(1)*1000000+Month_Q(1)*10000+Day_Q(1)*100+Hour_Q(1)
	IF	(Ldate .GE. Ldate1_Cal .AND. Ldate .LE. Ldate2_Cal) THEN
		N_Cal=N_Cal+1
		Year_Cal_Q(N_Cal)=Year_Q(i)
		Month_Cal_Q(N_Cal)=Month_Q(i)
		Day_Cal_Q(N_Cal)=Day_Q(i)
		Hour_Cal_Q(N_Cal)=Hour_Q(i)
		Qm_Cal(N_Cal)=Qm(i)
	endif
	IF	(Ldate .GE. Ldate1_Val .AND. Ldate .LE. Ldate2_Val) THEN
		N_Val=N_Val+1
		Year_Val_Q(N_Val)=Year_Q(i)
		Month_Val_Q(N_Val)=Month_Q(i)
		Day_Val_Q(N_Val)=Day_Q(i)
		Hour_Val_Q(N_Val)=Hour_Q(i)
		Qm_Val(N_Val)=Qm(i)
	endif
enddo

k=0
kk=0

do i=1, Nb
	read (20,*) Year_Bal(i),Month_Bal(i),Day_Bal(i),Hour_Bal(i),Rain(i),Interc(i),SM(i),Infil(i),EC(i),Perco(i),RS(i),RI(i),RG(i),RT(i),Grounwater_Storage(i)
	Ldate=Year_Bal(i)*1000000+Month_Bal(i)*10000+Day_Bal(i)*100+Hour_Bal(i)
	WB_StartTime=Year_Bal(1)*1000000+Month_Bal(1)*10000+Day_Bal(1)*100+Hour_Bal(1)
	IF (Ldate .GE. Ldate1_Cal .AND. Ldate .LE. Ldate2_Cal) THEN
		IF (Ldate==Ldate1_Cal) THEN
			Nt1=i
			Ld1=Day_Bal(i)
			Lm1=Month_Bal(i)
			ly1=Year_Bal(i)
			lh1=Hour_Bal(i)
		endif
		IF (Ldate==Ldate2_Cal) THEN
			Nt2=i
			Ld2=Day_Bal(i)
			lm2=Month_Bal(i)
			ly2=Year_Bal(i)
			lh2=Hour_Bal(i)
		endif
		k=k+1
		Year_Cal_Bal(k)=Year_Bal(i)
		Month_Cal_Bal(k)=Month_Bal(i)
		Day_Cal_Bal(k)=Day_Bal(i)
		Hour_Cal_Bal(k)=Hour_Bal(i)
		Rain_Cal(k)=Rain(i)
		Pm_Cal(k)=Rain(i)
		Interc_Cal(k)=Interc(i)
		SM_Cal(k)=SM(i)
		Infil_Cal(k)=Infil(i)
		EC_Cal(k)=EC(i)
		Perco_Cal(k)=Perco(i)
		RS_Cal(k)=RS(i)
		RI_Cal(k)=RI(i)
		RG_Cal(k)=RG(i)
		RT_Cal(k)=RT(i)
		Grounwater_Storage_Cal(k)=Grounwater_Storage(i)
	endif
	IF	(Ldate .GE. Ldate1_Val .AND. Ldate .LE. Ldate2_Val) THEN
		kk=kk+1
		Year_Val_Bal(kk)=Year_Bal(i)
		Month_Val_Bal(kk)=Month_Bal(i)
		Day_Val_Bal(kk)=Day_Bal(i)
		Hour_Val_Bal(kk)=Hour_Bal(i)
		Rain_Val(kk)=Rain(i)
		Pm_Val(kk)=Rain(i)
		EC_Val(kk)=EC(i)
		Interc_Val(kk)=Interc(i)
		SM_Val(kk)=SM(i)
		Infil_Val(kk)=Infil(i)
		EC_Val(kk)=EC(i)
		Perco_Val(kk)=Perco(i)
		RS_Val(kk)=RS(i)
		RI_Val(kk)=RI(i)
		RG_Val(kk)=RG(i)
		RT_Val(kk)=RT(i)
		Grounwater_Storage_Val(kk)=Grounwater_Storage(i)
	endif
enddo

k=0
kk=0
do i=1, Nb
	read (30,*) help,help,help,help,help,help,help,help,Qc(i)
	Ldate=Year_Bal(i)*1000000+Month_Bal(i)*10000+Day_Bal(i)*100+Hour_Bal(i)
	IF	(Ldate .GE. Ldate1_Cal .AND. Ldate .LE. Ldate2_Cal) THEN
		k=k+1
		Qc_Cal(k)=Qc(i)
	endif
	IF	(Ldate .GE. Ldate1_Val .AND. Ldate .LE. Ldate2_Val) THEN
		kk=kk+1
		Qc_Val(kk)=Qc(i)
	endif
enddo

close (10)
close (20)
close (30)
! ==========>   Initialization for Water Balance Analysis For the Calibration period
T_Pm=0.0	!total precipitation
T_IC=0.0	!total interception
T_SC=0.0	!soil moisture
T_FC=0.0	!total infiltration
T_EC=0.0	!total evapotranspiration
T_PER=0.0	!total Percolation
T_RS=0.0	!total surface runoff
T_RI=0.0	!total interflow
T_RG=0.0	!total groundwater flow
T_RC=0.0	!total runoff
T_GC=0.0	!groundwater storage
d_Pmax=0.0	!Maximum precipitation
d_Imax=0.0	!Maximum interception
d_Smax=0.0	!Maximum soil moisture
d_Fmax=0.0	!Maximum infiltration
d_Emax=0.0	!Maximum evapotranspiration
d_perMAX=0.0	!Maximum Percolation
d_RSmax=0.0	!MAXmum surface runoff
d_RImax=0.0	!MAXmum interflow
d_RGmax=0.0	!Maximum groundwater flow
d_RCmax=0.0	!Maximum runoff
d_GCmax=0.0	!Maximum groundwater storage
Qpeak=0.0	! The largest measured discharge recorded in the evaluation period
Ldate=0
Nt1=0
Nt2=0
Qm(0)=0.0
i=0
If (Q_StartTime .LE. WB_StartTime) THEN
	do ii=1, Nq
		Pm(ii)=0.0
		Em(ii)=0.0
		Ldate=Year_Q(ii)*1000000+Month_Q(ii)*10000+Day_Q(ii)*100+Hour_Q(ii)
		IF (Ldate .GE. Ldate1_Cal .and. Ldate .LE. Ldate2_Cal) THEN
			i=i+1
			Qpeak=MAX(Qm_Cal(i),Qpeak)
			IF ( Qm_Cal(i) > 0.0 ) THEN
				Pm_Cal(i) = Rain_Cal(i)
				Em_Cal(i) = EC_Cal(i)
				T_Pm=T_Pm+Pm_Cal(i)
				T_IC=T_IC+Interc_Cal(i)
				T_SC=T_SC+SM_Cal(i)
				T_FC=T_FC+Infil_Cal(i)
				T_EC=T_EC+EC_Cal(i)
				T_PER=T_PER+Perco_Cal(i)
				T_RS=T_RS+RS_Cal(i)
				T_RI=T_RI+RI_Cal(i)
				T_RG=T_RG+RG_Cal(i)
				T_RC=T_RC+RT_Cal(i)
				T_GC=T_GC+Grounwater_Storage_Cal(i)
				d_Pmax=MAX(d_Pmax,Pm_Cal(i))
				d_Imax=MAX(d_Imax,Interc_Cal(i))
				d_Smax=MAX(d_Smax,SM_Cal(i))
				d_Fmax=MAX(d_Fmax,Infil_Cal(i))
				d_Emax=MAX(d_Emax,EC_Cal(i))
				d_perMAX=MAX(d_perMAX,Perco_Cal(i))
				d_RSmax=MAX(d_RSmax,RS_Cal(i))
				d_RImax=MAX(d_RImax,RI_Cal(i))
				d_RGmax=MAX(d_RGmax,RG_Cal(i))
				d_RCmax=MAX(d_RCmax,RT_Cal(i))
				d_GCmax=MAX(d_GCmax,Grounwater_Storage_Cal(i))
			endif
		endif
	enddo
ELSE
	do ii=1, Nb
		Pm(ii)=0.0
		Em(ii)=0.0
		Ldate=Year_Bal(ii)*1000000+Month_Bal(ii)*10000+Day_Bal(ii)*100+Hour_Bal(ii)
		IF (Ldate .GE. Ldate1_Cal .and. Ldate .LE. Ldate2_Cal) THEN
			i=i+1
			Qpeak=MAX(Qm_Cal(i),Qpeak)
			IF ( Qm_Cal(i) > 0.0 ) THEN
				Pm_Cal(i) = Rain_Cal(i)
				Em_Cal(i) = EC_Cal(i)
				T_Pm=T_Pm+Pm_Cal(i)
				T_IC=T_IC+Interc_Cal(i)
				T_SC=T_SC+SM_Cal(i)
				T_FC=T_FC+Infil_Cal(i)
				T_EC=T_EC+EC_Cal(i)
				T_PER=T_PER+Perco_Cal(i)
				T_RS=T_RS+RS_Cal(i)
				T_RI=T_RI+RI_Cal(i)
				T_RG=T_RG+RG_Cal(i)
				T_RC=T_RC+RT_Cal(i)
				T_GC=T_GC+Grounwater_Storage_Cal(i)
				d_Pmax=MAX(d_Pmax,Pm_Cal(i))
				d_Imax=MAX(d_Imax,Interc_Cal(i))
				d_Smax=MAX(d_Smax,SM_Cal(i))
				d_Fmax=MAX(d_Fmax,Infil_Cal(i))
				d_Emax=MAX(d_Emax,EC_Cal(i))
				d_perMAX=MAX(d_perMAX,Perco_Cal(i))
				d_RSmax=MAX(d_RSmax,RS_Cal(i))
				d_RImax=MAX(d_RImax,RI_Cal(i))
				d_RGmax=MAX(d_RGmax,RG_Cal(i))
				d_RCmax=MAX(d_RCmax,RT_Cal(i))
				d_GCmax=MAX(d_GCmax,Grounwater_Storage_Cal(i))
			endif
		endif
	enddo
endif
!                  	Analysis Of Measured Data
!========================================================================!
write (777,*) "Period of missing discharge data in the CALIBRATION period"
T_Pm=0.0	!total rainfall
T_Em=0.0	!total pet
T_Qm=0.0	!total discharge
Pmax=0.0	!Maximum rainfall
Emax=0.0	!Maximum pet
Qmax=0.0	!MAXmum discharge
Nt0=0
i=0
If (Q_StartTime .LE. WB_StartTime) THEN
	do ii=1, Nq
		Ldate=Year_Q(ii)*1000000+Month_Q(ii)*10000+Day_Q(ii)*100+Hour_Q(ii)
		IF (ii==1) THEN
			wm_d1=Day_Q(ii)
			wm_m1=Month_Q(ii)
			wm_y1=Year_Q(ii)
			wm_h1=Hour_Q(ii)
		ELSEIF (Ldate==Ldate1_Cal) THEN
			wm_d2=Day_Q(ii-1)
			wm_m2=Month_Q(ii-1)
			wm_y2=Year_Q(ii-1)
			wm_h2=Hour_Q(ii-1)
			my1=ly1
			mm1=Lm1
			md1=Ld1
			mh1=lh1
		endif
		IF (Ldate .GE. Ldate1_Cal .AND. Ldate .LE. Ldate2_Cal) THEN
			i=i+1
			IF (Qm_Cal(i)>0.0) THEN	!missing discharge data
				Nt0=Nt0+1
				Pmax=MAX(Pmax,Pm_Cal(i))						
				Emax=MAX(Emax,Em_Cal(i))
				Qmax=MAX(Qmax,Qm_Cal(i))
				IF (Qm_Cal(i-1)<=0.0 .and. i>1) THEN
					my2=Year_Cal_Q(i-1)
					mm2=Month_Cal_Q(i-1)
					md2=Day_Cal_Q(i-1)
					mh2=Hour_Cal_Q(i-1)
					DateValue = Year_Cal_Q(i-1)*1000000+Month_Cal_Q(i-1)*10000+Day_Cal_Q(i-1)*100+Hour_Cal_Q(i-1)*1
					IF (DateValue .GE. Ldate1_Cal .AND. DateValue .LE. Ldate2_Cal) THEN
						write (777,107) md1,mm1,my1,mh1,md2,mm2,my2,mh2
					endif
				endif
				T_Pm=T_Pm+Pm_Cal(i)
				T_Em=T_Em+Em_Cal(i)
				T_Qm=T_Qm+Qm_Cal(i)
			ELSE
				IF (Qm_Cal(i-1)>0.0) THEN
					my1=Year_Cal_Q(i)
					mm1=Month_Cal_Q(i)
					md1=Day_Cal_Q(i)
					mh1=Hour_Cal_Q(i)
				endif
			endif
		endif
	enddo
ELSE
	do ii=1, Nb
		Ldate=Year_Bal(ii)*1000000+Month_Bal(ii)*10000+Day_Bal(ii)*100+Hour_Bal(ii)
		IF (ii==1) THEN
			wm_d1=Day_Bal(ii)
			wm_m1=Month_Bal(ii)
			wm_y1=Year_Bal(ii)
			wm_h1=Hour_Bal(ii)
		ELSEIF (Ldate==Ldate1_Cal) THEN
			wm_d2=Day_Bal(ii-1)
			wm_m2=Month_Bal(ii-1)
			wm_y2=Year_Bal(ii-1)
			wm_h2=Hour_Bal(ii-1)
			my1=ly1
			mm1=Lm1
			md1=Ld1
			mh1=lh1
		endif
		IF (Ldate .GE. Ldate1_Cal .AND. Ldate .LE. Ldate2_Cal) THEN
			i=i+1
			IF (Qm_Cal(i)>0.0) THEN	!missing discharge data
				Nt0=Nt0+1
				Pmax=MAX(Pmax,Pm_Cal(i))						
				Emax=MAX(Emax,Em_Cal(i))
				Qmax=MAX(Qmax,Qm_Cal(i))
				IF (Qm_Cal(i-1)<=0.0 .and. i>1) THEN
					my2=Year_Cal_Q(i-1)
					mm2=Month_Cal_Q(i-1)
					md2=Day_Cal_Q(i-1)
					mh2=Hour_Cal_Q(i-1)
					DateValue = Year_Cal_Q(i-1)*1000000+Month_Cal_Q(i-1)*10000+Day_Cal_Q(i-1)*100+Hour_Cal_Q(i-1)*1
					IF (DateValue .GE. Ldate1_Cal .AND. DateValue .LE. Ldate2_Cal) THEN
						write (777,107) md1,mm1,my1,mh1,md2,mm2,my2,mh2
					endif
				endif
				T_Pm=T_Pm+Pm_Cal(i)
				T_Em=T_Em+Em_Cal(i)
				T_Qm=T_Qm+Qm_Cal(i)
			ELSE
				IF (Qm_Cal(i-1)>0.0) THEN
					my1=Year_Cal_Q(i)
					mm1=Month_Cal_Q(i)
					md1=Day_Cal_Q(i)
					mh1=Hour_Cal_Q(i)
				endif
			endif
		endif
	enddo
endif
write (777,*)

If ((Nt-Nt0)==0) THEN 
	write (777,*)
	write (777,*) " 		No missing Data!"
	write (777,*)
endif
write (777,106) wm_d1,wm_m1,wm_y1,wm_h1,wm_d2,wm_m2,wm_y2,wm_h2
106	format (" Warm-up period is:"/" From ",I2.2,"/",I2.2,"/",I4," :",&
I2.2," to ",I2.2,"/",I2.2,"/",I4," :",I2.2)
write (777,*)

! ============> Period of simulation in CALIBRATION period
IF (Q_StartTime .LE. WB_StartTime) THEN
	do i=1, Nq
		Ldate=Year_Q(i)*1000000+Month_Q(i)*10000+Day_Q(i)*100+Hour_Q(i)
		IF (Ldate .GE. Ldate1_Cal .AND. Ldate .LE. Ldate2_Cal) THEN
			IF (Ldate==Ldate1_Cal) THEN
				Ld1=Day_Q(i)
				Lm1=Month_Q(i)
				ly1=Year_Q(i)
				lh1=Hour_Q(i)
			endif
			IF (Ldate==Ldate2_Cal) THEN
				Ld2=Day_Q(i)
				lm2=Month_Q(i)
				ly2=Year_Q(i)
				lh2=Hour_Q(i)
			endif
		endif
	enddo
ELSE
	do i=1, Nb
		Ldate=Year_Bal(i)*1000000+Month_Bal(i)*10000+Day_Bal(i)*100+Hour_Bal(i)
		IF (Ldate .GE. Ldate1_Cal .AND. Ldate .LE. Ldate2_Cal) THEN
			IF (Ldate==Ldate1_Cal) THEN
				Ld1=Day_Bal(i)
				Lm1=Month_Bal(i)
				ly1=Year_Bal(i)
				lh1=Hour_Bal(i)
			endif
			IF (Ldate==Ldate2_Cal) THEN
				Ld2=Day_Bal(i)
				lm2=Month_Bal(i)
				ly2=Year_Bal(i)
				lh2=Hour_Bal(i)
			endif
		endif
	enddo

endif	
write (777,*) "Period of simulation in CALIBRATION period:"
write (777,107) Ld1,Lm1,ly1,lh1,Ld2,lm2,ly2,lh2
Cal_Ld1=Ld1
Cal_Lm1=Lm1
Cal_ly1=ly1
Cal_lh1=lh1
Cal_Ld2=Ld2
Cal_lm2=lm2
Cal_ly2=ly2
Cal_lh2=lh2

107	format ( " From ",I2.2,"/",I2.2,"/",I4," :",I2.2," to ",I2.2,"/",I2.2,"/",I4," :",I2.2)
write (777,*) repeat("=", 11*n_Par)
em_perc=T_Em/T_Pm*100.0		!pet Percentage of P
pm_mean=T_Pm/Nt0		!mean precipitation
em_mean=T_Em/Nt0		!mean pet
Qm_mean=T_Qm/Nt0
T_Qmh=T_Qm/Total_Area/1000.0*3600.0*dt
qmh_perc=T_Qmh/T_Pm*100.0					!dischage Percentage of p	
qmh_mean=Qm_mean/Total_Area/1000.0*3600.0*dt	!mean discharge
qmh_MAX=Qmax/Total_Area/1000.0*3600.0*dt		!Maximum discharge in mm
write (777,*) "Measured precipitation, evaporation and discharge"
write (777,*) "                  P(mm)        Em(mm)        Qm(mm)      Qm(m3/s)"
write (777,220) T_Pm,T_Em,T_Qmh,T_Qm
write (777,230) em_perc,qmh_perc
write (777,240) pm_mean,em_mean,qmh_mean,Qm_mean
write (777,250) Pmax,Emax,qmh_MAX,Qmax
write (777,*) repeat("=", 11*n_Par)
220	format ("Sum       ",4f14.0)
230	format ("% of P	      ----------",2f14.3,"     ---------")
240	format ("Mean      ",4f14.3)
250	format ("Max       ",4f14.3)


!     		Water Balance Analysis for model simulation
!========================================================================!
delta_s=SM(Nt2)-SM(Nt1)				!soil moisture difference
delta_g=Grounwater_Storage(Nt2)-Grounwater_Storage(Nt1)	!groundwater storage difference
perc_ic=T_IC/T_Pm*100.0				!Percentage of interception
perc_sc=delta_s/T_Pm*100.0			!Percentage of moisture difference
perc_fc=T_FC/T_Pm*100.0				!Percentage of infiltration
perc_ec=T_EC/T_Pm*100.0				!Percentage of evaprotranspiration
perc_per=T_PER/T_Pm*100.0			!Percentage of Percolation
perc_rs=T_RS/T_Pm*100.0				!Percentage of surface runoff
perc_ri=T_RI/T_Pm*100.0				!Percentage of interflow
perc_rg=T_RG/T_Pm*100.0				!Percentage of groundwater flow
perc_rc=T_RC/T_Pm*100.0				!Percentage of runoff
perc_gc=delta_g/T_Pm*100.0			!Percentage of groundwater storage
av_pm=T_Pm/Nt0					!average precipitation
av_ic=T_IC/Nt0					!average interception
av_sc=T_SC/Nt0					!average soil moisture
av_fc=T_FC/Nt0					!average infiltration
av_ec=T_EC/Nt0					!average evapotranspiration
av_per=T_PER/Nt0				!average precolation
av_rs=T_RS/Nt0					!average surface runoff
av_ri=T_RI/Nt0					!average interflow
av_rg=T_RG/Nt0					!average groundwater flow
av_rc=T_RC/Nt0					!average runoff
av_gc=T_GC/Nt0					!average groundwater storage

write (777,*) "Calculated water balance during the simulation period"
write (777,108) "P(mm)     I(mm)   SD(mm)   F(mm)    E(mm)  PERC(mm)   SR(mm)   IR(mm)   GR(mm)   R(mm)    GD(mm)          "

write (777,109) T_Pm,T_IC,delta_s,T_FC,T_EC,T_PER,T_RS,T_RI,T_RG,T_RC,delta_g
write (777,110) perc_ic,perc_sc,perc_fc,perc_ec,perc_per,perc_rs,perc_ri,perc_rg,perc_rc,perc_gc
write (777,111) av_pm,av_ic,av_sc,av_fc,av_ec,av_per,av_rs,av_ri,av_rg,av_rc,av_gc
write (777,112) d_Pmax,d_Imax,d_Smax,d_Fmax,d_Emax,d_perMAX,d_RSmax,d_RImax,d_RGmax,d_RCmax,d_GCmax
write (777,*)
108	format (A116)
109     format ("Sum    ",11f9.1)
110     format ("% of P ","         ",12f9.2)
111     format ("Mean   ",12f9.3)
112     format ("Max    ",12f9.2)

write (777,113) "{P: total precipitation; I: total interception; SD: soil moisture difference; F: total infiltration"
write (777,113) "E: total evapotranspiration; Perc: total Percolation; SR: total surface runoff; IR: total interflow" 
write (777,114)"GR: total groundwater flow; R: total runoff; GD: groundwater storage difference}"
113	  format (A100)
114	  format (A81)


!     			Model evaluation
!========================================================================!
sum1=0.0
sum2=0.0
sum3=0.0
sum4=0.0
sum5=0.0
sum6=0.0
sum7=0.0
sum8=0.0
sum9=0.0

i=0
IF (Q_StartTime .LE. WB_StartTime) THEN
	do ii=1, Nq
		Ldate=Year_Q(ii)*1000000+Month_Q(ii)*10000+Day_Q(ii)*100+Hour_Q(ii)
		IF (Ldate .GE. Ldate1_Cal .AND. Ldate .LE. Ldate2_Cal) THEN
			i=i+1
			IF (Qm_Cal(i)>0.0 .and. Qc_Cal(i)>0.0) THEN
				sum1=sum1+Qc_Cal(i)
				sum2=sum2+Qm_Cal(i)
				sum3=sum3+(Qc_Cal(i)-Qm_Cal(i))**2
				sum4=sum4+(Qm_Cal(i)-Qm_mean)**2
				sum5=sum5+(LOG(Qc_Cal(i))-LOG(Qm_Cal(i)))**2
				sum6=sum6+(LOG(Qm_Cal(i))-LOG(Qm_mean))**2
				sum7=sum7+(Qm_Cal(i)+Qm_mean)*(Qc_Cal(i)-Qm_Cal(i))**2
				sum8=sum8+(Qm_Cal(i)+Qm_mean)*(Qm_Cal(i)-Qm_mean)**2
				sum9=sum9+(Qc_Cal(i)-Qm_mean)**2
			endif
		endif
	enddo
ELSE
	do ii=1, Nb
		Ldate=Year_Bal(ii)*1000000+Month_Bal(ii)*10000+Day_Bal(ii)*100+Hour_Bal(ii)
		IF (Ldate .GE. Ldate1_Cal .AND. Ldate .LE. Ldate2_Cal) THEN
			i=i+1
			IF (Qm_Cal(i)>0.0 .and. Qc_Cal(i)>0.0) THEN
				sum1=sum1+Qc_Cal(i)
				sum2=sum2+Qm_Cal(i)
				sum3=sum3+(Qc_Cal(i)-Qm_Cal(i))**2
				sum4=sum4+(Qm_Cal(i)-Qm_mean)**2
				sum5=sum5+(LOG(Qc_Cal(i))-LOG(Qm_Cal(i)))**2
				sum6=sum6+(LOG(Qm_Cal(i))-LOG(Qm_mean))**2
				sum7=sum7+(Qm_Cal(i)+Qm_mean)*(Qc_Cal(i)-Qm_Cal(i))**2
				sum8=sum8+(Qm_Cal(i)+Qm_mean)*(Qm_Cal(i)-Qm_mean)**2
				sum9=sum9+(Qc_Cal(i)-Qm_mean)**2
			endif
		endif
	enddo
endif

c1=sum1/sum2-1.0	!model bias
c2=sum9/sum4		!model deterMINation coefficieNt
c3=1.0-sum3/sum4	!model efficiency for the time evolution				
c4=1.0-sum5/sum6	!model efficiency for low flows
c5=1.0-sum7/sum8	!model efficiency for high flows
Qc_mean= sum1 / REAL(Nt0)
Qm_mean= sum2 / REAL(Nt0)
Bias= Qc_mean - Qm_mean
Mqs = Qc_mean*1.0
Mqo = Qm_mean*1.0
MSE = sum3 / REAL(Nt0)		! Error Variance or Mean Squared Error
RMSE= MSE ** 0.5		! Root Mean Squared Error
RMSEp=(RMSE / Qm_mean) * 100.0

YY=0.0
XX=0.0
XY=0.0
XiX=0.0
YiY=0.0
ABS_Error=0.0
sum10=0.0
sum11=0.0

i=0
If (Q_StartTime .LE. WB_StartTime) THEN
	do ii=1, Nq
		Ldate=Year_Q(ii)*1000000+Month_Q(ii)*10000+Day_Q(ii)*100+Hour_Q(ii)
		IF (Ldate .GE. Ldate1_Cal .and. Ldate .LE. Ldate2_Cal) THEN
			i=i+1
			IF (Qm_Cal(i)>0.0) THEN
				YY=YY+ (Qc_Cal(i)**2)	! Qc * Qc
				XX=XX+ (Qm_Cal(i)**2)	! Qm * Qm	
				XY=XY+ (Qc_Cal(i)*Qm_Cal(i))	! Qc * Qm
				XiX=XiX + (Qm_Cal(i)- Qm_mean)**2
				YiY=YiY + (Qc_Cal(i)- Qc_mean)**2
				ABS_Error= (ABS_Error+ ABS(Qc_Cal(i)-Qm_Cal(i)))*1.0
				Qc_mmh(i)= (Qc_Cal(i) *3.6) / Total_Area
				Qm_mmh(i)= (Qm_Cal(i) *3.6) / Total_Area
				sum10=sum10 + (Qc_mmh(i) -Qm_mmh(i))**2.0
				sum11=sum11+Qm_mmh(i)
			endif	
		endif
	enddo
ELSE
	do ii=1, Nb
		Ldate=Year_Bal(ii)*1000000+Month_Bal(ii)*10000+Day_Bal(ii)*100+Hour_Bal(ii)
		IF (Ldate .GE. Ldate1_Cal .and. Ldate .LE. Ldate2_Cal) THEN
			i=i+1
			IF (Qm_Cal(i)>0.0) THEN
				YY=YY+ (Qc_Cal(i)**2)	! Qc * Qc
				XX=XX+ (Qm_Cal(i)**2)	! Qm * Qm	
				XY=XY+ (Qc_Cal(i)*Qm_Cal(i))	! Qc * Qm
				XiX=XiX + (Qm_Cal(i)- Qm_mean)**2
				YiY=YiY + (Qc_Cal(i)- Qc_mean)**2
				ABS_Error= (ABS_Error+ ABS(Qc_Cal(i)-Qm_Cal(i)))*1.0
				Qc_mmh(i)= (Qc_Cal(i) *3.6) / Total_Area
				Qm_mmh(i)= (Qm_Cal(i) *3.6) / Total_Area
				sum10=sum10 + (Qc_mmh(i) -Qm_mmh(i))**2.0
				sum11=sum11+Qm_mmh(i)
			endif	
		endif
	enddo
endif
! ======> !Correlation Co-efficieNt calculation
!Correlation(r) = N*XY - (X)(Y) / SqRT([N*X**2 - (X)**2][NY2 - (Y)**2])
Correl1=(Nt0*XY)
Correl2=(sum1*sum2)
Correl_up=Correl1 - Correl2
Correl3=(Nt0*XX-sum2**2.0)
Correl4=(Nt0*YY-sum1**2.0)
Correl5=Correl3*Correl4
Correl_Down=Correl5**0.5
Correl=Correl_up/Correl_Down
! ======> Error Variance or Mean Squared Error in mm/h	
MSE_mmh = sum10 / REAL(Nt0)				
RMSE_mmh= MSE_mmh ** 0.5				
Qm_mean_mmh= sum11 / Nt0
RMSEp_mmh=(RMSE_mmh / Qm_mean_mmh) * 100.0
! ======> Modified Correlation Co-efficieNt
Qc_STDEV=sqRT(YiY/Nt0)
Qm_STDEV=sqRT(XiX/Nt0)
MAX_stdev=MAX(Qc_STDEV, Qm_STDEV)*1.0
MIN_stdev=MIN(Qc_STDEV, Qm_STDEV)*1.0
M_Correl= Correl * (MIN_stdev / MAX_stdev)*1.0
MAE= ABS_Error / REAL(Nt0)
RMAE= (MAE / Qm_mean) * 100.0
Variance= MSE - (Bias**2.0)
Forecast_Efficiency=1- (MSE/Variance)
MeanObservedFlow = Qm_mean * 1.0
write (777,*) '____________________________________________________________________________________________________________________'

write (777,*) "G)	Model evaluation (excluding the period of missing discharge)"
write (777,*)''
write (777,115) Qm_mean
115	format ('Mean of the observed stream flow---------> MQo: ', f12.4)
write (777,116) Qc_mean
116	format ('Mean of the simulated stream flow--------> MQs: ', f12.4)
write (777,117) Qm_STDEV
117	format ("Standard deviation of observed data------> SDO: ", F12.4)
write (777,118) Qc_STDEV
118	format ("Standard deviation of simulated data-----> SDs: ", F12.4)
write (777,119) MAE, RMAE
119	format ("Mean Absolute Error----------------------> MAE: ", F12.4, "	( % Relative MAE:", F10.2, " )")
write (777,120) Variance
120	format ("Variance---------------------------------> VAR: ", F12.4)
write (777,121) Forecast_Efficiency
121	format ("Forecast Efficiency---------------------->  FE: ", F12.4)
write (777,122) MSE
122	format ("Mean Squared Error (Error Variance)------> MSE: ", F12.4)
write (777,*)
write (777,123) RMSE , RMSEp
123	format ("Root Mean Squared Error(if unit is m3/s)->RMSE: ", F12.4, "	( % RMSE:", F10.2, " )")
write (777,124) RMSE_mmh
124	format ("Root Mean Squared Error(if unit is mm/h)->RMSE: ", F12.4)
write (777,125) Correl
125	format ("Correlation Co-efficieNt----------------->   r: ", F12.4)
write (777,126) M_Correl
126	format ("Modified Correlation Co-efficieNt-------->Rmod: ", F12.4)
write (777,127) Bias, (c1 * 100.0)
127	format ("Model bias------------------------------->Bias: ", F12.4, "	( % Bias:", F10.3, " )")
write (777,128) c2
128	format ("Model DeterMINation CoefficieNt----------> MDC: ", F12.4)
write (777,129) c3
129	format ("Nash-Sutcliffe model efficiency---------->  NS: ", F12.4)
write (777,130) c4
130	format ("Modified Nash-Sutcliffe for low flows----> NSL: ", F12.4)
write (777,131) c5
131	format ("Modified Nash-Sutcliffe for high flows---> NSH: ", F12.4)
write (777,*)
write (777,*) '____________________________________________________________________________________________________________________'
write (777,*) "                       Model performance results in brief for the calibration period"
write (777,*)
write (777,*) "     Bias (%)     RMSE(mm/h)   RMSE (%)     Nash(%)    Nash-LF(%)   Nash-HF(%)     Rmod(%)   Runoff_m(%)  Runoff_c(%)"
write (777,132) c1*100.0,RMSE_mmh,RMSEp,c3*100.0,c4*100.0,c5*100.0,M_Correl*100.0,qmh_perc,perc_rc
write (777,*) 
write (777,134) ((c3+M_Correl+(1-ABS(c1)))/3.0) * 100.0
132	format (9f13.3,1f10.4,1f12.3,1f8.3,1f9.3,1f8.3,1f7.3,10f14.3)
134	format ("The aggregated measure, AM=[ (1-ABS(Bias)) + Nash + rmod)/3 ], is:", F10.3,"%")
write (777,*) '____________________________________________________________________________________________________________________'
write (777,*)
write (777,*)
write (777,*) "                                 Yearly model performance evaluation"
write (777,*) '____________________________________________________________________________________________________________________'
write (777,*)
write (777,135) "Year      Bias      MDC*      Nash    Nash-LF   Nash-HF  RMSE(%)    Qo_ave   Qs_ave   QMAX  Rainfall(mm)  Case"
135   format (a110)

do j=ly1, ly2
        sum1=0.0
        sum2=0.0
        sum3=0.0
        sum4=0.0
        sum5=0.0
        sum6=0.0
        sum7=0.0
        sum8=0.0
	sum9=0.0
	Nt0=0
	QMAX=0.0
	rainfall=0.0
	i=0
	IF (Q_StartTime .LE. WB_StartTime) THEN
		do ii=1, Nq
			Ldate=Year_Q(ii)*1000000+Month_Q(ii)*10000+Day_Q(ii)*100+Hour_Q(ii)
			IF (Ldate .GE. Ldate1_Cal .and. Ldate .LE. Ldate2_Cal) THEN
				i=i+1
				IF (Year_Cal_Q(i) .EQ. j) THEN
					IF (Qm_Cal(i)>0.0) THEN
						Nt0=Nt0+1
						sum1=sum1+Qc_Cal(i)
						sum2=sum2+Qm_Cal(i)
						rainfall=rainfall + Pm_Cal(i)
						Qmax=MAX(Qmax,Qm_Cal(i))
					endif
				endif
			endif
		enddo
		Qc_mean= sum1 / REAL(Nt0)
		Qm_mean= sum2 / REAL(Nt0)
		sum1=0.0
		sum2=0.0
		Nt0=0
	ELSE
		do ii=1, Nb
			Ldate=Year_Bal(ii)*1000000+Month_Bal(ii)*10000+Day_Bal(ii)*100+Hour_Bal(ii)
			IF (Ldate .GE. Ldate1_Cal .and. Ldate .LE. Ldate2_Cal) THEN
				i=i+1
				IF (Year_Cal_Q(i) .EQ. j) THEN
					IF (Qm_Cal(i)>0.0) THEN
						Nt0=Nt0+1
						sum1=sum1+Qc_Cal(i)
						sum2=sum2+Qm_Cal(i)
						rainfall=rainfall + Pm_Cal(i)
						Qmax=MAX(Qmax,Qm_Cal(i))
					endif
				endif
			endif
		enddo
		Qc_mean= sum1 / REAL(Nt0)
		Qm_mean= sum2 / REAL(Nt0)
	endif
	sum1=0.0
	sum2=0.0
	Nt0=0
	i=0
	IF (Q_StartTime .LE. WB_StartTime) THEN
		do ii=1, Nq
			Ldate=Year_Q(ii)*1000000+Month_Q(ii)*10000+Day_Q(ii)*100+Hour_Q(ii)
			IF (Ldate .GE. Ldate1_Cal .and. Ldate .LE. Ldate2_Cal) THEN
				i=i+1
				IF (Year_Cal_Q(i) .EQ. j) THEN
					IF (Qm_Cal(i)>0.0 .AND. Qc_Cal(i)>0.0) THEN
						Nt0=Nt0+1
						sum1=sum1+Qc_Cal(i)
						sum2=sum2+Qm_Cal(i)
						sum3=sum3+(Qc_Cal(i)-Qm_Cal(i))**2
						sum4=sum4+(Qm_Cal(i)-Qm_mean)**2
						sum5=sum5+(LOG(Qc_Cal(i))-LOG(Qm_Cal(i)))**2
						sum6=sum6+(LOG(Qm_Cal(i))-LOG(Qm_mean))**2
						sum7=sum7+(Qm_Cal(i)+Qm_mean)*(Qc_Cal(i)-Qm_Cal(i))**2
						sum8=sum8+(Qm_Cal(i)+Qm_mean)*(Qm_Cal(i)-Qm_mean)**2
						sum9=sum9+(Qc_Cal(i)-Qm_mean)**2
					endif
				endif			
			endif
        	enddo
		Timesteps = Nt0
		c1=sum1/sum2-1.0		!model bias
		c2=sum9/sum4			!model deterMINation coefficieNt
		c3=1.0-sum3/sum4		!model efficiency for the time evolution				
		c4=1.0-sum5/sum6		!model efficiency for low flows
		c5=1.0-sum7/sum8		!model efficiency for high flows
		Qc_mean= sum1 / REAL(Nt0)
		Qm_mean= sum2 / REAL(Nt0)
		Bias= Qc_mean - Qm_mean
		MSE = sum3 / REAL(Nt0)		! Error Variance or Mean Squared Error
		RMSE= MSE ** 0.5		! Root Mean Squared Error
		RMSEp=(RMSE / Qm_mean) * 100.0
		write (777,136) j,c1, c2,c3,c4,c5,RMSEp, Qm_mean, Qc_mean,QMAX, INT(rainfall),INT(Timesteps)
	ELSE
		do ii=1, Nb
			Ldate=Year_Bal(ii)*1000000+Month_Bal(ii)*10000+Day_Bal(ii)*100+Hour_Bal(ii)
			IF (Ldate .GE. Ldate1_Cal .and. Ldate .LE. Ldate2_Cal) THEN
				i=i+1
				IF (Year_Cal_Q(i) .EQ. j) THEN
					IF (Qm_Cal(i)>0.0 .AND. Qc_Cal(i)>0.0) THEN
						Nt0=Nt0+1
						sum1=sum1+Qc_Cal(i)
						sum2=sum2+Qm_Cal(i)
						sum3=sum3+(Qc_Cal(i)-Qm_Cal(i))**2
						sum4=sum4+(Qm_Cal(i)-Qm_mean)**2
						sum5=sum5+(LOG(Qc_Cal(i))-LOG(Qm_Cal(i)))**2
						sum6=sum6+(LOG(Qm_Cal(i))-LOG(Qm_mean))**2
						sum7=sum7+(Qm_Cal(i)+Qm_mean)*(Qc_Cal(i)-Qm_Cal(i))**2
						sum8=sum8+(Qm_Cal(i)+Qm_mean)*(Qm_Cal(i)-Qm_mean)**2
						sum9=sum9+(Qc_Cal(i)-Qm_mean)**2
					endif
				endif			
			endif
        	enddo
		Timesteps = Nt0
		c1=sum1/sum2-1.0		!model bias
		c2=sum9/sum4			!model deterMINation coefficieNt
		c3=1.0-sum3/sum4		!model efficiency for the time evolution				
		c4=1.0-sum5/sum6		!model efficiency for low flows
		c5=1.0-sum7/sum8		!model efficiency for high flows
		Qc_mean= sum1 / REAL(Nt0)
		Qm_mean= sum2 / REAL(Nt0)
		Bias= Qc_mean - Qm_mean
		MSE = sum3 / REAL(Nt0)		! Error Variance or Mean Squared Error
		RMSE= MSE ** 0.5		! Root Mean Squared Error
		RMSEp=(RMSE / Qm_mean) * 100.0
		write (777,136) j,c1, c2,c3,c4,c5,RMSEp, Qm_mean, Qc_mean,QMAX, INT(rainfall),INT(Timesteps)

	endif
enddo
136   format (I4,1x,5F10.4,1x,F8.2,1x,2F9.3,F8.1,1x, I8, I10)
write (777,*) "*: Model Determination Coefficient"
write (777,*)
write (777,*)
write (777,*) "                                 Monthly model performance evaluation"
write (777,*) '____________________________________________________________________________________________________________________'
write (777,*)
write (777,*) "Month     Bias       MDC      Nash    Nash-LF   Nash-HF  RMSE(%)    Qo_ave   Qs_ave   QMAX  Rainfall(mm)  Case"
do j=1, 12
        sum1=0.0
        sum2=0.0
        sum3=0.0
        sum4=0.0
        sum5=0.0
        sum6=0.0
        sum7=0.0
        sum8=0.0
	sum9=0.0
	Nt0=0
	QMAX=0.0
	rainfall=0.0
 	i=0
	IF (Q_StartTime .LE. WB_StartTime) THEN
		do ii=1, Nq
			Ldate=Year_Q(ii)*1000000+Month_Q(ii)*10000+Day_Q(ii)*100+Hour_Q(ii)
			IF (Ldate .GE. Ldate1_Cal .and. Ldate .LE. Ldate2_Cal) THEN
				i=i+1
				IF (Month_Cal_Q(i) .EQ. j) THEN
					IF (Qm_Cal(i)>0.0 .AND. Qc_Cal(i)>0.0) THEN
						Nt0=Nt0+1
						sum1=sum1+Qc_Cal(i)
						sum2=sum2+Qm_Cal(i)
						rainfall=rainfall + Pm_Cal(i)
						Qmax=MAX(Qmax,Qm_Cal(i))
					endif
				endif
			endif
		enddo
		Qc_mean= sum1 / REAL(Nt0)
		Qm_mean= sum2 / REAL(Nt0)
	ELSE
		do ii=1, Nb
			Ldate=Year_Bal(ii)*1000000+Month_Bal(ii)*10000+Day_Bal(ii)*100+Hour_Bal(ii)
			IF (Ldate .GE. Ldate1_Cal .and. Ldate .LE. Ldate2_Cal) THEN
				i=i+1
				IF (Month_Cal_Q(i) .EQ. j) THEN
					IF (Qm_Cal(i)>0.0 .AND. Qc_Cal(i)>0.0) THEN
						Nt0=Nt0+1
						sum1=sum1+Qc_Cal(i)
						sum2=sum2+Qm_Cal(i)
						rainfall=rainfall + Pm_Cal(i)
						Qmax=MAX(Qmax,Qm_Cal(i))
					endif
				endif
			endif
		enddo
		Qc_mean= sum1 / REAL(Nt0)
		Qm_mean= sum2 / REAL(Nt0)
	endif
	sum1=0.0
	sum2=0.0
	Nt0=0
 	i=0
	IF (Q_StartTime .LE. WB_StartTime) THEN
		do ii=1, Nq
			Ldate=Year_Q(ii)*1000000+Month_Q(ii)*10000+Day_Q(ii)*100+Hour_Q(ii)
			IF (Ldate .GE. Ldate1_Cal .and. Ldate .LE. Ldate2_Cal) THEN
				i=i+1
				IF (Month_Cal_Q(i) .EQ. j) THEN
					IF (Qm_Cal(i)>0.0 .AND. Qc_Cal(i)>0.0) THEN
						Nt0=Nt0+1
						sum1=sum1+Qc_Cal(i)
						sum2=sum2+Qm_Cal(i)
						sum3=sum3+(Qc_Cal(i)-Qm_Cal(i))**2
						sum4=sum4+(Qm_Cal(i)-Qm_mean)**2
						sum5=sum5+(LOG(Qc_Cal(i))-LOG(Qm_Cal(i)))**2
						sum6=sum6+(LOG(Qm_Cal(i))-LOG(Qm_mean))**2
						sum7=sum7+(Qm_Cal(i)+Qm_mean)*(Qc_Cal(i)-Qm_Cal(i))**2
						sum8=sum8+(Qm_Cal(i)+Qm_mean)*(Qm_Cal(i)-Qm_mean)**2
						sum9=sum9+(Qc_Cal(i)-Qm_mean)**2
					endif
				endif
			endif
		enddo
		Timesteps = Nt0
		c1=sum1/sum2-1.0				!model bias
		c2=sum9/sum4				!model deterMINation coefficieNt
		c3=1.0-sum3/sum4				!model efficiency for the time evolution				
		c4=1.0-sum5/sum6				!model efficiency for low flows
		c5=1.0-sum7/sum8				!model efficiency for high flows
		Qc_mean= sum1 / REAL(Nt0)
		Qm_mean= sum2 / REAL(Nt0)
		Bias= Qc_mean - Qm_mean
		MSE = sum3 / REAL(Nt0)					! Error Variance or Mean Squared Error
		RMSE= MSE ** 0.5					! Root Mean Squared Error
		RMSEp=(RMSE / Qm_mean) * 100.0
		write (777,136) j,c1, c2,c3,c4,c5,RMSEp, Qm_mean, Qc_mean,QMAX, INT(rainfall),INT(Timesteps)
	ELSE
		do ii=1, Nb
			Ldate=Year_Bal(ii)*1000000+Month_Bal(ii)*10000+Day_Bal(ii)*100+Hour_Bal(ii)
			IF (Ldate .GE. Ldate1_Cal .and. Ldate .LE. Ldate2_Cal) THEN
				i=i+1
				IF (Month_Cal_Q(i) .EQ. j) THEN
					IF (Qm_Cal(i)>0.0 .AND. Qc_Cal(i)>0.0) THEN
						Nt0=Nt0+1
						sum1=sum1+Qc_Cal(i)
						sum2=sum2+Qm_Cal(i)
						sum3=sum3+(Qc_Cal(i)-Qm_Cal(i))**2
						sum4=sum4+(Qm_Cal(i)-Qm_mean)**2
						sum5=sum5+(LOG(Qc_Cal(i))-LOG(Qm_Cal(i)))**2
						sum6=sum6+(LOG(Qm_Cal(i))-LOG(Qm_mean))**2
						sum7=sum7+(Qm_Cal(i)+Qm_mean)*(Qc_Cal(i)-Qm_Cal(i))**2
						sum8=sum8+(Qm_Cal(i)+Qm_mean)*(Qm_Cal(i)-Qm_mean)**2
						sum9=sum9+(Qc_Cal(i)-Qm_mean)**2
					endif
				endif
			endif
		enddo
		Timesteps = Nt0
		c1=sum1/sum2-1.0		!model bias
		c2=sum9/sum4			!model deterMINation coefficieNt
		c3=1.0-sum3/sum4		!model efficiency for the time evolution				
		c4=1.0-sum5/sum6		!model efficiency for low flows
		c5=1.0-sum7/sum8		!model efficiency for high flows
		Qc_mean= sum1 / REAL(Nt0)
		Qm_mean= sum2 / REAL(Nt0)
		Bias= Qc_mean - Qm_mean
		MSE = sum3 / REAL(Nt0)		! Error Variance or Mean Squared Error
		RMSE= MSE ** 0.5		! Root Mean Squared Error
		RMSEp=(RMSE / Qm_mean) * 100.0
		write (777,136) j,c1, c2,c3,c4,c5,RMSEp, Qm_mean, Qc_mean,QMAX, INT(rainfall),INT(Timesteps)
	endif
enddo
write (777,*)
write (777,*)
!*************************************************************************************
write (777,*) "                                 Statistics for 10 flow Intervals"
write (777,*) '____________________________________________________________________________________________________________________'
write (777,*)
write (777,*) "Flow Intervals    Bias       MDC      Nash    Nash-LF   Nash-HF RMSE(%)    Qo_ave   Qs_ave   QMAX  Rainfall(mm)  Case"

Intervals = INT(Qpeak/Qm_mean)
If (Intervals > 10) THEN
	Intervals = 10
endif
Inter_value = Qpeak / Intervals
do j=1, Intervals
        sum1=0.0
        sum2=0.0
        sum3=0.0
        sum4=0.0
        sum5=0.0
        sum6=0.0
        sum7=0.0
        sum8=0.0
	sum9=0.0
	Nt0=0
	QMAX=0.0
	rainfall=0.0
	m=j
	Inter1 = Inter_value * (m-1)
	IF (M==10) THEN
		Inter2 = Inter_Value * M +1.0
	ELSE
		Inter2 = Inter_value * m
	endif
	i=0
	IF (Q_StartTime .LE. WB_StartTime) THEN
		do ii=1, Nq
			Ldate=Year_Q(ii)*1000000+Month_Q(ii)*10000+Day_Q(ii)*100+Hour_Q(ii)
			IF (Ldate .GE. Ldate1_Cal .and. Ldate .LE. Ldate2_Cal) THEN
				i=i+1
				IF (Qm_Cal(i) > Inter1 .And. Qm_Cal(i) .LE. Inter2 .And. Qc_Cal(i) > 0.0) THEN
					Nt0=Nt0+1
					Sum1=Sum1+Qc_Cal(i)
					Sum2=Sum2+Qm_Cal(i)
					Rainfall=Rainfall + Pm_Cal(i)
					Qmax=Max(Qmax,Qm_Cal(i))
				endif
			endif
		enddo
		Qc_Mean= Sum1 / Real(Nt0)
		Qm_Mean= Sum2 / Real(Nt0)
	ELSE
		do ii=1, Nb
			Ldate=Year_Bal(ii)*1000000+Month_Bal(ii)*10000+Day_Bal(ii)*100+Hour_Bal(ii)
			IF (Ldate .GE. Ldate1_Cal .and. Ldate .LE. Ldate2_Cal) THEN
				i=i+1
				IF (Qm_Cal(i) > Inter1 .And. Qm_Cal(i) .LE. Inter2 .And. Qc_Cal(i) > 0.0) THEN
					Nt0=Nt0+1
					sum1=sum1+Qc_Cal(i)
					sum2=sum2+Qm_Cal(i)
					Rainfall=Rainfall + Pm_Cal(i)
					Qmax=Max(Qmax,Qm_Cal(i))
				endif
			endif
		enddo
		Qc_Mean= Sum1 / Real(Nt0)
		Qm_Mean= Sum2 / Real(Nt0)
	endif	
	Sum1=0.0
	Sum2=0.0
	Nt0=0
	i=0
	IF (Q_StartTime .LE. WB_StartTime) THEN
		do ii=1, Nq
			Ldate=Year_Q(ii)*1000000+Month_Q(ii)*10000+Day_Q(ii)*100+Hour_Q(ii)
			IF (Ldate .GE. Ldate1_Cal .and. Ldate .LE. Ldate2_Cal) THEN
				i=i+1
				IF (Qm_Cal(i) > Inter1 .And. Qm_Cal(i) .LE. Inter2 .And. Qc_Cal(i) > 0.0) THEN
					Nt0=Nt0+1
					Sum1=Sum1+Qc_Cal(i)
					Sum2=Sum2+Qm_Cal(i)
					Sum3=Sum3+(Qc_Cal(i)-Qm_Cal(i))**2
					Sum4=Sum4+(Qm_Cal(i)-Qm_Mean)**2
					Sum5=Sum5+(Log(Qc_Cal(i))-Log(Qm_Cal(i)))**2
					Sum6=Sum6+(Log(Qm_Cal(i))-Log(Qm_Mean))**2
					Sum7=Sum7+(Qm_Cal(i)+Qm_Mean)*(Qc_Cal(i)-Qm_Cal(i))**2
					Sum8=Sum8+(Qm_Cal(i)+Qm_Mean)*(Qm_Cal(i)-Qm_Mean)**2
					Sum9=Sum9+(Qc_Cal(i)-Qm_Mean)**2
				endif
			endif
		enddo
	ELSE
		do ii=1, Nb
			Ldate=Year_Bal(ii)*1000000+Month_Bal(ii)*10000+Day_Bal(ii)*100+Hour_Bal(ii)
			IF (Ldate .GE. Ldate1_Cal .and. Ldate .LE. Ldate2_Cal) THEN
				i=i+1
				IF (Qm_Cal(i) > Inter1 .And. Qm_Cal(i) .LE. Inter2 .And. Qc_Cal(i) > 0.0) THEN
					Nt0=Nt0+1
					sum1=sum1+Qc_Cal(i)
					sum2=sum2+Qm_Cal(i)
					Sum3=Sum3+(Qc_Cal(i)-Qm_Cal(i))**2
					Sum4=Sum4+(Qm_Cal(i)-Qm_Mean)**2
					Sum5=Sum5+(Log(Qc_Cal(i))-Log(Qm_Cal(i)))**2
					Sum6=Sum6+(Log(Qm_Cal(i))-Log(Qm_Mean))**2
					Sum7=Sum7+(Qm_Cal(i)+Qm_Mean)*(Qc_Cal(i)-Qm_Cal(i))**2
					Sum8=Sum8+(Qm_Cal(i)+Qm_Mean)*(Qm_Cal(i)-Qm_Mean)**2
					Sum9=Sum9+(Qc_Cal(i)-Qm_Mean)**2
				endif
			endif
		enddo
	endif
	Timesteps = Nt0
	IF (Timesteps<3) THEN 
		GOTO 139
	endif
	C1=Sum1/Sum2-1.0		!Model Bias
	C2=Sum9/Sum4			!Model Determination Coefficient
	C3=1.0-Sum3/Sum4		!Model Efficiency For The Time Evolution				
	C4=1.0-Sum5/Sum6		!Model Efficiency For Low Flows
	C5=1.0-Sum7/Sum8		!Model Efficiency For High Flows
	Qc_Mean= Sum1 / Real(Nt0)
	Qm_Mean= Sum2 / Real(Nt0)
	Bias= Qc_Mean - Qm_Mean
	Mse = Sum3 / Real(Nt0)		! Error Variance Or Mean Squared Error
	RMSE= Mse ** 0.5		! Root Mean Squared Error
	RMSEp=(RMSE / Qm_Mean) * 100.0

	IF ( Abs(C1)>10.0 .Or. Abs(C2)>10.0 .Or. Abs(C3)>10.0 .Or. Abs(C4)>10.0 .Or. Abs(C5)>10.0) THEN 
		write (777,137) Int(Inter1),Int(Inter2),C1, C2,C3,C4,C5,RMSEp, Qm_Mean, Qc_Mean,Qmax, Int(Rainfall),Int(Timesteps)
	ELSE
		write (777,138) Int(Inter1),Int(Inter2),C1, C2,C3,C4,C5,RMSEp, Qm_Mean, Qc_Mean,Qmax, Int(Rainfall),Int(Timesteps)
	endif
enddo
137   format (I5," --",I5,F10.2,4F10.1,1X,F7.1,1X,2F9.3,1X,F7.1,1X,I8,1X,I9)
138   format (I5," --",I5,5F10.2,1X,F7.1,1X,2F9.3,1X,F7.1,1X,I8,1X,I9)
139 Continue
write (777,*)
write (777,*)
!*************************************************************************************
write (777,*) "                         The Statistics For Flows Greater Than Given Values"
write (777,*) '____________________________________________________________________________________________________________________'
write (777,*)
write (777,141) "Condition    Bias       Mdc      Nash    Nash-Lf   Nash-Hf  RMSE(%)    Qo_Ave   Qs_Ave   Qmax  Rainfall(Mm)  Case"

Flowcondition(1) = 0.001
Flowcondition(2) = 2.0
Flowcondition(3) = 5.0
Flowcondition(4) = 10.0
Flowcondition(5) = 20.0
Flowcondition(6) = 50.0
Flowcondition(7) = 100.0
Flowcondition(8) = 200.0
Flowcondition(9) = 300.0
Flowcondition(10) = 500.0
do J=1, 10
        Sum1=0.0
        Sum2=0.0
        Sum3=0.0
        Sum4=0.0
        Sum5=0.0
        Sum6=0.0
        Sum7=0.0
        Sum8=0.0
	Sum9=0.0
	Nt0=0
	Qmax=0.0
	Rainfall=0.0
	i=0
	IF (Q_StartTime .LE. WB_StartTime) THEN
		do ii=1, Nq
			Ldate=Year_Q(ii)*1000000+Month_Q(ii)*10000+Day_Q(ii)*100+Hour_Q(ii)
			IF (Ldate .GE. Ldate1_Cal .and. Ldate .LE. Ldate2_Cal) THEN
				i=i+1
				IF (Qm_Cal(i) > Flowcondition(J)) THEN
					Nt0=Nt0+1
					Sum1=Sum1+Qc_Cal(i)
					Sum2=Sum2+Qm_Cal(i)
					Rainfall=Rainfall + Pm_Cal(i)
					Qmax=Max(Qmax,Qm_Cal(i))
				endif
			endif
		enddo
		Qc_Mean= Sum1 / Real(Nt0)
		Qm_Mean= Sum2 / Real(Nt0)
	ELSE
		do ii=1, Nb
			Ldate=Year_Bal(ii)*1000000+Month_Bal(ii)*10000+Day_Bal(ii)*100+Hour_Bal(ii)
			IF (Ldate .GE. Ldate1_Cal .and. Ldate .LE. Ldate2_Cal) THEN
				i=i+1
				IF (Qm_Cal(i) > Flowcondition(J)) THEN
					Nt0=Nt0+1
					sum1=sum1+Qc_Cal(i)
					sum2=sum2+Qm_Cal(i)
					Rainfall=Rainfall + Pm_Cal(i)
					Qmax=Max(Qmax,Qm_Cal(i))
				endif
			endif
		enddo
		Qc_Mean= Sum1 / Real(Nt0)
		Qm_Mean= Sum2 / Real(Nt0)
	endif
	Sum1=0.0
	Sum2=0.0
	Nt0=0
	i=0
 	IF (Q_StartTime .LE. WB_StartTime) THEN
 		do ii=1, Nq
 			Ldate=Year_Q(ii)*1000000+Month_Q(ii)*10000+Day_Q(ii)*100+Hour_Q(ii)
 			IF (Ldate .GE. Ldate1_Cal .and. Ldate .LE. Ldate2_Cal) THEN
 				i=i+1
 				IF (Qm_Cal(i) > Flowcondition(J)) THEN
 					Nt0=Nt0+1
 					Sum1=Sum1+Qc_Cal(i)
 					Sum2=Sum2+Qm_Cal(i)
					Sum3=Sum3+(Qc_Cal(i)-Qm_Cal(i))**2
					Sum4=Sum4+(Qm_Cal(i)-Qm_Mean)**2
					Sum5=Sum5+(Log(Qc_Cal(i))-Log(Qm_Cal(i)))**2
					Sum6=Sum6+(Log(Qm_Cal(i))-Log(Qm_Mean))**2
					Sum7=Sum7+(Qm_Cal(i)+Qm_Mean)*(Qc_Cal(i)-Qm_Cal(i))**2
					Sum8=Sum8+(Qm_Cal(i)+Qm_Mean)*(Qm_Cal(i)-Qm_Mean)**2
					Sum9=Sum9+(Qc_Cal(i)-Qm_Mean)**2
				endif
			endif
		enddo
	ELSE
		do ii=1, Nb
			Ldate=Year_Bal(ii)*1000000+Month_Bal(ii)*10000+Day_Bal(ii)*100+Hour_Bal(ii)
			IF (Ldate .GE. Ldate1_Cal .and. Ldate .LE. Ldate2_Cal) THEN
				i=i+1
				IF (Qm_Cal(i) > Flowcondition(J)) THEN
					Nt0=Nt0+1
					sum1=sum1+Qc_Cal(i)
					sum2=sum2+Qm_Cal(i)
					Sum3=Sum3+(Qc_Cal(i)-Qm_Cal(i))**2
					Sum4=Sum4+(Qm_Cal(i)-Qm_Mean)**2
					Sum5=Sum5+(Log(Qc_Cal(i))-Log(Qm_Cal(i)))**2
					Sum6=Sum6+(Log(Qm_Cal(i))-Log(Qm_Mean))**2
					Sum7=Sum7+(Qm_Cal(i)+Qm_Mean)*(Qc_Cal(i)-Qm_Cal(i))**2
					Sum8=Sum8+(Qm_Cal(i)+Qm_Mean)*(Qm_Cal(i)-Qm_Mean)**2
					Sum9=Sum9+(Qc_Cal(i)-Qm_Mean)**2
				endif
			endif
		enddo
	endif
	IF (Nt0 .LE. 3) THEN
		write (777,142) Int(Flowcondition(J))
142 		format (" Q > ",I3,"    ----      ----      ----      ----      ----      ----     ----     ----     ----     ----")
		GOTO 143
	endif
	Timesteps = Nt0
	C1=Sum1/Sum2-1.0				!Model Bias
	C2=Sum9/Sum4				    !Model Determination Coefficient
	C3=1.0-Sum3/Sum4				!Model Efficiency For The Time Evolution				
	C4=1.0-Sum5/Sum6				!Model Efficiency For Low Flows
	C5=1.0-Sum7/Sum8				!Model Efficiency For High Flows
	Bias= Qc_Mean - Qm_Mean
	Mse = Sum3 / Real(Nt0)			! Error Variance Or Mean Squared Error
	RMSE= Mse ** 0.5				! Root Mean Squared Error
	RMSEp=(RMSE / Qm_Mean) * 100.0
	write (777,145) Int(Flowcondition(J)),C1, C2,C3,C4,C5,RMSEp, Qm_Mean, Qc_Mean,Qmax, Int(Rainfall),Int(Timesteps)
145	format (" Q > ",I3,5F10.4,1X,F8.3,1X,2F9.3,1X,F7.1,1X, I8,1X, I9)
143 	Continue
enddo
write (777,*)
write (777,*)
!*************************************************************************************
write (777,'("Hydrograph analysis for the peaks larger than 3 times mean flow discharge (i.e., >",F7.2," m³/s.)")') 3.0*MeanObservedFlow
write (777,*) '__________________________________________________________________________________________________________________________________________________________________________________________________'
write (777,146) "Event   Observed       Date        Simulated       Date       Timedif(Hr) Peakdif(%) Peakratio    Bias      Mdc      Nash      Nash-Lf   Nash-Hf      RMSE(%)    Qo_Ave   Qs_Ave Rainfall(Mm)  Case"
146   format (A195)

Eventnr = 0
M=0
i=0
aa=0
bb=0
cc=0
dd=0
ee=0
ff=0
gg=0
hh=0
ii=0
IF (Q_StartTime .LE. WB_StartTime) THEN
	do While (M .LT. Nq)
		i=i+1
		Ldate=Year_Q(i)*1000000+Month_Q(i)*10000+Day_Q(i)*100+Hour_Q(i)
		Sum1=0.0
		Sum2=0.0
		Sum3=0.0
		Sum4=0.0
		Sum5=0.0
		Sum6=0.0
		Sum7=0.0
		Sum8=0.0
		Sum9=0.0
		Nt0=0
		Qpo=0.0
		Qps=0.0
		Qmax=0.0
		Rainfall=0.0
		ObsPeakTime=0
		SimPeakTime=0
		IF (Dt>23) THEN
			EndHydrograph=M+30
		ELSE
			EndHydrograph=M+120
		endif
		do K=M+1, EndHydrograph
			Ldate=Year_Q(k)*1000000+Month_Q(k)*10000+Day_Q(k)*100+Hour_Q(k)
			IF (Ldate .GE. Ldate1_Cal .and. Ldate .LE. Ldate2_Cal) THEN
				IF (Qm_Cal(K)>0.0) THEN
					Nt0=Nt0+1
					Qpo=Max(Qpo,Qm_Cal(K))
					Qps=Max(Qps,Qc_Cal(K))
				endif
			endif
		enddo
		IF (Qpo .GE. (3.0*MeanObservedFlow)) THEN
			do K=M+1, EndHydrograph
				Ldate=Year_Q(k)*1000000+Month_Q(k)*10000+Day_Q(k)*100+Hour_Q(k)
				IF (Ldate .GE. Ldate1_Cal .and. Ldate .LE. Ldate2_Cal) THEN
					IF (Qm_Cal(K)==Qpo) THEN
						ObsPeakTime=K
						Ly1 = Year_Q(K)
						Lm1 = Month_Q(K)
						Ld1 = Day_Q(K)
						Lh1 = Hour_Q(K)
					endif
					IF (Qc_Cal(K)==Qps) THEN
						SimPeakTime=K
						Ly2 = Year_Q(K)
						Lm2 = Month_Q(K)
						Ld2 = Day_Q(K)
						Lh2 = Hour_Q(K)
					endif
				endif
			enddo
			If (Dt>23) THEN
				zz=int(ObsPeakTime-10)
				IF (zz<1) Then
					zz=1
				endif
				zzz=int(ObsPeakTime+20)
				IF (zzz> Nq) Then
					zzz=Nq
				endif
			ELSE
				zz=int(ObsPeakTime-40)
				IF (zz<1) Then
					zz=1
				endif
				zzz=int(ObsPeakTime+80)
				IF (zzz> Nq) Then
					zzz=Nq
				endif
			endif
			do z = zz, zzz
				Ldate=Year_Q(z)*1000000+Month_Q(z)*10000+Day_Q(z)*100+Hour_Q(z)
				IF (Ldate .GE. Ldate1_Cal .and. Ldate .LE. Ldate2_Cal) THEN
					IF (Qm_Cal(z)>0.0 .and. Qc_Cal(z)>0.0) THEN
						Rainfall=Rainfall + Pm_Cal(z)
						Sum1=Sum1+Qc_Cal(z)
						Sum2=Sum2+Qm_Cal(z)
					endif
				endif
			enddo
			Qc_Mean= Sum1 / Real(Nt0)
			Qm_Mean= Sum2 / Real(Nt0)
			do z=zz, zzz
				Ldate=Year_Q(z)*1000000+Month_Q(z)*10000+Day_Q(z)*100+Hour_Q(z)
				IF (Ldate .GE. Ldate1_Cal .and. Ldate .LE. Ldate2_Cal) THEN
					IF (Qm_Cal(z)>0.0 .and. Qc_Cal(z)>0.0) THEN
						Sum3=Sum3+(Qc_Cal(z)-Qm_Cal(z))**2
						Sum4=Sum4+(Qm_Cal(z)-Qm_Mean)**2
						Temp001=Log(Qc_Cal(z))
						Temp002=Log(Qm_Cal(z))
						Temp003=Log(Qm_Mean)
						Sum5=Sum5+(Temp001-Temp002)**2
						Sum6=Sum6+(Temp002-Temp003)**2
						Sum7=Sum7+(Qm_Cal(z)+Qm_Mean)*(Qc_Cal(z)-Qm_Cal(z))**2
						Sum8=Sum8+(Qm_Cal(z)+Qm_Mean)*(Qm_Cal(z)-Qm_Mean)**2
						Sum9=Sum9+(Qc_Cal(z)-Qm_Mean)**2
					endif
				endif
			enddo
			Timedif = SimPeakTime-ObsPeakTime 
			Peakdif = (Qps - Qpo) / Qpo * 100.0
			Peakratio = Qps / Qpo
			Timesteps = Nt0
			C1=Sum1/Sum2-1.0		!Model Bias
			C2=Sum9/Sum4			!Model Determination Coefficient
			C3=1.0-Sum3/Sum4		!Model Efficiency For The Time Evolution				
			C4=1.0-Sum5/Sum6		!Model Efficiency For Low Flows
			C5=1.0-Sum7/Sum8		!Model Efficiency For High Flows
			Bias= Qc_Mean - Qm_Mean
			Mse = Sum3 / Real(Nt0)		! Error Variance Or Mean Squared Error
			RMSE= Mse ** 0.5		! Root Mean Squared Error
			RMSEp=(RMSE / Qm_Mean) * 100.0
			Eventnr=Eventnr+1
			write (777,147) Eventnr,Qpo,Ly1, Lm1, Ld1, Lh1,Qps,Ly2, Lm2, Ld2, &
			Lh2,Timedif,Peakdif,Peakratio,C1,C2,C3,C4,C5,RMSEp, Qm_Mean, &
			Qc_Mean,Int(Rainfall),Int(Timesteps)
147			format (I5,1X,F10.3,2X,I4,"/",I2,"/",I2,":",I2,3X,F10.3,2X,&
I4,"/",I2,"/",I2,":",I2,3X,I8,2X,F10.2,2X,F9.4,1X,5F10.4,1X,&
F12.3,1X,2F9.3,1X,I8,1X, I9)
		endif
		If (Dt>23) THEN
			M=M+30
		ELSE
			M=M+120
		endif
	enddo
ELSE
	do While (M .LT. Nb)
		i=i+1
		Ldate=Year_Bal(i)*1000000+Month_Bal(i)*10000+Day_Bal(i)*100+Hour_Bal(i)
		Sum1=0.0
		Sum2=0.0
		Sum3=0.0
		Sum4=0.0
		Sum5=0.0
		Sum6=0.0
		Sum7=0.0
		Sum8=0.0
		Sum9=0.0
		Nt0=0
		Qpo=0.0
		Qps=0.0
		Qmax=0.0
		Rainfall=0.0
		ObsPeakTime=0
		SimPeakTime=0
		IF (Dt>23) THEN
			EndHydrograph=M+30
		ELSE
			EndHydrograph=M+120
		endif
		do K=M+1, EndHydrograph
			Ldate=Year_Bal(k)*1000000+Month_Bal(k)*10000+Day_Bal(k)*100+Hour_Bal(k)
			IF (Ldate .GE. Ldate1_Cal .and. Ldate .LE. Ldate2_Cal) THEN
				aa=aa+1
				IF (Qm_Cal(aa)>0.0) THEN
					Nt0=Nt0+1
					Qpo=Max(Qpo,Qm_Cal(aa))
					Qps=Max(Qps,Qc_Cal(aa))
				endif
			endif
		enddo
		IF (Qpo .GE. (3.0*MeanObservedFlow)) THEN
			do K=M+1, EndHydrograph
				Ldate=Year_Q(k)*1000000+Month_Q(k)*10000+Day_Q(k)*100+Hour_Q(k)
				IF (Ldate .GE. Ldate1_Cal .and. Ldate .LE. Ldate2_Cal) THEN
					bb=bb+1
					IF (Qm_Cal(bb)==Qpo) THEN
						ObsPeakTime=bb
						Ly1 = Year_Q(bb)
						Lm1 = Month_Q(bb)
						Ld1 = Day_Q(bb)
						Lh1 = Hour_Q(bb)
					endif
					IF (Qc_Cal(bb)==Qps) THEN
						SimPeakTime=bb
						Ly2 = Year_Q(bb)
						Lm2 = Month_Q(bb)
						Ld2 = Day_Q(bb)
						Lh2 = Hour_Q(bb)
					endif
				endif
			enddo
			If (Dt>23) THEN
				zz=int(ObsPeakTime-10)
				IF (zz<1) Then
					zz=1
				endif
				zzz=int(ObsPeakTime+20)
				IF (zzz> Nb) Then
					zzz=Nb
				endif
			ELSE
				zz=int(ObsPeakTime-40)
				IF (zz<1) Then
					zz=1
				endif
				zzz=int(ObsPeakTime+80)
				IF (zzz> Nb) Then
					zzz=Nb
				endif
			endif
			cc=0
			do z = zz, zzz
				Ldate=Year_Q(z)*1000000+Month_Q(z)*10000+Day_Q(z)*100+Hour_Q(z)
				IF (Ldate .GE. Ldate1_Cal .and. Ldate .LE. Ldate2_Cal) THEN
					cc=cc+1
					IF (Qm_Cal(cc)>0.0 .and. Qc_Cal(cc)>0.0) THEN
						Rainfall=Rainfall + Pm_Cal(cc)
						Sum1=Sum1+Qc_Cal(cc)
						Sum2=Sum2+Qm_Cal(cc)
					endif
				endif
			enddo
			Qc_Mean= Sum1 / Real(Nt0)
			Qm_Mean= Sum2 / Real(Nt0)
			do z=zz, zzz
				Ldate=Year_Q(z)*1000000+Month_Q(z)*10000+Day_Q(z)*100+Hour_Q(z)
				IF (Ldate .GE. Ldate1_Cal .and. Ldate .LE. Ldate2_Cal) THEN
					dd=dd+1
					IF (Qm_Cal(dd)>0.0 .and. Qc_Cal(dd)>0.0) THEN
						Sum3=Sum3+(Qc_Cal(dd)-Qm_Cal(dd))**2
						Sum4=Sum4+(Qm_Cal(dd)-Qm_Mean)**2
						Temp001=Log(Qc_Cal(dd))
						Temp002=Log(Qm_Cal(dd))
						Temp003=Log(Qm_Mean)
						Sum5=Sum5+(Temp001-Temp002)**2
						Sum6=Sum6+(Temp002-Temp003)**2
						Sum7=Sum7+(Qm_Cal(dd)+Qm_Mean)*(Qc_Cal(dd)-Qm_Cal(dd))**2
						Sum8=Sum8+(Qm_Cal(dd)+Qm_Mean)*(Qm_Cal(dd)-Qm_Mean)**2
						Sum9=Sum9+(Qc_Cal(dd)-Qm_Mean)**2
					endif
				endif
			enddo
			Timedif = SimPeakTime-ObsPeakTime 
			Peakdif = (Qps - Qpo) / Qpo * 100.0
			Peakratio = Qps / Qpo
			Timesteps = Nt0
			C1=Sum1/Sum2-1.0		!Model Bias
			C2=Sum9/Sum4			!Model Determination Coefficient
			C3=1.0-Sum3/Sum4		!Model Efficiency For The Time Evolution				
			C4=1.0-Sum5/Sum6		!Model Efficiency For Low Flows
			C5=1.0-Sum7/Sum8		!Model Efficiency For High Flows
			Bias= Qc_Mean - Qm_Mean
			Mse = Sum3 / Real(Nt0)		! Error Variance Or Mean Squared Error
			RMSE= Mse ** 0.5		! Root Mean Squared Error
			RMSEp=(RMSE / Qm_Mean) * 100.0
			Eventnr=Eventnr+1
			write (777,147) Eventnr,Qpo,Ly1, Lm1, Ld1, Lh1,Qps,Ly2, Lm2, Ld2, &
			Lh2,Timedif,Peakdif,Peakratio,C1,C2,C3,C4,C5,RMSEp, Qm_Mean, &
			Qc_Mean,Int(Rainfall),Int(Timesteps)
		endif
		If (Dt>23) THEN
			M=M+30
		ELSE
			M=M+120
		endif
	enddo
endif




call Date_And_Time(Date,Time,Zone,Values)
call Date_And_Time(Date=Date,Zone=Zone)
call Date_And_Time(Time=Time)
call Date_And_Time(Values=Values)

write (777,*) '__________________________________________________________________________________________________________________________________________________________________________________________________'
write (777,*) 'Remarks:'
If (Dt>23) THEN
	write (777,'("* Modeling window size for analyzing peak flows is:",I2, " days.")') 30
ELSE
	write (777,'("* Modeling window size for analyzing peak flows is:",I3, " hours.")') 120
endif
write (777,*)

write (777,*) '......'
write (777,*) '.....'
write (777,*) '....'
write (777,*) '...'
write (777,*) '..'
write (777,*) '.'
write (777,*) '..'
write (777,*) '...'
write (777,*) '....'
write (777,*) '.....'
write (777,*) '......'
write (777, '(A57,A8,A16,A6,A2)' ) "Program Terminated Successfully! ***** (Date (Yyyymmdd):", Date,", Time (Hhmmss):", Time,")."
close (777)

!************************************************************************!
!************************************************************************!
!************************************************************************!
!************************************************************************!
!========================================================================!
!	   Evaluate Model Performance for Validation Period
!========================================================================!
!************************************************************************!
!************************************************************************!
!************************************************************************!
!************************************************************************!
print*, char(219), ' Results for the validation period:'
write (*,*) 	
print*,  char(16), ' ..\Model\Output\Evaluation_VAL_'//TRIM(WatershedName)//'.TXT '
write (*,*) 	
write (*,*) 	
open (777, FILE=Trim(WetSpa_WrkDir)//'\Model\Output\Evaluation_VAL_'//TRIM(WatershedName)//'.TXT')
write (777,*)
write (777,*) '          ******** Comprehensive WetSpa Model Performance Evaluation for the VALIDATION period ********'
write (777,*)
write (777,101) Trim(WatershedName),Total_Area
write (777,*)
!		WetSpa global parameters & modeling timestep
write (777,*) "» WetSpa Global Model Parameter Values «"
	do i=1,n_Par
		write (777,'(A7,I3,A2,A7,A1,F12.6)') '       ', i,'» ',WGParName(i),'=',WetSpaGParVal(i)
	enddo
write (777,*) repeat("»", int(6.5*n_Par)), repeat("«", int(6.5*n_Par))
! ==========>   Initialization for Water Balance Analysis For the Calibration period
T_Pm=0.0	!total precipitation
T_IC=0.0	!total interception
T_SC=0.0	!soil moisture
T_FC=0.0	!total infiltration
T_EC=0.0	!total evapotranspiration
T_PER=0.0	!total Percolation
T_RS=0.0	!total surface runoff
T_RI=0.0	!total interflow
T_RG=0.0	!total groundwater flow
T_RC=0.0	!total runoff
T_GC=0.0	!groundwater storage
d_Pmax=0.0	!Maximum precipitation
d_Imax=0.0	!Maximum interception
d_Smax=0.0	!Maximum soil moisture
d_Fmax=0.0	!Maximum infiltration
d_Emax=0.0	!Maximum evapotranspiration
d_perMAX=0.0	!Maximum Percolation
d_RSmax=0.0	!MAXmum surface runoff
d_RImax=0.0	!MAXmum interflow
d_RGmax=0.0	!Maximum groundwater flow
d_RCmax=0.0	!Maximum runoff
d_GCmax=0.0	!Maximum groundwater storage
Qpeak=0.0	! The largest measured discharge recorded in the evaluation period
Ldate=0
Nt1=0
Nt2=0
Qm(0)=0.0
i=0
IF (Q_StartTime .LE. WB_StartTime) THEN
	do ii=1, Nq
		Pm(ii)=0.0
		Em(ii)=0.0
		Ldate=Year_Q(ii)*1000000+Month_Q(ii)*10000+Day_Q(ii)*100+Hour_Q(ii)
		IF (Ldate .GE. Ldate1_Val .and. Ldate .LE. Ldate2_Val) THEN
			i=i+1
			Qpeak=MAX(Qm_Val(i),Qpeak)
			IF ( Qm_Val(i) > 0.0 ) THEN
				Pm_Val(i) = Rain_Val(i)
				Em_Val(i) = EC_Val(i)
				T_Pm=T_Pm+Pm_Val(i)
				T_IC=T_IC+Interc_Val(i)
				T_SC=T_SC+SM_Val(i)
				T_FC=T_FC+Infil_Val(i)
				T_EC=T_EC+EC_Val(i)
				T_PER=T_PER+Perco_Val(i)
				T_RS=T_RS+RS_Val(i)
				T_RI=T_RI+RI_Val(i)
				T_RG=T_RG+RG_Val(i)
				T_RC=T_RC+RT_Val(i)
				T_GC=T_GC+Grounwater_Storage_Val(i)
				d_Pmax=MAX(d_Pmax,Pm_Val(i))
				d_Imax=MAX(d_Imax,Interc_Val(i))
				d_Smax=MAX(d_Smax,SM_Val(i))
				d_Fmax=MAX(d_Fmax,Infil_Val(i))
				d_Emax=MAX(d_Emax,EC_Val(i))
				d_perMAX=MAX(d_perMAX,Perco_Val(i))
				d_RSmax=MAX(d_RSmax,RS_Val(i))
				d_RImax=MAX(d_RImax,RI_Val(i))
				d_RGmax=MAX(d_RGmax,RG_Val(i))
				d_RCmax=MAX(d_RCmax,RT_Val(i))
				d_GCmax=MAX(d_GCmax,Grounwater_Storage_Val(i))
			endif
		endif
	enddo
ELSE
	do ii=1, Nb
		Pm(ii)=0.0
		Em(ii)=0.0
		Ldate=Year_Bal(ii)*1000000+Month_Bal(ii)*10000+Day_Bal(ii)*100+Hour_Bal(ii)
		IF (Ldate .GE. Ldate1_Val .and. Ldate .LE. Ldate2_Val) THEN
			i=i+1
			Qpeak=MAX(Qm_Val(i),Qpeak)
			IF ( Qm_Val(i) > 0.0 ) THEN
				Pm_Val(i) = Rain_Val(i)
				Em_Val(i) = EC_Val(i)
				T_Pm=T_Pm+Pm_Val(i)
				T_IC=T_IC+Interc_Val(i)
				T_SC=T_SC+SM_Val(i)
				T_FC=T_FC+Infil_Val(i)
				T_EC=T_EC+EC_Val(i)
				T_PER=T_PER+Perco_Val(i)
				T_RS=T_RS+RS_Val(i)
				T_RI=T_RI+RI_Val(i)
				T_RG=T_RG+RG_Val(i)
				T_RC=T_RC+RT_Val(i)
				T_GC=T_GC+Grounwater_Storage_Val(i)
				d_Pmax=MAX(d_Pmax,Pm_Val(i))
				d_Imax=MAX(d_Imax,Interc_Val(i))
				d_Smax=MAX(d_Smax,SM_Val(i))
				d_Fmax=MAX(d_Fmax,Infil_Val(i))
				d_Emax=MAX(d_Emax,EC_Val(i))
				d_perMAX=MAX(d_perMAX,Perco_Val(i))
				d_RSmax=MAX(d_RSmax,RS_Val(i))
				d_RImax=MAX(d_RImax,RI_Val(i))
				d_RGmax=MAX(d_RGmax,RG_Val(i))
				d_RCmax=MAX(d_RCmax,RT_Val(i))
				d_GCmax=MAX(d_GCmax,Grounwater_Storage_Val(i))
			endif
		endif
	enddo
endif
!                  	Analysis Of Measured Data
!========================================================================!
write (777,*) "Period of missing discharge data in the VALIDATION period"
T_Pm=0.0	!total rainfall
T_Em=0.0	!total pet
T_Qm=0.0	!total discharge
Pmax=0.0	!Maximum rainfall
Emax=0.0	!Maximum pet
Qmax=0.0	!MAXmum discharge
Nt0=0
i=0
IF (Q_StartTime .LE. WB_StartTime) THEN
	do ii=1, Nq
		Ldate=Year_Q(ii)*1000000+Month_Q(ii)*10000+Day_Q(ii)*100+Hour_Q(ii)
		IF (ii==1) THEN
			wm_d1=Day_Q(ii)
			wm_m1=Month_Q(ii)
			wm_y1=Year_Q(ii)
			wm_h1=Hour_Q(ii)
		ELSEIF (Ldate==Ldate1_Cal) THEN
			wm_d2=Day_Q(ii-1)
			wm_m2=Month_Q(ii-1)
			wm_y2=Year_Q(ii-1)
			wm_h2=Hour_Q(ii-1)
		ELSEIF (Ldate==Ldate1_Val) THEN
			my1=ly1
			mm1=Lm1
			md1=Ld1
			mh1=lh1
		endif
		IF (Ldate .GE. Ldate1_Val .AND. Ldate .LE. Ldate2_Val) THEN
			i=i+1
			IF (Qm_Val(i)>0.0) THEN	!missing discharge data
				Nt0=Nt0+1
				Pmax=MAX(Pmax,Pm_Val(i))						
				Emax=MAX(Emax,Em_Val(i))
				Qmax=MAX(Qmax,Qm_Val(i))
				IF (Qm_Val(i-1)<=0.0 .and. i>1) THEN
					my2=Year_Val_Q(i-1)
					mm2=Month_Val_Q(i-1)
					md2=Day_Val_Q(i-1)
					mh2=Hour_Val_Q(i-1)
					DateValue = Year_Val_Q(i-1)*1000000+Month_Val_Q(i-1)*10000+Day_Val_Q(i-1)*100+Hour_Val_Q(i-1)*1
					IF (DateValue .GE. Ldate1_Val .AND. DateValue .LE. Ldate2_Val) THEN
						write (777,107) md1,mm1,my1,mh1,md2,mm2,my2,mh2
					endif
				endif
				T_Pm=T_Pm+Pm_Val(i)
				T_Em=T_Em+Em_Val(i)
				T_Qm=T_Qm+Qm_Val(i)
			ELSE
				IF (Qm_Val(i-1)>0.0) THEN
					my1=Year_Val_Q(i)
					mm1=Month_Val_Q(i)
					md1=Day_Val_Q(i)
					mh1=Hour_Val_Q(i)
				endif
			endif
		endif
	enddo
ELSE
	do ii=1, Nb
		Ldate=Year_Bal(ii)*1000000+Month_Bal(ii)*10000+Day_Bal(ii)*100+Hour_Bal(ii)
		IF (ii==1) THEN
			wm_d1=Day_Bal(ii)
			wm_m1=Month_Bal(ii)
			wm_y1=Year_Bal(ii)
			wm_h1=Hour_Bal(ii)
		ELSEIF (Ldate==Ldate1_Cal) THEN
			wm_d2=Day_Bal(ii-1)
			wm_m2=Month_Bal(ii-1)
			wm_y2=Year_Bal(ii-1)
			wm_h2=Hour_Bal(ii-1)
		ELSEIF (Ldate==Ldate1_Val) THEN
			my1=ly1
			mm1=Lm1
			md1=Ld1
			mh1=lh1
		endif
		IF (Ldate .GE. Ldate1_Val .AND. Ldate .LE. Ldate2_Val) THEN
			i=i+1
			IF (Qm_Val(i)>0.0) THEN	!missing discharge data
				Nt0=Nt0+1
				Pmax=MAX(Pmax,Pm_Val(i))						
				Emax=MAX(Emax,Em_Val(i))
				Qmax=MAX(Qmax,Qm_Val(i))
				IF (Qm_Val(i-1)<=0.0 .and. i>1) THEN
					my2=Year_Val_Q(i-1)
					mm2=Month_Val_Q(i-1)
					md2=Day_Val_Q(i-1)
					mh2=Hour_Val_Q(i-1)
					DateValue = Year_Val_Q(i-1)*1000000+Month_Val_Q(i-1)*10000+Day_Val_Q(i-1)*100+Hour_Val_Q(i-1)*1
					IF (DateValue .GE. Ldate1_Val .AND. DateValue .LE. Ldate2_Val) THEN
						write (777,107) md1,mm1,my1,mh1,md2,mm2,my2,mh2
					endif
				endif
				T_Pm=T_Pm+Pm_Val(i)
				T_Em=T_Em+Em_Val(i)
				T_Qm=T_Qm+Qm_Val(i)
			ELSE
				IF (Qm_Val(i-1)>0.0) THEN
					my1=Year_Val_Q(i)
					mm1=Month_Val_Q(i)
					md1=Day_Val_Q(i)
					mh1=Hour_Val_Q(i)
				endif
			endif
		endif
	enddo
endif
write (777,*)

If ((Nt-Nt0)==0) THEN 
	write (777,*)
	write (777,*) " 		No missing Data!"
	write (777,*)
endif
write (777,106) wm_d1,wm_m1,wm_y1,wm_h1,wm_d2,wm_m2,wm_y2,wm_h2
write (777,*)
write (777,*) "Period of simulation in CALIBRATION period:"
write (777,107) Cal_Ld1,Cal_Lm1,Cal_ly1,Cal_lh1,Cal_Ld2,Cal_lm2,Cal_ly2,Cal_lh2
write (777,*)
! ============> Period of simulation in VALIDATION period
IF (Q_StartTime .LE. WB_StartTime) THEN
	do i=1, Nq
		Ldate=Year_Q(i)*1000000+Month_Q(i)*10000+Day_Q(i)*100+Hour_Q(i)
		IF (Ldate .GE. Ldate1_Val .AND. Ldate .LE. Ldate2_Val) THEN
			IF (Ldate==Ldate1_Val) THEN
				Ld1=Day_Q(i)
				Lm1=Month_Q(i)
				ly1=Year_Q(i)
				lh1=Hour_Q(i)
			endif
			IF (Ldate==Ldate2_Val) THEN
				Ld2=Day_Q(i)
				lm2=Month_Q(i)
				ly2=Year_Q(i)
				lh2=Hour_Q(i)
			endif
		endif
	enddo
ELSE
	do i=1, Nb
		Ldate=Year_Bal(i)*1000000+Month_Bal(i)*10000+Day_Bal(i)*100+Hour_Bal(i)
		IF (Ldate .GE. Ldate1_Val .AND. Ldate .LE. Ldate2_Val) THEN
			IF (Ldate==Ldate1_Val) THEN
				Ld1=Day_Bal(i)
				Lm1=Month_Bal(i)
				ly1=Year_Bal(i)
				lh1=Hour_Bal(i)
			endif
			IF (Ldate==Ldate2_Val) THEN
				Ld2=Day_Bal(i)
				lm2=Month_Bal(i)
				ly2=Year_Bal(i)
				lh2=Hour_Bal(i)
			endif
		endif
	enddo
endif	

write (777,*) "Period of simulation in VALIDATION period:"
write (777,107) Ld1,Lm1,ly1,lh1,Ld2,lm2,ly2,lh2
write (777,*) repeat("=", 11*n_Par)
em_perc=T_Em/T_Pm*100.0		!pet Percentage of P
pm_mean=T_Pm/Nt0		!mean precipitation
em_mean=T_Em/Nt0		!mean pet
Qm_mean=T_Qm/Nt0
T_Qmh=T_Qm/Total_Area/1000.0*3600.0*dt
qmh_perc=T_Qmh/T_Pm*100.0					!dischage Percentage of p	
qmh_mean=Qm_mean/Total_Area/1000.0*3600.0*dt	!mean discharge
qmh_MAX=Qmax/Total_Area/1000.0*3600.0*dt		!Maximum discharge in mm
write (777,*) "Measured precipitation, evaporation and discharge"
write (777,*) "                  P(mm)        Em(mm)        Qm(mm)      Qm(m3/s)"
write (777,220) T_Pm,T_Em,T_Qmh,T_Qm
write (777,230) em_perc,qmh_perc
write (777,240) pm_mean,em_mean,qmh_mean,Qm_mean
write (777,250) Pmax,Emax,qmh_MAX,Qmax
write (777,*) repeat("=", 11*n_Par)

!     		Water Balance Analysis for model simulation
!========================================================================!
delta_s=SM(Nt2)-SM(Nt1)				!soil moisture difference
delta_g=Grounwater_Storage(Nt2)-Grounwater_Storage(Nt1)	!groundwater storage difference
perc_ic=T_IC/T_Pm*100.0				!Percentage of interception
perc_sc=delta_s/T_Pm*100.0			!Percentage of moisture difference
perc_fc=T_FC/T_Pm*100.0				!Percentage of infiltration
perc_ec=T_EC/T_Pm*100.0				!Percentage of evaprotranspiration
perc_per=T_PER/T_Pm*100.0			!Percentage of Percolation
perc_rs=T_RS/T_Pm*100.0				!Percentage of surface runoff
perc_ri=T_RI/T_Pm*100.0				!Percentage of interflow
perc_rg=T_RG/T_Pm*100.0				!Percentage of groundwater flow
perc_rc=T_RC/T_Pm*100.0				!Percentage of runoff
perc_gc=delta_g/T_Pm*100.0			!Percentage of groundwater storage
av_pm=T_Pm/Nt0					!average precipitation
av_ic=T_IC/Nt0					!average interception
av_sc=T_SC/Nt0					!average soil moisture
av_fc=T_FC/Nt0					!average infiltration
av_ec=T_EC/Nt0					!average evapotranspiration
av_per=T_PER/Nt0				!average precolation
av_rs=T_RS/Nt0					!average surface runoff
av_ri=T_RI/Nt0					!average interflow
av_rg=T_RG/Nt0					!average groundwater flow
av_rc=T_RC/Nt0					!average runoff
av_gc=T_GC/Nt0					!average groundwater storage

write (777,*) "Calculated water balance during the simulation period"
write (777,108) "P(mm)     I(mm)   SD(mm)   F(mm)    E(mm)  PERC(mm)   SR(mm)   IR(mm)   GR(mm)   R(mm)    GD(mm)          "

write (777,109) T_Pm,T_IC,delta_s,T_FC,T_EC,T_PER,T_RS,T_RI,T_RG,T_RC,delta_g
write (777,110) perc_ic,perc_sc,perc_fc,perc_ec,perc_per,perc_rs,perc_ri,perc_rg,perc_rc,perc_gc
write (777,111) av_pm,av_ic,av_sc,av_fc,av_ec,av_per,av_rs,av_ri,av_rg,av_rc,av_gc
write (777,112) d_Pmax,d_Imax,d_Smax,d_Fmax,d_Emax,d_perMAX,d_RSmax,d_RImax,d_RGmax,d_RCmax,d_GCmax
write (777,*)
write (777,113) "{P: total precipitation; I: total interception; SD: soil moisture difference; F: total infiltration"
write (777,113) "E: total evapotranspiration; Perc: total Percolation; SR: total surface runoff; IR: total interflow" 
write (777,114)"GR: total groundwater flow; R: total runoff; GD: groundwater storage difference}"

!     			Model evaluation
!========================================================================!
sum1=0.0
sum2=0.0
sum3=0.0
sum4=0.0
sum5=0.0
sum6=0.0
sum7=0.0
sum8=0.0
sum9=0.0
i=0
IF (Q_StartTime .LE. WB_StartTime) THEN
	do ii=1, Nq
		Ldate=Year_Q(ii)*1000000+Month_Q(ii)*10000+Day_Q(ii)*100+Hour_Q(ii)
		IF (Ldate .GE. Ldate1_Val .AND. Ldate .LE. Ldate2_Val) THEN
			i=i+1
			IF (Qm_Val(i)>0.0 .and. Qc_Val(i)>0.0) THEN
				sum1=sum1+Qc_Val(i)
				sum2=sum2+Qm_Val(i)
				sum3=sum3+(Qc_Val(i)-Qm_Val(i))**2
				sum4=sum4+(Qm_Val(i)-Qm_mean)**2
				sum5=sum5+(LOG(Qc_Val(i))-LOG(Qm_Val(i)))**2
				sum6=sum6+(LOG(Qm_Val(i))-LOG(Qm_mean))**2
				sum7=sum7+(Qm_Val(i)+Qm_mean)*(Qc_Val(i)-Qm_Val(i))**2
				sum8=sum8+(Qm_Val(i)+Qm_mean)*(Qm_Val(i)-Qm_mean)**2
				sum9=sum9+(Qc_Val(i)-Qm_mean)**2
			endif
		endif
	enddo
ELSE
	do ii=1, Nb
		Ldate=Year_Bal(ii)*1000000+Month_Bal(ii)*10000+Day_Bal(ii)*100+Hour_Bal(ii)
		IF (Ldate .GE. Ldate1_Val .AND. Ldate .LE. Ldate2_Val) THEN
			i=i+1
			IF (Qm_Val(i)>0.0 .and. Qc_Val(i)>0.0) THEN
				sum1=sum1+Qc_Val(i)
				sum2=sum2+Qm_Val(i)
				sum3=sum3+(Qc_Val(i)-Qm_Val(i))**2
				sum4=sum4+(Qm_Val(i)-Qm_mean)**2
				sum5=sum5+(LOG(Qc_Val(i))-LOG(Qm_Val(i)))**2
				sum6=sum6+(LOG(Qm_Val(i))-LOG(Qm_mean))**2
				sum7=sum7+(Qm_Val(i)+Qm_mean)*(Qc_Val(i)-Qm_Val(i))**2
				sum8=sum8+(Qm_Val(i)+Qm_mean)*(Qm_Val(i)-Qm_mean)**2
				sum9=sum9+(Qc_Val(i)-Qm_mean)**2
			endif
		endif
	enddo
endif

c1=sum1/sum2-1.0	!model bias
c2=sum9/sum4		!model deterMINation coefficieNt
c3=1.0-sum3/sum4	!model efficiency for the time evolution				
c4=1.0-sum5/sum6	!model efficiency for low flows
c5=1.0-sum7/sum8	!model efficiency for high flows
Qc_mean= sum1 / REAL(Nt0)
Qm_mean= sum2 / REAL(Nt0)
Bias= Qc_mean - Qm_mean
Mqs = Qc_mean*1.0
Mqo = Qm_mean*1.0
MSE = sum3 / REAL(Nt0)		! Error Variance or Mean Squared Error
RMSE= MSE ** 0.5		! Root Mean Squared Error
RMSEp=(RMSE / Qm_mean) * 100.0

YY=0.0
XX=0.0
XY=0.0
XiX=0.0
YiY=0.0
ABS_Error=0.0
sum10=0.0
sum11=0.0

i=0
IF (Q_StartTime .LE. WB_StartTime) THEN
	do ii=1, Nq
		Ldate=Year_Q(ii)*1000000+Month_Q(ii)*10000+Day_Q(ii)*100+Hour_Q(ii)
		IF (Ldate .GE. Ldate1_Val .and. Ldate .LE. Ldate2_Val) THEN
			i=i+1
			IF (Qm_Val(i)>0.0) THEN
				YY=YY+ (Qc_Val(i)**2)	! Qc * Qc
				XX=XX+ (Qm_Val(i)**2)	! Qm * Qm	
				XY=XY+ (Qc_Val(i)*Qm_Val(i))	! Qc * Qm
				XiX=XiX + (Qm_Val(i)- Qm_mean)**2
				YiY=YiY + (Qc_Val(i)- Qc_mean)**2
				ABS_Error= (ABS_Error+ ABS(Qc_Val(i)-Qm_Val(i)))*1.0
				Qc_mmh(i)= (Qc_Val(i) *3.6) / Total_Area
				Qm_mmh(i)= (Qm_Val(i) *3.6) / Total_Area
				sum10=sum10 + (Qc_mmh(i) -Qm_mmh(i))**2.0
				sum11=sum11+Qm_mmh(i)
			endif	
		endif
	enddo
ELSE
	do ii=1, Nb
		Ldate=Year_Bal(ii)*1000000+Month_Bal(ii)*10000+Day_Bal(ii)*100+Hour_Bal(ii)
		IF (Ldate .GE. Ldate1_Val .and. Ldate .LE. Ldate2_Val) THEN
			i=i+1
			IF (Qm_Val(i)>0.0) THEN
				YY=YY+ (Qc_Val(i)**2)	! Qc * Qc
				XX=XX+ (Qm_Val(i)**2)	! Qm * Qm	
				XY=XY+ (Qc_Val(i)*Qm_Val(i))	! Qc * Qm
				XiX=XiX + (Qm_Val(i)- Qm_mean)**2
				YiY=YiY + (Qc_Val(i)- Qc_mean)**2
				ABS_Error= (ABS_Error+ ABS(Qc_Val(i)-Qm_Val(i)))*1.0
				Qc_mmh(i)= (Qc_Val(i) *3.6) / Total_Area
				Qm_mmh(i)= (Qm_Val(i) *3.6) / Total_Area
				sum10=sum10 + (Qc_mmh(i) -Qm_mmh(i))**2.0
				sum11=sum11+Qm_mmh(i)
			endif	
		endif
	enddo
endif
! ======> !Correlation Co-efficieNt calculation
!Correlation(r) = N*XY - (X)(Y) / SqRT([N*X**2 - (X)**2][NY2 - (Y)**2])
Correl1=(Nt0*XY)
Correl2=(sum1*sum2)
Correl_up=Correl1 - Correl2
Correl3=(Nt0*XX-sum2**2.0)
Correl4=(Nt0*YY-sum1**2.0)
Correl5=Correl3*Correl4
Correl_Down=Correl5**0.5
Correl=Correl_up/Correl_Down
! ======> Error Variance or Mean Squared Error in mm/h	
MSE_mmh = sum10 / REAL(Nt0)				
RMSE_mmh= MSE_mmh ** 0.5				
Qm_mean_mmh= sum11 / Nt0
RMSEp_mmh=(RMSE_mmh / Qm_mean_mmh) * 100.0
! ======> Modified Correlation Co-efficieNt
Qc_STDEV=sqRT(YiY/Nt0)
Qm_STDEV=sqRT(XiX/Nt0)
MAX_stdev=MAX(Qc_STDEV, Qm_STDEV)*1.0
MIN_stdev=MIN(Qc_STDEV, Qm_STDEV)*1.0
M_Correl= Correl * (MIN_stdev / MAX_stdev)*1.0
MAE= ABS_Error / REAL(Nt0)
RMAE= (MAE / Qm_mean) * 100.0
Variance= MSE - (Bias**2.0)
Forecast_Efficiency=1- (MSE/Variance)
MeanObservedFlow = Qm_mean * 1.0
write (777,*) '____________________________________________________________________________________________________________________'

write (777,*) "G)	Model evaluation (excluding the period of missing discharge)"
write (777,*)''
write (777,115) Qm_mean
write (777,116) Qc_mean
write (777,117) Qm_STDEV
write (777,118) Qc_STDEV
write (777,119) MAE, RMAE
write (777,120) Variance
write (777,121) Forecast_Efficiency
write (777,122) MSE
write (777,*)
write (777,123) RMSE , RMSEp
write (777,124) RMSE_mmh
write (777,125) Correl
write (777,126) M_Correl
write (777,127) Bias, (c1 * 100.0)
write (777,128) c2
write (777,129) c3
write (777,130) c4
write (777,131) c5
write (777,*)
write (777,*) '____________________________________________________________________________________________________________________'
write (777,*) "                        Model performance results in brief for the validation period"
write (777,*)
write (777,*) "     Bias (%)     RMSE(mm/h)   RMSE (%)     Nash(%)    Nash-LF(%)   Nash-HF(%)     Rmod(%)   Runoff_m(%)  Runoff_c(%)"
write (777,132) c1*100.0,RMSE_mmh,RMSEp,c3*100.0,c4*100.0,c5*100.0,M_Correl*100.0,qmh_perc,perc_rc
write (777,*) 
write (777,134) ((c3+M_Correl+(1-ABS(c1)))/3.0) * 100.0
write (777,*) '____________________________________________________________________________________________________________________'
write (777,*)
write (777,*)
write (777,*) "                                 Yearly model performance evaluation"
write (777,*) '____________________________________________________________________________________________________________________'
write (777,*)
write (777,135) "Year      Bias      MDC*      Nash    Nash-LF   Nash-HF  RMSE(%)    Qo_ave   Qs_ave   QMAX  Rainfall(mm)  Case"

do j=ly1, ly2
        sum1=0.0
        sum2=0.0
        sum3=0.0
        sum4=0.0
        sum5=0.0
        sum6=0.0
        sum7=0.0
        sum8=0.0
	sum9=0.0
	Nt0=0
	QMAX=0.0
	rainfall=0.0
	i=0
	IF (Q_StartTime .LE. WB_StartTime) THEN
		do ii=1, Nq
			Ldate=Year_Q(ii)*1000000+Month_Q(ii)*10000+Day_Q(ii)*100+Hour_Q(ii)
			IF (Ldate .GE. Ldate1_Val .and. Ldate .LE. Ldate2_Val) THEN
				i=i+1
				IF (Year_Val_Q(i) .EQ. j) THEN
					IF (Qm_Val(i)>0.0) THEN
						Nt0=Nt0+1
						sum1=sum1+Qc_Val(i)
						sum2=sum2+Qm_Val(i)
						rainfall=rainfall + Pm_Val(i)
						Qmax=MAX(Qmax,Qm_Val(i))
					endif
				endif
			endif
		enddo
		Qc_mean= sum1 / REAL(Nt0)
		Qm_mean= sum2 / REAL(Nt0)
		sum1=0.0
		sum2=0.0
		Nt0=0
	ELSE
		do ii=1, Nb
			Ldate=Year_Bal(ii)*1000000+Month_Bal(ii)*10000+Day_Bal(ii)*100+Hour_Bal(ii)
			IF (Ldate .GE. Ldate1_Val .and. Ldate .LE. Ldate2_Val) THEN
				i=i+1
				IF (Year_Val_Q(i) .EQ. j) THEN
					IF (Qm_Val(i)>0.0) THEN
						Nt0=Nt0+1
						sum1=sum1+Qc_Val(i)
						sum2=sum2+Qm_Val(i)
						rainfall=rainfall + Pm_Val(i)
						Qmax=MAX(Qmax,Qm_Val(i))
					endif
				endif
			endif
		enddo
		Qc_mean= sum1 / REAL(Nt0)
		Qm_mean= sum2 / REAL(Nt0)
	endif
	sum1=0.0
	sum2=0.0
	Nt0=0
	i=0
	IF (Q_StartTime .LE. WB_StartTime) THEN
		do ii=1, Nq
			Ldate=Year_Q(ii)*1000000+Month_Q(ii)*10000+Day_Q(ii)*100+Hour_Q(ii)
			IF (Ldate .GE. Ldate1_Val .and. Ldate .LE. Ldate2_Val) THEN
				i=i+1
				IF (Year_Val_Q(i) .EQ. j) THEN
					IF (Qm_Val(i)>0.0 .AND. Qc_Val(i)>0.0) THEN
						Nt0=Nt0+1
						sum1=sum1+Qc_Val(i)
						sum2=sum2+Qm_Val(i)
						sum3=sum3+(Qc_Val(i)-Qm_Val(i))**2
						sum4=sum4+(Qm_Val(i)-Qm_mean)**2
						sum5=sum5+(LOG(Qc_Val(i))-LOG(Qm_Val(i)))**2
						sum6=sum6+(LOG(Qm_Val(i))-LOG(Qm_mean))**2
						sum7=sum7+(Qm_Val(i)+Qm_mean)*(Qc_Val(i)-Qm_Val(i))**2
						sum8=sum8+(Qm_Val(i)+Qm_mean)*(Qm_Val(i)-Qm_mean)**2
						sum9=sum9+(Qc_Val(i)-Qm_mean)**2
					endif
				endif			
			endif
        	enddo
		Timesteps = Nt0
		c1=sum1/sum2-1.0		!model bias
		c2=sum9/sum4			!model deterMINation coefficieNt
		c3=1.0-sum3/sum4		!model efficiency for the time evolution				
		c4=1.0-sum5/sum6		!model efficiency for low flows
		c5=1.0-sum7/sum8		!model efficiency for high flows
		Qc_mean= sum1 / REAL(Nt0)
		Qm_mean= sum2 / REAL(Nt0)
		Bias= Qc_mean - Qm_mean
		MSE = sum3 / REAL(Nt0)		! Error Variance or Mean Squared Error
		RMSE= MSE ** 0.5		! Root Mean Squared Error
		RMSEp=(RMSE / Qm_mean) * 100.0
		write (777,136) j,c1, c2,c3,c4,c5,RMSEp, Qm_mean, Qc_mean,QMAX, INT(rainfall),INT(Timesteps)
	ELSE
		do ii=1, Nb
			Ldate=Year_Bal(ii)*1000000+Month_Bal(ii)*10000+Day_Bal(ii)*100+Hour_Bal(ii)
			IF (Ldate .GE. Ldate1_Val .and. Ldate .LE. Ldate2_Val) THEN
				i=i+1
				IF (Year_Val_Q(i) .EQ. j) THEN
					IF (Qm_Val(i)>0.0 .AND. Qc_Val(i)>0.0) THEN
						Nt0=Nt0+1
						sum1=sum1+Qc_Val(i)
						sum2=sum2+Qm_Val(i)
						sum3=sum3+(Qc_Val(i)-Qm_Val(i))**2
						sum4=sum4+(Qm_Val(i)-Qm_mean)**2
						sum5=sum5+(LOG(Qc_Val(i))-LOG(Qm_Val(i)))**2
						sum6=sum6+(LOG(Qm_Val(i))-LOG(Qm_mean))**2
						sum7=sum7+(Qm_Val(i)+Qm_mean)*(Qc_Val(i)-Qm_Val(i))**2
						sum8=sum8+(Qm_Val(i)+Qm_mean)*(Qm_Val(i)-Qm_mean)**2
						sum9=sum9+(Qc_Val(i)-Qm_mean)**2
					endif
				endif			
			endif
        	enddo
		Timesteps = Nt0
		c1=sum1/sum2-1.0		!model bias
		c2=sum9/sum4			!model deterMINation coefficieNt
		c3=1.0-sum3/sum4		!model efficiency for the time evolution				
		c4=1.0-sum5/sum6		!model efficiency for low flows
		c5=1.0-sum7/sum8		!model efficiency for high flows
		Qc_mean= sum1 / REAL(Nt0)
		Qm_mean= sum2 / REAL(Nt0)
		Bias= Qc_mean - Qm_mean
		MSE = sum3 / REAL(Nt0)		! Error Variance or Mean Squared Error
		RMSE= MSE ** 0.5		! Root Mean Squared Error
		RMSEp=(RMSE / Qm_mean) * 100.0
		write (777,136) j,c1, c2,c3,c4,c5,RMSEp, Qm_mean, Qc_mean,QMAX, INT(rainfall),INT(Timesteps)

	endif
enddo
write (777,*) "*: Model Determination Coefficient"
write (777,*)
write (777,*)
write (777,*) "                                 Monthly model performance evaluation"
write (777,*) '____________________________________________________________________________________________________________________'
write (777,*)
write (777,*) "Month     Bias       MDC      Nash    Nash-LF   Nash-HF  RMSE(%)    Qo_ave   Qs_ave   QMAX  Rainfall(mm)  Case"
do j=1, 12
        sum1=0.0
        sum2=0.0
        sum3=0.0
        sum4=0.0
        sum5=0.0
        sum6=0.0
        sum7=0.0
        sum8=0.0
	sum9=0.0
	Nt0=0
	QMAX=0.0
	rainfall=0.0
 	i=0
	IF (Q_StartTime .LE. WB_StartTime) THEN
		do ii=1, Nq
			Ldate=Year_Q(ii)*1000000+Month_Q(ii)*10000+Day_Q(ii)*100+Hour_Q(ii)
			IF (Ldate .GE. Ldate1_Val .and. Ldate .LE. Ldate2_Val) THEN
				i=i+1
				IF (Month_Val_Q(i) .EQ. j) THEN
					IF (Qm_Val(i)>0.0 .AND. Qc_Val(i)>0.0) THEN
						Nt0=Nt0+1
						sum1=sum1+Qc_Val(i)
						sum2=sum2+Qm_Val(i)
						rainfall=rainfall + Pm_Val(i)
						Qmax=MAX(Qmax,Qm_Val(i))
					endif
				endif
			endif
		enddo
		Qc_mean= sum1 / REAL(Nt0)
		Qm_mean= sum2 / REAL(Nt0)
	ELSE
		do ii=1, Nb
			Ldate=Year_Bal(ii)*1000000+Month_Bal(ii)*10000+Day_Bal(ii)*100+Hour_Bal(ii)
			IF (Ldate .GE. Ldate1_Val .and. Ldate .LE. Ldate2_Val) THEN
				i=i+1
				IF (Month_Val_Q(i) .EQ. j) THEN
					IF (Qm_Val(i)>0.0 .AND. Qc_Val(i)>0.0) THEN
						Nt0=Nt0+1
						sum1=sum1+Qc_Val(i)
						sum2=sum2+Qm_Val(i)
						rainfall=rainfall + Pm_Val(i)
						Qmax=MAX(Qmax,Qm_Val(i))
					endif
				endif
			endif
		enddo
		Qc_mean= sum1 / REAL(Nt0)
		Qm_mean= sum2 / REAL(Nt0)
	endif
	sum1=0.0
	sum2=0.0
	Nt0=0
 	i=0
	IF (Q_StartTime .LE. WB_StartTime) THEN
		do ii=1, Nq
			Ldate=Year_Q(ii)*1000000+Month_Q(ii)*10000+Day_Q(ii)*100+Hour_Q(ii)
			IF (Ldate .GE. Ldate1_Val .and. Ldate .LE. Ldate2_Val) THEN
				i=i+1
				IF (Month_Val_Q(i) .EQ. j) THEN
					IF (Qm_Val(i)>0.0 .AND. Qc_Val(i)>0.0) THEN
						Nt0=Nt0+1
						sum1=sum1+Qc_Val(i)
						sum2=sum2+Qm_Val(i)
						sum3=sum3+(Qc_Val(i)-Qm_Val(i))**2
						sum4=sum4+(Qm_Val(i)-Qm_mean)**2
						sum5=sum5+(LOG(Qc_Val(i))-LOG(Qm_Val(i)))**2
						sum6=sum6+(LOG(Qm_Val(i))-LOG(Qm_mean))**2
						sum7=sum7+(Qm_Val(i)+Qm_mean)*(Qc_Val(i)-Qm_Val(i))**2
						sum8=sum8+(Qm_Val(i)+Qm_mean)*(Qm_Val(i)-Qm_mean)**2
						sum9=sum9+(Qc_Val(i)-Qm_mean)**2
					endif
				endif
			endif
		enddo
		Timesteps = Nt0
		c1=sum1/sum2-1.0				!model bias
		c2=sum9/sum4				!model deterMINation coefficieNt
		c3=1.0-sum3/sum4				!model efficiency for the time evolution				
		c4=1.0-sum5/sum6				!model efficiency for low flows
		c5=1.0-sum7/sum8				!model efficiency for high flows
		Qc_mean= sum1 / REAL(Nt0)
		Qm_mean= sum2 / REAL(Nt0)
		Bias= Qc_mean - Qm_mean
		MSE = sum3 / REAL(Nt0)					! Error Variance or Mean Squared Error
		RMSE= MSE ** 0.5					! Root Mean Squared Error
		RMSEp=(RMSE / Qm_mean) * 100.0
		write (777,136) j,c1, c2,c3,c4,c5,RMSEp, Qm_mean, Qc_mean,QMAX, INT(rainfall),INT(Timesteps)
	ELSE
		do ii=1, Nb
			Ldate=Year_Bal(ii)*1000000+Month_Bal(ii)*10000+Day_Bal(ii)*100+Hour_Bal(ii)
			IF (Ldate .GE. Ldate1_Val .and. Ldate .LE. Ldate2_Val) THEN
				i=i+1
				IF (Month_Val_Q(i) .EQ. j) THEN
					IF (Qm_Val(i)>0.0 .AND. Qc_Val(i)>0.0) THEN
						Nt0=Nt0+1
						sum1=sum1+Qc_Val(i)
						sum2=sum2+Qm_Val(i)
						sum3=sum3+(Qc_Val(i)-Qm_Val(i))**2
						sum4=sum4+(Qm_Val(i)-Qm_mean)**2
						sum5=sum5+(LOG(Qc_Val(i))-LOG(Qm_Val(i)))**2
						sum6=sum6+(LOG(Qm_Val(i))-LOG(Qm_mean))**2
						sum7=sum7+(Qm_Val(i)+Qm_mean)*(Qc_Val(i)-Qm_Val(i))**2
						sum8=sum8+(Qm_Val(i)+Qm_mean)*(Qm_Val(i)-Qm_mean)**2
						sum9=sum9+(Qc_Val(i)-Qm_mean)**2
					endif
				endif
			endif
		enddo
		Timesteps = Nt0
		c1=sum1/sum2-1.0		!model bias
		c2=sum9/sum4			!model deterMINation coefficieNt
		c3=1.0-sum3/sum4		!model efficiency for the time evolution				
		c4=1.0-sum5/sum6		!model efficiency for low flows
		c5=1.0-sum7/sum8		!model efficiency for high flows
		Qc_mean= sum1 / REAL(Nt0)
		Qm_mean= sum2 / REAL(Nt0)
		Bias= Qc_mean - Qm_mean
		MSE = sum3 / REAL(Nt0)		! Error Variance or Mean Squared Error
		RMSE= MSE ** 0.5		! Root Mean Squared Error
		RMSEp=(RMSE / Qm_mean) * 100.0
		write (777,136) j,c1, c2,c3,c4,c5,RMSEp, Qm_mean, Qc_mean,QMAX, INT(rainfall),INT(Timesteps)
	endif
enddo
write (777,*)
write (777,*)
!*************************************************************************************
write (777,*) "                                 Statistics for 10 flow Intervals"
write (777,*) '____________________________________________________________________________________________________________________'
write (777,*)
write (777,*) "Flow Intervals    Bias       MDC      Nash    Nash-LF   Nash-HF RMSE(%)    Qo_ave   Qs_ave   QMAX  Rainfall(mm)  Case"

Intervals = INT(Qpeak/Qm_mean)
If (Intervals > 10) THEN
	Intervals = 10
endif
Inter_value = Qpeak / Intervals
do j=1, Intervals
        sum1=0.0
        sum2=0.0
        sum3=0.0
        sum4=0.0
        sum5=0.0
        sum6=0.0
        sum7=0.0
        sum8=0.0
	sum9=0.0
	Nt0=0
	QMAX=0.0
	rainfall=0.0
	m=j
	Inter1 = Inter_value * (m-1)
	IF (M==10) THEN
		Inter2 = Inter_Value * M +1.0
	ELSE
		Inter2 = Inter_value * m
	endif
	i=0
	IF (Q_StartTime .LE. WB_StartTime) THEN
		do ii=1, Nq
			Ldate=Year_Q(ii)*1000000+Month_Q(ii)*10000+Day_Q(ii)*100+Hour_Q(ii)
			IF (Ldate .GE. Ldate1_Val .and. Ldate .LE. Ldate2_Val) THEN
				i=i+1
				IF (Qm_Val(i) > Inter1 .And. Qm_Val(i) .LE. Inter2 .And. Qc_Val(i) > 0.0) THEN
					Nt0=Nt0+1
					Sum1=Sum1+Qc_Val(i)
					Sum2=Sum2+Qm_Val(i)
					Rainfall=Rainfall + Pm_Val(i)
					Qmax=Max(Qmax,Qm_Val(i))
				endif
			endif
		enddo
		Qc_Mean= Sum1 / Real(Nt0)
		Qm_Mean= Sum2 / Real(Nt0)
	ELSE
		do ii=1, Nb
			Ldate=Year_Bal(ii)*1000000+Month_Bal(ii)*10000+Day_Bal(ii)*100+Hour_Bal(ii)
			IF (Ldate .GE. Ldate1_Val .and. Ldate .LE. Ldate2_Val) THEN
				i=i+1
				IF (Qm_Val(i) > Inter1 .And. Qm_Val(i) .LE. Inter2 .And. Qc_Val(i) > 0.0) THEN
					Nt0=Nt0+1
					sum1=sum1+Qc_Val(i)
					sum2=sum2+Qm_Val(i)
					Rainfall=Rainfall + Pm_Val(i)
					Qmax=Max(Qmax,Qm_Val(i))
				endif
			endif
		enddo
		Qc_Mean= Sum1 / Real(Nt0)
		Qm_Mean= Sum2 / Real(Nt0)
	endif	
	Sum1=0.0
	Sum2=0.0
	Nt0=0
	i=0
	IF (Q_StartTime .LE. WB_StartTime) THEN
		do ii=1, Nq
			Ldate=Year_Q(ii)*1000000+Month_Q(ii)*10000+Day_Q(ii)*100+Hour_Q(ii)
			IF (Ldate .GE. Ldate1_Val .and. Ldate .LE. Ldate2_Val) THEN
				i=i+1
				IF (Qm_Val(i) > Inter1 .And. Qm_Val(i) .LE. Inter2 .And. Qc_Val(i) > 0.0) THEN
					Nt0=Nt0+1
					Sum1=Sum1+Qc_Val(i)
					Sum2=Sum2+Qm_Val(i)
					Sum3=Sum3+(Qc_Val(i)-Qm_Val(i))**2
					Sum4=Sum4+(Qm_Val(i)-Qm_Mean)**2
					Sum5=Sum5+(Log(Qc_Val(i))-Log(Qm_Val(i)))**2
					Sum6=Sum6+(Log(Qm_Val(i))-Log(Qm_Mean))**2
					Sum7=Sum7+(Qm_Val(i)+Qm_Mean)*(Qc_Val(i)-Qm_Val(i))**2
					Sum8=Sum8+(Qm_Val(i)+Qm_Mean)*(Qm_Val(i)-Qm_Mean)**2
					Sum9=Sum9+(Qc_Val(i)-Qm_Mean)**2
				endif
			endif
		enddo
	ELSE
		do ii=1, Nb
			Ldate=Year_Bal(ii)*1000000+Month_Bal(ii)*10000+Day_Bal(ii)*100+Hour_Bal(ii)
			IF (Ldate .GE. Ldate1_Val .and. Ldate .LE. Ldate2_Val) THEN
				i=i+1
				IF (Qm_Val(i) > Inter1 .And. Qm_Val(i) .LE. Inter2 .And. Qc_Val(i) > 0.0) THEN
					Nt0=Nt0+1
					sum1=sum1+Qc_Val(i)
					sum2=sum2+Qm_Val(i)
					Sum3=Sum3+(Qc_Val(i)-Qm_Val(i))**2
					Sum4=Sum4+(Qm_Val(i)-Qm_Mean)**2
					Sum5=Sum5+(Log(Qc_Val(i))-Log(Qm_Val(i)))**2
					Sum6=Sum6+(Log(Qm_Val(i))-Log(Qm_Mean))**2
					Sum7=Sum7+(Qm_Val(i)+Qm_Mean)*(Qc_Val(i)-Qm_Val(i))**2
					Sum8=Sum8+(Qm_Val(i)+Qm_Mean)*(Qm_Val(i)-Qm_Mean)**2
					Sum9=Sum9+(Qc_Val(i)-Qm_Mean)**2
				endif
			endif
		enddo
	endif
	Timesteps = Nt0
	IF (Timesteps<3) THEN 
		GOTO 1390
	endif
	C1=Sum1/Sum2-1.0		!Model Bias
	C2=Sum9/Sum4			!Model Determination Coefficient
	C3=1.0-Sum3/Sum4		!Model Efficiency For The Time Evolution				
	C4=1.0-Sum5/Sum6		!Model Efficiency For Low Flows
	C5=1.0-Sum7/Sum8		!Model Efficiency For High Flows
	Qc_Mean= Sum1 / Real(Nt0)
	Qm_Mean= Sum2 / Real(Nt0)
	Bias= Qc_Mean - Qm_Mean
	Mse = Sum3 / Real(Nt0)		! Error Variance Or Mean Squared Error
	RMSE= Mse ** 0.5		! Root Mean Squared Error
	RMSEp=(RMSE / Qm_Mean) * 100.0

	IF ( Abs(C1)>10.0 .Or. Abs(C2)>10.0 .Or. Abs(C3)>10.0 .Or. Abs(C4)>10.0 .Or. Abs(C5)>10.0) THEN 
		write (777,137) Int(Inter1),Int(Inter2),C1, C2,C3,C4,C5,RMSEp, Qm_Mean, Qc_Mean,Qmax, Int(Rainfall),Int(Timesteps)
	ELSE
		write (777,138) Int(Inter1),Int(Inter2),C1, C2,C3,C4,C5,RMSEp, Qm_Mean, Qc_Mean,Qmax, Int(Rainfall),Int(Timesteps)
	endif
enddo
1390 Continue
write (777,*)
write (777,*)
!*************************************************************************************
write (777,*) "                         The Statistics For Flows Greater Than Given Values"
write (777,*) '____________________________________________________________________________________________________________________'
write (777,*)
write (777,141) "Condition    Bias       Mdc      Nash    Nash-Lf   Nash-Hf  RMSE(%)    Qo_Ave   Qs_Ave   Qmax  Rainfall(Mm)  Case"
141   format (A113)

Flowcondition(1) = 0.001
Flowcondition(2) = 2.0
Flowcondition(3) = 5.0
Flowcondition(4) = 10.0
Flowcondition(5) = 20.0
Flowcondition(6) = 50.0
Flowcondition(7) = 100.0
Flowcondition(8) = 200.0
Flowcondition(9) = 300.0
Flowcondition(10) = 500.0
do J=1, 10
        Sum1=0.0
        Sum2=0.0
        Sum3=0.0
        Sum4=0.0
        Sum5=0.0
        Sum6=0.0
        Sum7=0.0
        Sum8=0.0
	Sum9=0.0
	Nt0=0
	Qmax=0.0
	Rainfall=0.0
	i=0
	IF (Q_StartTime .LE. WB_StartTime) THEN
		do ii=1, Nq
			Ldate=Year_Q(ii)*1000000+Month_Q(ii)*10000+Day_Q(ii)*100+Hour_Q(ii)
			IF (Ldate .GE. Ldate1_Val .and. Ldate .LE. Ldate2_Val) THEN
				i=i+1
				IF (Qm_Val(i) > Flowcondition(J)) THEN
					Nt0=Nt0+1
					Sum1=Sum1+Qc_Val(i)
					Sum2=Sum2+Qm_Val(i)
					Rainfall=Rainfall + Pm_Val(i)
					Qmax=Max(Qmax,Qm_Val(i))
				endif
			endif
		enddo
		Qc_Mean= Sum1 / Real(Nt0)
		Qm_Mean= Sum2 / Real(Nt0)
	ELSE
		do ii=1, Nb
			Ldate=Year_Bal(ii)*1000000+Month_Bal(ii)*10000+Day_Bal(ii)*100+Hour_Bal(ii)
			IF (Ldate .GE. Ldate1_Val .and. Ldate .LE. Ldate2_Val) THEN
				i=i+1
				IF (Qm_Val(i) > Flowcondition(J)) THEN
					Nt0=Nt0+1
					sum1=sum1+Qc_Val(i)
					sum2=sum2+Qm_Val(i)
					Rainfall=Rainfall + Pm_Val(i)
					Qmax=Max(Qmax,Qm_Val(i))
				endif
			endif
		enddo
		Qc_Mean= Sum1 / Real(Nt0)
		Qm_Mean= Sum2 / Real(Nt0)
	endif
	Sum1=0.0
	Sum2=0.0
	Nt0=0
	i=0
 	IF (Q_StartTime .LE. WB_StartTime) THEN
 		do ii=1, Nq
 			Ldate=Year_Q(ii)*1000000+Month_Q(ii)*10000+Day_Q(ii)*100+Hour_Q(ii)
 			IF (Ldate .GE. Ldate1_Val .and. Ldate .LE. Ldate2_Val) THEN
 				i=i+1
 				IF (Qm_Val(i) > Flowcondition(J)) THEN
 					Nt0=Nt0+1
 					Sum1=Sum1+Qc_Val(i)
 					Sum2=Sum2+Qm_Val(i)
					Sum3=Sum3+(Qc_Val(i)-Qm_Val(i))**2
					Sum4=Sum4+(Qm_Val(i)-Qm_Mean)**2
					Sum5=Sum5+(Log(Qc_Val(i))-Log(Qm_Val(i)))**2
					Sum6=Sum6+(Log(Qm_Val(i))-Log(Qm_Mean))**2
					Sum7=Sum7+(Qm_Val(i)+Qm_Mean)*(Qc_Val(i)-Qm_Val(i))**2
					Sum8=Sum8+(Qm_Val(i)+Qm_Mean)*(Qm_Val(i)-Qm_Mean)**2
					Sum9=Sum9+(Qc_Val(i)-Qm_Mean)**2
				endif
			endif
		enddo
	ELSE
		do ii=1, Nb
			Ldate=Year_Bal(ii)*1000000+Month_Bal(ii)*10000+Day_Bal(ii)*100+Hour_Bal(ii)
			IF (Ldate .GE. Ldate1_Val .and. Ldate .LE. Ldate2_Val) THEN
				i=i+1
				IF (Qm_Val(i) > Flowcondition(J)) THEN
					Nt0=Nt0+1
					sum1=sum1+Qc_Val(i)
					sum2=sum2+Qm_Val(i)
					Sum3=Sum3+(Qc_Val(i)-Qm_Val(i))**2
					Sum4=Sum4+(Qm_Val(i)-Qm_Mean)**2
					Sum5=Sum5+(Log(Qc_Val(i))-Log(Qm_Val(i)))**2
					Sum6=Sum6+(Log(Qm_Val(i))-Log(Qm_Mean))**2
					Sum7=Sum7+(Qm_Val(i)+Qm_Mean)*(Qc_Val(i)-Qm_Val(i))**2
					Sum8=Sum8+(Qm_Val(i)+Qm_Mean)*(Qm_Val(i)-Qm_Mean)**2
					Sum9=Sum9+(Qc_Val(i)-Qm_Mean)**2
				endif
			endif
		enddo
	endif
	IF (Nt0 .LE. 3) THEN
		write (777,142) Int(Flowcondition(J))
		GOTO 1430
	endif
	Timesteps = Nt0
	C1=Sum1/Sum2-1.0				!Model Bias
	C2=Sum9/Sum4				    !Model Determination Coefficient
	C3=1.0-Sum3/Sum4				!Model Efficiency For The Time Evolution				
	C4=1.0-Sum5/Sum6				!Model Efficiency For Low Flows
	C5=1.0-Sum7/Sum8				!Model Efficiency For High Flows
	Bias= Qc_Mean - Qm_Mean
	Mse = Sum3 / Real(Nt0)			! Error Variance Or Mean Squared Error
	RMSE= Mse ** 0.5				! Root Mean Squared Error
	RMSEp=(RMSE / Qm_Mean) * 100.0
	write (777,145) Int(Flowcondition(J)),C1, C2,C3,C4,C5,RMSEp, Qm_Mean, Qc_Mean,Qmax, Int(Rainfall),Int(Timesteps)
1430 	Continue
enddo
write (777,*)
write (777,*)
!*************************************************************************************
write (777,'("Hydrograph analysis for the peaks larger than 3 times mean flow discharge (i.e., >",F7.2," m³/s.)")') 3.0*MeanObservedFlow
write (777,*) '__________________________________________________________________________________________________________________________________________________________________________________________________'
write (777,146) "Event   Observed       Date        Simulated       Date       Timedif(Hr) Peakdif(%) Peakratio    Bias      Mdc      Nash      Nash-Lf   Nash-Hf      RMSE(%)    Qo_Ave   Qs_Ave Rainfall(Mm)  Case"

Eventnr = 0
M=0
i=0
aa=0
bb=0
cc=0
dd=0
ee=0
ff=0
gg=0
hh=0
ii=0
EndHydrograph=0

do i=1, N_VAL
	Sum1=0.0
	Sum2=0.0
	Sum3=0.0
	Sum4=0.0
	Sum5=0.0
	Sum6=0.0
	Sum7=0.0
	Sum8=0.0
	Sum9=0.0
	Nt0=0
	Qpo=0.0
	Qps=0.0
	Qmax=0.0
	Rainfall=0.0
	ObsPeakTime=0
	SimPeakTime=0
	IF (Dt>23) THEN
		EndHydrograph=M+30
		IF (EndHydrograph >= N_VAL) THEN
			GOTO 170
		endif
	ELSE
		EndHydrograph=M+120
		IF (EndHydrograph >= N_VAL) THEN
			GOTO 170
		endif
	endif

	do K=M+1, EndHydrograph
		IF (Qm_Val(k)>0.0) THEN
			Qpo=Max(Qpo,Qm_Val(k))
			Qps=Max(Qps,Qc_Val(k))
		endif
	enddo
	IF (Qpo .GE. (3*MeanObservedFlow)) THEN
		do K=M+1, EndHydrograph
			IF (Qm_Val(K)==Qpo) THEN
				ObsPeakTime=K
				Ly1 = Year_Val_Q(K)
				Lm1 = Month_Val_Q(K)
				Ld1 = Day_Val_Q(K)
				Lh1 = Hour_Val_Q(K)
			endif
			IF (Qc_Val(K)==Qps) THEN
				SimPeakTime=K
				Ly2 = Year_Val_Q(K)
				Lm2 = Month_Val_Q(K)
				Ld2 = Day_Val_Q(K)
				Lh2 = Hour_Val_Q(K)
			endif
		enddo
		IF (Dt>23) THEN
			zz=int(ObsPeakTime-10)
			IF (zz<1) Then
				zz=1
			endif
			zzz=int(ObsPeakTime+20)
			IF (zzz> N_VAL) Then
				zzz=N_VAL
			endif
		ELSE
			zz=int(ObsPeakTime-40)
			IF (zz<1) Then
				zz=1
			endif
			zzz=int(ObsPeakTime+80)
			IF (zzz> N_VAL) Then
				zzz=N_VAL
			endif
		endif
		do z = zz, zzz
			IF (Qm_Val(z)>0.0 .and. Qc_Val(z)>0.0) THEN
				Nt0=Nt0+1
				Rainfall=Rainfall + Pm_Val(z)
				Sum1=Sum1+Qc_Val(z)
				Sum2=Sum2+Qm_Val(z)
			endif
		enddo
		Qc_Mean= Sum1 / Real(Nt0)
		Qm_Mean= Sum2 / Real(Nt0)
		do z=zz, zzz
			IF (Qm_Val(z)>0.0 .and. Qc_Val(z)>0.0) THEN
				Sum3=Sum3+(Qc_Val(z)-Qm_Val(z))**2
				Sum4=Sum4+(Qm_Val(z)-Qm_Mean)**2
				Temp001=Log(Qc_Val(z))
				Temp002=Log(Qm_Val(z))
				Temp003=Log(Qm_Mean)
				Sum5=Sum5+(Temp001-Temp002)**2
				Sum6=Sum6+(Temp002-Temp003)**2
				Sum7=Sum7+(Qm_Val(z)+Qm_Mean)*(Qc_Val(z)-Qm_Val(z))**2
				Sum8=Sum8+(Qm_Val(z)+Qm_Mean)*(Qm_Val(z)-Qm_Mean)**2
				Sum9=Sum9+(Qc_Val(z)-Qm_Mean)**2
			endif
		enddo
		Timedif = SimPeakTime-ObsPeakTime 
		Peakdif = (Qps - Qpo) / Qpo * 100.0
		Peakratio = Qps / Qpo
		Timesteps = Nt0
		C1=Sum1/Sum2-1.0		!Model Bias
		C2=Sum9/Sum4			!Model Determination Coefficient
		C3=1.0-Sum3/Sum4		!Model Efficiency For The Time Evolution				
		C4=1.0-Sum5/Sum6		!Model Efficiency For Low Flows
		C5=1.0-Sum7/Sum8		!Model Efficiency For High Flows
		Bias= Qc_Mean - Qm_Mean
		Mse = Sum3 / Real(Nt0)		! Error Variance Or Mean Squared Error
		RMSE= Mse ** 0.5		! Root Mean Squared Error
		RMSEp=(RMSE / Qm_Mean) * 100.0
		Eventnr=Eventnr+1
		write (777,147) Eventnr,Qpo,Ly1, Lm1, Ld1, Lh1,Qps,Ly2, Lm2, Ld2, &
		Lh2,Timedif,Peakdif,Peakratio,C1,C2,C3,C4,C5,RMSEp, Qm_Mean, &
		Qc_Mean,Int(Rainfall),Int(Timesteps)
	endif
	IF (Dt>23) THEN
		M=M+30
	ELSE
		M=M+120
	endif
170		Continue
enddo

call Date_And_Time(Date,Time,Zone,Values)
call Date_And_Time(Date=Date,Zone=Zone)
call Date_And_Time(Time=Time)
call Date_And_Time(Values=Values)

write (777,*) '__________________________________________________________________________________________________________________________________________________________________________________________________'
write (777,*) 'Remarks:'
If (Dt>23) THEN
	write (777,'("* Modeling window size for analyzing peak flows is:",I2, " days.")') 30
ELSE
	write (777,'("* Modeling window size for analyzing peak flows is:",I3, " hours.")') 120
endif
write (777,*)

write (777,*) '......'
write (777,*) '.....'
write (777,*) '....'
write (777,*) '...'
write (777,*) '..'
write (777,*) '.'
write (777,*) '..'
write (777,*) '...'
write (777,*) '....'
write (777,*) '.....'
write (777,*) '......'
write (777, '(A57,A8,A16,A6,A2)' ) "Program Terminated Successfully! ***** (Date (Yyyymmdd):", Date,", Time (Hhmmss):", Time,")."

close (777)

DEALLOCATE (Watershed,Rain,Pm,Em,Qc,Qm,rs,ri,rg,rt,Grounwater_Storage,Interc,sm,Infil,EC,Perco,Qc_mmh,Qm_mmh)
print '("Program terminated successfully (on ",I4,"/",I2.2,"/",I2.2," at ",I2.2,":",I2.2,":",I2.2,").")',&
Values(1),Values(2),Values(3),Values(5),Values(6),Values(7)
write (*,*) 

print*, Char(7)
print*, Char(7)

End