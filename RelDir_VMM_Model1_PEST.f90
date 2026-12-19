PROGRAM RelDir_VMM_Model1_PEST
Implicit None
	!		WetSpa Extension, Semi-distributed model on small subcatchment scale
	!		input files
	!		from subdirectory ..\..\model\input\       
	!	1. P.txt, rainfall series
	!	2. pet.txt, potential evapotranspiration series
	!	3. Input.txt, input lumped parameters
	!		from subdirectory ..\..\model\output\
	!	4. Mean.txt, mean parameters of each subWatershed
	!	5. UH_Sub_h.txt, IUH to the Watershed outlet from each subWatershed
	!	6. UH_Sub_s.txt, IUH of each subWatershed
	!	7. UH_River.txt, IUH of main rivers
	!		from subdirectory ..\..\arcviewl\ascii\
	!	8. Watershed.asc, definition of subWatershed
	!		output files (stored in the subdirectory ..\..\model\output\)
	!	1. q_tot.txt, predicted Watershed outflow hydrograph
	!	2. Q_SUB.txt, predicted subWatershed outflow hydrograph
	!	3. balace.txt, water balance for the simulation period

	integer*8	:: Ldate,Ldate1_Cal,Ldate2_Cal, Ldate1_Val,Ldate2_Val	! start and end of calibration and validation periods
integer 	::	i,j,k,l,m,n,nr,nu,np,NSIZE,NQ_SUB,lchoice,NRows,NCols,max_uh,&
nSubs,toks,Exit,nr_Items,n_Par
integer, parameter	::	dp=kind(0.0d0)
INTEGER*4 TODAY(3), NOW(3)
INTEGER, allocatable :: Thiessen_P_Stations(:,:), Watershed(:,:),cols(:)
INTEGER 	:: ModelCalls_nr,nRPT,Nr_WetSpa_Par
INTEGER		:: Len_CWD,Len_WetSpa,Length,ntokens
 INTEGER,DIMENSION(8):: VALUES

real(dp)	:: start, finish

 CHARACTER(len=512) 	:: CWD,WetSpa_WrkDir,MetaData_M2,Mean_Spatial_Parameters,&
Mean_aerial_Precipitation,IUH_Subbasin_h,filename
 CHARACTER(len=*), PARAMETER :: fmt_huge='999999'
 CHARACTER (LEN=13)	:: HELP
 CHARACTER (len=512):: WatershedName,Model_Execuables
 CHARACTER (len=512)	:: Mean_Execuable,IUH_Execuable,Model1_Execuable,&
Model2_Execuable, Evalu_Execuable,Thiessen_Execuable
 CHARACTER(8)		:: DATE,Date_Value,Dummy
 CHARACTER(6)		:: TIME
 CHARACTER(5)		:: ZONE
 CHARACTER(4)		:: CHARACTER_Year
 CHARACTER(2)		:: CHARACTER_Month,CHARACTER_Day
 CHARACTER(1000)	:: Line
 CHARACTER*1		:: Karakter(0:10000)
logical :: exist,IsThere,simperiod_exist
! ------------------------------------------------------------------------------------
! ------------------------------------------------------------------------------------
! ------------------------------------------------------------------------------------
!Call Execute_Command_Line ("CLS")
CALL date_and_time(date,time,zone,values)
CALL date_and_time(DATE=date,ZONE=zone)
CALL date_and_time(TIME=time)
CALL date_and_time(VALUES=values)

CALL CPU_TIME(start)

CALL GETCWD(CWD)
Len_CWD=Len(Trim(CWD))
Len_WetSpa=Len_CWD-13
WetSpa_WrkDir=CWD(1:Len_WetSpa)

nRPT=78

!"»»»»»»»»»»»»»»»»»»»»»»»»»»»»»»»»»»»» WetSpa Global Model Parameter Values ««««««««««««««««««««««««««««««««««««««««"
Write (*,*) 	
Write (*,*) 	
Write (*,*) 	
10 Continue
Print *, Repeat(char(219), 78)
Print *
	Print '(25x,A)', 'WetSpa Model application'
	Print *
	Print '(20x,A)',' Modeling mode: semi-distributed'	
	Print *
Print *, Repeat(char(219), 78)

CALL ModelCALLs(ModelCalls_nr,WetSpa_WrkDir)
inquire (file=Trim(WetSpa_WrkDir)//'\Model\Input\SimInfo.txt',&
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
Write (*,*) 	
Write(*, '(" applying to the catchment: ",A)') Trim(WatershedName)	! Progress bar  1
Print *
If (Lchoice==1) then
	Print*, "Semi-Distributed modelling choice: Subbasin ->  Basin Outlet"
Elseif (Lchoice==2) then
	Print*, "Semi-Distributed modelling choice: Subbasin ->  Main River  ->  Basin Outlet"
else
	Print*, "Distributed modelling choice is assumed: Subbasin ->  Basin Outlet"
	Lchoice=1
endif

Mean_Spatial_Parameters=TRIM(WetSpa_WrkDir)//'\Model\Output\Mean_SP.txt'
Inquire(FILE=TRIM(Mean_Spatial_Parameters), EXIST=IsThere) 
IF(IsThere) then 
	Open (10,FILE=TRIM(Mean_Spatial_Parameters),STATUS='old')
ELSE 
	Write (*,*)
	Write (*,*)
	Write (*,*) Repeat(char(31),78)
	Write (*,*)	
	Write(*,'(2A)') Char(219),' Mean_SP.txt does NOT exist in the directory of OUTPUT files!.' 
	Print*,' The model first runs '//TRIM(Mean_Execuable)//' from the Program folder.'
	Print*,
	Print*,' '//TRIM(Mean_Execuable)//' is running...'
	Print*,
	Print*
	Print*
	Call Execute_Command_Line (Mean_Execuable, wait=.true.)
	Write (*,*) Repeat(char(30),78)
	Open (10,FILE=TRIM(Mean_Spatial_Parameters),STATUS='old')
ENDIF

Mean_aerial_Precipitation=TRIM(WetSpa_WrkDir)//'\Model\Output\Subbasin_P.txt'
Inquire(FILE=TRIM(Mean_aerial_Precipitation), EXIST=IsThere) 
IF(IsThere) then 
	Open (20,FILE=TRIM(Mean_aerial_Precipitation),STATUS='old')
ELSE 
	Write (*,*)
	Write (*,*)
	Write (*,*) Repeat(char(31),78)
	Write (*,*)	
	Write(*,'(A)') 'Subbasin_P.txt does NOT exist in the directory of OUTPUT files!.' 
	Print*,' The model first runs '//TRIM(Thiessen_Execuable)//' from the Program folder.'
	Print*,
	Print*,' '//TRIM(Thiessen_Execuable)//' is running...'
	Print*,
	Call Execute_Command_Line (Thiessen_Execuable, wait=.true.)
	Write (*,*) Repeat(char(30),78)
	Open (20,FILE=TRIM(Mean_aerial_Precipitation),STATUS='old')
	CLOSE(101)
ENDIF

IUH_Subbasin_h=TRIM(WetSpa_WrkDir)//'\Model\Output\UH_Sub_h.txt'
Inquire(FILE=TRIM(IUH_Subbasin_h), EXIST=IsThere) 
IF(IsThere) then 
	Open (30,FILE=TRIM(IUH_Subbasin_h),STATUS='old')
ELSE 
	Write (*,*)
	Write (*,*)
	Write (*,*) Repeat(char(31),78)
	Write (*,*)	
	Write(*,'(A)') 'IUH files do NOT exist in the directory of OUTPUT files!.' 
	Print*,' The model first runs '//TRIM(IUH_Execuable)//' from the Program folder.'
	Print*,
	Print*,' '//TRIM(IUH_Execuable)//' is running...'
	Print*,
	Call Execute_Command_Line (IUH_Execuable, wait=.true.)
	Write (*,*) Repeat(char(30),78)
	Open (30,FILE=TRIM(IUH_Subbasin_h),STATUS='old')
ENDIF
!Do i=1,255
!	Write (*,'(i0,a,1x)',advance='no') i,char(i)
!enddo
!****************************************************************************
nSubs=0			!number of subcatchment
Do
	READ (10,*,END=100)
	nSubs=nSubs+1
ENDDO
100	nSubs=nSubs-1
CLOSE (10)

!****************************************************************************
Nr=0	! Nr=length of rainfall series
Do
	READ (20,*,END=200)
	Nr=Nr+1
ENDDO
200	Nr=Nr-1
CLOSE (20)

!****************************************************************************
! reading maximum length of subbasin's IUH in hours
NU=0
READ (30,*)
DO
	READ (30,*,END=300) help,MAX_UH
	NU=max(NU,MAX_UH)
ENDDO
300	CONTINUE
CLOSE (30)

!****************************************************************************
Open (40, FILE=Trim(WetSpa_WrkDir)//'\arcview\ascii\Watershed.asc',STATUS='old')
Open (45, FILE=Trim(WetSpa_WrkDir)//'\arcview\ascii\Thiessen_P.asc',STATUS='old')
READ (40,*) help, NCols								!number of columns
READ (40,*) help, NRows	

!number of rows
DO i=1,2
	READ (40,*)
ENDDO
READ (40,*) help, NSIZE								!cell size

!number of precipitation stations from Thiessen_P.asc
READ (40,*)
DO i=1,6
	READ (45,*)
ENDDO

ALLOCATE (Watershed(NRows, NCols))
ALLOCATE (Thiessen_P_Stations(NRows, NCols))
np=0
DO i=1, NRows
	READ (40,*) (Watershed(i,k),k=1, NCols)
	Read (45,*) (Thiessen_P_Stations(i,k),k=1, NCols)
	DO j=1,NCols
		IF (Watershed(i,j)>0) then
			np=MAX(np,Thiessen_P_Stations(i,j))
		ENDIF
	END DO
END DO
deallocate (Thiessen_P_Stations, Watershed)
CLOSE (40)
CLOSE (45)
!****************************************************************************
!Print*, 'Number of sub-watersheds for discharge output'
Open (50, FILE=Trim(WetSpa_WrkDir)//'\model\input\Input.txt',STATUS='old')
DO i=1,4
	READ (50,*)
ENDDO
READ (50,*) help, NQ_SUB !number of sub-watersheds for discharge output
Rewind(50)
!****************************************************************************
! obtaining number of parameters from the file input.txt 
DO i=1,3
	READ (50,'(a)') Line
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
CLOSE (50)

!****************************************************************************
 CALL SEMIMODEL(start, finish, nSubs,nr,nu,np,NSIZE,NQ_SUB,lchoice,NRows,&
 NCols,WetSpa_WrkDir,ModelCalls_nr,Ldate1_Cal,Ldate2_Cal, Ldate1_Val,&
 Ldate2_Val,WatershedName,n_Par)

End program

!========================================================================!
SUBROUTINE SEMIMODEL(start, finish, nSubs,nr,nu,np,NSIZE,NQ_SUB,lchoice,&
 NRows,NCols,WetSpa_WrkDir,ModelCalls_nr,Ldate1_Cal,Ldate2_Cal,&
 Ldate1_Val,Ldate2_Val,WatershedName,n_Par)
 implicit doubleprecision (a-h, o-z)
!        subroutine semimodel(NCols,NRows,nSubs,nr,nu,np,ne,ntm,NSIZE,NQ_SUB,lchoice)
!		Semi-distributed model on small subcatchment scale
integer, parameter	::	dp=kind(0.0d0)
integer 	::	i,j,k,nr,nu,np,NSIZE,NQ_SUB,lchoice,NRows,NCols,nd0
integer*8	:: Ldate,Ldate1_Cal,Ldate2_Cal, Ldate1_Val,Ldate2_Val
real(dp)	:: Ki					!interflow scaling factor
real(dp)	:: Kg,GWS_Exp					!groundwater flow recession coefficient
real(dp)	:: K_SS					!intial soil moisture vs field capacity
real(dp)	:: K_EP					!plant coefficient
real(dp)	:: g0					!initial groundwater storage
real(dp)	:: G_Max					!maximum groundwater storage
real(dp)	:: K_SNOW,K_RAIN				!temperature and rainfall coefficient for snow melt
real(dp)	:: K_RUN					!rainfall intensity adjusting coefficient for runoff coefficient	 
real(dp)	:: P_MAX					!maximum rainfall intensity used for calculating runoff coefficient
real(dp)	:: T0					!temperature shreshold for calculating snowmelt
real(dp)	:: RunTime					!Run Time in second
real(dp)	:: C_Max					!maximum amount of interception
real(dp)	:: C_Min					!minimum amount of interception
real(dp)	:: p(nr,np)!,pet(nr,ne),t(nr,ntm)		!rainfall, potential evapotranspiration and teperature
real(dp)	:: elevation(nSubs)!,eleva_t(ntm)		!mean elevation & elevation of the temperature station
real(dp)	:: Runoff_Co(nSubs),Slope_Sub(nSubs)		!potential runoff coefficient and slope
real(dp)	:: conductivity(nSubs),Porosity(nSubs)	!conductivity and Porosity
real(dp)	:: FieldCap(nSubs),poreindex(nSubs)	!field capacity and pore distribution index
real(dp)	:: wilting(nSubs),residual(nSubs)		!wilting point and residual moisture
real(dp)	:: INTERC_MAX(nSubs),INTERC_MIN(nSubs)	!maximum and minimum interception capacity
real(dp)	:: depression(nSubs),rootdepth(nSubs)	!depression capacity and root depth
real(dp)	:: IMP(nSubs),area_sub(nSubs)		!percentage of impervious area and subarea
real(dp)	:: uh(nSubs,0:nu),UH_River(nSubs,0:nu)	!IUH of subWatershed and river
real(dp)	:: qs(nr),qi(nr),qg(nr)			!overland flow, interflow and groundwater flow
real(dp)	:: qs_sub(nr),qi_sub(nr),qg_sub(nr)	!qs, qi and qg of subWatershed
real(dp)	:: qsr_sub(nr),qir_sub(nr)			!qs and qi of main river
real(dp)	:: rain(nr),interc(nr),temp(nr)		!Watershed average rainfall, interception and temperature
real(dp)	:: ss(nr),infil(nr)			!Watershed soil moisture and infiltration
real(dp)	:: et(nr),perco(nr)			!Watershed evapotranspiration and percolation
real(dp)	:: rs(nr),ri(nr)				!Watershed surface runoff and interflow
real(dp)	:: rg(nr),gt(nr),Qm(nr)				!Watershed groundwater flow and storage
real(dp)	:: Q_SUB(NQ_SUB,nr)			!discharge at subWatershed outlet
real(dp)	:: mon(12),nd(nr)				!month and date of the year
real(dp)	:: WEIGHT(nSubs)				!WEIGHT of each subWatershed
real(dp)	:: Kg_Sub(nSubs),Ki_Sub(nSubs)			!interflow factor and baseflow recession coefficient
real(dp)	:: P_sub(nr,nSubs), PET_SUB(nr,nSubs),TEMP_SUB(nr,nSubs)	!, cell(nSubs)
real(dp)	:: InitialMoisture(NCols),Watershed1(NCols),meanMoisture(nSubs)
real(dp)	:: Q_tot,Hour_Quarter(nr),Pi
real(dp)	:: SUM_Sqrd_Residuals_Cal,SUM_Sqrd_Residuals_Val,&
SUM_Sqrd_Residuals_tot,temp0,temp1,temp2
Real(dp)	:: WetSpaGParVal(n_Par) !WetSpa Global Parameter Values 
INTEGER :: no_sub(nSubs)			!number of subWatersheds for discharge output
INTEGER :: uh_max(nSubs),uh_min(nSubs)		!start and end time of IUH
INTEGER :: uhr_max(nSubs),uhr_min(nSubs)	!start and end time of IUH river
INTEGER :: year(nr),month(nr),day(nr),hour(nr),WatershedNr
INTEGER			:: Len_CWD,Len_WetSpa,n_Par,ModelCalls_nr
CHARACTER(len=512) 	:: CWD,WetSpa_WrkDir,Mean_aerial_Precipitation,Mean_aerial_PEvapotranspiration,&
Mean_aerial_Temprature,Mean_Spatial_Parameters
CHARACTER(len=512) 	:: IUH_Cell_H,IUH_Sub_H,IUH_Watershed_H,IUH_Cell_s,IUH_SUB_s,IUH_River_H,Title
CHARACTER(len=13) help,Date_Value
CHARACTER(len=7), PARAMETER :: fmt_huge='999999'
CHARACTER(len=10)	:: WGParName(n_Par) 	!WetSpa Global Parameter names 
CHARACTER (len=120)	:: WatershedName
CHARACTER(4)		:: CHARACTER_Year,CHARACTER_ModelCalls_nr
CHARACTER(2)		:: CHARACTER_Month,CHARACTER_Day
CHARACTER(8)		:: DATE
CHARACTER(6)		:: TIME		!																	|
CHARACTER(5)		:: ZONE,CHARACTER_HHQQ		!													|
INTEGER			:: VALUES(8),Response,GnuPlot,PEST_report,Residuals,Title_Length,Cal_Method	!		|
INTEGER*8		:: DATE_TIME,Cal_Date1,Cal_Date2,Val_Date1,Val_Date2 !								|
logical :: exist !																					|
DATA (mon(i),i=1,12)/31,28,31,30,31,30,31,31,30,31,30,31/ !											|
CALL date_and_time(date,time,zone,values)	!														|
!___________________________________________________________________________________________________|
Open (10,FILE=Trim(WetSpa_WrkDir)//'\model\input\Input.txt',STATUS='old')
READ (10,*)
READ (10,*) Dt	! Modeling time step
READ (10,*)(WGParName(i),i=1,n_Par)
READ (10,*) (WetSpaGParVal(j),j=1,n_Par)

IF (n_Par==1) THEN
	Ki=WetSpaGParVal(1)
ELSEIF (n_Par<=2) THEN
	Ki=WetSpaGParVal(1)
	Kg=WetSpaGParVal(2)
ELSEIF (n_Par<=3) THEN
	Ki=WetSpaGParVal(1)
	Kg=WetSpaGParVal(2)
	K_SS=WetSpaGParVal(3)
ELSEIF (n_Par<=4) THEN
	Ki=WetSpaGParVal(1)
	Kg=WetSpaGParVal(2)
	K_SS=WetSpaGParVal(3)
	K_EP=WetSpaGParVal(4)
ELSEIF (n_Par<=5) THEN
	Ki=WetSpaGParVal(1)
	Kg=WetSpaGParVal(2)
	K_SS=WetSpaGParVal(3)
	K_EP=WetSpaGParVal(4)
	g0=WetSpaGParVal(5)
ELSEIF (n_Par<=6) THEN
	Ki=WetSpaGParVal(1)
	Kg=WetSpaGParVal(2)
	K_SS=WetSpaGParVal(3)
	K_EP=WetSpaGParVal(4)
	g0=WetSpaGParVal(5)
	G_Max=WetSpaGParVal(6)
ELSEIF (n_Par<=7) THEN
	Ki=WetSpaGParVal(1)
	Kg=WetSpaGParVal(2)
	K_SS=WetSpaGParVal(3)
	K_EP=WetSpaGParVal(4)
	g0=WetSpaGParVal(5)
	G_Max=WetSpaGParVal(6)
	T0=WetSpaGParVal(7)
ELSEIF (n_Par<=8) THEN
	Ki=WetSpaGParVal(1)
	Kg=WetSpaGParVal(2)
	K_SS=WetSpaGParVal(3)
	K_EP=WetSpaGParVal(4)
	g0=WetSpaGParVal(5)
	G_Max=WetSpaGParVal(6)
	T0=WetSpaGParVal(7)
	K_SNOW=WetSpaGParVal(8)
ELSEIF (n_Par<=9) THEN
	Ki=WetSpaGParVal(1)
	Kg=WetSpaGParVal(2)
	K_SS=WetSpaGParVal(3)
	K_EP=WetSpaGParVal(4)
	g0=WetSpaGParVal(5)
	G_Max=WetSpaGParVal(6)
	T0=WetSpaGParVal(7)
	K_SNOW=WetSpaGParVal(8)
	K_RAIN=WetSpaGParVal(9)
ELSEIF (n_Par<=10) THEN
	Ki=WetSpaGParVal(1)
	Kg=WetSpaGParVal(2)
	K_SS=WetSpaGParVal(3)
	K_EP=WetSpaGParVal(4)
	g0=WetSpaGParVal(5)
	G_Max=WetSpaGParVal(6)
	T0=WetSpaGParVal(7)
	K_SNOW=WetSpaGParVal(8)
	K_RAIN=WetSpaGParVal(9)
	K_RUN=WetSpaGParVal(10)
ELSEIF (n_Par<=11) THEN
	Ki=WetSpaGParVal(1)
	Kg=WetSpaGParVal(2)
	K_SS=WetSpaGParVal(3)
	K_EP=WetSpaGParVal(4)
	g0=WetSpaGParVal(5)
	G_Max=WetSpaGParVal(6)
	T0=WetSpaGParVal(7)
	K_SNOW=WetSpaGParVal(8)
	K_RAIN=WetSpaGParVal(9)
	K_RUN=WetSpaGParVal(10)
	P_MAX=WetSpaGParVal(11)
ELSEIF (n_Par<=12) THEN
	Ki=WetSpaGParVal(1)
	Kg=WetSpaGParVal(2)
	K_SS=WetSpaGParVal(3)
	K_EP=WetSpaGParVal(4)
	g0=WetSpaGParVal(5)
	G_Max=WetSpaGParVal(6)
	T0=WetSpaGParVal(7)
	K_SNOW=WetSpaGParVal(8)
	K_RAIN=WetSpaGParVal(9)
	K_RUN=WetSpaGParVal(10)
	P_MAX=WetSpaGParVal(11)
	GWS_Exp=WetSpaGParVal(12)
ENDIF
Print*
READ (10,*) help, NQ_SUB						
IF (NQ_SUB>0) THEN
	READ (10,*) (no_sub(i),i=1,NQ_SUB)
ENDIF
CLOSE (10)

!****************************************************************************
Mean_Spatial_Parameters=TRIM(WetSpa_WrkDir)//'\Model\Output\Mean_SP.txt'
Open (20,FILE=TRIM(Mean_Spatial_Parameters),Status='old', Action='Read')
Area_Watershed=0.0	!Watershed area
Slope_tot=0.0										
READ (20,*)
DO i=1,nSubs
	READ (20,*) help,Runoff_Co(i),Slope_Sub(i),conductivity(i),Porosity(i),FieldCap(i),&
	poreindex(i),wilting(i),residual(i),INTERC_MAX(i),INTERC_MIN(i), &
	depression(i),rootdepth(i),IMP(i),area_sub(i),elevation(i)
	area_sub(i)=max(real(NSIZE*NSIZE), area_sub(i)*1000000.0)
	FieldCap(i)=FieldCap(i)*rootdepth(i)*1000.0
	Porosity(i)=Porosity(i)*rootdepth(i)*1000.0
	depression(i)=max(0.01,depression(i))
	wilting(i)=wilting(i)*rootdepth(i)*1000.0
	residual(i)=residual(i)*rootdepth(i)*1000.0
	conductivity(i)=conductivity(i)*dt
	Slope_Sub(i)=Slope_Sub(i)/100.0
	Slope_tot=Slope_tot+Slope_Sub(i)*area_sub(i)
	Area_Watershed=Area_Watershed+area_sub(i)
ENDDO
!Print*, 'baseflow flow recession coefficient for each subcatchment'

Slope_tot=Slope_tot/Area_Watershed
do i=1,nSubs
	WEIGHT(i)=area_sub(i)/Area_Watershed
	Kg_Sub(i)=Kg*(Slope_Sub(i)/Slope_tot)**GWS_Exp	!baseflow flow recession coefficient
	Ki_Sub(i)=Ki*(Slope_Sub(i)/Slope_tot)**2.0
ENDDO
CLOSE (20)

If (K_SS<0) THEN
	Open (1111, FILE=Trim(WetSpa_WrkDir)//'\arcview\ascii\Watershed.asc',STATUS='old')
	Open (2222, FILE=Trim(WetSpa_WrkDir)//'\arcview\ascii\Moisture.asc',STATUS='old')
	WatershedNr=0
	Do n=1,nSubs
		meanMoisture(n)=0.0
	ENDDO
	DO K=1,6
		READ (1111,*)
		READ (2222,*)
	END DO
	DO I=1,NROWS
		READ (1111,*) (Watershed1(m),m=1,NCOLS)
		READ (2222,*) (InitialMoisture(m),m=1,NCOLS)
		DO J=1,NCOLS
			IF (Watershed1(J)>0 .AND. InitialMoisture(J)>0) THEN
				WatershedNr=Watershed1(J)
				meanMoisture(WatershedNr)=meanMoisture(WatershedNr)+InitialMoisture(J)
			ENDIF
		ENDDO
	ENDDO
ENDIF
!**************************************************
!	              	input IUH
!**************************************************
!Print *,"Loading IUH from:"		! Progress bar
IUH_Sub_H=TRIM(WetSpa_WrkDir)//'\Model\Output\UH_Sub_h.txt'
IUH_SUB_s=TRIM(WetSpa_WrkDir)//'\Model\Output\UH_SUB_s.txt'
IF (NQ_SUB==0) THEN
	Open (30, FILE=Trim(IUH_Sub_H),STATUS='old',Action='Read')
ELSE
	Open (30, FILE=Trim(IUH_SUB_s),STATUS='old',Action='Read')
ENDIF

DO i=1,nSubs
	READ (30,*) uh_min(i),uh_max(i),(uh(i,j),j=uh_min(i),uh_max(i))
ENDDO
CLOSE (30)

IUH_River_H=TRIM(WetSpa_WrkDir)//'\Model\Output\UH_River.txt'
Open (40, FILE=Trim(IUH_River_H),STATUS='old',Action='Read')
DO i=1,nSubs
	READ (40,*) uhr_min(i),uhr_max(i),(UH_River(i,j),j=uhr_min(i),uhr_max(i))
	do j=1,uhr_min(i)-1
		UH_River(i,j)=0.0
	ENDDO
ENDDO
CLOSE (40)

!*****************************************************************
!calculate the date of the year
Open (10,FILE=Trim(WetSpa_WrkDir)//'\model\input\P.txt',STATUS='old')

READ(10,*)
do i=1,nr	! Nr=length of rainfall series
!		READ (10,*) year(i),month(i),day(i),hour(i),(p(i,j),j=1,np)
	READ (10,*) year(i),month(i),day(i),Hour_Quarter(i)

	if (i>1 .and. year(i)==year(i-1)) THEN
		GOTO 5000
	ENDIF
	nxx=1900
	do ny=1900,year(i)
		if (ny==nxx+4) THEN
			nxx=ny
		ENDIF
	ENDDO
	if (year(i)==nxx) THEN			!test the date in February
		mon(2)=29
	ENDIF
5000			nd(i)=0

	if (month(i)==1) THEN
		nd(i)=day(i)
	ELSE
		do j=1,month(i)-1
			nd(i)=nd(i)+mon(j)
		ENDDO
		nd(i)=nd(i)+day(i)
	ENDIF
ENDDO
CLOSE (10)

!****************************************************************************
!Print*, 'initialization................................'

DO i=1,nr	! Nr=length of rainfall series
	rain(i)=0.0
	temp(i)=0.0
	interc(i)=0.0
	ss(i)=0.0
	infil(i)=0.0
	et(i)=0.0 
	perco(i)=0.0
	rs(i)=0.0
	ri(i)=0.0
	rg(i)=0.0
	gt(i)=0.0
	qs(i)=0.0
	qi(i)=0.0
	qg(i)=0.0
	IF (NQ_SUB>0) THEN
		DO j=1,NQ_SUB
			Q_SUB(j,i)=0.0
		ENDDO
	ENDIF
ENDDO
!********** Calculating outflow hydrograph and water balance **************
!Write (*,'(" ***.Calculating outflow hydrograph and water balance:")') 
!Write (*,*) '	..\OUTPUT\Q_tot.txt'
!Write (*,*) '	..\OUTPUT\Balance.txt'
!Write (*,*) 
Open (60,FILE=Trim(WetSpa_WrkDir)//'\model\output\BALANCE.txt') 
Open (70,FILE=Trim(WetSpa_WrkDir)//'\model\output\Q_tot.txt')
IF (NQ_SUB>0) THEN
	Open (80,FILE=Trim(WetSpa_WrkDir)//'\model\output\Q_SUB.txt')
ENDIF

Write (60,'(A64,1x,A)') '--> Applied model: RelDir_VMM_Model1_PEST.exe for the catchment:', (WatershedName)
Write (60,'(A,I3,A)')"»»>",n_Par," WetSpa global model parameters and their values:"
Write (60,'(4x,20(A10,1x),'//fmt_huge//'(A14))')(WGParName(i),i=1,n_Par)
Write (60,'(1F10.4,1x,1F10.8,1x,2(F10.5,1x),3(F10.2,1x),2(F10.5,1x),1(F10.2,1x),2(F10.5,1x),'//fmt_huge//'(F14.7,1x))') (WetSpaGParVal(j),j=1,n_Par)
Write (60,*) repeat('-',150)
Write (70,'(A64,1x,A)') '--> Applied model: RelDir_VMM_Model1_PEST.exe for the catchment:', (WatershedName)
Write (70,'(A,I3,A)')"»»>",n_Par," WetSpa global model parameters and their values:"
Write (70,'(4x,20(A10,1x),'//fmt_huge//'(A14))')(WGParName(i),i=1,n_Par)
Write (70,'(1F10.4,1x,1F10.8,1x,2(F10.5,1x),3(F10.2,1x),2(F10.5,1x),1(F10.2,1x),2(F10.5,1x),'//fmt_huge//'(F14.7,1x))') (WetSpaGParVal(j),j=1,n_Par)
Write (70,*) repeat('-',122)

IF (K_Snow>=0.0) THEN
	Write (60,'("Year MM  DD Hour Precipitation Interception SoilMoisture Infiltration Evaporation  Percolation SurfaceRunoff   InterFlow  GroundWFlow  TotalRunoff       GT_H	      TEMP")')
	Write (70,'("Year MM  DD Hour     Rainfall     S.Runoff    InterFlow      GW.Flow    TotalFlow    T(°c)")')
ELSE
	Write (60,'("Year MM  DD Hour Precipitation Interception SoilMoisture Infiltration Evaporation  Percolation SurfaceRunoff   InterFlow  GroundWFlow  TotalRunoff       GT_H")')
	Write (70,'("Year MM  DD Hour     Rainfall     S.Runoff    InterFlow      GW.Flow    TotalFlow")')
ENDIF
If (ModelCalls_nr==1) Then
	Open (101,FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\PEST_Runtime_report.txt', Action='Write',STATUS='unknown')
	Write (101, *)
	Write (101, *) Repeat(char(219), 12*n_Par)
	Write (101, *)
	Write (101, '(30x,A)') 'Automatic semi-distributed WetSpa model calibration by PEST'
	Write (101, *)	
	Write (101, *) Repeat(char(219), 12*n_Par)
	Write (101, *)
	Write (101, *)  "CALL_Number      Start_Date      Start_Time"
	Write (101, '(I10,7x,A10,6x,A10)') ModelCalls_nr,Trim(DATE),Trim(TIME)
Else
	INQUIRE(FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\PEST_Runtime_report.txt', exist=exist)
	IF (exist) then
		Open (101,FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\PEST_Runtime_report.txt', STATUS="old", POSITION="append", ACTION="Write")
		Write (101, *) Repeat(char(220), 12*n_Par)
		Write (101, *)  "CALL_Number      Start_Date      Start_Time"
		Write (101, '(I10,7x,A10,6x,A10)') ModelCalls_nr,Trim(DATE),Trim(TIME)
	ELSE
		Open (101,FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\PEST_Runtime_report.txt', STATUS="new", ACTION="Write")
		Write (101, *)
		Write (101, *) Repeat(char(219), 12*n_Par)
		Write (101, *)
		Write (101, '(30x,A)') 'Automatic semi-distributed WetSpa model calibration by PEST'
		Write (101, *)	
		Write (101, *) Repeat(char(219), 12*n_Par)
		Write (101, *)
		Write (101, *)  "CALL_Number      Start_Date      Start_Time"
		Write (101, '(I10,7x,A10,6x,A10)') ModelCalls_nr,Trim(DATE),Trim(TIME)
	END IF
Endif
Mean_aerial_Precipitation=TRIM(WetSpa_WrkDir)//'\Model\Output\Subbasin_P.txt'
Mean_aerial_PEvapotranspiration=TRIM(WetSpa_WrkDir)//'\Model\Output\Subbasin_pET.txt'
Mean_aerial_Temprature=TRIM(WetSpa_WrkDir)//'\Model\Output\Subbasin_T.txt'

Open (100,FILE=TRIM(Mean_aerial_Precipitation),STATUS='old')
Open (110,FILE=TRIM(Mean_aerial_PEvapotranspiration),STATUS='old')
READ (100,*)
READ (110,*)

IF (K_SNOW >= 0.0) THEN
	Open (120,FILE=TRIM(Mean_aerial_Temprature),STATUS='old')
	READ (120,*)
ENDIF
DO i=1,nr
	READ (100,*) help,help,help,help,(P_sub(i,j),j=1,nSubs)
	READ (110,*) help,help,help,help,(PeT_SUB(i,j),j=1,nSubs)
	If (K_SNOW >= 0.0) THEN
		READ (120,*) help,help,help,help,(TEMP_SUB(i,j),j=1,nSubs)
	ENDIF
ENDDO

CLOSE (100)
CLOSE (110)
If (K_SNOW >= 0.0) THEN
	CLOSE (120)
ENDIF

!   description of state variables and their initial values  			
DO i=1,nSubs
	IF (K_SS>0) THEN
		v_SS=FieldCap(i)*K_SS	!soil moisture
	ELSE
		v_SS=meanMoisture(i)*(0.0-K_SS)	!soil moisture
	ENDIF
	IF (v_SS>Porosity(i)) THEN
		v_SS=Porosity(i)
	ENDIF
!	v_SS1=0.0	!virtual soil moisture
	V_Sint=0.0	!interception storage
	V_SDep=0.0	!depression storage
	v_gt=g0		!groundwater storage
	V_Rain=0.0	!rainfall
	V_PET=0.0	!potential evapotranspiration
	V_NetP=0.0	!net precipitation
	V_Infil=0.0	!infiltration
	V_RS=0.0	!excess rainfall
	v_crain=0.0	!cumulative excess rainfall
	V_Depre=0.0	!depression
	V_Interc=0.0	!interception
	v_run=0.0	!v_run=actual runoff coefficient
	V_EI=0.0	!evaporation from interception storage
	V_ED=0.0	!evaporation from depression storage
	V_ES=0.0	!evapotranspiration from soil
	v_eg=0.0	!evapotranspiration from groundwater storage				
	V_Perco=0.0	!percolation in mm
	V_RI=0.0	!interflow in m³/s 
	v_rg=0.0	!groundwater flow in m³/s
	v_qg=0.0	!groundwater flow in m³/s
	V_SM=0.0	!snowmelt in mm
	V_Snow=0.0

	DO m=1,nr
		qs_sub(m)=0.0
		qi_sub(m)=0.0
		qg_sub(m)=0.0
		IF (lchoice==2) THEN
			qsr_sub(m)=0.0
			qir_sub(m)=0.0
		ENDIF
	ENDDO

!****************************************************************************
	DO j=1,nr   ! Nr=length of rainfall series  

!	precipitation and potential evapotranspiration for each subWatershed
		V_Rain=P_sub(j,i)			!subWatershed rainfall 
		V_PET=PeT_SUB(j,i)*K_EP		!subWatershed potential evapotranspiration
!****************************************************************************
! 'Snowmelt'
		IF (K_SNOW < 0.0) THEN
			V_SM=0.0	!snowmelt mm
			GOTO 10000
		ELSE
			T_SUB=TEMP_SUB(j,i)
		ENDIF
		IF (T_SUB<=T0) THEN
			V_SM=0.0
			V_Snow=V_Snow+V_Rain		
			V_EI=0.0
			V_Interc=0.0
			V_Sint=0.0
			V_NetP=0.0 !net precipitation
			V_RS=0.0
			V_Infil=0.0
			V_ED=0.0
			V_Depre=0.0
			V_SDep=0.0
			V_ES=0.0
			V_RI=0.0
			V_Perco=0.0
			GOTO 20000
		ELSEIF (V_Snow<=0.0) THEN
			V_SM=0.0
			GOTO 10000 
		ELSE
			V_SM=min((K_SNOW*(T_SUB-T0)*dt/24+K_RAIN*V_Rain*(T_SUB-T0)*dt/24),V_Snow) !snowmelt mm
			V_Snow=V_Snow-V_SM
		ENDIF

!****************************************************************************
! Print*, ' interception'
10000		IF (V_Rain>0.0 .or. V_Sint>0.0) THEN
			C_MAX=INTERC_MAX(i)
			C_MIN=INTERC_MIN(i)
			nd0=nd(j)
			!calculate interception capacity
			pi=3.14159265
			temp1=(1.0+SIN(2.0*pi*(nd0-87.0)/365.0))**1.35
			CAP_I=c_min+(c_max-c_min)*temp1/2.55
			IF (V_PET<V_Sint) THEN
				V_EI=V_PET							
			ELSE
				V_EI=V_Sint
			ENDIF
			IF (V_Rain<=(CAP_I-V_Sint)) THEN
				V_Interc=V_Rain
			ELSE
				V_Interc=max(0.0,CAP_I-V_Sint)
			ENDIF
			V_Sint=MAX(0.0,V_Sint+V_Interc-V_EI)
			V_NetP=V_Rain-V_Interc !V_NetP=net precipitation
		ELSE
			V_EI=0.0
			V_Interc=0.0
			V_Sint=0.0
			V_NetP=0.0  !net precipitation
		ENDIF

!****************************************************************************
!Print*, 'Rainfall excess and infiltration'

		V_NetP=V_NetP+V_SM			!V_NetP=net precipitation   !V_SM: snowmelt mm

		IF (V_NetP>0.0) THEN
			IF (V_NetP>=P_MAX) THEN
				cp=1.0
			ELSE
				cp=K_RUN-(K_RUN-1.0)*V_Rain/P_MAX
			ENDIF

			v_run=Min(1.0, IMP(i)+(Runoff_Co(i)-IMP(i))*(v_SS/Porosity(i))**cp)	 !v_run: actual runoff coefficient , v_SS: soil moisture
			V_RS=V_NetP*v_run		! V_RS: excess rainfall
			V_Infil=V_NetP*(1-v_run)
			IF (v_SS>0.9*Porosity(i)) THEN		!for saturation overland flow
				V_RS=V_NetP
				V_Infil=0.0
			ENDIF
		ELSE
			V_RS=0.0
			V_Infil=0.0
		ENDIF

!****************************************************************************
!Print*, 'depression and overland flow'
		IF (V_RS>0.0) THEN
			IF ((V_PET-V_EI)<V_SDep) THEN
				V_ED=V_PET-V_EI
			ELSE
				V_ED=V_SDep
			ENDIF
			V_SDep1=V_SDep
			v_crain=V_RS-depression(i)*LOG(1.0001-V_SDep/depression(i))
			V_Depre=V_RS*EXP(0.0-v_crain/depression(i))
			V_SDep=MAX(0.0,V_SDep+V_Depre-V_ED)
			if (V_SDep>=depression(i)) THEN
				V_Depre=depression(i)-V_SDep1
				V_SDep=depression(i)
			ENDIF
			V_RS=V_RS-V_Depre
		ELSEIF (V_SDep>0.0) THEN
			IF ((V_PET-V_EI)<V_SDep) THEN
				V_ED=V_PET-V_EI
			ELSE
				V_ED=V_SDep
			ENDIF
			v_run=Runoff_Co(i)*v_SS/Porosity(i)		!v_run=actual runoff coefficient       
			V_Infil=max(0.0,(V_SDep-V_ED)*(1-v_run))
			V_Depre=0.0
			V_SDep=V_SDep-V_ED-V_Infil
			V_RS=0.0
		ELSE
			V_ED=0.0
			V_Depre=0.0
			V_SDep=0.0
			V_RS=0.0
		ENDIF

!****************************************************************************
!Print*, 'evapotranspiration from soil'
		IF (v_SS>residual(i)) THEN
			IF (v_SS<FieldCap(i)) THEN
				V_ES=(V_PET-V_EI-V_ED)*((v_SS-wilting(i))/(FieldCap(i)-wilting(i)))
			ELSE
				V_ES=max(0.0,V_PET-V_EI-V_ED)
			ENDIF
		ELSE
			V_ES=0.0
		ENDIF
		IF (IMP(i)>0.0) THEN
			V_ES=V_ES*(1-IMP(i))
		ENDIF

!****************************************************************************
!Print*, 'groundwater recharge and interflow'
		temp0 = Max(0.0,v_SS - V_ES - residual(i))
		temp1 = Porosity(i)- residual(i)
		IF ((v_SS-V_ES)>FieldCap(i)) THEN
			V_Perco=conductivity(i)*(temp0/temp1)**poreindex(i) !percolation
		ELSE
			V_Perco=0.0
		ENDIF

		temp2=Max(0.0,v_SS-V_ES-V_Perco-residual(i))
		IF ((v_SS-V_ES-V_Perco)>FieldCap(i)) THEN
			V_RI=Ki_Sub(i)*Slope_Sub(i)*conductivity(i)*(temp2/temp1)**poreindex(i)  !interflow
		ELSE
			V_RI=0.0
		ENDIF

!****************************************************************************
!Print*, 'groundwater reservoir'
20000		CONTINUE
		v_rg=Kg_Sub(i)*v_gt**1.0
		v_qg=v_rg*area_sub(i)/1000.0/dt/3600.0				
		v_eg=(V_PET-V_EI-V_ED-V_ES)*v_gt/G_Max
		v_gt=Max(0.0, v_gt+V_Perco-v_rg-v_eg)


!****************************************************************************
!Print*, 'Water balance'
		v_SS=Max(0.0, v_SS+V_Infil-V_ES-V_Perco-V_RI)
		rain(j)=rain(j)+V_Rain*WEIGHT(i)
		IF (K_SNOW>=0.0) THEN
			temp(j)=temp(j)+T_SUB*WEIGHT(i)
		ENDIF
		interc(j)=interc(j)+V_Interc*WEIGHT(i)
		ss(j)=ss(j)+v_SS*WEIGHT(i)
		infil(j)=infil(j)+V_Infil*WEIGHT(i)
		et(j)=et(j)+(V_EI+V_ED+V_ES+v_eg)*WEIGHT(i)
		perco(j)=perco(j)+V_Perco*WEIGHT(i)
		rs(j)=rs(j)+V_RS*WEIGHT(i)
		ri(j)=ri(j)+V_RI*WEIGHT(i)
		rg(j)=rg(j)+v_rg*WEIGHT(i)
		gt(j)=gt(j)+v_gt*WEIGHT(i)		

!****************************************************************************
!Print*, 'flow routing'
		IF (V_RS>0.0) THEN				!surface runoff
			DO K=uh_min(i),uh_max(i)
				nt=k+j+1			!time step 
				if (nt>nr) THEN
					GOTO 160
				ENDIF
				qs_sub(nt)=qs_sub(nt)+V_RS/1000.0*uh(i,k)*area_sub(i)/dt/3600.0
			ENDDO
		ENDIF

160		IF (V_RI>0.0) THEN				!interflow
			DO K=uh_min(i),uh_max(i)
				nt=k+j+1			!time step 
				if (nt>nr) THEN
					GOTO 165
				ENDIF
				qi_sub(nt)=qi_sub(nt)+V_RI/1000.0*uh(i,k)*area_sub(i)/dt/3600.0
			ENDDO
		ENDIF	

165		DO K=uhr_min(i),uhr_max(i)	!groundwater flow
			nt=k+j	
			IF (nt>nr) THEN
				GOTO 170
			ENDIF
			qg_sub(nt)=qg_sub(nt)+v_qg*UH_River(i,k)
		ENDDO

170		IF (NQ_SUB>0) THEN						
			IF (NQ_SUB>0) THEN		!give output of subWatershed flow 						
				do m=1,NQ_SUB
					if (i==no_sub(m)) THEN
						Q_SUB(m,j)=qs_sub(j)+qi_sub(j)+v_qg
					ENDIF
				ENDDO
			ENDIF

			DO K=uhr_min(i),uhr_max(i)	!river damping
			nt=k+j								
				IF (nt>nr) THEN
					GOTO 180
				ENDIF
			qsr_sub(nt)=qsr_sub(nt)+qs_sub(j)*UH_River(i,k)
			qir_sub(nt)=qir_sub(nt)+qi_sub(j)*UH_River(i,k)
			ENDDO
180		ENDIF

		IF (lchoice==1) THEN			!summation of qs, qi, qg
			qs(j)=qs(j)+qs_sub(j)
			qi(j)=qi(j)+qi_sub(j)
			qg(j)=qg(j)+qg_sub(j)
		ELSE
			qs(j)=qs(j)+qsr_sub(j)
			qi(j)=qi(j)+qir_sub(j)
			qg(j)=qg(j)+qg_sub(j)
		ENDIF
	ENDDO
ENDDO

!****************************************************************************
DO i=1,nr
	Q_tot = qs(i)+qi(i)+qg(i)
	IF (K_SNOW>=0.0) THEN
		Write(70,'(I4,1x,2(I2.2,1x),1(F5.2,x),'//fmt_huge//'(F12.4,1x))') year(i), &
		month(i),day(i),Hour_Quarter(i),rain(i),qs(i), qi(i),qg(i),Q_tot,temp(i)
		Write(60,'(I4,1x,2(I2.2,1x),1(F5.2,x),'//fmt_huge//'(F12.4,1x))') year(i),month(i),day(i),Hour_Quarter(i),rain(i),interc(i),ss(i),infil(i), &
		et(i),perco(i),rs(i),ri(i),rg(i),rs(i)+ri(i)+rg(i),gt(i),temp(i)
	ELSE
		Write(70,'(I4,1x,2(I2.2,1x),1(F5.2,x),'//fmt_huge//'(F12.4,1x))') year(i),month(i),day(i),Hour_Quarter(i),rain(i),qs(i), &
			qi(i),qg(i),Q_tot
		Write(60,'(I4,1x,2(I2.2,1x),1(F5.2,x),'//fmt_huge//'(F12.4,1x))') year(i),month(i),day(i),Hour_Quarter(i),rain(i),interc(i),ss(i),infil(i),et(i),perco(i), &
		rs(i),ri(i),rg(i),rs(i)+ri(i)+rg(i),gt(i)
	ENDIF
ENDDO
IF (NQ_SUB>0) THEN
	Write (80,'(A64,1x,A)') '--> Applied model: RelDir_VMM_Model1_PEST.exe for the catchment:', (WatershedName)
	Write (80,'(A,I3,A)')"»»>",n_Par," WetSpa global model parameters and their values:"
	Write (80,'(4x,20(A10,1x),'//fmt_huge//'(A14))')(WGParName(i),i=1,n_Par)
	Write (80,'(1F10.4,1x,1F10.8,1x,2(F10.5,1x),3(F10.2,1x),2(F10.5,1x),1(F10.2,1x),2(F12.5,1x),'//fmt_huge//'(F14.7,1x))') (WetSpaGParVal(j),j=1,n_Par)
	Write (80,*) repeat('-',n_Par*12)
	Write (80, '(A20,'//fmt_huge//'(I12))' ) "YEAR  MONTH DAY HOUR", (no_sub(i),i=1,NQ_SUB)
	DO i=1,nr
		Q_tot = qs(i)+qi(i)+qg(i)
		Write (80,'(I4,1x,2(I2.2,1x),1(F5.2,x),'//fmt_huge//'(F12.4))') year(i),month(i),day(i),Hour_Quarter(i),(Q_SUB(j,i),j=1,NQ_SUB), Q_tot
	ENDDO
ENDIF
CLOSE (60)
CLOSE (70)
CLOSE (80)
!============> Preparing Model residuals for calibration and validation periods
INQUIRE(FILE=TRIM(WetSpa_WrkDir)//'\Model\Input\Q.txt', exist=exist)
Write (CHARACTER_ModelCalls_nr,'(I4.4)') ModelCalls_nr

IF (exist) then
	Open (201,FILE=TRIM(WetSpa_WrkDir)//'\Model\Input\Q.txt',STATUS="old",ACTION="read")
	READ (201,*)
	Open  (501,FILE=TRIM(WetSpa_WrkDir)//'\model\Output\Residuals_CAL.txt',STATUS="unknown",ACTION="Write")
	Open  (502,FILE=TRIM(WetSpa_WrkDir)//'\model\Output\Residuals_VAL.txt',STATUS="unknown",ACTION="Write")
	Open  (503,FILE=TRIM(WetSpa_WrkDir)//'\model\Output\Residuals_tot.txt',STATUS="unknown",ACTION="Write")
	Title="#TimeStep YearMmDdHhMm     Qmeasured   Qsimulated    Residuals(m³/s)"
	Title_Length=Len(Trim(Title))
	Do j=501,503
		Write (j,'(A,I3,A)')"-->",n_Par," model parameter values for this run:"
		Write (j,'(4x,20(A10,1x),'//fmt_huge//'(A14))')(WGParName(i),i=1,n_Par)
		Write (j,'(1F10.4,1x,1F10.8,1x,2(F10.5,1x),3(F10.2,1x),2(F10.5,1x),1(F10.2,1x),2(F12.5,1x),'//fmt_huge//'(F14.7,1x))') (WetSpaGParVal(i),i=1,n_Par)
		Write (j,*) Repeat('-', n_Par*11)
		Write (j,*) Title
		Write (j,*) Repeat('-', Title_Length)
	ENDDO
	SUM_Sqrd_Residuals_Cal=0.0
	SUM_Sqrd_Residuals_Val=0.0
	SUM_Sqrd_Residuals_tot=0.0
	Do i=1,NR
		READ (201,*) Year(i),Month(i),Day(i),Hour_Quarter(i),Qm(i)
		DATE_TIME= Year(i)*1000000+Month(i)*10000+Day(i)*100+int(Hour_Quarter(i))
		Q_tot = qs(i)+qi(i)+qg(i)
		If (DATE_TIME>=Cal_Date1 .and. DATE_TIME<=Cal_Date2) Then
			Write (501,'(i8,2x,i13,1x,3(F12.5,1x))') i,DATE_TIME,Qm(i),Q_tot,Qm(i)-Q_tot
		SUM_Sqrd_Residuals_Cal=SUM_Sqrd_Residuals_Cal+(Qm(i)-Q_tot)**2.0
		Endif
		If (DATE_TIME>=Val_Date1 .and. DATE_TIME<=Val_Date2) Then
			Write (502,'(i8,2x,i13,1x,3(F12.5,1x))') i,DATE_TIME,Qm(i),Q_tot,Qm(i)-Q_tot
		SUM_Sqrd_Residuals_Val=SUM_Sqrd_Residuals_Val+(Qm(i)-Q_tot)**2.0
		Endif
		If (DATE_TIME>=Cal_Date1 .and. DATE_TIME<=Val_Date2) Then
			Write (503,'(i8,2x,i13,1x,3(F12.5,1x))') i,DATE_TIME,Qm(i),Q_tot,Qm(i)-Q_tot
		SUM_Sqrd_Residuals_tot=SUM_Sqrd_Residuals_tot+(Qm(i)-Q_tot)**2.0
		Endif
	ENDDO	
	Do j=501,503
		Write (j,*) Repeat('-', Title_Length)
	ENDDO
	Write (501,'(A100,1x,F14.1)') "The obtained value for Sum of Squared Residuals (the PEST objective function) for this period is:",SUM_Sqrd_Residuals_Cal
	Write (502,'(A100,1x,F14.1)') "The obtained value for Sum of Squared Residuals (the PEST objective function) for this period is:",SUM_Sqrd_Residuals_Val
	Write (503,'(A100,1x,F14.1)') "The obtained value for Sum of Squared Residuals (the PEST objective function) for this period is:",SUM_Sqrd_Residuals_tot
ENDIF		
CLOSE(201)
CLOSE(501)
CLOSE(502)
CLOSE(503)

CALL CPU_TIME(finish)
RunTime= finish-start
Print*
If (RunTime<60.001) THEN	
	Write(*, 10001) RunTime
	Write (101, 10001) RunTime
ELSEIF (RunTime>60.001 .and. RunTime<3600.01) THEN
	Write(*, 10002) RunTime/60.0
	Write (101, 10002) RunTime/60.0
ELSE
	Write(*, 10003) RunTime/3600.0
	Write (101, 10003) RunTime/3600.0
ENDIF
10001	FORMAT('Run-time:', F4.1," seconds.")
10002	FORMAT('Run-time:', F5.2," minutes.")
10003	FORMAT('Run-time:', F10.2," hours.")
CLOSE(101)
Print*, CHAR(7)
Print*, CHAR(7)

RETURN
END

!========================================================================!
!========================================================================!
Subroutine ModelCALLs(ModelCalls_nr,WetSpa_WrkDir)
integer, parameter	::	dp=kind(0.0d0)
INTEGER			:: Line_Nr,ModelCalls_nr
character(8)  	:: date,Time_CALL
character(10) 	:: time,Date_CALL
character(5)  	:: zone
character(4)	:: Year
character(2)	:: Month,Day,Hour,Minute,Second
integer			:: values(8)
CHARACTER(len=35), ALLOCATABLE 	:: Line_Text(:) 	!WetSpa Global Parameter names 
INTEGER			:: Len_CWD,Len_WetSpa
CHARACTER(len=512) 	:: CWD,WetSpa_WrkDir

!-----------> Get date and time
CALL date_and_time(date,time,zone,values)
CALL date_and_time(DATE=date,ZONE=zone)
CALL date_and_time(TIME=time)
CALL date_and_time(VALUES=values)


CALL system ('IF not EXIST '//Trim(WetSpa_WrkDir)//'\Model\PROGRAM\ModelCALLs.txt type nul>'//Trim(WetSpa_WrkDir)//'\Model\PROGRAM\ModelCALLs.txt')
Open(10, file=Trim(WetSpa_WrkDir)//'\Model\PROGRAM\ModelCALLs.txt',STATUS='old',Action='Read')
CWD=' '
READ (10,'(A)', END=5554) CWD
5554	CONTINUE
CLOSE(10)
If (Len(Trim(CWD))==0) THEN
	CALL system ('ECHO Total model CALLs by PEST program: >>'//Trim(WetSpa_WrkDir)//'\Model\PROGRAM\ModelCALLs.txt')
	CALL system ('ECHO 0 >>'//Trim(WetSpa_WrkDir)//'\Model\PROGRAM\ModelCALLs.txt')
ENDIF


Open(10, file=Trim(WetSpa_WrkDir)//'\Model\PROGRAM\ModelCALLs.txt',STATUS='old',Action='Read')
Line_Nr=0
DO
	 If (Line_Nr==0) READ (10, *, END=5555)
	 If (Line_Nr>0) READ (10, *, END=5555) ModelCalls_nr
	 Line_Nr = Line_Nr + 1
ENDDO
5555  Line_Nr= Line_Nr - 1
REWIND(10)
ALLOCATE (Line_Text(0:Line_Nr))
DO i=0,Line_Nr
	 If (i==1) READ (10,'(A)') Line_Text(i)
	 If (i/=1) READ (10,'(A)') Line_Text(i)
ENDDO
Close(10)

Open(10, file=Trim(WetSpa_WrkDir)//'\Model\PROGRAM\ModelCALLs.txt',STATUS='unknown',Action='Write')
CALL date_and_time(VALUES=values)
ModelCalls_nr=ModelCalls_nr+1
Write (Year, '(i4)') values(1)
Write (Month, '(i2.2)') values(2)
Write (Day,'(i2.2)') values(3)
Date_CALL=Day//'/'//Month//'/'//Year
Write (Hour,'(i2.2)') values(5)
Write (Minute,'(i2.2)') values(6)
Write (Second,'(i2.2)') values(7)
Time_CALL=Hour//':'//Minute//':'//Second
DO i=0,Line_Nr
	If (i==1) Write (10,'(A4,1x,A10,3x,A8)') (Line_Text(i)), "Date","Time"
	If (i/=1) Write (10,'(a)') Line_Text(i)
ENDDO
Write (10,'(i6,2x,A10,2x,A8)') ModelCalls_nr,Date_CALL,Time_CALL
Print*

Close (10)
END Subroutine ModelCALLs