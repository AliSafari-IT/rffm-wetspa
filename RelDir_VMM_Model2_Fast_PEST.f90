				PROGRAM RelDir_VMM_Model2_Fast_PEST 
! WetSpa Extension, Fully-distributed model on grid cell scale 
! // =========== Fully Distributed Model on Grid Scale =========== \\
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
REAL, allocatable :: RG_H(:),GT_H(:),QS(:),QI(:),QG(:),sm_h(:),RI_H(:),ET(:),Qm(:)
REAL, allocatable :: Perco_S(:,:),PET_S(:,:),ET_S(:,:),QS_S(:,:),QI_S(:,:)
REAL, allocatable :: Kg_Sub(:),Ki_Sub(:),V_EG(:),GT_S(:,:),NSM(:),Snow(:),Qs_cell(:),Qi_cell(:)

INTEGER, allocatable :: Thiessen_p(:),Thiessen_E(:),Thiessen_T(:),Watershed(:)
INTEGER, allocatable :: UH_Min(:),UH_MAX(:),UHR_MAX(:),UHR_Min(:)
!INTEGER, allocatable :: Subbasins(:)
INTEGER, allocatable :: Year(:),Month(:),Day(:),Hour(:),MON(:),ND(:),No_Sub(:),NSP(:)

INTEGER :: RowCol,PPP,tt0,NRows,NCols,NSP_max,ND0,kkk,MMM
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
REAL 	:: T1,T2,T3,T4,TimeLeft,Runtime,Q_tot

INTEGER 		:: np,ModelCalls_nr,TimePassed
INTEGER			:: Len_CWD,Len_WetSpa,nRPT,nCell
CHARACTER(len=512) 	:: CWD,WetSpa_WrkDir,MetaData_M2,Mean_Spatial_Parameters,Mean_aerial_Precipitation,IUH_Cell_h
CHARACTER(LEN=13) :: HELP1(6), HELP2(6), HELP	!HELP variables
CHARACTER (LEN=10) :: HELP3
CHARACTER :: name1*1				!file names for spatial OUTPUT
CHARACTER :: name2*2			!file names for spatial OUTPUT
CHARACTER :: name3*3		!file names for spatial OUTPUT
CHARACTER :: name4*4	!file names for spatial OUTPUT
CHARACTER(len=*), PARAMETER :: fmt_huge='999999'
CHARACTER(len=10), ALLOCATABLE 	:: WGParName(:) 	!WetSpa Global Parameter names 
DOUBLE PRECISION, ALLOCATABLE	:: Pi,WetSpaGParVal(:),SUM_Sqrd_Residuals	!WetSpa Global Parameter Values 
CHARACTER (len=82)			 	:: WatershedName,Model_Execuables
CHARACTER(8)		:: DATE,Date_Value
CHARACTER(6)		:: TIME
CHARACTER(5)		:: ZONE
CHARACTER(4)		:: CHARACTER_Year
CHARACTER(2)		:: CHARACTER_Month,CHARACTER_Day
INTEGER,DIMENSION(8) :: VALUES
logical :: exist,IsThere
! \\ =========== Fully Distributed Model on Grid Scale =========== //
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
nRPT=78

CALL ModelCalls(ModelCalls_nr,WetSpa_WrkDir)

Call Execute_Command_Line ("CLS")
OPEN (10, FILE=Trim(WetSpa_WrkDir)//'\Model\Input\Simulation_Periods.txt',STATUS='old')
	READ (10,*) HELP,WatershedName
CLOSE (10)

IUH_Cell_h=TRIM(WetSpa_WrkDir)//'Model\Output\UH_Sub_h_'//TRIM(WatershedName)//'.txt'
Inquire(FILE=TRIM(IUH_Cell_h), EXIST=IsThere) 
IF(IsThere) then 
	Goto 901
ELSE 
	OPEN (101,FILE='WetSpa_Excutables.txt',STATUS='old')
	Do i=1,12
		READ(101,*)
	ENDDO
	READ(101,*) Model_Execuables
	Write (*,*)
	Write (*,*)
	Write(*,'(A)') 'IUH files do NOT exist in the directory of OUTPUT files!.' 
	PRINT*,' The model first runs '//TRIM(Model_Execuables)//' from the Program folder.'
	PRINT*,
	PRINT*,' '//TRIM(Model_Execuables)//' is running...'
	PRINT*,
	Call Execute_Command_Line (TRIM(Model_Execuables)// ">nul", Wait=.true.)
	CLOSE(101)
ENDIF
901	Continue
MetaData_M2=TRIM(WetSpa_WrkDir)//'Model\Output\MetaData_M2_'//TRIM(WatershedName)//'.txt'
Inquire(FILE=TRIM(MetaData_M2), EXIST=IsThere) 
IF(IsThere) then 
	OPEN (10,FILE=TRIM(MetaData_M2),STATUS='old')
ELSE 
	Write(*,'(A)') 'MetaData_M2_'//TRIM(WatershedName)//'.txt does NOT exist in the directory of OUTPUT files!.' 
	PRINT*,' The model first runs Model2_SpatialParameters.exe from the Program folder.'
	PRINT*,
	PRINT*,' Model2_SpatialParameters.exe is running...'
	PRINT*,
	Call Execute_Command_Line ( "Model2_SpatialParameters.exe >nul", Wait=.true.)
	OPEN (10,FILE=TRIM(MetaData_M2),STATUS='old')
ENDIF
READ (10,*)  
READ (10,*)  
READ (10,*)  
READ (10,*)  NCols	! Number of columns (NCols)
READ (10,*)  
READ (10,*)  NRows	! Number of rows (NRows)
READ (10,*) 
READ (10,*)  NSize	! Grid cell size
READ (10,*)  
READ (10,*)  LCHOICE	! Modeling mode (LCHOICE)
READ (10,*)  
READ (10,*)  NSubs	! Number of subcatchments ()
READ (10,*)  
READ (10,*)  NP		! MNumber of Rainfall stations ()
READ (10,*)  
READ (10,*)  NE		! Number of evaporation stations ()
READ (10,*)  
READ (10,*)  NTT	! Number of temperature stations ()
READ (10,*)  
READ (10,*)  NR		! Length of precipitation time series ()
READ (10,*)  
READ (10,*)  NU		! Maximum length of IUH (NU) in dt
READ (10,*)  
READ (10,*)  NCell	! Number of cells within the boundary of the watershed ()
READ (10,*)  
READ (10,*)  River_NU	! Maximum length of River IUH (River_NU) in dt
READ (10,*)  
READ (10,*)  NQ_Sub	! Number of specified subcatchment outlets to obtain their flow hydrographs
READ (10,*)  
READ (10,*)  N1		! Number of periods for spatial distribution of surface runoff
READ (10,*)  
READ (10,*)  N2		! Number of periods for spatial distribution of Interflow:
READ (10,*)  
READ (10,*)  N3		! Number of periods for spatial distribution of groundwater-recharge
READ (10,*)  
READ (10,*)  N4		! Number of periods for spatial distribution of relative soil saturation
READ (10,*)  
READ (10,*)  N5		! Number of periods for spatial distribution of actual evapotranspiration
READ (10,*)  
READ (10,*)  Area	! The area of each grid cell ()
READ (10,*)  
READ (10,*)  
READ (10,*) 
READ (10,*)  ! The global parameters of the WetSpa model, intial values
READ (10,*)  !Ki,Kg,K_ss,K_ep,g0,g_Max,T0,K_Snow,K_Rain,K_run,P_max		
OPEN (1000, FILE=TRIM(WetSpa_WrkDir)//'\Model\Input\Input.txt',STATUS='old')
READ (1000, *) 
READ (1000, *) dt,n_Par		! The modeling time step in hour & and number of global model parameters
Allocate	(WGParName(n_Par),WetSpaGParVal(n_Par))
READ (1000,*)(WGParName(i),i=1,n_Par)
READ (1000,*) (WetSpaGParVal(j),j=1,n_Par)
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
Close(1000)
READ (10,*) 
READ (10,*) K_IMP	! Runoff coefficient of the impervious area ()
READ (10,*) 
READ (10,*) Slope_tot	! Average slope of the basin in m/m (Slope_tot)
READ (10,*)
READ (10,*) 

Allocate (Slope_Sub(NSubs),CELL_SUB(NSubs))
DO K=1,NSubs
	READ(10,*)help,Slope_Sub(k),CELL_SUB(k)
ENDDO
CLOSE (10)

! ******************************** M o D e L 2 ********************************
WRITE (*,*) 	
WRITE (*,*) 	
WRITE (*,*) 	
Print *, Repeat(char(219), 78)
Print *
Print '(15x,A)', 'Automatic WetSpa (Model 2) calibration by PEST'
Print *,''	
Write(*, '("Catchment: ",A)') Trim(WatershedName)	! Progress bar  1
Print *
Print *, Repeat(char(219), 78)
WRITE (*,*) 	

RowCol=int(NRows * NCols)
Allocate (Runoff_Co(RowCol),FieldCap(RowCol),Porosity(RowCol),Conductivity(RowCol))
Allocate (Poreindex(RowCol),Depression(RowCol),Interc_Max(RowCol),Interc_Min(RowCol))
Allocate (Residual(RowCol),Rootdepth(RowCol),Slope(RowCol),Wiltingpoint(RowCol))
Allocate (Elevation(RowCol),Moisture(RowCol))
Allocate (Thiessen_p(RowCol),Thiessen_E(RowCol),Thiessen_T(RowCol),Watershed(RowCol))
Allocate (UH_Min(NCell),UH_MAX(NCell))
Allocate (UHR_Min(NSubs),UHR_MAX(NSubs))
Allocate (UH(NCell,0:NU),UH_River(NSubs,0:NU))		!IUH of grid cell and river
Allocate (P(Nr,NP),PET(Nr,NE),T(Nr,NTT),Year(Nr),Month(Nr),Day(Nr),Hour(Nr),MON(12),ND(Nr),Hour_Quarter(Nr))
Allocate (OUT_RS(N1,RowCol),OUT_RI(N2,RowCol),OUT_RG(N3,RowCol),OUT_SM(N4,RowCol))
Allocate (OUT_ET(N5,RowCol),S_INT(RowCol),S_DEP(RowCol))
Allocate (Rain_h(NR),TEMP(NR),Interc_h(NR),Infil_h(NR),ET_H(NR),Perco_h(NR),RS_H(NR))
Allocate (RG_H(NR),GT_H(NR),QS(NR),QI(NR),QG(NR),sm_h(NR),RI_H(NR))
Allocate (Perco_S(NR,NSubs),PET_S(NR,NSubs),ET_S(NR,NSubs),QS_S(NR,NSubs),QI_S(NR,NSubs))
Allocate (Kg_Sub(NSubs),Ki_Sub(NSubs),V_EG(NSubs),GT_S(0:nr,NSubs),NSM(n4),Snow(RowCol),Qs_cell(Nr),Qi_cell(Nr))
Allocate (No_Sub(NSubs),ET(RowCol),QG_s(Nr,NSubs),NSP(5),Qm(NR))

! Each month's number of days; ! added by Ali Safari 20/04/2018
MON(1)=31
MON(2)=28
MON(3)=31
MON(4)=30
MON(5)=31
MON(6)=30
MON(7)=31
MON(8)=31
MON(9)=30
MON(10)=31
MON(11)=30
MON(12)=31

!		input spatial parameters
OPEN (100,FILE=TRIM(WetSpa_WrkDir)//'\ArcView\ASCii\Temp_Model2\Runoff_Co.TXT',STATUS='old')
OPEN (110,FILE=TRIM(WetSpa_WrkDir)//'\ArcView\ASCii\Temp_Model2\FieldCap.TXT',STATUS='old')
OPEN (120,FILE=TRIM(WetSpa_WrkDir)//'\ArcView\ASCii\Temp_Model2\Porosity.TXT',STATUS='old')
OPEN (130,FILE=TRIM(WetSpa_WrkDir)//'\ArcView\ASCii\Temp_Model2\Conductivity.TXT',STATUS='old')
OPEN (140,FILE=TRIM(WetSpa_WrkDir)//'\ArcView\ASCii\Temp_Model2\Poreindex.TXT',STATUS='old')
OPEN (150,FILE=TRIM(WetSpa_WrkDir)//'\ArcView\ASCii\Temp_Model2\Depression.TXT',STATUS='old')
OPEN (160,FILE=TRIM(WetSpa_WrkDir)//'\ArcView\ASCii\Temp_Model2\Interc_max.TXT',STATUS='old')
OPEN (170,FILE=TRIM(WetSpa_WrkDir)//'\ArcView\ASCii\Temp_Model2\Interc_min.TXT',STATUS='old')
OPEN (180,FILE=TRIM(WetSpa_WrkDir)//'\ArcView\ASCii\Temp_Model2\Residual.TXT',STATUS='old')
OPEN (190,FILE=TRIM(WetSpa_WrkDir)//'\ArcView\ASCii\Temp_Model2\Rootdepth.TXT',STATUS='old')
OPEN (200,FILE=TRIM(WetSpa_WrkDir)//'\ArcView\ASCii\Temp_Model2\Slope.TXT',STATUS='old')
OPEN (210,FILE=TRIM(WetSpa_WrkDir)//'\ArcView\ASCii\Temp_Model2\Wiltingpoint.TXT',STATUS='old')
OPEN (220,FILE=TRIM(WetSpa_WrkDir)//'\ArcView\ASCii\Temp_Model2\Thiessen_P.TXT',STATUS='old')
OPEN (230,FILE=TRIM(WetSpa_WrkDir)//'\ArcView\ASCii\Temp_Model2\Thiessen_E.TXT',STATUS='old')
OPEN (240,FILE=TRIM(WetSpa_WrkDir)//'\ArcView\ASCii\Temp_Model2\Watershed.TXT',STATUS='old')
OPEN (250,FILE=TRIM(WetSpa_WrkDir)//'\ArcView\ASCii\Temp_Model2\elevation.TXT',STATUS='old')
IF (K_Snow .GT. 0) THEN
	OPEN (260,FILE=TRIM(WetSpa_WrkDir)//'\ArcView\ASCii\Temp_Model2\Thiessen_T.TXT',STATUS='old')
ENDIF
IF (K_ss<0.0) THEN
	OPEN (270,FILE=TRIM(WetSpa_WrkDir)//'\ArcView\ASCii\Temp_Model2\Moisture.TXT',STATUS='old')
ENDIF

	READ (100,*)
	READ (110,*)
	READ (120,*)
	READ (130,*)
	READ (140,*)
	READ (150,*)
	READ (160,*)
	READ (170,*)
	READ (180,*)
	READ (190,*)
	READ (200,*)
	READ (210,*)
	READ (220,*)
	READ (230,*)
	READ (240,*)
	READ (250,*)
	IF (K_Snow .GT. 0) THEN
		READ (260,*)
	ENDIF
	IF (K_ss<0.0) THEN
		READ (270,*)
	ENDIF

DO i=1,RowCol
	READ (100,*)  HELP,HELP, Runoff_Co(i)
	READ (110,*)  HELP,HELP, FieldCap(i)
	READ (120,*)  HELP,HELP, Porosity(i)
	READ (130,*)  HELP,HELP, Conductivity(i)
	READ (140,*)  HELP,HELP, Poreindex(i)
	READ (150,*)  HELP,HELP, Depression(i)
	READ (160,*)  HELP,HELP, Interc_MAX(i)
	READ (170,*)  HELP,HELP, Interc_Min(i)
	READ (180,*)  HELP,HELP, Residual(i)
	READ (190,*)  HELP,HELP, Rootdepth(i)
	READ (200,*)  HELP,HELP, Slope(i)
	READ (210,*)  HELP,HELP, Wiltingpoint(i)
	READ (220,*)  HELP,HELP, Thiessen_P(i)
	READ (230,*)  HELP,HELP, Thiessen_E(i)
	READ (240,*)  HELP,HELP, Watershed(i)
	READ (250,*)  HELP,HELP, Elevation(i)
	IF (K_Snow .GT. 0) THEN
		READ (260,*)  HELP,HELP, Thiessen_T(i)
	ENDIF
	IF (K_ss<0.0) THEN
		READ (270,*)  HELP,HELP, Moisture(i)
		IF (Porosity(i)>0.0) THEN
			Moisture(i)=Moisture(i)*Porosity(i)	!initial soil moisture
		ENDIF
	ENDIF
ENDDO

Do i=100,250,10
	CLOSE (i)
ENDDO

IF (K_Snow .GT. 0) THEN
	CLOSE (260)
ENDIF
IF (K_ss .LT. 0) THEN
	CLOSE (270)
ENDIF
!-------------------------------------------------------------
NSP(1)=N1
NSP(2)=N2
NSP(3)=N3
NSP(4)=N4
NSP(5)=N5
NSP_max =0
Do i=1,5
	NSP_max = Max(NSP_max, NSP(i))
ENDDO
Allocate (OUTPUT(5,NSP_max,8), tt(5,NSP_max,2))
IF (NSP_max>0) THEN
	Do i=1,5
		Do j=1,NSP_max
			Do k=1,8
				OUTPUT(i,j,k)=0.0
			ENDDO
		ENDDO
	ENDDO
	Do i=1,5
		Do j=1,NSP_max
			Do k=1,2
				tt(i,j,k)=0
			ENDDO
		ENDDO
	ENDDO

	OPEN (10,FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\MetaData_M2.txt',STATUS='old')
	kkk=NSubs+55
	Do i= 1, kkk
		READ (10,*)
	ENDDO

	IF (N1>0) THEN
		Do k=1, N1
			READ (10,*) tt(1,k,1), tt(1,k,2)
		ENDDO
	ENDIF
	READ (10,*)
	IF (N2>0) THEN
		Do k=1, N2
			READ (10,*) tt(2,k,1), tt(2,k,2)
		ENDDO
	ENDIF
	READ (10,*)
	IF (N3>0) THEN
		Do k=1, N3
			READ (10,*) tt(3,k,1), tt(3,k,2)
		ENDDO
	ENDIF
	READ (10,*)
	IF (N4>0) THEN
		Do k=1, N4
			READ (10,*) tt(4,k,1), tt(4,k,2)
		ENDDO
	ENDIF
	READ (10,*)
	IF (N5>0) THEN
		Do k=1, N5
			READ (10,*) tt(5,k,1), tt(5,k,2)
		ENDDO
	ENDIF
	CLOSE (10)
ENDIF
Print *
!--------------------------------------------------
!**************************************************
!	              	input IUH
IF (LChoice==1) THEN
	OPEN (300, FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\UH_Cell_h.txt',STATUS='old')
ELSE
	OPEN (300, FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\UH_Cell_s.txt',STATUS='old')
	IF (NQ_Sub>0) THEN
		OPEN (800,FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\Q_Sub.txt')
		WRITE(800,80) (No_Sub(i),i=1,NQ_Sub)
	ENDIF
80	FORMAT("Year MM  DD Hour ",'//fmt_huge//'(I8))
ENDIF
DO i=1,NCell
	READ (300,*) UH_Min(i),UH_MAX(i),(uh(i,j),j=UH_Min(i),UH_MAX(i))
ENDDO
CLOSE (300)

OPEN (400, FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\UH_River.txt',STATUS='old')
DO i=1,NSubs
	READ (400,*) UHR_Min(i),UHR_MAX(i),(UH_River(i,j),j=UHR_Min(i),UHR_MAX(i))
ENDDO
CLOSE (400)
!**************************************************
! input Rainfall and Potential Evapotranspiration data
!**************************************************
OPEN (1,FILE=TRIM(WetSpa_WrkDir)//'\Model\Input\P.txt',STATUS='old')
OPEN (2,FILE=TRIM(WetSpa_WrkDir)//'\Model\Input\PET.txt',STATUS='old')
	IF (K_Snow >= 0.0) THEN
		OPEN (3,FILE=TRIM(WetSpa_WrkDir)//'\Model\Input\T.txt',STATUS='old')
		READ (3,*) 
	ENDIF
	READ (1,*) 
	READ (2,*)

DO i=1,Nr
	READ (1,*) Year(i),Month(i),Day(i),Hour_Quarter(i),(P(i,j),j=1,NP)
	READ (2,*) HELP,HELP,HELP,HELP,(PET(i,j),j=1,NE)
	IF (K_Snow>=0.0) THEN
		READ (3,*) HELP,HELP,HELP,HELP,(T(i,j), j=1,NTT)
	ENDIF
! 	Calculate Number Of Days In A Given Year
110	ND(i)=0
	IF (MOD(Year(i),4)==0) THEN
		MON(2)=29
	ELSE
		MON(2)=28
	ENDIF
	IF (Month(i)==1) THEN
		ND(i)=Day(i)
	ELSE
		Do j = 1, Month(i)-1
			ND(i)=ND(i)+MON(j)
		ENDDO
		ND(i)=ND(i)+Day(i)    
	ENDIF
ENDDO
CLOSE (1)
CLOSE (2)
CLOSE (3)

!		initialization
DO i=1,RowCol
	IF (N1>0) THEN
		DO  K=1,N1
			OUT_RS(k,i)=0.0
		ENDDO
	ENDIF
	IF (N2>0) THEN
		DO  K=1,N2
			OUT_RI(k,i)=0.0
		ENDDO
	ENDIF
	IF (N3>0) THEN
		DO  K=1,N3
			OUT_RG(k,i)=0.0
		ENDDO
	ENDIF
	IF (N4>0) THEN
		DO  K=1,N4
			OUT_SM(k,i)=0.0
		ENDDO
	ENDIF
	IF (N5>0) THEN
		DO  K=1,N5
			OUT_ET(k,i)=0.0
		ENDDO
	ENDIF
	S_INT(i)=0.0	!initial interception storage
	S_DEP(i)=0.0	!initial Depression storage
ENDDO

IF (K_ss .GE. 0.0) THEN
	DO i=1,RowCol
		IF (FieldCap(i)>0.0) THEN
			Moisture(i) = FieldCap(i)*K_ss	!initial soil moisture
		ELSE
			Moisture(i) = -1
		ENDIF
	ENDDO
ENDIF

DO i=1,Nr
	Rain_h(i)=0.0
	TEMP(i)=0.0
	Interc_h(i)=0.0
	Infil_h(i)=0.0
	ET_H(i)=0.0 
	Perco_h(i)=0.0
	RS_H(i)=0.0
	RI_H(i)=0.0
	RG_H(i)=0.0
	GT_H(i)=0.0
	QS(i)=0.0
	QI(i)=0.0
	QG(i)=0.0
	sm_h(i)=0.0
	DO j=1,NSubs
		Perco_S(i,j)=0.0
		PET_S(i,j)=0.0
		ET_S(i,j)=0.0
		QS_S(i,j)=0.0
		QI_S(i,j)=0.0
	ENDDO
ENDDO

DO i=1,NSubs
	Kg_Sub(i)=Kg*(Slope_Sub(i)/Slope_tot)**0.5	!baseflow flow recession coefficient
	Ki_Sub(i)=Ki*(Slope_Sub(i)/Slope_tot)**2.0
	V_EG(i)=0.0
	GT_S(0,i)=g0
ENDDO

DO i=1,N4
	NSM(i)=0
ENDDO

DO m=1,RowCol
	IF (Month(1)==11) THEN
		Snow(m)=15.0
	ELSEIF (Month(1)==12) THEN
		Snow(m)=25.0
	ELSEIF (Month(1)==1) THEN
		Snow(m)=35.0
	ELSEIF (Month(1)==2) THEN
		Snow(m)=45.0
	ELSE
		Snow(m)=0.0
	ENDIF
ENDDO
!Write(*, '("****.Calculating outflow hydrograph and water balance:")')		! Progress bar 4
!WRITE (*,*) '	..\OUTPUT\Q_tot.txt'
!WRITE (*,*) '	..\OUTPUT\Balance.txt'
!WRITE (*,*) 
!	========================================================
!      ************* model simulation *************
!	========================================================
OPEN (3,FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\Balance.txt')
OPEN (4,FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\Q_tot.txt')

WRITE (3,'(A64,1x,A)') '--> Applied model: RelDir_VMM_Model2_Fast_PEST.exe for the catchment:', (WatershedName)
WRITE (3,'(A,I3,A)')"-->",n_Par," WetSpa global model parameters and their values:"
WRITE (3,'(4x,20(A10,1x),'//fmt_huge//'(A14))')(WGParName(i),i=1,n_Par)
WRITE (3,'(1F10.4,1x,1F10.8,1x,2(F10.5,1x),3(F10.2,1x),2(F10.5,1x),1(F10.2,1x),2(F10.5,1x),'//fmt_huge//'(F14.7,1x))') (WetSpaGParVal(j),j=1,n_Par)
WRITE (3,*) repeat('-',150)
WRITE (4,'(A64,1x,A)') '--> Applied model: RelDir_VMM_Model2_Fast_PEST.exe for the catchment:', (WatershedName)
WRITE (4,'(A,I3,A)')"-->",n_Par," WetSpa global model parameters and their values:"
WRITE (4,'(4x,20(A10,1x),'//fmt_huge//'(A14))')(WGParName(i),i=1,n_Par)
WRITE (4,'(1F10.4,1x,1F10.8,1x,2(F10.5,1x),3(F10.2,1x),2(F10.5,1x),1(F10.2,1x),2(F10.5,1x),'//fmt_huge//'(F14.7,1x))') (WetSpaGParVal(j),j=1,n_Par)
WRITE (4,*) repeat('-',122)

IF (K_Snow>=0.0) THEN
	write (3,'("Year MM  DD Hour Precipitation Interception SoilMoisture Infiltration Evaporation  Percolation SurfaceRunoff   InterFlow  GroundWFlow  TotalRunoff       GT_H	      TEMP")')
	write (4,'("Year MM  DD Hour     Rainfall     S.Runoff    InterFlow      GW.Flow    TotalFlow    T(°c)")')
ELSE
	write (3,'("Year MM  DD Hour Precipitation Interception SoilMoisture Infiltration Evaporation  Percolation SurfaceRunoff   InterFlow  GroundWFlow  TotalRunoff       GT_H")')
	write (4,'("Year MM  DD Hour     Rainfall     S.Runoff    InterFlow      GW.Flow    TotalFlow")')
ENDIF

If (ModelCalls_nr==1) Then
	OPEN (101,FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\PEST_Runtime_report.txt', Action='Write',STATUS='unknown')
	WRITE (101, *)
	WRITE (101, *)
	WRITE (101, *)'		Calibrating Fully Distributed WetSpa Model using PEST program'
	WRITE (101, *) Repeat("-", 121)
	WRITE (101, *)  "Call_Number      Start_Date      Start_Time"
	WRITE (101, '(I10,7x,A10,6x,A10)') ModelCalls_nr,Trim(DATE),Trim(TIME)
Else
	INQUIRE(FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\PEST_Runtime_report.txt', exist=exist)
	IF (exist) then
		OPEN (101,FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\PEST_Runtime_report.txt', STATUS="old", POSITION="append", ACTION="write")
		WRITE (101, *) Repeat("-", 121)
		WRITE (101, '(I10,7x,A10,6x,A10)') ModelCalls_nr,Trim(DATE),Trim(TIME)
	ELSE
		OPEN (101,FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\PEST_Runtime_report.txt', STATUS="new", ACTION="write")
		WRITE (101, *)
		WRITE (101, *)
		WRITE (101, *)'		Calibrating Fully Distributed WetSpa Model using PEST program'
		WRITE (101, *) Repeat("-", 121)
		WRITE (101, *)  "Call_Number      Start_Date      Start_Time"
		WRITE (101, '(I10,7x,A10,6x,A10)') ModelCalls_nr,Trim(DATE),Trim(TIME)
	END IF
Endif

NUnit=0												!cell unit
PPP=1
CellnumberTemP=0
v_sm=0.0
v_Rain=0.0	
V_EI=0.0
v_Interc=0.0
v_netP=0.0
v_RS=0.0
v_Infil=0.0
V_ED=0.0
v_Depre=0.0
V_ES=0.0
v_RI=0.0
v_Perco=0.0
v_run=0.0
TimeLeft=0.0
Runtime=0.0
TimePassed=0
MMM=1
CALL CPU_TIME(T3)
!WRITE (*,'(" *****.Calculating outflow hydrograph and water balance:")') 
!	Print*	! 1
!	Print*	! 2
!	Print*	! 3
PRINT*, 'Number of grid cells within the study area: ', nCell
! LOOP OVER ALL ROWS AND COLUMNS  ===================================================
DO m=1,RowCol
	CALL CPU_TIME(T4)
	CellnumberTemP=CellnumberTemP+1
	IF (Watershed(m)<0 .or. Runoff_Co(m)<0.0 .or. Thiessen_p(m)<0.0 .or. &
	Slope(m)<0.0 .or. Porosity(m)<0.0 .or. Rootdepth(m)<0.0) GOTO 200
	NUnit=NUnit+1								!cell unit
!	Percentage = (REAL(CellnumberTemP)/(REAL(RowCol))*100.0)
	Percentage = (REAL(NUnit)/(REAL(nCell))*100.0)
	MMM= int(0.02*RowCol**0.9439)
	If (Percentage>98.0) PPP=CellnumberTemP
	TimePassed=(T4-T1)
	Runtime=real(nCell)*real(TimePassed)/real(NUnit)
	TimeLeft=Runtime-TimePassed
	If(NUnit==1) Then
		!PRINT*,REPEAT( "-", 77)
!			Print*	! 1
!			WRITE (*,'("Auto-calibration of the fully-distributed WetSpa model by PEST")') 
!			Print*	! 1
!			WRITE (*,'("	for the catchment: ", A)') TRIM(WatershedName)
		Print*	! 1
		WRITE (*,'("   Progress %       Model Calls        Elapsed Time        Cells done!")')
		PRINT*,REPEAT( "-", 77)
		Print '(3x,f7.3,11x,I6,12x,I3,A,9x,I10)', Percentage, ModelCalls_nr,INT(TimePassed),' seconds',NUnit
	ENDIF
	IF (CellnumberTemP>PPP .and. NUnit>10) THEN
		PPP = PPP + MMM
		If ((TimePassed)<60.001) Print '(3x,f7.3,11x,I6,12x,I3,A,9x,I10)', Percentage, ModelCalls_nr,INT(TimePassed),' seconds',NUnit
		If (TimePassed>60.001 .and. TimePassed<3600.01) Print '(3x,f7.3,11x,I6,12x,f5.2,A,7x,I10)', Percentage, ModelCalls_nr,TimePassed/60.0,' minutes',NUnit
		If (TimePassed>3600.01 .and. TimePassed<86400.01) Print '(3x,f7.3,11x,I6,12x,f5.2,A,7x,I10)', Percentage, ModelCalls_nr,TimePassed/3600.0,' hours',NUnit
		If (TimePassed>86400.01 .and. TimePassed<2592000.01) Print '(3x,f7.3,11x,I6,12x,f5.2,A,7x,I10)', Percentage, ModelCalls_nr,TimePassed/86400.0,' days',NUnit
	ELSEIF (Runtime>2592000) Then
			Print*
			IF (TimePassed>60.001 .and. TimePassed<3600.01) Print '(A,f7.3,A)', "Elapsed Time=",TimePassed/60, " minutes!"
			IF (TimePassed>3600.01 .and. TimePassed<86400.01) Print '(A,f7.3,A)', "Elapsed Time=",TimePassed/3600, " hours!"
			IF (TimePassed>86400.01 .and. TimePassed<2592000.01) Print '(A,f7.3,A)', "Elapsed Time=",TimePassed/86400, " days!"
			IF (TimePassed>2592000.01) Print '(A,f7.3,A)', "Predicted runtime of the model=",Runtime/2592000, " months per each run!"
			IF (TimePassed>2592000.01) Print*, 'Warning! It may take months to calibrate this model! You better forget it!'
	ENDIF
	DO j=1,Nr
		Qs_cell(j)=0.0
		Qi_cell(j)=0.0
	ENDDO
!		LOOP OVER ALL TIME PERIODS  ===================================================
	DO i=1,Nr
		tt0=Year(i)*1000000+Month(i)*10000+Day(i)*100+Hour_Quarter(i)
!		PRECIPITATION AND PET FOR EACH GRID CELL  **************************
		v_Rain=P(i,Thiessen_P(m))
		v_PET=PET(i,Thiessen_E(m))*K_ep

!		SNOWMELT *******************
		IF (K_Snow<0.0) THEN
			v_sm=0.0
			GOTO 152
		ELSE
			T_cell=T(i,Thiessen_T(m))
		ENDIF
		IF (T_cell<=T0) THEN
			v_sm=0.0
			Snow(m)=Snow(m)+v_Rain		
			V_EI=0.0
			v_Interc=0.0
			S_INT(m)=0.0		
			v_netP=0.0
			v_RS=0.0
			v_Infil=0.0
			V_ED=0.0
			v_Depre=0.0
			S_DEP(m)=0.0	
			V_ES=0.0
			v_RI=0.0
			v_Perco=0.0
			GOTO 180
		ELSEIF (Snow(m)<=0.0) THEN
			v_sm=0.0
			GOTO 152 
		ELSE
			v_sm=min((K_Snow*(T_cell-T0)*dt/24+K_Rain*v_Rain*(T_cell-T0)*dt/24),Snow(m))
			Snow(m)=Snow(m)-v_sm
		ENDIF
!		INTERCEPTION  *********************************************************
152		IF (v_Rain>0.0 .or. S_INT(m)>0.0) THEN
			C_max=Interc_MAX(m)
			C_min=Interc_min(m)
			ND0=ND(i)
			Cap_I=CAPACITY_I(ND0,C_Max,C_Min)	!calculate interception capacity
			IF (v_PET<S_INT(m)) THEN
				V_EI=v_PET							!evaporation from interception storage						
			ELSE
				V_EI=S_INT(m)
			ENDIF
			IF (v_Rain<=(Cap_I-S_INT(m))) THEN
				v_Interc=v_Rain		!interception
			ELSE
				v_Interc=MAX(0.0,Cap_I-S_INT(m))
			ENDIF
			S_INT(m)=MAX(0.0,S_INT(m)+v_Interc-V_EI)	!interception storage
			v_netP=v_Rain-v_Interc							!net Rainfall to the ground
		ELSE
			V_EI=0.0
			v_Interc=0.0
			S_INT(m)=0.0
			v_netP=0.0
		ENDIF
!		RAINFALL EXCESS AND INFILTRATION *************************************
		v_netP=v_netP+v_sm

		IF (v_netP>0.0) THEN

			IF (v_netP>=P_max) THEN
				cp=1.0
			ELSE
				cp=K_run-(K_run-1.0)*v_Rain/P_max
			ENDIF

			IF (Moisture(m)>Porosity(m)) THEN					!for saturation overland flow
				TEMP1 = Moisture(m)-Porosity(m)
				v_RS=v_RS+TEMP1
				v_Infil=Max(0.0,v_Infil-TEMP1)
				Moisture(m)=Porosity(m)
			ENDIF
			IF (v_RS<0.000001) THEN
				v_RS=0.0
			ENDIF
			IF (Runoff_Co(m)>0.99) THEN
				v_run=1.0
			ELSEIF (Interc_MAX(m)<0.01) THEN
				v_run=K_IMP+(Runoff_Co(m)-K_IMP)*(Moisture(m)/Porosity(m))**cp    
			ELSE 	
				v_run=Runoff_Co(m)*(Moisture(m)/Porosity(m))**cp    
			ENDIF   
			v_RS = v_netP*v_run								!Rainfall excess
			v_Infil=v_netP*(1-v_run)						!infiltration
			Moisture(m)=Moisture(m)+v_Infil							!add to water content
		ELSE
			v_RS=0.0
			v_Infil=0.0
		ENDIF
!			DEPRESSION AND OVERLAND FLOW  ******************************************
		IF (v_RS>0.0 .and. Depression(m)>0.0) THEN
			IF ((v_PET-V_EI)<S_DEP(m)) THEN
				V_ED=v_PET-V_EI				!evaporation from Depression storage
			ELSE
				V_ED=S_DEP(m)
			ENDIF
			s_dep1=S_DEP(m) 
			IF (s_dep1> Depression(m)) THEN
				s_dep1=0.9*Depression(m)
			ENDIF	
			v_cRain=v_RS-Depression(m)*LOG(1.0-s_dep1/Depression(m))
			v_Depre=v_RS*EXP(0.0-v_cRain/Depression(m))	!Depression
			S_DEP(m)=MAX(0.0,S_DEP(m)+v_Depre-V_ED)		!Depression storage
			IF (S_DEP(m)>=Depression(m)) THEN
				v_Depre=Depression(m)-s_dep1
				S_DEP(m)=Depression(m)
			ENDIF
			v_RS=v_RS-v_Depre								!overland flow
		ELSEIF (S_DEP(m)>0.0) THEN
			IF ((v_PET-V_EI)<S_DEP(m)) THEN
				V_ED=v_PET-V_EI
			ELSE
				V_ED=S_DEP(m)
			ENDIF
			v_run=Runoff_Co(m)*Moisture(m)/Porosity(m)		       
			v_Infil=MAX(0.0,(S_DEP(m)-V_ED)*(1-v_run))	!infiltration
			v_Depre=0.0
			S_DEP(m)=S_DEP(m)-V_ED-v_Infil
			v_RS=0.0
		ELSE
			V_ED=0.0
			v_Depre=0.0
			S_DEP(m)=0.0
			v_RS=0.0
		ENDIF	
!		INTERFLOW   *********************************************************
		TEMP1=Porosity(m)-Residual(m)
		TEMP2=Moisture(m)-Residual(m)
		IF (TEMP2>0) THEN	!Interflow
		!	v_RI=Ki*Slope(m)*Conductivity(m)*(TEMP2/TEMP1)**Poreindex(m)  ! by Liu, 2004
			v_RI=Ki_Sub(Watershed(m))*Slope(m)*Conductivity(m)*(TEMP2/TEMP1)**Poreindex(m)  ! by Ali Safari, June 2018
		ELSE
			v_RI=0.0
		ENDIF
		IF (v_RI>TEMP2) Then
			v_RI = TEMP2 !maximum possible
		ENDIF
		Moisture(m) = Moisture(m)-v_RI
!		EVAPOTRANSPIRATION FROM SOIL  ***************************************
		IF (Moisture(m)>Residual(m)) THEN
			IF (Moisture(m)<FieldCap(m)) THEN
				V_ES=(v_PET-V_EI-V_ED)*((Moisture(m)-Wiltingpoint(m))/(FieldCap(m)-Wiltingpoint(m)))
			ELSE
				V_ES=MAX(0.0,v_PET-V_EI-V_ED)
			ENDIF
		ELSE
			V_ES=0.0
		ENDIF

		IF (Interc_MAX(m)<0.01) THEN
			V_ES=V_ES*0.3		!for urban Areas				
		ENDIF

		IF (V_ES>(Moisture(m)-Residual(m))) THEN 
			V_ES = Moisture(m)-Residual(m) !maximum possible
			Moisture(m) = Moisture(m)-V_ES
		ENDIF
!		GROUNDWATER RECHARGE  *********************************************
		IF (Moisture(m)>Residual(m)) THEN	!percolation
			v_Perco = Conductivity(m)*((Moisture(m)-Residual(m))/TEMP1)**Poreindex(m) 
		ELSE
			v_Perco = 0.0
		ENDIF

		IF (v_Perco > (Moisture(m)-Residual(m))) THEN 
			v_Perco = Moisture(m)-Residual(m)	!maximum possible
			Moisture(m) = Moisture(m)-v_Perco
		ENDIF
!		FLOW ROUTING *********************************************************
		IF (v_RS>0.0) THEN						
			DO k=UH_Min(NUnit),UH_MAX(NUnit)
				nt=k+i+1										!time step 
				IF (nt>nr) THEN
					GOTO 160
				ENDIF
				Qs_cell(nt)=Qs_cell(nt)+v_RS/1000.0*uh(NUnit,k)*Area/dt/3600.0
			ENDDO
		ENDIF

160		IF (v_RI>0.0) THEN
			DO k=UH_Min(NUnit),UH_MAX(NUnit)
				nt=k+i+1										!time step 
				IF (nt>nr) THEN
					GOTO 180
				ENDIF
				Qi_cell(nt)=Qi_cell(nt)+v_RI/1000.0*uh(NUnit,k)*Area/dt/3600.0
			ENDDO
		ENDIF									

		IF (LChoice==1) THEN	
			QS(i)=QS(i)+Qs_cell(i)	!summation of Qs_cell	
			QI(i)=QI(i)+Qi_cell(i)	!summation of Qi_cell
		ELSE
			QS_S(i,Watershed(m))=QS_S(i,Watershed(m))+Qs_cell(i)
			QI_S(i,Watershed(m))=QI_S(i,Watershed(m))+Qi_cell(i)
		ENDIF
!		Water Balance *********************************************************
180		Rain_h(i)=Rain_h(i)+v_Rain/NCell
		IF (K_Snow>=0.0) THEN
			TEMP(i)=TEMP(i)+T_cell/NCell
		ENDIF
		Interc_h(i)=Interc_h(i)+v_Interc/NCell
		sm_h(i)=sm_h(i)+Moisture(m)/NCell
		Infil_h(i)=Infil_h(i)+v_Infil/NCell
		ET_H(i)=ET_H(i)+(V_EI+V_ED+V_ES)/NCell
		RS_H(i)=RS_H(i)+v_RS/NCell
		RI_H(i)=RI_H(i)+v_RI/NCell
		Perco_S(i,Watershed(m))=Perco_S(i,Watershed(m))+v_Perco/CELL_SUB(Watershed(m))
		PET_S(i,Watershed(m))=PET_S(i,Watershed(m))+v_PET/CELL_SUB(Watershed(m))
		ET_S(i,Watershed(m))=ET_S(i,Watershed(m))+(V_EI+V_ED+V_ES)/CELL_SUB(Watershed(m))
		ET(m)=V_EI+V_ED+V_ES
!		Spatial Output Calculation **************************************
		IF (NSP(1)>0) THEN
			DO k=1,NSP(1)
				IF (tt0>=tt(1,k,1) .and. tt0<=tt(1,k,2)) THEN
					out_rs(k,m)=out_rs(k,m)+v_RS
				ENDIF
			ENDDO

		ENDIF
		IF (NSP(2)>0) THEN
			DO k=1,NSP(2)
				IF (tt0>=tt(2,k,1) .and. tt0<=tt(2,k,2)) THEN
					OUT_RI(k,m)=OUT_RI(k,m)+v_RI
				ENDIF
			ENDDO
		ENDIF
		IF (NSP(3)>0) THEN
			DO k=1,NSP(3)
				IF (tt0>=tt(3,k,1) .and. tt0<=tt(3,k,2)) THEN
					OUT_RG(k,m)=OUT_RG(k,m)+v_Perco
				ENDIF
			ENDDO
		ENDIF
		IF (NSP(4)>0) THEN
			DO k=1,NSP(4)
				IF (tt0>=tt(4,k,1) .and. tt0<=tt(4,k,2)) THEN
					OUT_SM(k,m)=OUT_SM(k,m)+Moisture(m)
					IF (NUnit==1) THEN
						NSM(k)=NSM(k)+1
					ENDIF
				ENDIF
			ENDDO
		ENDIF
		IF (NSP(5)>0) THEN
			DO k=1,NSP(5)
				IF (tt0>=tt(5,k,1) .and. tt0<=tt(5,k,2)) THEN
					OUT_ET(k,m)=OUT_ET(k,m)+ET(m)
				ENDIF
			ENDDO
		ENDIF
	ENDDO
200	CONTINUE
ENDDO
PRINT*,REPEAT( "-", 77)

!	INTEGRATION *********************************************************
PRINT *

DO i=1,Nr
!	GROUNDWATER RESERVOIR ***********************************************
	NRiver=0													!number of channels
	V_EGmin=0.0
	DO j=1,NSubs
		NRiver=NRiver+1
!		V_RG=Kg_Sub(j)*GT_S(i-1,j)**2.0							!non-linear
		V_RG=Kg_Sub(j)*GT_S(i-1,j)
		QG_s(i,j)=V_RG*CELL_SUB(j)*Area/1000/dt/3600			
		V_EG(j)=(PET_S(i,j)-ET_S(i,j))*GT_S(i-1,j)/g_Max
		GT_S(i,j)=GT_S(i-1,j)+Perco_S(i,j)-V_RG-V_EG(j)
		Perco_h(i)=Perco_h(i)+Perco_S(i,j)*CELL_SUB(j)/NCell
		RG_H(i)=RG_H(i)+V_RG*CELL_SUB(j)/NCell
		GT_H(i)=GT_H(i)+GT_S(i,j)*CELL_SUB(j)/NCell
		IF (V_EG(j)>0.0) THEN										!total evapotraNSPiration
			ET_H(i)=ET_H(i)+V_EG(j)*CELL_SUB(j)/NCell
			V_EGmin=MAX(V_EGmin,V_EG(j))
		ENDIF

		DO k=UHR_Min(NRiver),UHR_MAX(NRiver)						!base flow routing
			nt=k+i	
			IF (nt>nr) THEN
				GOTO 210
			ENDIF
			QG(nt)=QG(nt)+QG_s(i,j)*UH_River(NRiver,k)
		ENDDO

!		DISCHARGE AT SUBWATERSHED OUTLET *******************************
210		IF (LChoice==2) THEN						
			IF (NQ_Sub>0) THEN												
				DO m=1,NQ_Sub
					IF (j==No_Sub(m)) THEN
						QS_S(i,m)=QS_S(i,m)+QI_S(i,m)+QG_s(i,m)
					ENDIF
				ENDDO
			ENDIF	
!			OUTFLOW AT WATERSHED OUTLET  ****************************
			DO k=UHR_Min(NRiver),UHR_MAX(NRiver)	!river damping
           		nt=k+i
				IF (nt>nr) THEN
					GOTO 220
				ENDIF
           		QS(nt)=QS(nt)+QS_S(i,j)*UH_River(NRiver,k)
           		QI(nt)=QI(nt)+QI_S(i,j)*UH_River(NRiver,k)
  			ENDDO
		ENDIF
220		CONTINUE
	ENDDO

	IF (NSP(5)>0 .and.V_EGmin>0.0) THEN	 
		DO k=1,NSP(5)
			DO m=1,RowCol
				IF (Watershed(m)>0 .and. tt0>=tt(5,k,1) .and. tt0<=tt(5,k,2)) THEN
					OUT_ET(k,m)=OUT_ET(k,m)+V_EG(Watershed(m))
				ENDIF
			ENDDO
		ENDDO
	ENDIF
	
!	Discharge and water balance OUTPUT
	Q_tot = qs(i)+qi(i)+qg(i)
	IF (K_Snow>=0.0) THEN
		write(4,'(I4,1x,2(I2.2,1x),1(F5.2,x),'//fmt_huge//'(F12.4,1x))') Year(i),Month(i),Day(i),Hour_Quarter(i), &
		Rain_h(i),QS(i),QI(i),QG(i),Q_tot,TEMP(i)
		write(3,'(I4,1x,2(I2.2,1x),1(F5.2,x),'//fmt_huge//'(F12.4,1x))') Year(i),Month(i),Day(i),Hour_Quarter(i), &
		Rain_h(i),Interc_h(i),sm_h(i),Infil_h(i),ET_H(i),Perco_h(i),RS_H(i), &
		RI_H(i),RG_H(i),RS_H(i)+RI_H(i)+RG_H(i),GT_H(i),TEMP(i)
	ELSE
		write(4,'(I4,1x,2(I2.2,1x),1(F5.2,x),'//fmt_huge//'(F12.4,1x))') Year(i),Month(i),Day(i),Hour_Quarter(i), &
		Rain_h(i),QS(i),QI(i),QG(i),Q_tot
		write(3,'(I4,1x,2(I2.2,1x),1(F5.2,x),'//fmt_huge//'(F12.4,1x))') Year(i),Month(i),Day(i),Hour_Quarter(i), &
		Rain_h(i),Interc_h(i),sm_h(i),Infil_h(i),ET_H(i),Perco_h(i),RS_H(i), &
		RI_H(i),RG_H(i),RS_H(i)+RI_H(i)+RG_H(i),GT_H(i)
	ENDIF

	IF (LChoice==2 .and. NQ_Sub>0) THEN
		write(8,'(I4,2(I2.2,1x),1(F5.2,x),'//fmt_huge//'(F12.4))') Year(i),Month(i),Day(i),Hour_Quarter(i),(QS_S(i,j),j=1,NQ_Sub)
	ENDIF

ENDDO

INQUIRE(FILE=TRIM(WetSpa_WrkDir)//'\Model\Input\Q.txt', exist=exist)
IF (exist) then
	WRITE (*,'("*****.Preparing model residuals...")') 
	PRINT *,'	..\Output\Residuals.txt'
	PRINT *
	OPEN (201,FILE=TRIM(WetSpa_WrkDir)//'\Model\Input\Q.txt',STATUS="old",ACTION="read")
	OPEN (301,FILE=TRIM(WetSpa_WrkDir)//'\model\Output\Residuals.txt',STATUS="unknown",ACTION="write")
	Write(301,'(A61)') "Date(YearMmDd)  Time    Qmeasured  Qsimulated	 Residuals(m³/s)"
	READ(201,*)
	SUM_Sqrd_Residuals=0.0
	Do i=1,NR
		READ(201,*) Year(i),Month(i),Day(i),Hour_Quarter(i),Qm(i)
		Write (CHARACTER_Year,'(I4.4)') Year(i)
		Write (CHARACTER_Month,'(I2.2)') Month(i)
		Write (CHARACTER_Day,'(I2.2)') Day(i)
		Date_Value=CHARACTER_Year//CHARACTER_Month//CHARACTER_Day
		Q_tot = qs(i)+qi(i)+qg(i)
		Write(301,'(3x,A8,4x,F5.2,1x,3(F11.4,1x))') Date_Value,Hour_Quarter(i),Qm(i),Q_tot,Qm(i)-Q_tot
		SUM_Sqrd_Residuals=SUM_Sqrd_Residuals+(Qm(i)-Q_tot)**2.0
	ENDDO
	WRITE (101,'(A,I3,A)')"-->",n_Par," Model parameter values for this run:"
	WRITE (*,'(A,I3,A)')"-->",n_Par," Model parameter values for this run:"
	WRITE (101,'(4x,20(A10,1x),'//fmt_huge//'(A14))')(WGParName(j),j=1,n_Par)
	WRITE (101,'(1F10.4,1x,1F10.8,1x,2(F10.5,1x),3(F10.2,1x),2(F10.5,1x),1(F10.2,1x),2(F10.5,1x),'//fmt_huge//'(F14.7,1x))') (WetSpaGParVal(j),j=1,n_Par)
	WRITE (101,'(A100,1x,F14.1)') "The obtained value for Sum of Squared Residuals (the PEST objective function for this model run) is:",SUM_Sqrd_Residuals
	Do i=1,n_Par
		WRITE (*,'(i3,A1,A,A1,F12.6)') i,'-',WGParName(i),'=',WetSpaGParVal(i)
	ENDDO
	PRINT *
	WRITE (*,'(A,F14.3)') 'Sum of squared residuals (PEST objective function value)=', SUM_Sqrd_Residuals
ENDIF	
CLOSE(201)
CLOSE(301)
! -----------------------> Preparing spatial parameter maps **********************
IF (NSP_max>0) Then
	PRINT *,"Preparing spatial parameter maps..."
	PRINT *
ENDIF
!       SPATIAL OUTPUT *********************************************************
OPEN (16,FILE=TRIM(WetSpa_WrkDir)//'\Arcview\ASCii\Watershed.asc',STATUS='old')
	DO j=1,6
		READ (16,*) HELP1(j), HELP2(j)
	ENDDO
CLOSE (16)

IF (NSP(1)>0) THEN
	DO k=1,NSP(1)
		IF (k<10) THEN
			write (name1, '(I1)') k		 
			OPEN (5,FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\Runoff000'//name1//'.ASC')
		ELSEIF (k<100) THEN
			write (name2, '(I2)') k
			OPEN (5,FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\Runoff00'//name2//'.ASC')
		ELSEIF (k<1000) THEN
			write (name3, '(I3)') k
			OPEN (5,FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\Runoff0'//name3//'.ASC')
		ELSE 
			write (name4, '(I4)') k
			OPEN (5,FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\Runoff'//name4//'.ASC')
		ENDIF
		DO j=1,5
			write (5,*) HELP1(j),HELP2(j)
		ENDDO
		write (5,*) HELP1(6),"-1.0"
		DO m=1,RowCol
			IF (Watershed(m)<0.0 .or. out_rs(k,m)<0.0) THEN
				out_rs(k,m)=-1.0
			ENDIF
		ENDDO
		Do i=1,Nrows
			write (5,'('//fmt_huge//'(F10.3))') (out_rs(k,j), j=1,Ncols) 
		ENDDO
		CLOSE(5)
	ENDDO
ENDIF
230		FORMAT ('//fmt_huge//'(F10.3))

IF (NSP(2)>0) THEN
	DO k=1,NSP(2)
		IF (k<10) THEN		
			write (name1, '(I1)') k		 
			OPEN (5,FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\Interflow000'//name1//'.ASC')
		ELSEIF (k<100) THEN
			write (name2, '(I2)') k
			OPEN (5,FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\Interflow00'//name2//'.ASC')
		ELSEIF (k<1000) THEN
			write (name3, '(I3)') k
			OPEN (5,FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\Interflow0'//name3//'.ASC')
		ELSE
			write (name4, '(I4)') k
			OPEN (5,FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\Interflow'//name4//'.ASC')					
		ENDIF
		DO j=1,5
			write (5,*) HELP1(j),HELP2(j)
		ENDDO
		write (5,*) HELP1(6),"-1.0"
		DO m=1,RowCol
			IF (Watershed(m)<0.0 .or. OUT_RI(k,m)<0.0) THEN
				OUT_RI(k,m)=-1.0
			ENDIF
		ENDDO
		Do i=1,Nrows
			write (5,'('//fmt_huge//'(F10.3))') (OUT_RI(k,j), j=1,Ncols) 
		ENDDO
		CLOSE(5)
	ENDDO
ENDIF

IF (NSP(3)>0) THEN
	DO k=1,NSP(3)
		IF (k<10) THEN		 
			write (name1, '(I1)') k		 
			OPEN (5,FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\recharge000'//name1//'.ASC')
		ELSEIF (k<100) THEN
			write (name2, '(I2)') k
			OPEN (5,FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\recharge00'//name2//'.ASC')
		ELSEIF (k<1000) THEN
			write (name3, '(I3)') k
			OPEN (5,FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\recharge0'//name3//'.ASC')
		ELSE
			write (name4, '(I4)') k
			OPEN (5,FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\recharge'//name4//'.ASC')
		ENDIF
		DO j=1,5
			write (5,*) HELP1(j),HELP2(j)
		ENDDO
		write (5,*) HELP1(6),"-1.0"
		DO m=1,RowCol
			IF (Watershed(m)<0.0 .or. OUT_RG(k,m)<0.0) THEN
				OUT_RG(k,m)=-1.0
			ENDIF
		ENDDO
		Do i=1,Nrows
			write (5,'('//fmt_huge//'(F10.3))') (OUT_RG(k,j), j=1,Ncols) 
		ENDDO
		CLOSE(5)
	ENDDO
ENDIF

IF (NSP(4)>0) THEN
	DO k=1,NSP(4)
		IF (k<10) THEN		 
			write (name1, '(I1)') k		 
			OPEN (5,FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\moisture000'//name1//'.ASC')
		ELSEIF (k<100) THEN
			write (name2, '(I2)') k
			OPEN (5,FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\moisture00'//name2//'.ASC')
		ELSEIF (k<1000) THEN
			write (name3, '(I3)') k
			OPEN (5,FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\moisture0'//name3//'.ASC')
		ELSE
			write (name4, '(I4)') k
			OPEN (5,FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\moisture'//name4//'.ASC')
		ENDIF
		DO j=1,5
			write (5,*) HELP1(j),HELP2(j)
		ENDDO
		write (5,*) HELP1(6),"-1.0"
		DO m=1,RowCol
			IF (Watershed(m)<0.0 .or. OUT_SM(k,m)<0.0) THEN
				OUT_SM(k,m)=-1.0
			ELSE
				OUT_SM(k,m)=OUT_SM(k,m)/NSM(k)/Porosity(m)		!relative saturation
			ENDIF
		ENDDO
		Do i=1,Nrows
			write (5,'('//fmt_huge//'(F10.3))') (OUT_SM(k,j), j=1,Ncols) 
		ENDDO
		CLOSE(5)
	ENDDO
ENDIF

IF (NSP(5)>0) THEN
	DO k=1,NSP(5)
		IF (k<10) THEN		 
			write (name1, '(I1)') k		 
			OPEN (5,FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\evaporation000'//name1//'.ASC')
		ELSEIF (k<100) THEN
			write (name2, '(I2)') k
			OPEN (5,FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\evaporation00'//name2//'.ASC')
		ELSEIF (k<1000) THEN
			write (name3, '(I3)') k
			OPEN (5,FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\evaporation0'//name3//'.ASC')
		ELSE
			write (name4, '(I4)') k
			OPEN (5,FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\evaporation'//name4//'.ASC')
		ENDIF
		DO j=1,5
			write (5,*) HELP1(j),HELP2(j)
		ENDDO
		write (5,*) HELP1(6),"-1.0"
		DO m=1,RowCol
			IF (Watershed(m)<0.0 .or. OUT_ET(k,m)<0.0) THEN
				OUT_ET(k,m)=-1.0
			ENDIF
		ENDDO
		Do i=1,Nrows
			write (5,'('//fmt_huge//'(F10.3))') (OUT_ET(k,j), j=1,Ncols) 
		ENDDO
		CLOSE(5)
	ENDDO
ENDIF
CLOSE (3)
CLOSE (4)
CLOSE (8)

500     CONTINUE
Print *
PRINT *
PRINT *
PRINT *, 'WetSpa-Fully Distributed Model Program terminated successfully!'
CALL CPU_TIME(T2)
If ((T2-T1)<60.001) THEN	
	WRITE(*, 10001) (T2-T1)
	WRITE (101, 10001) (T2-T1)
ELSEIF ((T2-T1)>60.001 .and. (T2-T1)<3600.01) THEN
	WRITE(*, 10002) (T2-T1)/60.0
	WRITE (101, 10002) (T2-T1)/60.0
ELSE
	WRITE(*, 10003) (T2-T1)/3600.0
	WRITE (101, 10003) (T2-T1)/3600.0
ENDIF

10001	FORMAT('    Run-time:', F4.1," seconds.")
10002	FORMAT('    Run-time:', F5.2," minutes.")
10003	FORMAT('    Run-time:', F10.2," hours.")
PRINT*
Close (101)
Print *, Repeat(CHAR(220), 78)
PRINT*, CHAR(7)
PRINT *
END

!========================================================================!
FUNCTION CAPACITY_I(ND0,C_max,C_min)
	PARAMETER (pi=3.14159)
	HELP0=(1.0+SIN(2.0*Pi*(ND0-87.0)/365.0))**1.35
	CAPACITY_I=C_min+(C_max-C_min)*HELP0/2.55
END
!========================================================================!
Subroutine ModelCalls(ModelCalls_nr,WetSpa_WrkDir)
INTEGER			:: Line_Nr,ModelCalls_nr
character(8)  	:: date,Time_call
character(10) 	:: time,Date_call
character(5)  	:: zone
character(4)	:: Year
character(2)	:: Month,Day,Hour,Minute,Second
integer			:: values(8)
CHARACTER(len=35), ALLOCATABLE 	:: Line_Text(:) 	!WetSpa Global Parameter names 
INTEGER			:: Len_CWD,Len_WetSpa
CHARACTER(len=512) 	:: CWD,WetSpa_WrkDir

!-----------> Get date and time
call date_and_time(date,time,zone,values)
call date_and_time(DATE=date,ZONE=zone)
call date_and_time(TIME=time)
call date_and_time(VALUES=values)


CALL system ('IF not EXIST '//Trim(WetSpa_WrkDir)//'\Model\PROGRAM\ModelCalls.txt type nul>'//Trim(WetSpa_WrkDir)//'\Model\PROGRAM\ModelCalls.txt')
OPEN(10, file=Trim(WetSpa_WrkDir)//'\Model\PROGRAM\ModelCalls.txt',STATUS='old',Action='Read')
CWD=' '
READ (10,'(A)', END=5554) CWD
5554	CONTINUE
CLOSE(10)
If (Len(Trim(CWD))==0) THEN
	CALL system ('ECHO Total model calls by PEST program: >>'//Trim(WetSpa_WrkDir)//'\Model\PROGRAM\ModelCalls.txt')
	CALL system ('ECHO 0 >>'//Trim(WetSpa_WrkDir)//'\Model\PROGRAM\ModelCalls.txt')
ENDIF


OPEN(10, file=Trim(WetSpa_WrkDir)//'\Model\PROGRAM\ModelCalls.txt',STATUS='old',Action='Read')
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

OPEN(10, file=Trim(WetSpa_WrkDir)//'\Model\PROGRAM\ModelCalls.txt',STATUS='unknown',Action='Write')
call date_and_time(VALUES=values)
ModelCalls_nr=ModelCalls_nr+1
WRITE (Year, '(i4)') values(1)
WRITE (Month, '(i2.2)') values(2)
WRITE (Day,'(i2.2)') values(3)
Date_call=Day//'/'//Month//'/'//Year
WRITE (Hour,'(i2.2)') values(5)
WRITE (Minute,'(i2.2)') values(6)
WRITE (Second,'(i2.2)') values(7)
Time_call=Hour//':'//Minute//':'//Second
DO i=0,Line_Nr
	If (i==1) WRITE (10,'(A4,1x,A10,3x,A8)') (Line_Text(i)), "Date","Time"
	If (i/=1) WRITE (10,'(a)') Line_Text(i)
ENDDO
Write (10,'(i6,2x,A10,2x,A8)') ModelCalls_nr,Date_call,Time_call
PRINT*

Close (10)
END Subroutine ModelCalls