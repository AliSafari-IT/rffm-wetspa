PROGRAM RelDir_VMM_Model1_PEST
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
	!	7. uh_river.txt, IUH of main rivers
	!		from subdirectory ..\..\arcviewl\ascii\
	!	8. Watershed.asc, definition of subWatershed
	!		output files (stored in the subdirectory ..\..\model\output\)
	!	1. q_tot.txt, predicted Watershed outflow hydrograph
	!	2. Q_SUB.txt, predicted subWatershed outflow hydrograph
	!	3. balace.txt, water balance for the simulation period

REAL :: start, finish
INTEGER*4 TODAY(3), NOW(3)
INTEGER, allocatable :: Thiessen_P_Stations(:,:), Watershed(:,:)
INTEGER :: np,ModelCalls_nr
INTEGER			:: Len_CWD,Len_WetSpa
CHARACTER(len=512) 	:: CWD,WetSpa_WrkDir
CHARACTER (LEN=13) :: HELP
CHARACTER(len=*), PARAMETER :: fmt_huge='999999'
CHARACTER (len=82)			 	:: WatershedName

! ------------------------------------------------------------------------------------
! ------------------------------------------------------------------------------------
! ------------------------------------------------------------------------------------
CALL CPU_TIME(start)
CALL GETCWD(CWD)
Len_CWD=Len(Trim(CWD))
Len_WetSpa=Len_CWD-13
WetSpa_WrkDir=CWD(1:Len_WetSpa)

CALL ModelCalls(ModelCalls_nr,WetSpa_WrkDir)

! -------------------------------------------------------------------------------------
PRINT*, ' '
OPEN (10, FILE=Trim(WetSpa_WrkDir)//'\model\output\Mean.txt',STATUS='old')
OPEN (20, FILE=Trim(WetSpa_WrkDir)//'\model\input\P.txt',STATUS='old')
OPEN (30, FILE=Trim(WetSpa_WrkDir)//'\model\output\UH_Sub_h.txt',STATUS='old')
OPEN (40, FILE=Trim(WetSpa_WrkDir)//'\arcview\ascii\Watershed.asc',STATUS='old')
OPEN (45, FILE=Trim(WetSpa_WrkDir)//'\arcview\ascii\Thiessen_P.asc',STATUS='old')
OPEN (50, FILE=Trim(WetSpa_WrkDir)//'\model\input\Input.txt',STATUS='old')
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
NU=0
READ (30,*)
DO
	READ (30,*,END=300) help,MAX_UH
	NU=max(NU,MAX_UH)
ENDDO
300	CONTINUE
CLOSE (30)

!****************************************************************************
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
!PRINT*, 'Number of subwtersheds for discharge output'
DO i=1,4
	READ (50,*)
ENDDO
READ (50,*) help,NQ_SUB					!number of subwtersheds for discharge output
CLOSE (50)

!****************************************************************************
lchoice=1
CALL SEMIMODEL(start, finish, nSubs,nr,nu,np,NSIZE,NQ_SUB,lchoice,NRows, NCols,WetSpa_WrkDir,ModelCalls_nr)

End program

!========================================================================!
SUBROUTINE SEMIMODEL(start, finish, nSubs,nr,nu,np,NSIZE,NQ_SUB,lchoice,NRows, NCols,WetSpa_WrkDir,ModelCalls_nr)
!        subroutine semimodel(NCols,NRows,nSubs,nr,nu,np,ne,ntm,NSIZE,NQ_SUB,lchoice)
!		Semi-distributed model on small subcatchment scale
REAL :: Ki					!interflow scaling factor
REAL :: Kg					!groundwater flow recession coefficient
REAL :: K_SS					!intial soil moisture vs field capacity
REAL :: K_EP					!plant coefficient
REAL :: g0					!initial groundwater storage
REAL :: G_Max					!maximum groundwater storage
REAL :: K_SNOW,K_RAIN				!temperature and rainfall coefficient for snow melt
REAL :: K_RUN					!rainfall intensity adjusting coefficient for runoff coefficient	 
REAL :: P_MAX					!maximum rainfall intensity used for calculating runoff coefficient
REAL :: T0					!temperature shreshold for calculating snowmelt
REAL :: RunTime					!Run Time in second
REAL :: p(nr,np)!,pet(nr,ne),t(nr,ntm)		!rainfall, potential evapotranspiration and teperature
REAL :: elevation(nSubs)!,eleva_t(ntm)		!mean elevation & elevation of the temperature station
REAL :: Runoff_Co(nSubs),Slope_Sub(nSubs)		!potential runoff coefficient and slope
REAL :: conductivity(nSubs),Porosity(nSubs)	!conductivity and Porosity
REAL :: FieldCap(nSubs),poreindex(nSubs)	!field capacity and pore distribution index
REAL :: wilting(nSubs),residual(nSubs)		!wilting point and residual moisture
REAL :: INTERC_MAX(nSubs),INTERC_MIN(nSubs)	!maximum and minimum interception capacity
REAL :: depression(nSubs),rootdepth(nSubs)	!depression capacity and root depth
REAL :: IMP(nSubs),area_sub(nSubs)		!percentage of impervious area and subarea
REAL :: uh(nSubs,0:nu),uh_river(nSubs,0:nu)	!IUH of subWatershed and river
REAL :: qs(nr),qi(nr),qg(nr)			!overland flow, interflow and groundwater flow
REAL :: qs_sub(nr),qi_sub(nr),qg_sub(nr)	!qs, qi and qg of subWatershed
REAL :: qsr_sub(nr),qir_sub(nr)			!qs and qi of main river
REAL :: rain(nr),interc(nr),temp(nr)		!Watershed average rainfall, interception and temperature
REAL :: ss(nr),infil(nr)			!Watershed soil moisture and infiltration
REAL :: et(nr),perco(nr)			!Watershed evapotranspiration and percolation
REAL :: rs(nr),ri(nr)				!Watershed surface runoff and interflow
REAL :: rg(nr),gt(nr)				!Watershed groundwater flow and storage
REAL :: Q_SUB(NQ_SUB,nr)			!discharge at subWatershed outlet
REAL :: mon(12),nd(nr)				!month and date of the year
REAL :: WEIGHT(nSubs)				!WEIGHT of each subWatershed
REAL :: Kg_Sub(nSubs),Ki_Sub(nSubs)			!interflow factor and baseflow recession coefficient
REAL :: P_sub(nr,nSubs), PET_SUB(nr,nSubs),TEMP_SUB(nr,nSubs)	!, cell(nSubs)
REAL :: InitialMoisture(NCols),Watershed1(NCols),meanMoisture(nSubs)
REAL :: Q_tot,Hour_Quarter(nr)
INTEGER :: no_sub(nSubs)			!number of subWatersheds for discharge output
INTEGER :: uh_max(nSubs),uh_min(nSubs)		!start and end time of IUH
INTEGER :: uhr_max(nSubs),uhr_min(nSubs)	!start and end time of IUH river
INTEGER :: year(nr),month(nr),day(nr),hour(nr),WatershedNr
INTEGER			:: Len_CWD,Len_WetSpa,n_Par,ModelCalls_nr
CHARACTER(len=512) 	:: CWD,WetSpa_WrkDir
CHARACTER(len=13) help
CHARACTER(len=7), PARAMETER :: fmt_huge='999999'
CHARACTER(len=10), ALLOCATABLE 	:: WGParName(:) 	!WetSpa Global Parameter names 
DOUBLE PRECISION, ALLOCATABLE	:: Pi,WetSpaGParVal(:)	!WetSpa Global Parameter Values 
CHARACTER (len=82)			 	:: WatershedName
DATA (mon(i),i=1,12)/31,28,31,30,31,30,31,31,30,31,30,31/

!"»»»»»»»»»»»»»»»»»»»»»»»»»»»»»»»»»»»» WetSpa Global Model Parameter Values ««««««««««««««««««««««««««««««««««««««««"
OPEN (10,FILE=Trim(WetSpa_WrkDir)//'\model\input\Input.txt',STATUS='old')
	READ (10,*)
	READ (10,*) Dt,n_Par	! Modeling time step	and number of WetSpa Global Parameters
	Allocate	(WGParName(n_Par),WetSpaGParVal(n_Par))
	READ (10,*)(WGParName(i),i=1,n_Par)
	READ (10,*) (WetSpaGParVal(j),j=1,n_Par)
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
	READ (10,*) help, NQ_SUB						
	IF (NQ_SUB>0) THEN
		READ (10,*) (no_sub(i),i=1,NQ_SUB)
	ENDIF
CLOSE (10)

!****************************************************************************
!PRINT*, 'input spatial parameters'

OPEN (20, FILE=Trim(WetSpa_WrkDir)//'\model\output\Mean.txt',STATUS='old')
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
	!PRINT*, 'baseflow flow recession coefficient for each subcatchment'

	Slope_tot=Slope_tot/Area_Watershed
	do i=1,nSubs
		WEIGHT(i)=area_sub(i)/Area_Watershed
		Kg_Sub(i)=Kg*(Slope_Sub(i)/Slope_tot)**0.5	!baseflow flow recession coefficient
		Ki_Sub(i)=Ki*(Slope_Sub(i)/Slope_tot)**2.0
	ENDDO
CLOSE (20)

If (K_SS<0) THEN
	OPEN (1111, FILE=Trim(WetSpa_WrkDir)//'\arcview\ascii\Watershed.asc',STATUS='old')
	OPEN (2222, FILE=Trim(WetSpa_WrkDir)//'\arcview\ascii\Moisture.asc',STATUS='old')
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
	
!****************************************************************************
!PRINT*, ' input IUH'
IF (NQ_SUB==0) THEN
	PRINT*,REPEAT( "-", 70)
	PRINT*, '                       Model_1 Calibration by PEST' 
	OPEN (30, FILE=Trim(WetSpa_WrkDir)//'\model\output\UH_Sub_h.txt',STATUS='old')
	PRINT*
ELSE
	PRINT*,REPEAT( "-", 70)
	PRINT*, '                       Model_1 Calibration by PEST' 
	OPEN (30, FILE=Trim(WetSpa_WrkDir)//'\model\output\UH_Sub_s.txt',STATUS='old')
	PRINT*
ENDIF
Write(*, '("Total Model Calls by PEST so far: ",I6)') ModelCalls_nr

DO i=1,nSubs
	READ (30,*) uh_min(i),uh_max(i),(uh(i,j),j=uh_min(i),uh_max(i))
ENDDO
CLOSE (30)

OPEN (40, FILE=Trim(WetSpa_WrkDir)//'\model\output\uh_river.txt',STATUS='old')
DO i=1,nSubs
	READ (40,*) uhr_min(i),uhr_max(i),(uh_river(i,j),j=uhr_min(i),uhr_max(i))
	do j=1,uhr_min(i)-1
		uh_river(i,j)=0.0
	ENDDO
ENDDO
CLOSE (40)

!*****************************************************************
!calculate the date of the year
OPEN (10,FILE=Trim(WetSpa_WrkDir)//'\model\input\P.txt',STATUS='old')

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
OPEN (10, FILE=Trim(WetSpa_WrkDir)//'\Model\Input\Simulation_Periods.txt',STATUS='old')
	READ (10,*) HELP,WatershedName
CLOSE (10)

!****************************************************************************
!PRINT*, 'initialization................................'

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
!****************************************************************************
!PRINT*, 'model simulation'
OPEN (60,FILE=Trim(WetSpa_WrkDir)//'\model\output\BALANCE.txt') 
OPEN (70,FILE=Trim(WetSpa_WrkDir)//'\model\output\Q_tot.txt')
IF (NQ_SUB>0) THEN
	OPEN (80,FILE=Trim(WetSpa_WrkDir)//'\model\output\Q_SUB.txt')
ENDIF

WRITE (60,'(A64,1x,A)') '--> Applied model: RelDir_VMM_Model1_PEST.exe for the catchment:', (WatershedName)
WRITE (60,'(A,I3,A)')"»»>",n_Par," WetSpa global model parameters and their values:"
WRITE (60,'(4x,20(A10,1x),'//fmt_huge//'(A14))')(WGParName(i),i=1,n_Par)
WRITE (60,'(1F10.4,1x,1F10.8,1x,2(F10.5,1x),3(F10.2,1x),2(F10.5,1x),1(F10.2,1x),2(F10.5,1x),'//fmt_huge//'(F14.7,1x))') (WetSpaGParVal(j),j=1,n_Par)
WRITE (60,*) repeat('-',150)
WRITE (70,'(A64,1x,A)') '--> Applied model: RelDir_VMM_Model1_PEST.exe for the catchment:', (WatershedName)
WRITE (70,'(A,I3,A)')"»»>",n_Par," WetSpa global model parameters and their values:"
WRITE (70,'(4x,20(A10,1x),'//fmt_huge//'(A14))')(WGParName(i),i=1,n_Par)
WRITE (70,'(1F10.4,1x,1F10.8,1x,2(F10.5,1x),3(F10.2,1x),2(F10.5,1x),1(F10.2,1x),2(F10.5,1x),'//fmt_huge//'(F14.7,1x))') (WetSpaGParVal(j),j=1,n_Par)
WRITE (70,*) repeat('-',122)

IF (K_Snow>=0.0) THEN
	write (60,'("Year MM  DD Hour Precipitation Interception SoilMoisture Infiltration Evaporation  Percolation SurfaceRunoff   InterFlow  GroundWFlow  TotalRunoff       GT_H	      TEMP")')
	write (70,'("Year MM  DD Hour     Rainfall     S.Runoff    InterFlow      GW.Flow    TotalFlow    T(°c)")')
ELSE
	write (60,'("Year MM  DD Hour Precipitation Interception SoilMoisture Infiltration Evaporation  Percolation SurfaceRunoff   InterFlow  GroundWFlow  TotalRunoff       GT_H")')
	write (70,'("Year MM  DD Hour     Rainfall     S.Runoff    InterFlow      GW.Flow    TotalFlow")')
ENDIF

OPEN (100,FILE=Trim(WetSpa_WrkDir)//'\model\output\Subbasin_P.txt',STATUS='old') 
OPEN (110,FILE=Trim(WetSpa_WrkDir)//'\model\output\Subbasin_E.txt',STATUS='old') 

READ (100,*)
READ (110,*)

IF (K_SNOW >= 0.0) THEN
	OPEN (120,FILE=Trim(WetSpa_WrkDir)//'\model\output\Subbasin_T.txt',STATUS='old') 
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
! PRINT*, ' interception'
10000		IF (V_Rain>0.0 .or. V_Sint>0.0) THEN
			C_MAX=INTERC_MAX(i)
			C_MIN=INTERC_MIN(i)
			nd0=nd(j)
			CAP_I=CAPACITY_I(nd0,C_MAX,C_MIN)		!calculate interception capacity
			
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
!PRINT*, 'Rainfall excess and infiltration'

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
!PRINT*, 'depression and overland flow'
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
!PRINT*, 'evapotranspiration from soil'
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
!PRINT*, 'groundwater recharge and interflow'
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
!PRINT*, 'groundwater reservoir'
20000		CONTINUE
		v_rg=Kg_Sub(i)*v_gt**1.0
		v_qg=v_rg*area_sub(i)/1000.0/dt/3600.0				
		v_eg=(V_PET-V_EI-V_ED-V_ES)*v_gt/G_Max
		v_gt=Max(0.0, v_gt+V_Perco-v_rg-v_eg)


!****************************************************************************
!PRINT*, 'Water balance'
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
!PRINT*, 'flow routing'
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
			qg_sub(nt)=qg_sub(nt)+v_qg*uh_river(i,k)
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
			qsr_sub(nt)=qsr_sub(nt)+qs_sub(j)*uh_river(i,k)
			qir_sub(nt)=qir_sub(nt)+qi_sub(j)*uh_river(i,k)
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
!PRINT*, 'Model output preparation', TIME
DO i=1,nr
	Q_tot = qs(i)+qi(i)+qg(i)
	IF (K_SNOW>=0.0) THEN
		WRITE(70,'(I4,1x,2(I2.2,1x),1(F5.2,x),'//fmt_huge//'(F12.4,1x))') year(i), &
		month(i),day(i),Hour_Quarter(i),rain(i),qs(i), qi(i),qg(i),Q_tot,temp(i)
		WRITE(60,'(I4,1x,2(I2.2,1x),1(F5.2,x),'//fmt_huge//'(F12.4,1x))') year(i),month(i),day(i),Hour_Quarter(i),rain(i),interc(i),ss(i),infil(i), &
		et(i),perco(i),rs(i),ri(i),rg(i),rs(i)+ri(i)+rg(i),gt(i),temp(i)
	ELSE
		WRITE(70,'(I4,1x,2(I2.2,1x),1(F5.2,x),'//fmt_huge//'(F12.4,1x))') year(i),month(i),day(i),Hour_Quarter(i),rain(i),qs(i), &
			qi(i),qg(i),Q_tot
		WRITE(60,'(I4,1x,2(I2.2,1x),1(F5.2,x),'//fmt_huge//'(F12.4,1x))') year(i),month(i),day(i),Hour_Quarter(i),rain(i),interc(i),ss(i),infil(i),et(i),perco(i), &
		rs(i),ri(i),rg(i),rs(i)+ri(i)+rg(i),gt(i)
	ENDIF
ENDDO
CLOSE (60)
CLOSE (70)

IF (NQ_SUB>0) THEN
	WRITE (80,'(A64,1x,A)') '--> Applied model: RelDir_VMM_Model1_PEST.exe for the catchment:', (WatershedName)
	WRITE (80,'(A,I3,A)')"»»>",n_Par," WetSpa global model parameters and their values:"
	WRITE (80,'(4x,20(A10,1x),'//fmt_huge//'(A14))')(WGParName(i),i=1,n_Par)
	WRITE (80,'(1F10.4,1x,1F10.8,1x,2(F10.5,1x),3(F10.2,1x),2(F10.5,1x),1(F10.2,1x),2(F10.5,1x),'//fmt_huge//'(F14.7,1x))') (WetSpaGParVal(j),j=1,n_Par)
	WRITE (80,*) repeat('-',n_Par*11)
	WRITE (80, '(A20,'//fmt_huge//'(I12))' ) "YEAR  MONTH DAY HOUR", (no_sub(i),i=1,NQ_SUB)
	do i=1,nr
		Q_tot = qs(i)+qi(i)+qg(i)
		WRITE (80,'(I4,1x,2(I2.2,1x),1(F5.2,x),'//fmt_huge//'(F12.4))') year(i),month(i),day(i),Hour_Quarter(i),(Q_SUB(j,i),j=1,NQ_SUB), Q_tot
	ENDDO
ENDIF
CLOSE (80)

CALL CPU_TIME(finish)

RunTime= finish-start
PRINT*
If (RunTime<60.001) THEN	
	WRITE(*, 10001) RunTime
ELSEIF (RunTime>60.001 .and. RunTime<3600.01) THEN
	WRITE(*, 10002) RunTime/60.0
ELSE
	WRITE(*, 10003) RunTime/3600.0
ENDIF
10001	FORMAT('Run-time:', F4.1," seconds.")
10002	FORMAT('Run-time:', F5.2," minutes.")
10003	FORMAT('Run-time:', F10.2," hours.")
PRINT*,REPEAT( "-", 70)
PRINT*,'In this iteration:'

PRINT*, CHAR(7)
PRINT*, CHAR(7)

RETURN
END

!========================================================================!
FUNCTION CAPACITY_I(nd0,c_max,c_min)
	PARAMETER (pi=3.1415926535897932384626433832795)
	HELP0=(1.0+SIN(2.0*pi*(nd0-87.0)/365.0))**1.35
	CAPACITY_I=c_min+(c_max-c_min)*help0/2.55
END FUNCTION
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