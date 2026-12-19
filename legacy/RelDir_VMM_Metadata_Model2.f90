PROGRAM RelDir_VMM_Metadata_Model2 
! Preparing metadata for WetSpa-Model1 in order to reduce computation burden in PEST iterations

!***************************************************************************
INTEGER, ALLOCATABLE, DIMENSION(:,:,:) :: OUTPUT,tt
REAL, allocatable :: Slope_Sub(:)
INTEGER :: NP, NE, NR, NSubs, NQ_Sub, NCell, NU, NRows, NCols,LCHOICE,River_NU,Max_RiverUH
REAL :: Ki,Kg,K_ss,K_ep,g0,g_Max,T0,K_Snow,K_Rain,K_run,P_max
REAL :: K_IMP,kc,cg,Slope_tot,dt
REAL, allocatable :: Runoff_Co1(:),FieldCap1(:),Porosity1(:),Conductivity1(:)
REAL, allocatable :: Poreindex1(:),Depression1(:),Interc_Max1(:),Interc_Min1(:)
REAL, allocatable :: Residual1(:),Rootdepth1(:),Slope1(:),Wiltingpoint1(:)
REAL, allocatable :: Elevation1(:),Moisture(:)
Real:: Time_of_Writing
INTEGER, allocatable :: Thiessen_p1(:),Thiessen_E1(:),Thiessen_T1(:),Watershed1(:),CELL_SUB(:)
INTEGER, allocatable :: No1_1(:),NO_2_1(:),NO_3_1(:),NO_5_1(:),NO_4(:),NSP(:),No_Sub(:)
CHARACTER (LEN=13) :: HELP
CHARACTER (LEN=21) :: Test_String
CHARACTER(len = 21), DIMENSION(5) :: String_Array
CHARACTER(len=*), PARAMETER :: fmt_huge='99999'
INTEGER			:: Len_CWD,Len_WetSpa
CHARACTER(len=512) 	:: CWD,WetSpa_WrkDir
!==================================================
CHARACTER(8)  :: date
CHARACTER(10) :: time
CHARACTER(5)  :: zone
INTEGER,dimension(8) :: values
!***************************************************************************
CALL GETCWD(CWD)
Len_CWD=Len(Trim(CWD))
Len_WetSpa=Len_CWD-13
WetSpa_WrkDir=CWD(1:Len_WetSpa)

PRINT*
PRINT*
PRINT*, '               Preparing metadata for WetSpa-Model1'
PRINT*
PRINT*, '     (in order to reduce computation burden in PEST iterations)'
PRINT*
PRINT*
PRINT*, ' Developed by Ali Safari; April, 2018.'
PRINT*, ' Compiled by MinGW/GFortran v5.0.3'
PRINT*
PRINT*
PRINT*, ' Working directory: ',WetSpa_WrkDir

WRITE (*,*) 'creating directory "Temp_Model2", if doesn''t exist.'
CALL SYSTEM('MD '//TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Temp_Model2\')
CALL SYSTEM('Del '//TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Temp_Model2\Interc_Max.TXT>nul')
CALL SYSTEM('Del '//TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Temp_Model2\Conductivity.TXT>nul')
CALL SYSTEM('Del '//TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Temp_Model2\FieldCap.TXT>nul')
CALL SYSTEM('Del '//TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Temp_Model2\Porosity.TXT>nul')
CALL SYSTEM('Del '//TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Temp_Model2\Residual.TXT>nul')
CALL SYSTEM('Del '//TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Temp_Model2\Wiltingpoint.TXT>nul')
CALL SYSTEM('Del '//TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Temp_Model2\Poreindex.TXT>nul')
CALL SYSTEM('Del '//TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Temp_Model2\Depression.TXT>nul')
CALL SYSTEM('Del '//TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Temp_Model2\Interc_min.TXT>nul')
CALL SYSTEM('Del '//TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Temp_Model2\Slope.TXT>nul')
CALL SYSTEM('Del '//TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Temp_Model2\Elevation.TXT>nul')
CALL SYSTEM('Del '//TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Temp_Model2\Thiessen_P.TXT>nul')
CALL SYSTEM('Del '//TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Temp_Model2\Thiessen_E.TXT>nul')
CALL SYSTEM('Del '//TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Temp_Model2\Thiessen_T.TXT>nul')
CALL SYSTEM('Del '//TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Temp_Model2\Watershed.TXT>nul')
CALL SYSTEM('Del '//TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Temp_Model2\RootDepth.TXT>nul')
CALL SYSTEM('Del '//TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Temp_Model2\Runoff_Co.TXT>nul')

PRINT*
PRINT*

LCHOICE = 1

OPEN (10, FILE=TRIM(WetSpa_WrkDir)//'model\output\MetaData_M2.txt')
Write(10, '(A86)') "Metadata for WetSpa-Model2 in order to reduce computation burden for PEST iterations."

OPEN (20,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Watershed.asc',STATUS='old')
	READ (20,*) HELP, NCols	!number of columns
	READ (20,*) HELP, NRows	!number of rows
	DO i=1,2
		READ (20,*)
	ENDDO
	READ (20,*) HELP, NSize	!cell size
CLOSE (20)

Write(10, *) "Number of columns (NCols):"
Write(10, *)NCols
Write(10, *) "Number of rows (NRows):"
Write(10, *)NRows
Write(10,*) 'Grid cell size (NSize): '
Write(10,*) NSize
Write(10,*) 'Modeling mode (LCHOICE): '
Write(10,*) LCHOICE

OPEN (20, FILE=TRIM(WetSpa_WrkDir)//'model\input\Input.txt',STATUS='old')
READ (20,*) 
READ (20,*) dt 								
READ (20,*) 
READ (20,*) HELP,HELP,HELP,HELP,HELP,HELP,HELP,K_Snow
READ (20,*) HELP,NQ_Sub						
CLOSE (20)

OPEN (30,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Watershed.asc', STATUS='old')
OPEN (40,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Thiessen_P.asc',STATUS='old')
OPEN (50,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Thiessen_E.asc',STATUS='old')
IF (K_Snow .GE. 0.0) THEN
	OPEN (60,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Thiessen_T.asc',STATUS='old')
ENDIF

DO i=1,6
	READ (30,*)
	READ (40,*)
	READ (50,*)
	IF (K_Snow .GE. 0.0) THEN
		READ (60,*)
	ENDIF
ENDDO

NSubs=0		!number of subcatchment
NP=0		!number of Rainfall stations
NE=0		!number of evaporation stations
NTT=0		!number of temperature stations

ALLOCATE (Watershed1(NCols))
ALLOCATE (No1_1(NCols))
ALLOCATE (NO_2_1(NCols))
ALLOCATE (NO_3_1(NCols))
ALLOCATE (NO_4(5),NO_5_1(NCols))

DO i=1,NRows
	READ (30,*) (No1_1(j),j=1,NCols)
	READ (40,*) (NO_2_1(j),j=1,NCols)
	READ (50,*) (NO_3_1(j),j=1,NCols)
	IF (K_Snow .GE. 0.0) THEN
		READ (60,*) (NO_5_1(j),j=1,NCols)
	ENDIF
	DO j=1,NCols
		NSubs=MAX(NSubs, No1_1(j))
		NP=MAX(NP, NO_2_1(j))
		NE=MAX(NE, NO_3_1(j))
		IF (K_Snow .GE. 0.0) THEN
			NTT = MAX(NTT, NO_5_1(j))
		ENDIF
	ENDDO
ENDDO
Write(10,*) 'Number of subcatchments (NSubs): '
Write(10,*) NSubs
Write(10,*) 'Number of Rainfall stations (NP): '
Write(10,*) NP
Write(10,*) 'Number of evaporation stations (NE): '
Write(10,*) NE
Write(10,*) 'Number of temperature stations (NTT): '
Write(10,*) NTT

CLOSE (30)
CLOSE (40)
CLOSE (50)
CLOSE (60)
DEALLOCATE (Watershed1,No1_1,NO_2_1,NO_3_1,NO_5_1)

NR=0	!length of Rainfall series	
OPEN (60,FILE=TRIM(WetSpa_WrkDir)//'model\input\P.txt',STATUS='old')
	DO 
		READ (60,*,END=100)
		NR=NR+1
	ENDDO
	100 NR=NR-1	
CLOSE (60)

Write(10,*) 'Length of precipitation time series (NR): '
Write(10,*) NR


OPEN (70,FILE=TRIM(WetSpa_WrkDir)//'model\OUTPUT\UH_Cell_h.txt',STATUS='old')

NU=0	!maximum length of IUH
NCell=0	!number of cells

DO
	READ (70,*,END=200) HELP,Max_UH
	NU = MAX (NU,Max_UH)
	NCell = NCell + 1
ENDDO
200	CLOSE (70)
NU = NU +1
Write(10,'(A34/I5)') 'Maximum length of IUH (NU) in dt: ',NU
Write(10,'(A62)') 'Number of cells within the boundary of the watershed (NCell): '
Write(10,*) NCell

OPEN (70,FILE=TRIM(WetSpa_WrkDir)//'model\OUTPUT\UH_River.txt',STATUS='old')
River_NU=0	!maximum length of subbasin's IUH
DO
	READ (70,*,END=201) HELP,Max_RiverUH
	River_NU = MAX (River_NU,Max_RiverUH)
ENDDO
201	CLOSE (70)
River_NU = MAX (River_NU,Max_RiverUH)+1


Write(10,'(A46/I5)') 'Maximum length of River IUH (River_NU) in dt: ',River_NU



OPEN (20, FILE=TRIM(WetSpa_WrkDir)//'model\input\Input.txt',STATUS='old')
Do i=1, 5
	READ (20,*)
	NO_4(i)=0
ENDDO

DO i=1,5
	READ (20,*)
	READ (20,*)
	READ (20,*) NO_4(i)
	IF (NO_4(i)>0) THEN
		DO j=1, NO_4(i)
			READ (20,*)
		ENDDO
	ENDIF
ENDDO
CLOSE (20)

Write(10,'(A75)') 'Number of specified subcatchment outlets to obtain their flow hydrographs: '
Write(10,*) NQ_SUB
Write(10,'(A62)') 'Number of periods for spatial distribution of surface runoff: '
Write(10,*) NO_4(1)
Write(10,'(A57)') 'Number of periods for spatial distribution of interflow: '
Write(10,*) NO_4(2)
Write(10,'(A68)') 'Number of periods for spatial distribution of groundwater-recharge: '
Write(10,*) NO_4(3)
Write(10,'(A72)') 'Number of periods for spatial distribution of relative soil saturation: '
Write(10,*) NO_4(4)
Write(10,'(A73)') 'Number of periods for spatial distribution of actual evapotranspiration: '
Write(10,*) NO_4(5)

Area=REAL(NSize*NSize) ! The area of each grid cell
Write(10,'(A36/F10.2,A3)') 'The area of each grid cell (Area):',Area, "m²"

!	input global parameters 
OPEN (100,FILE=TRIM(WetSpa_WrkDir)//'model\input\input.txt',STATUS='old')
READ (100,*) 
READ (100,*) dt											!time interval
READ (100,*) 
READ (100,*) Ki,Kg,K_ss,K_ep,g0,g_Max,T0,K_Snow,K_Rain,K_run,P_max	!global parameters
READ (100,*)
	
Write(10,*) 'The modeling time step in hour (dt): '
Write(10,*) dt

Write(10,*)  'The global parameters of the WetSpa model (initial values): '
Write(10,'(A102)') "    Ki       Kg       K_ss     K_ep       g0      g_Max      T0     K_Snow   K_Rain    K_run    P_max"
Write(10,'(F9.3,(1x,E9.4),2(1x,F8.4),2(1x,F9.1),(1x,F8.3),&
(1x,F8.4),(1x,F8.4),(1x,F8.3),(1x,F9.1))') Ki,Kg,K_ss,K_ep,g0,g_Max,T0,K_Snow,&
K_Rain,K_run,P_max	!global parameters

ALLOCATE (NSP(5))

String_Array(1) = 'Surface'
String_Array(2) = 'Interflow'
String_Array(3) = 'Groundwater-recharge'
String_Array(4) = 'Soil'
String_Array(5) = 'Evapotranspiration'

Do
	READ (100,*, END=700) Test_String
	IF (String_Array(1) == Test_String) THEN
		READ (100,*) NSP(1)
		GOTO 300
	END IF
ENDDO
300	CONTINUE

Do
	READ (100,*, END=700) Test_String
	IF (String_Array(2) == Test_String) THEN
		READ (100,*) NSP(2)
		GOTO 400
	ENDIF
ENDDO
400	CONTINUE

Do
	READ (100,*, END=700) Test_String
	IF (String_Array(3) == Test_String) THEN
		READ (100,*) NSP(3)
		GOTO 500
	ENDIF
ENDDO
500	CONTINUE

Do
	READ (100,*, END=700) Test_String
	IF (String_Array(4) == Test_String) THEN
		READ (100,*) NSP(4)
		GOTO 600
	ENDIF
ENDDO
600	CONTINUE

Do
	READ (100,*, END=700) Test_String
	IF (String_Array(5) == Test_String) THEN
		READ (100,*) NSP(5)
		GOTO 700
	ENDIF
ENDDO
700	CONTINUE
CLOSE (100)

!Write(10,*) 'Number of periods for spatial distribution of surface runoff: '
!Write(10,*) NSP(1)
!Write(10,*) 'Number of periods for spatial distribution of interflow: '
!Write(10,*) NSP(2)
!Write(10,*) 'Number of periods for spatial distribution of groundwater-recharge: '
!Write(10,*) NSP(3)
!Write(10,*) 'Number of periods for spatial distribution of relative soil saturation: '
!Write(10,*) NSP(4)
!Write(10,*) 'Number of periods for spatial distribution of actual evapotranspiration: '
!Write(10,*) NSP(5)
Close (10)
Print *,"            ****************************************"
Print *,"                 ******************************"
Print *,"                       ******************"
Print *,"                            ********"
Print *,"                               ***"
Print *,"                                *"

ALLOCATE (Watershed1(NCols))
ALLOCATE (Runoff_Co1(NCols))
ALLOCATE (Interc_max1(NCols))
ALLOCATE (Conductivity1(NCols))
ALLOCATE (Rootdepth1(NCols))
ALLOCATE (FieldCap1(NCols))
ALLOCATE (Porosity1(NCols))
ALLOCATE (Residual1(NCols))
ALLOCATE (Wiltingpoint1(NCols))
ALLOCATE (Poreindex1(NCols))
ALLOCATE (Depression1(NCols))
ALLOCATE (Interc_min1(NCols))
ALLOCATE (Slope1(NCols))
ALLOCATE (Elevation1(NCols))
ALLOCATE (Thiessen_P1(NCols))
ALLOCATE (Thiessen_E1(NCols))
IF (K_Snow .GE. 0) THEN
	ALLOCATE (Thiessen_T1(NCols))
ENDIF
IF (K_ss .LT. 0) THEN
	ALLOCATE (Moisture(NCols))
ENDIF

ALLOCATE (CELL_SUB(NSubs),Slope_Sub(NSubs))

!		input spatial parameters
Print *,'Spatial parameters, which are stored in '//TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Temp_Model2\ are as follows:'   
Print *, Repeat('-', 78)

!	*************** 1. Interc_Max **************
OPEN (10,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Watershed.asc',STATUS='old')
OPEN (20,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Runoff_Co.asc',STATUS='old')
OPEN (30,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Rootdepth.asc',STATUS='old')
OPEN (40,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Interc_max.asc',STATUS='old')
OPEN (200,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Temp_Model2\Interc_Max.TXT', STATUS='REPLACE')
Write(200,*) " NRows   NCols  Interc_Max"

DO i=1,6
	READ (10,*)	!Watershed.asc
	READ (20,*)	!Runoff_Co.asc
	READ (30,*)	!Rootdepth.asc
	READ (40,*)	!Interc_max.asc
ENDDO
DO i=1, NRows
	READ (10,*) (Watershed1(k), k=1, NCols)
	READ (20,*) (Runoff_Co1(k), k=1, NCols)
	READ (30,*) (Rootdepth1(k), k=1, NCols)
	READ (40,*) (Interc_Max1(k), k=1, NCols)
	DO j=1,NCols
		IF (Watershed1(j)>0 .and. Rootdepth1(j)>0 .and. Runoff_Co1(j)>0) THEN
			Interc_Max1(j) = Interc_Max1(j)
		Else
			Interc_Max1(j) = -1
		ENDIF
		IF (Interc_Max1(j)>0) THEN
			Write(200,'(I5, 1x, I5,(1x,F6.3))') i,j,Interc_Max1(j)
		Else
			Write(200,'(I5, 1x, I5,1x, I2)') i,j,-1
		ENDif
	ENDDO
ENDDO
CLOSE (200)
CLOSE (10)
CLOSE (20)
CLOSE (30)
CLOSE (40)
Print *,"1.  Interc_Max.TXT"   ! Progress bar

!	*************** 2. Conductivity **************
OPEN (10,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Watershed.asc',STATUS='old')
OPEN (20,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Runoff_Co.asc',STATUS='old')
OPEN (30,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Rootdepth.asc',STATUS='old')
OPEN (40,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Interc_max.asc',STATUS='old')
OPEN (50,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Conductivity.asc',STATUS='old')
OPEN (200,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Temp_Model2\Conductivity.TXT', STATUS='REPLACE')
Write(200,*) "  NRows NCols Conductivity"

K_IMP = 0.0
DO i=1,6
	READ (10,*)	!Watershed.asc
	READ (20,*)	!Runoff_Co.asc
	READ (30,*)	!Rootdepth.asc
	READ (40,*)	!Interc_max.asc
	READ (50,*)	!Conductivity.asc
ENDDO
DO i=1, NRows
	READ (10,*) (Watershed1(k), k=1, NCols)
	READ (20,*) (Runoff_Co1(k), k=1, NCols)
	READ (30,*) (Rootdepth1(k), k=1, NCols)
	READ (40,*) (Interc_Max1(k), k=1, NCols)
	READ (50,*) (Conductivity1(k), k=1, NCols)
	DO j=1,NCols
		IF (Runoff_Co1(j)>0.0 .AND. Interc_max1(j)<0.01) THEN
			K_IMP=MAX(K_IMP, Runoff_Co1(j))
			kc=Conductivity1(j)
		ENDIF
		IF (Watershed1(j)>0 .and. Rootdepth1(j)>0 .and. Runoff_Co1(j)>0) THEN
			Conductivity1(j) = Conductivity1(j) * dt
		Else
			Conductivity1(j)=-1
		ENDIF
		IF (Conductivity1(j)>0) THEN
			Write(200,'(I5, 1x, I5,(1x,F9.2))') i,j,Conductivity1(j)
		Else
			Write(200,'(I5, 1x, I5,1x, I2)') i,j,-1
		ENDif
	ENDDO
ENDDO
CLOSE (200)
CLOSE (10)
CLOSE (20)
CLOSE (30)
CLOSE (40)
CLOSE (50)
Print *,"2.  Conductivity.TXT"   ! Progress bar

IF (kc>100.0) then
	cg=0.14
ELSEIF (kc>50.0) then
	cg=0.18
ELSEIF (kc>20.0) then
	cg=0.21
ELSEIF (kc>10.0) then
	cg=0.24
ELSEIF (kc>5.0) then
	cg=0.28
ELSEIF (kc>4.0) then
	cg=0.31
ELSEIF (kc>3.0) then
	cg=0.34
ELSEIF (kc>2.0) then
	cg=0.38
ELSEIF (kc>1.3) then
	cg=0.41
ELSEIF (kc>1.0) then
	cg=0.44
ELSEIF (kc>0.5) then
	cg=0.48
ELSE
	cg=0.51
ENDIF	

K_IMP=INT((K_IMP-cg)/(1.0-cg)*100)/100.0

OPEN (5, FILE=TRIM(WetSpa_WrkDir)//'model\output\MetaData_M2.txt',Access = 'append',Status='old')

Write(5,*) 'Runoff coefficient of the impervious area (K_IMP)'
Write(5,*) K_IMP

Deallocate (Interc_max1)
Deallocate (Conductivity1)

!	*************** 3.  Field Capacity **************
OPEN (10,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Watershed.asc',STATUS='old')
OPEN (20,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Runoff_Co.asc',STATUS='old')
OPEN (30,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Rootdepth.asc',STATUS='old')
OPEN (60,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\FieldCap.asc',STATUS='old')
OPEN (200,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Temp_Model2\FieldCap.TXT', STATUS='REPLACE')
Write(200,*) " NRows   NCols  Field-Capacity"

DO i=1,6
	READ (10,*)	!Watershed.asc
	READ (20,*)	!Runoff_Co.asc
	READ (30,*)	!Rootdepth.asc
	READ (60,*)	!FieldCap.asc
ENDDO
DO i=1, NRows
	READ (10,*) (Watershed1(k), k=1, NCols)
	READ (20,*) (Rootdepth1(k), k=1, NCols)
	READ (30,*) (Runoff_Co1(k), k=1, NCols)
	READ (60,*) (FieldCap1(k), k=1, NCols)
	DO j=1,NCols
		IF (Watershed1(j)>0 .and. Rootdepth1(j)>0 .and. Runoff_Co1(j)>0) THEN
			FieldCap1(j) = FieldCap1(j) * Rootdepth1(j) * 1000.0
		Else
			FieldCap1(j) = -1
		ENDIF
		IF (FieldCap1(j)>0) THEN
			Write(200,'(I5, 1x, I5,(1x,F6.2))') i,j,FieldCap1(j)
		Else
			Write(200,'(I5, 1x, I5,1x, I2)') i,j,-1
		ENDif
	ENDDO
ENDDO
CLOSE (200)
CLOSE (10)
CLOSE (20)
CLOSE (30)
CLOSE (60)
Print *,"3.  FieldCapacity.TXT"	   ! Progress bar
Deallocate (FieldCap1)

!	*************** 4. Porosity **************
OPEN (10,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Watershed.asc',STATUS='old')
OPEN (20,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Runoff_Co.asc',STATUS='old')
OPEN (30,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Rootdepth.asc',STATUS='old')
OPEN (70,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Porosity.asc',STATUS='old')
OPEN (200,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Temp_Model2\Porosity.TXT', STATUS='REPLACE')
Write(200,*) " NRows   NCols  Porosity"

DO i=1,6
	READ (10,*)	!Watershed.asc
	READ (20,*)	!Runoff_Co.asc
	READ (30,*)	!Rootdepth.asc
	READ (70,*)	!Porosity.asc
ENDDO
DO i=1, NRows
	READ (10,*) (Watershed1(k), k=1, NCols)
	READ (20,*) (Rootdepth1(k), k=1, NCols)
	READ (30,*) (Runoff_Co1(k), k=1, NCols)
	READ (70,*) (Porosity1(k), k=1, NCols)
	DO j=1,NCols
		IF (Watershed1(j)>0 .and. Rootdepth1(j)>0 .and. Runoff_Co1(j)>0) THEN
			Porosity1(j) = Porosity1(j) * Rootdepth1(j) * 1000.0
		Else
			Porosity1(j) = -1
		ENDIF
		IF (Porosity1(j)>0) THEN
			Write(200,'(I5, 1x, I5,(1x,F6.2))') i,j,Porosity1(j)
		Else
			Write(200,'(I5, 1x, I5,1x, I2)') i,j,-1
		ENDif
	ENDDO
ENDDO
CLOSE (200)
CLOSE (10)
CLOSE (20)
CLOSE (30)
CLOSE (70)
Print *,"4.  Porosity.TXT"	   ! Progress bar
Deallocate (Porosity1)

!	*************** 5. Residual **************
OPEN (10,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Watershed.asc',STATUS='old')
OPEN (20,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Runoff_Co.asc',STATUS='old')
OPEN (30,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Rootdepth.asc',STATUS='old')
OPEN (80,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Residual.asc',STATUS='old')
OPEN (200,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Temp_Model2\Residual.TXT', STATUS='REPLACE')
Write(200,*) " NRows   NCols  Residual"

DO i=1,6
	READ (10,*)	!Watershed.asc
	READ (20,*)	!Runoff_Co.asc
	READ (30,*)	!Rootdepth.asc
	READ (80,*)	!Residual.asc
ENDDO
DO i=1, NRows
	READ (10,*) (Watershed1(k), k=1, NCols)
	READ (20,*) (Rootdepth1(k), k=1, NCols)
	READ (30,*) (Runoff_Co1(k), k=1, NCols)
	READ (80,*) (Residual1(k), k=1, NCols)
	DO j=1,NCols
		IF (Watershed1(j)>0 .and. Rootdepth1(j)>0 .and. Runoff_Co1(j)>0) THEN
			Residual1(j) = Residual1(j) * Rootdepth1(j) * 1000.0
		Else
			Residual1(j) = -1
		ENDIF
		IF (Residual1(j)>0) THEN
			Write(200,'(I5, 1x, I5,(1x,F6.2))') i,j,Residual1(j)
		Else
			Write(200,'(I5, 1x, I5,1x, I2)') i,j,-1
		ENDif
	ENDDO
ENDDO
CLOSE (200)
CLOSE (10)
CLOSE (20)
CLOSE (30)
CLOSE (80)
Print *,"5.  Residual.TXT"	   ! Progress bar
Deallocate (Residual1)

!	*************** 6. Wiltingpoint **************
OPEN (10,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Watershed.asc',STATUS='old')
OPEN (20,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Runoff_Co.asc',STATUS='old')
OPEN (30,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Rootdepth.asc',STATUS='old')
OPEN (90,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Wiltingpoint.asc',STATUS='old')
OPEN (200,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Temp_Model2\Wiltingpoint.TXT', STATUS='REPLACE')
Write(200,*) " NRows   NCols  Wiltingpoint"

DO i=1,6
	READ (10,*)	!Watershed.asc
	READ (20,*)	!Runoff_Co.asc
	READ (30,*)	!Rootdepth.asc
	READ (90,*)	!Wiltingpoint.asc
ENDDO
DO i=1, NRows
	READ (10,*) (Watershed1(k), k=1, NCols)
	READ (20,*) (Rootdepth1(k), k=1, NCols)
	READ (30,*) (Runoff_Co1(k), k=1, NCols)
	READ (90,*) (Wiltingpoint1(k), k=1, NCols)
	DO j=1,NCols
		IF (Watershed1(j)>0 .and. Rootdepth1(j)>0 .and. Runoff_Co1(j)>0) THEN
			Wiltingpoint1(j) = Wiltingpoint1(j) * Rootdepth1(j) * 1000.0
		Else
			Wiltingpoint1(j) = -1
		ENDIF
		IF (Wiltingpoint1(j)>0) THEN
			Write(200,'(I5, 1x, I5,(1x,F6.2))') i,j,Wiltingpoint1(j)
		Else
			Write(200,'(I5, 1x, I5,1x, I2)') i,j,-1
		ENDif
	ENDDO
ENDDO
CLOSE (200)
CLOSE (10)
CLOSE (20)
CLOSE (30)
CLOSE (90)
Print *,"6.  Wiltingpoint.TXT"	   ! Progress bar
Deallocate (Wiltingpoint1)

!	*************** 7. Poreindex **************
OPEN (10,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Watershed.asc',STATUS='old')
OPEN (20,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Runoff_Co.asc',STATUS='old')
OPEN (30,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Rootdepth.asc',STATUS='old')
OPEN (100,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Poreindex.asc',STATUS='old')
OPEN (200,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Temp_Model2\Poreindex.TXT', STATUS='REPLACE')
Write(200,*) " NRows   NCols  Poreindex"

DO i=1,6
	READ (10,*)	!Watershed.asc
	READ (20,*)	!Runoff_Co.asc
	READ (30,*)	!Rootdepth.asc
	READ (100,*)	!Poreindex.asc
ENDDO
DO i=1, NRows
	READ (10,*) (Watershed1(k), k=1, NCols)
	READ (20,*) (Rootdepth1(k), k=1, NCols)
	READ (30,*) (Runoff_Co1(k), k=1, NCols)
	READ (100,*) (Poreindex1(k), k=1, NCols)
	DO j=1,NCols
		IF (Watershed1(j)>0 .and. Rootdepth1(j)>0 .and. Runoff_Co1(j)>0) THEN
			Poreindex1(j) = Poreindex1(j)
		Else
			Poreindex1(j) = -1
		ENDIF
		IF (Poreindex1(j)>0) THEN
			Write(200,'(I5, 1x, I5,(1x,F6.2))') i,j,Poreindex1(j)
		Else
			Write(200,'(I5, 1x, I5,1x, I2)') i,j,-1
		ENDif
	ENDDO
ENDDO
CLOSE (200)
CLOSE (10)
CLOSE (20)
CLOSE (30)
CLOSE (100)
Print *,"7.  Poreindex.TXT"	   ! Progress bar
Deallocate (Poreindex1)

!	*************** 8. Depression **************
OPEN (10,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Watershed.asc',STATUS='old')
OPEN (20,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Runoff_Co.asc',STATUS='old')
OPEN (30,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Rootdepth.asc',STATUS='old')
OPEN (110,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Depression.asc',STATUS='old')
OPEN (200,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Temp_Model2\Depression.TXT', STATUS='REPLACE')
Write(200,*) " NRows   NCols  Depression"

DO i=1,6
	READ (10,*)	!Watershed.asc
	READ (20,*)	!Runoff_Co.asc
	READ (30,*)	!Rootdepth.asc
	READ (110,*)	!Depression.asc
ENDDO
DO i=1, NRows
	READ (10,*) (Watershed1(k), k=1, NCols)
	READ (20,*) (Rootdepth1(k), k=1, NCols)
	READ (30,*) (Runoff_Co1(k), k=1, NCols)
	READ (110,*) (Depression1(k), k=1, NCols)
	DO j=1,NCols
		IF (Watershed1(j)>0 .and. Rootdepth1(j)>0 .and. Runoff_Co1(j)>0) THEN
			Depression1(j) = Depression1(j)
		Else
			Depression1(j) = -1
		ENDIF
		IF (Depression1(j)>0) THEN
			Write(200,'(I5, 1x, I5,(1x,F6.2))') i,j,Depression1(j)
		Else
			Write(200,'(I5, 1x, I5,1x, I2)') i,j,-1
		ENDif
	ENDDO
ENDDO
CLOSE (200)
CLOSE (10)
CLOSE (20)
CLOSE (30)
CLOSE (110)
Print *,"8.  Depression.TXT"	   ! Progress bar
Deallocate (Depression1)

!	*************** 9. Interc_min **************
OPEN (10,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Watershed.asc',STATUS='old')
OPEN (20,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Runoff_Co.asc',STATUS='old')
OPEN (30,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Rootdepth.asc',STATUS='old')
OPEN (120,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Interc_min.asc',STATUS='old')
OPEN (200,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Temp_Model2\Interc_min.TXT', STATUS='REPLACE')
Write(200,*) " NRows   NCols  Interc_min"

DO i=1,6
	READ (10,*)	!Watershed.asc
	READ (20,*)	!Runoff_Co.asc
	READ (30,*)	!Rootdepth.asc
	READ (120,*)	!Interc_min.asc
ENDDO
DO i=1, NRows
	READ (10,*) (Watershed1(k), k=1, NCols)
	READ (20,*) (Rootdepth1(k), k=1, NCols)
	READ (30,*) (Runoff_Co1(k), k=1, NCols)
	READ (120,*) (Interc_min1(k), k=1, NCols)
	DO j=1,NCols
		IF (Watershed1(j)>0 .and. Rootdepth1(j)>0 .and. Runoff_Co1(j)>0) THEN
			Interc_min1(j) = Interc_min1(j)
		Else
			Interc_min1(j) = -1
		ENDIF
		IF (Interc_min1(j)>0) THEN
			Write(200,'(I5, 1x, I5,(1x,F6.2))') i,j,Interc_min1(j)
		Else
			Write(200,'(I5, 1x, I5,1x, I2)') i,j,-1
		ENDif
	ENDDO
ENDDO
CLOSE (200)
CLOSE (10)
CLOSE (20)
CLOSE (30)
CLOSE (120)
Print *,"9.  Interc_min.TXT"	   ! Progress bar
Deallocate (Interc_min1)

!	*************** 10. Slope **************
OPEN (10,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Watershed.asc',STATUS='old')
OPEN (130,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Slope.asc',STATUS='old')
OPEN (200,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Temp_Model2\Slope.TXT', STATUS='REPLACE')
Write(200,*) " NRows   NCols  Slope(m/m)"

DO i=1,NSubs
	CELL_SUB(i)=0
	Slope_Sub(i)=0.0
ENDDO
Slope_tot = 0.0
Basin_Cell_Numbers=0
DO i=1,6
	READ (10,*)	!Watershed.asc
	READ (130,*)	!Slope.asc
ENDDO
DO i=1, NRows
	READ (10,*) (Watershed1(k), k=1, NCols)
	READ (130,*) (Slope1(k), k=1, NCols)
	DO j=1,NCols
		IF (Watershed1(j)>0) THEN
			Basin_Cell_Numbers=Basin_Cell_Numbers+1
			Slope1(j) = Slope1(j)/100.0
			Slope_tot = Slope_tot + Slope1(j)
			nc=Watershed1(j)
			Slope_Sub(nc) = Slope_Sub(nc) + Slope1(j)
			CELL_SUB(nc) = CELL_SUB(nc) + 1
		Else
			Slope1(j) = -1
		ENDIF
		IF (Slope1(j)>0) THEN
			Write(200,'(I5, 1x, I5,(1x,F7.3))') i,j,Slope1(j)
		Else
			Write(200,'(I5, 1x, I5,1x, I2)') i,j,-1
		ENDif
	ENDDO
ENDDO
CLOSE (200)
CLOSE (10)
CLOSE (130)
Print *,"10. Slope.TXT"	   ! Progress bar
!------------------
Slope_tot = Slope_tot / Basin_Cell_Numbers
Write(5,*) 'Average slope of the basin in m/m (Slope_tot)'
Write(5,'(F10.5)') Slope_tot

Write(5,*) 'Average slope of the subbasins m/m (Slope_Sub)'
Write(5,*) 'Subbasin        Slope(m/m)    CELL_SUB'

DO K=1,NSubs
	Slope_Sub(k)=Slope_Sub(K)/CELL_SUB(K)
	Write(5,250) K,Slope_Sub(k),CELL_SUB(K)
250	FORMAT(I10,6x,F10.5,1x,I12)
ENDDO
!------------------
Deallocate (Slope1)
!*********************************************************************************
!*********************************************************************************
NSP_max =0
Do i=1,5
	NSP_max = Max(NSP_max, NSP(i))
ENDDO
	
ALLOCATE (No_Sub(NQ_Sub),OUTPUT(5,NSP_max,8), tt(5,NSP_max,2))

OPEN (110,FILE=TRIM(WetSpa_WrkDir)//'model\input\input.txt',STATUS='old')
DO i=1,5
	READ (110,*)
ENDDO

IF (NQ_Sub>0) THEN
	READ (110,*) (No_Sub(i),i=1,NQ_Sub)
	Write(5,'(A74)') 'The specified subcatchment outlets for simulating their flow hydrographs: '
	Write(5,'(A11,'//fmt_huge//'(I4))') "Subbasins: ",(No_Sub(i),i=1,NQ_Sub)
Else
	READ (110,*)
	Write(5,'(A40)') "Number of subcatchment outlets (NQ_Sub)"
	Write(5,*) NQ_Sub
ENDIF
IF (NSP_max>0) THEN
!	input the date and Hours for spatial OUTPUT
	Write(5,'(A58)') ' ******** The date and hours for spatial outputs ******** '
	Write(5,'(A48)') '         NSP   Start-time              End-time'
	Write(5,*) '	=========================================='
	READ (110,*)
	DO i=1,5
		READ (110,*) NSP(i)
		IF (NSP(i)>0) THEN
			Write(5,*) NSP(i)
			DO j=1,NSP(i)
				READ (110,*) (OUTPUT(i,j,k), k=1,8)
				tt(i,j,1)=OUTPUT(i,j,1)*1000000+OUTPUT(i,j,2)*10000+OUTPUT(i,j,3)*100+OUTPUT(i,j,4)
				tt(i,j,2)=OUTPUT(i,j,5)*1000000+OUTPUT(i,j,6)*10000+OUTPUT(i,j,7)*100+OUTPUT(i,j,8)
				Write(5,800) tt(i,j,1), tt(i,j,2)
800				FORMAT("		",I10,"		",I10)
			ENDDO
		ELSE
			Write(5,*) NSP(i)
			Write(5,*) " 		----------		----------"
		ENDIF
		IF (i<5) THEN
			READ (110,*)
			READ (110,*)
		ENDIF
	ENDDO
ENDIF

CLOSE (110)

!*********************************************************************************
!*********************************************************************************
!	*************** 11. Elevation **************
OPEN (10,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Watershed.asc',STATUS='old')
OPEN (140,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Elevation.asc',STATUS='old')
OPEN (200,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Temp_Model2\Elevation.TXT', STATUS='REPLACE')
Write(200,*) " NRows   NCols  Elevation"

DO i=1,6
	READ (10,*)	!Watershed.asc
	READ (140,*)	!Elevation.asc
ENDDO
DO i=1, NRows
	READ (10,*) (Watershed1(k), k=1, NCols)
	READ (140,*) (Elevation1(k), k=1, NCols)
	DO j=1,NCols
		IF (Watershed1(j)>0) THEN
			Elevation1(j) = Elevation1(j)
		Else
			Elevation1(j) = -1
		ENDIF
		IF (Elevation1(j)>0) THEN
			Write(200,'(I5, 1x, I5,(1x,F8.3))') i,j,Elevation1(j)
		Else
			Write(200,'(I5, 1x, I5,1x, I2)') i,j,-1
		ENDif
	ENDDO
ENDDO
CLOSE (200)
CLOSE (10)
CLOSE (140)
Print *,"11. Elevation.TXT"	   ! Progress bar
Deallocate (Elevation1)

!	*************** 12. Thiessen_P **************
OPEN (10,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Watershed.asc',STATUS='old')
OPEN (150,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Thiessen_P.asc',STATUS='old')
OPEN (200,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Temp_Model2\Thiessen_P.TXT', STATUS='REPLACE')
Write(200,*) " NRows   NCols  Thiessen_P"

DO i=1,6
	READ (10,*)	!Watershed.asc
	READ (150,*)	!Thiessen_P.asc
ENDDO
DO i=1, NRows
	READ (10,*) (Watershed1(k), k=1, NCols)
	READ (150,*) (Thiessen_P1(k), k=1, NCols)
	DO j=1,NCols
		IF (Watershed1(j)>0) THEN
			Thiessen_P1(j) = Thiessen_P1(j)
		Else
			Thiessen_P1(j) = -1
		ENDIF
		IF (Thiessen_P1(j)>0) THEN
			Write(200,'(I5, 1x, I5,(1x,I5))') i,j,Thiessen_P1(j)
		Else
			Write(200,'(I5, 1x, I5,1x, I2)') i,j,-1
		ENDif
	ENDDO
ENDDO
CLOSE (200)
CLOSE (10)
CLOSE (150)
Print *,"12. Thiessen_P.TXT"	   ! Progress bar
Deallocate (Thiessen_P1)

!	*************** 13. Thiessen_E **************
OPEN (10,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Watershed.asc',STATUS='old')
OPEN (160,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Thiessen_E.asc',STATUS='old')
OPEN (200,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Temp_Model2\Thiessen_E.TXT', STATUS='REPLACE')
Write(200,*) " NRows   NCols  Thiessen_E"

DO i=1,6
	READ (10,*)		!Watershed.asc
	READ (160,*)	!Thiessen_E.asc
ENDDO
DO i=1, NRows
	READ (10,*) (Watershed1(k), k=1, NCols)
	READ (160,*) (Thiessen_E1(k), k=1, NCols)
	DO j=1,NCols
		IF (Watershed1(j)>0) THEN
			Thiessen_E1(j) = Thiessen_E1(j)
		Else
			Thiessen_E1(j) = -1
		ENDIF
		IF (Thiessen_E1(j)>0) THEN
			Write(200,'(I5, 1x, I5,(1x,I5))') i,j,Thiessen_E1(j)
		Else
			Write(200,'(I5, 1x, I5,1x, I2)') i,j,-1
		ENDif
	ENDDO
ENDDO
CLOSE (200)
CLOSE (10)
CLOSE (160)
Print *,"13. Thiessen_E.TXT"	   ! Progress bar
Deallocate (Thiessen_E1)

!	*************** 14. Thiessen_T **************
IF (K_Snow .GE. 0) THEN
	OPEN (10,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Watershed.asc',STATUS='old')
	OPEN (170,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Thiessen_T.asc',STATUS='old')
	OPEN (200,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Temp_Model2\Thiessen_T.TXT', STATUS='REPLACE')
	Write(200,*) " NRows   NCols  Thiessen_T"
	DO i=1,6
		READ (10,*)		!Watershed.asc
		READ (170,*)	!Thiessen_T.asc
	ENDDO
	DO i=1, NRows
		READ (10,*) (Watershed1(k), k=1, NCols)
		READ (170,*) (Thiessen_T1(k), k=1, NCols)
		DO j=1,NCols
			IF (Watershed1(j)>0) THEN
				Thiessen_T1(j) = Thiessen_T1(j)
			Else
				Thiessen_T1(j) = -1
			ENDIF
			IF (Thiessen_T1(j)>0) THEN
				Write(200,'(I5, 1x, I5,(1x,I5))') i,j,Thiessen_T1(j)
			Else
				Write(200,'(I5, 1x, I5,1x, I2)') i,j,-1
			ENDif
		ENDDO
	ENDDO
	CLOSE (200)
	CLOSE (10)
	CLOSE (170)
	Print *,"14. Thiessen_T.TXT"	   ! Progress bar
	Deallocate (Thiessen_T1)
ELSE
	Print *,"14. No Thiessen_T.TXT ( because K_snow<0 )!"	   ! Progress bar
ENDIF

!	*************** 15. Runoff_Co **************
OPEN (10,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Watershed.asc',STATUS='old')
OPEN (20,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Runoff_Co.asc',STATUS='old')
OPEN (200,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Temp_Model2\Runoff_Co.TXT', STATUS='REPLACE')
Write(200,*) " NRows   NCols  Runoff_Co"

DO i=1,6
	READ (10,*)		!Watershed.asc
	READ (20,*)	!Runoff_Co.asc
ENDDO
DO i=1, NRows
	READ (10,*) (Watershed1(k), k=1, NCols)
	READ (20,*) (Runoff_Co1(k), k=1, NCols)
	DO j=1,NCols
		IF (Watershed1(j)>0) THEN
			Runoff_Co1(j) = Runoff_Co1(j)
		Else
			Runoff_Co1(j) = -1
		ENDIF
		IF (Runoff_Co1(j)>0) THEN
			Write(200,'(I5, 1x, I5,(1x,F7.5))') i,j,Runoff_Co1(j)
		Else
			Write(200,'(I5, 1x, I5,1x, I2)') i,j,-1
		ENDif
	ENDDO
ENDDO
CLOSE (200)
CLOSE (10)
CLOSE (20)
Print *,"15. Runoff_Co.TXT"	   ! Progress bar
Deallocate (Runoff_Co1)


!	*************** 16. RootDepth **************
OPEN (10,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Watershed.asc',STATUS='old')
OPEN (30,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\RootDepth.asc',STATUS='old')
OPEN (200,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Temp_Model2\RootDepth.TXT', STATUS='REPLACE')
Write(200,*) " NRows   NCols  RootDepth(mm)"

DO i=1,6
	READ (10,*)		!Watershed.asc
	READ (30,*)	!RootDepth.asc
ENDDO
DO i=1, NRows
	READ (10,*) (Watershed1(k), k=1, NCols)
	READ (30,*) (RootDepth1(k), k=1, NCols)
	DO j=1,NCols
		IF (Watershed1(j)>0) THEN
			RootDepth1(j) = RootDepth1(j)*1000.0
		Else
			RootDepth1(j) = -1
		ENDIF
		IF (RootDepth1(j)>0) THEN
			Write(200,'(I5, 1x, I5,(1x,F8.3))') i,j,RootDepth1(j)
		Else
			Write(200,'(I5, 1x, I5,1x, I2)') i,j,-1
		ENDif
	ENDDO
ENDDO
CLOSE (200)
CLOSE (10)
CLOSE (30)
Print *,"16. RootDepth.TXT"	   ! Progress bar
Deallocate (RootDepth1)


!	*************** 17. Watershed **************
OPEN (10,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Watershed.asc',STATUS='old')
OPEN (200,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Temp_Model2\Watershed.TXT', STATUS='REPLACE')
Write(200,*) " NRows   NCols  Watershed"

DO i=1,6
	READ (10,*)		!Watershed.asc
ENDDO
DO i=1, NRows
	READ (10,*) (Watershed1(k), k=1, NCols)
	DO j=1,NCols
		IF (Watershed1(j)>0) THEN
			Watershed1(j) = Watershed1(j)
		Else
			Watershed1(j) = -1
		ENDIF
		IF (Watershed1(j)>0) THEN
			Write(200,'(I5, 1x, I5,(1x,I8))') i,j,Watershed1(j)
		Else
			Write(200,'(I5, 1x, I5,1x, I2)') i,j,-1
		ENDif
	ENDDO
ENDDO
CLOSE (200)
CLOSE (10)
Print *,"17. Watershed.TXT"	   ! Progress bar

!	*************** 18. Moisture **************
IF (K_ss .LT. 0) THEN
	OPEN (10,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Watershed.asc',STATUS='old')
	OPEN (180,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Moisture.asc',STATUS='old')
	OPEN (200,FILE=TRIM(WetSpa_WrkDir)//'Arcview\ASCii\Temp_Model2\Moisture.TXT', STATUS='REPLACE')
	Write(200,*) " NRows   NCols  Moisture"
	DO i=1,6
		READ (10,*)		!Watershed.asc
		READ (180,*)	!Moisture.asc
	ENDDO
	DO i=1, NRows
		READ (10,*) (Watershed1(k), k=1, NCols)
		READ (180,*) (Moisture(k), k=1, NCols)
		DO j=1,NCols
			IF (Watershed1(j)>0) THEN
				Moisture(j) = Moisture(j)
			Else
				Moisture(j) = -1
			ENDIF
			IF (Moisture(j)>0) THEN
				Write(200,'(I5, 1x, I5,(1x,F6.3))') i,j,Moisture(j)
			Else
				Write(200,'(I5, 1x, I5,1x, I2)') i,j,-1
			ENDif
		ENDDO
	ENDDO
	CLOSE (200)
	CLOSE (10)
	CLOSE (180)
	Print *,"18. Moisture.TXT"	   ! Progress bar
	Deallocate (Moisture)
ELSE
	Print *,"18. No Moisture.TXT ( because K_ss>0 )!"	   ! Progress bar
ENDIF

!	*************** The End **************	Last modified: 20/04/2018
Deallocate (Watershed1)
Deallocate (CELL_SUB,Slope_Sub)
PRINT*, CHAR(7)
PRINT*, CHAR(7)
Write(*,*)
Write(*,*)
CALL DATE_AND_TIME(date,time,zone,values)
CALL DATE_AND_TIME(DATE=date,ZONE=zone)
CALL DATE_AND_TIME(TIME=time)
CALL DATE_AND_TIME(VALUES=values)

Write (5,*) '_______________________________________________________________________________________'
WRITE (5, '(A57,A8,A16,A6,A2)' ) "Program terminated successfully! ===> (Date (YYYYmmDD):", date,", Time (HHmmSS):", time,")."
CLOSE (5)

END PROGRAM