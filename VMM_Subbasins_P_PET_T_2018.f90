        Program Subbasins_P_PET_T_April_2018_AliSafari
	!		WetSpa Extension, Semi-distributed model on small subcatchment scale
	!		input files
	!		from subdirectory ..\..\model\input\       
	!	1. p.txt, rainfall series
	!	2. pet.txt, potential evapotranspiration series
	!	3. input.txt, input lumped parameters
	!		from subdirectory ..\..\model\output\
	!	4. mean.txt, mean parameters of each subwatershed
	!	5. uh_sub_h.txt, IUH to the watershed outlet from each subwatershed
	!	6. uh_sub_s.txt, IUH of each subwatershed
	!	7. uh_river.txt, IUH of main rivers
	!		from subdirectory ..\..\arcviewl\ascii\
	!	8. watershed.asc, definition of subwatershed
	!		output files (stored in the subdirectory ..\..\model\output\)
	!	1. q_tot.txt, predicted watershed outflow hydrograph
	!	2. q_sub.txt, predicted subwatershed outflow hydrograph
	!	3. balace.txt, water balance for the simulation period


CHARACTER (LEN=13) :: HELP
REAL :: HELP1(15), NSIZE, START, FINISH, RUNTIME
INTEGER			:: Len_CWD,Len_WetSpa
CHARACTER(len=255) 	:: CWD,WetSpa_WrkDir
!***********************************************************************

CALL CPU_TIME(START)
CALL GETCWD(CWD)
Len_CWD=Len(Trim(CWD))
Len_WetSpa=Len_CWD-13
WetSpa_WrkDir=CWD(1:Len_WetSpa)
! -------------------------------------------------------------------------------------

Open (1, FILE=TRIM(WetSpa_WrkDir)//'\arcview\ascii\watershed.asc',STATUS='old')
	READ (1,*) help, ncols								!number of columns
	READ (1,*) help, nrows								!number of rows
	READ (1,*)
	READ (1,*)
	READ (1,*) help, nsize								!cell size
close (1)
        print*, ''
        print*, 'Mean areal precipitation, evapotranspiration ( and Temperature) over subbasins!'
        print*, ''
        print*, ''
        print*, '                       by applying Thiessen polygon method'
        print*, ''
        print*, ''
	PRINT*, ' Last up-date: APR. 2018'
	PRINT*, ' Compiled by MinGW/GFortran v5.0.3'
	PRINT*, ' '

		call Nr_of_Watershed_cells_and_Nr_of_Subbasins_and_stations (nrows, ncols, nsize, basincells, NSUBS, NPS, NES, NTS,nr,WetSpa_WrkDir)
		call Thiessen_Polygons (nrows, ncols, nsize, basincells, NSUBS, NPS, NES, NTS,nr,WetSpa_WrkDir)
continue
PRINT *, char(7) ! making bell sound by the end of the program
call cpu_time(finish)
RunTime= finish-start
print *, '                         Program terminated successfully!'
print '("                             Run-time was",i5," seconds.")',int(RunTime)
print*
End program
!*********************************************************************************

Subroutine Nr_of_Watershed_cells_and_Nr_of_Subbasins_and_stations (nrows, ncols, nsize,basincells, NSUBS, NPS, NES, NTS,nr,WetSpa_WrkDir)
!Integer :: watershed(nrows,ncols),Thiessen_P(nrows,ncols),Thiessen_E(nrows,ncols),Thiessen_T(nrows,ncols)
Integer :: watershed1(ncols),Thiessen_P1(ncols),Thiessen_E1(ncols),Thiessen_T1(ncols)
INTEGER			:: Len_CWD,Len_WetSpa
CHARACTER(len=255) 	:: CWD,WetSpa_WrkDir
Character (LEN=13) :: help
Real :: nsize,K_SNOW

Print *, ''
open (9,FILE=TRIM(WetSpa_WrkDir)//'\model\input\input.txt',STATUS='old')
	READ (9,*) 
	READ (9,*)
	READ (9,*)
	READ (9,*) help,help,help,help,help,help,help,K_SNOW
close (9)

Open (10,FILE=TRIM(WetSpa_WrkDir)//'\arcview\ascii\watershed.asc', STATUS='old')
Open (20,FILE=TRIM(WetSpa_WrkDir)//'\arcview\ascii\Thiessen_P.asc',STATUS='old')
Open (30,FILE=TRIM(WetSpa_WrkDir)//'\arcview\ascii\Thiessen_E.asc',STATUS='old')
IF (K_SNOW>=0) THEN
	Open (40,FILE=TRIM(WetSpa_WrkDir)//'\arcview\ascii\Thiessen_T.asc',STATUS='old')
ENDIF
	do i=1,6
		READ (10,*) 
		READ (20,*) 
		READ (30,*) 
		IF (K_SNOW>=0) THEN
				READ (40,*) 
		ENDIF
	ENDDO
	basincells=0    ! nr of grid cells in the watershed
	NSUBS=0	        ! nr of subbasins
	NPS=0	!nr of precipitation stations
	NES=0 !nr of evaporation stations
	NTS=0	!nr of temperature stations
	Do i=1,NCols
		Thiessen_T1(i)=0
	ENDDO
	
	do i=1,nrows
		READ (10,*) (watershed1(j),j=1,ncols)
		READ (20,*) (Thiessen_P1(j),j=1,ncols)
		READ (30,*) (Thiessen_E1(j),j=1,ncols)
		IF (K_SNOW>=0) THEN
			READ (40,*) (Thiessen_T1(j),j=1,ncols)
		ENDIF
		do j=1,ncols
			if (watershed1(j)>0) THEN
				basincells=basincells+1
				NSUBS=max(NSUBS,watershed1(j))
				NPS=max(NPS,Thiessen_P1(j))
				NES=max(NES,Thiessen_E1(j))
				IF (K_SNOW>=0) THEN
					NTS=max(NTS,Thiessen_T1(j))
				ENDIF	
			ENDIF
		ENDDO
	ENDDO
close (10)
close (20)
close (30)
close (40)
Open (20, FILE=TRIM(WetSpa_WrkDir)//'\model\input\p.txt',STATUS='old')

	Nr = 0	 ! Nr =length of rainfall time series
	DO
		 READ (20, *, END=5555)
		 Nr = Nr + 1
	ENDDO
	5555  Nr= Nr - 1
close (20)
End
!************************************************************************
!************************************************************************
Subroutine Thiessen_Polygons (nrows, ncols, nsize,basincells, NSUBS, NPS, NES, NTS, Nr,WetSpa_WrkDir)
integer :: N_P(NSUBS,NPS),N_E(NSUBS,NES),N_T(NSUBS,NTS)				!number of stations 
real :: P_sub(nr,NSUBS), PET_sub(nr,NSUBS),T_sub(nr,NSUBS), SubbasinCells(NSUBS)
real :: Weight_P(NSUBS,NPS),Weight_E(NSUBS,NES), Weight_T(NSUBS,NTS)		!weight of P, PET and T polygons
!integer :: watershed(nrows,ncols), P_Thissen_nr(nrows,ncols), Pet_Thissen_nr(nrows,ncols), T_Thissen_nr(nrows,ncols)
integer :: Year(nr),Month(nr),Day(nr),Hour(nr), Subbasin(NSUBS)
Integer :: watershed1(ncols),Thiessen_P1(ncols),Thiessen_E1(ncols),Thiessen_T1(ncols)
Integer :: P_Thissen_nr1(ncols), Pet_Thissen_nr1(ncols), T_Thissen_nr1(ncols)
!real :: elevation(NSUBS),eleva_t(NTS)		!mean elevation & elevation of the temperature station
real :: p(nr,NPS),pet(nr,NES),t(nr,NTS)		!rainfall, potential evapotranspiration and teperature
Real :: nsize,K_SNOW
INTEGER			:: Len_CWD,Len_WetSpa
CHARACTER(len=255) 	:: CWD,WetSpa_WrkDir
Character (LEN=13) :: help
CHARACTER(len=*), PARAMETER :: fmt_huge='99999999'
!--------------------------------------------------------------------------------

K_SNOW=1.0	! by default K_SNOW is equal to 1.
Print *, ''
!Print *, 'Loading spatial maps of Thissen polygons...'
Print *, ''
open (1,FILE=TRIM(WetSpa_WrkDir)//'\model\input\input.txt',STATUS='old')
	READ (1,*) 
	READ (1,*) dt	!time interval in Hour
	READ (1,*) 
	READ (1,*) help,help,help,help,help,help,help,K_SNOW
close (1)

Open (1,FILE=TRIM(WetSpa_WrkDir)//'\arcview\ascii\watershed.asc', STATUS='old')
Open (2,FILE=TRIM(WetSpa_WrkDir)//'\arcview\ascii\Thiessen_P.asc',STATUS='old')
Open (3,FILE=TRIM(WetSpa_WrkDir)//'\arcview\ascii\Thiessen_E.asc',STATUS='old')
IF (K_SNOW>=0) THEN
	Open (4,FILE=TRIM(WetSpa_WrkDir)//'\arcview\ascii\Thiessen_T.asc',STATUS='old')
ENDIF

DO i=1,6
	READ(1,*)
	READ(2,*)
	READ(3,*)
	IF (K_SNOW>=0) THEN
		READ(4,*)
	ENDIF
ENDDO

DO i=1,NSUBS
	SubbasinCells(i)= 0
ENDDO

DO j=1,ncols
	T_Thissen_nr1(j)=0
ENDDO

Do i=1, NSUBS
	DO m=1,NPS
		N_P(i,m)=0
	ENDDO
ENDDO
Do i=1, NSUBS
	DO m=1,NES
		N_E(i,m)=0
	ENDDO
ENDDO
IF (K_SNOW .GE. 0.0) THEN
	Do i=1, NSUBS
		DO m=1,NTS
			N_T(i,m)=0
		ENDDO
	ENDDO
ENDIF

Do i=1,nrows
	READ (1,*) (watershed1(k),k=1,ncols)
	READ (2,*) (P_Thissen_nr1(k),k=1,ncols)
	READ (3,*) (Pet_Thissen_nr1(k),k=1,ncols)
	if (K_SNOW < 0.0) THEN
		GOTO 900
	else
		READ (4,*) (T_Thissen_nr1(k),k=1,ncols)
	ENDIF
900	DO j=1,ncols
		IF (watershed1(j)>0 .and. P_Thissen_nr1(j)>0 .and. Pet_Thissen_nr1(j)>0) THEN
			nc = watershed1(j)	
			SubbasinCells(nc) = SubbasinCells(nc) + 1
			DO m=1,NPS
				IF (P_Thissen_nr1(j)==m) THEN
					N_P(nc,m)=N_P(nc,m)+1
				ENDIF
			ENDDO
			DO m=1,NES
				IF (Pet_Thissen_nr1(j)==m) THEN
					N_E(nc,m)=N_E(nc,m)+1
				ENDIF
			ENDDO
			IF (K_SNOW .GE. 0.0) THEN
				DO m=1,NTS
					IF (T_Thissen_nr1(j)==m) THEN
						N_T(nc,m)=N_T(nc,m)+1
					ENDIF
				ENDDO
			ENDIF
		ENDIF
	ENDDO			
ENDDO
close (1)
close (2)
close (3)
close (4)
Print *, ''
!Print *, 'Calculating weight of precipitation stations...'
Print *, ''

!		weight of precipitation Thiessen polygon
DO ii=1,NSUBS
	do i=1,NPS
		Weight_P(ii,i)=0.0
	ENDDO
ENDDO

DO i=1,NSUBS
	DO j=1,NPS
		Weight_P(i,j)=N_P(i,j)/SubbasinCells(i)
	ENDDO			
ENDDO
Print *, ''
!Print *, 'Calculating weight of evaporation stations...'
Print *, ''
!		weight of evaporation Thiessen polygon
do ii=1,NSUBS
	do i=1,NES
		Weight_E(ii,i)=0.0
	ENDDO
ENDDO

do i=1,NSUBS
	do j=1,NES
		Weight_E(i,j)=N_E(i,j)/SubbasinCells(i)
	ENDDO			
ENDDO
!		weight of Temperature Thiessen polygon
If (K_SNOW >= 0.0) THEN
	Print *, ''
!	Print *, 'Calculating weight of temperature stations...'
	PRINT *, ''
	DO ii=1,NSUBS
		do i=1,NTS
			Weight_T(ii,i)=0.0
		ENDDO
	ENDDO

	DO i=1,NSUBS
		DO j=1,NTS
			Weight_T(i,j)=N_T(i,j)/SubbasinCells(i)
		ENDDO			
	ENDDO
ENDIF

open (1,FILE=TRIM(WetSpa_WrkDir)//'\model\input\P.TXT',STATUS='old')
open (2,FILE=TRIM(WetSpa_WrkDir)//'\model\input\PET.TXT',STATUS='old')
	if (K_SNOW >= 0.0) THEN
		open (3,FILE=TRIM(WetSpa_WrkDir)//'\model\input\T.TXT',STATUS='old')
	ENDIF
READ(1,*)
READ(2,*)

if (K_SNOW >= 0.0) THEN
	READ(3,*)
ENDIF


DO i=1,nr
	do j=1,NSUBS
		P_sub(i,j)=0.0
	ENDDO
ENDDO

do i=1,nr
	do j=1,NSUBS
		PET_sub(i,j)=0.0
	ENDDO
ENDDO

IF (K_SNOW >= 0.0) THEN
	DO i=1,nr
		DO j=1,NSUBS
			T_sub(i,j)=0.0
		ENDDO
	ENDDO
ENDIF
Print *, ''
!Print *, 'Calculating precipitation, evaporation (and temperature) of each subbasin ...'
Print *, ''

Do i=1,nr	! nr=length of rainfall series
	READ (1,*) Year(i),Month(i),Day(i),Hour(i),(P(I,J),j=1,NPS)
	READ (2,*) help,help,help,help,(PET(I,J),j=1,NES)
	if (K_SNOW>=0.0) THEN
		READ (3,*) help,help,help,help,(T(I,J),j=1,NTS)
	ENDIF
	DO ii=1,NSUBS
		do jj=1,NPS
			P_sub(i,ii)=P_sub(i,ii)+p(i,jj)*Weight_P(ii,jj)
	ENDDO
	ENDDO
	do ii=1,NSUBS
		do jj=1,NES
			Pet_sub(i,ii)=Pet_sub(i,ii)+pet(i,jj)*Weight_E(ii,jj)
		ENDDO
	ENDDO
	if (K_SNOW >= 0.0) THEN
		do ii=1,NSUBS
			do jj=1,NTS
				T_sub(i,ii)=T_sub(i,ii)+t(i,jj)*Weight_T(ii,jj)
			ENDDO
		ENDDO
	ENDIF
ENDDO

close(1)
close(2)
if (K_SNOW >= 0.0) THEN
	close(3)
ENDIF

Open (1, FILE=TRIM(WetSpa_WrkDir)//'\model\output\Subbasin_P.txt')
Open (2, FILE=TRIM(WetSpa_WrkDir)//'\model\output\Subbasin_E.txt')
if (K_SNOW >= 0.0) THEN
	Open (3, FILE=TRIM(WetSpa_WrkDir)//'\model\output\Subbasin_T.txt')
ENDIF

do i=1, NSUBS
	Subbasin(i)=i
ENDDO

WRITE (1, '(A19,'//fmt_huge//'I9.3)' ) "Year Month Day Hour", (Subbasin(j),j=1,NSUBS)
WRITE (2, '(A19,'//fmt_huge//'I9.3)' ) "Year Month Day Hour", (Subbasin(j),j=1,NSUBS)

if (K_SNOW >= 0.0) THEN
	WRITE (3, '(A19,'//fmt_huge//'I9.3)' ) "Year Month Day Hour", (Subbasin(j),j=1,NSUBS)
ENDIF

Do i=1, nr
	WRITE (1, '(i4,2X,i2.2,3X,i2.2,2X,i2.2,2X,'//fmt_huge//'F9.3)' ) Year(i),Month(i),Day(i),Hour(i),(P_sub(i,j),j=1,NSUBS)
	WRITE (2, '(i4,2X,i2.2,3X,i2.2,2X,i2.2,2X,'//fmt_huge//'F9.4)' ) Year(i),Month(i),Day(i),Hour(i),(Pet_sub(i,j),j=1,NSUBS)
	if (K_SNOW >= 0.0) THEN
		WRITE (3, '(i4,2X,i2.2,3X,i2.2,2X,i2.2,2X,'//fmt_huge//'F9.2)' ) Year(i),Month(i),Day(i),Hour(i),(T_sub(i,j),j=1,NSUBS)
	ENDIF
ENDDO

Close(1)
Close(2)
if (K_SNOW >= 0.0) THEN
	close(3)
ENDIF


RETURN
END 
!************************************************************************

