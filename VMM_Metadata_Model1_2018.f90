PROGRAM Meta_Data_Model1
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

! ------------------------------------------------------------------------------------
! ------------------------------------------------------------------------------------
! ------------------------------------------------------------------------------------
INTEGER, allocatable :: Thiessen_P_Stations(:,:), Watershed(:,:)
INTEGER :: np
CHARACTER (LEN=13) :: HELP
! -------------------------------------------------------------------------------------

DO i=1,2
	PRINT*, ' '
ENDDO

PRINT*, '               Preparing metadata for WetSpa-Model1'
PRINT*, ' '
PRINT*, '     (in order to reduce computation burden in PEST iterations)'
PRINT*, ' '
PRINT*, ' '
PRINT*, ' Developed by Ali Safari; April, 2018.'
PRINT*, ' Compiled by MinGW/GFortran v5.0.3'
PRINT*, ' '
PRINT*, ' '

OPEN (10, FILE='..\..\model\output\Mean.txt',STATUS='old')
OPEN (20, FILE='..\..\model\input\P.txt',STATUS='old')
OPEN (30, FILE='..\..\model\output\UH_Sub_h.txt',STATUS='old')
OPEN (40, FILE='..\..\arcview\ascii\Watershed.asc',STATUS='old')
OPEN (45, FILE='..\..\arcview\ascii\Thiessen_P.asc',STATUS='old')
OPEN (50, FILE='..\..\model\input\Input.txt',STATUS='old')
OPEN (60, FILE='..\..\model\output\MetaData_Model1.TXT')

!****************************************************************************
NSUBS=0			!number of subcatchment
Do
	READ (10,*,END=100)
	NSUBS=NSUBS+1
ENDDO
100	NSUBS=NSUBS-1
CLOSE (10)
Write(60,*) 'Number of subcatchments from the file Mean.txt (NSUBS):'
Write(60,*) NSUBS

!****************************************************************************
!PRINT*, 'length of rainfall series from ..\..\model\input\P.txt'

Nr=0	! Nr=length of rainfall series
Do
	READ (20,*,END=200)
	Nr=Nr+1
ENDDO
200	Nr=Nr-1
CLOSE (20)
Write(60,*) 'Length (time-steps) of rainfall series (Nr):' 
Write(60,*) Nr
!****************************************************************************
!PRINT*, 'maximum number of UH unit from ..\..\model\output\UH_Sub_h.txt'

NU=0
READ (30,*)
DO
	READ (30,*,END=300) help,MAX_UH
	NU=max(NU,MAX_UH)
ENDDO
300	CONTINUE
CLOSE (30)
Write(60,*)"Maximum number of units in Unit Hydrographs of UH_Sub_h.txt (NU):"
Write(60,*) NU
!****************************************************************************
!PRINT*, 'Reading cell size from ..\..\arcview\ascii\Watershed.asc'
!PRINT*, 'Reading number of precipitation stations from ..\..\arcview\ascii\Thiessen_P.asc'

READ (40,*) help, NCols								!number of columns
READ (40,*) help, NRows	

!number of rows
DO i=1,2
	READ (40,*)
ENDDO
READ (40,*) help, NSIZE								!cell size
Write(60,*)  'Number of columns (NCols): ' 
Write(60,*) NCols
Write(60,*)  'Number of rows (NRows): ' 
Write(60,*) NRows
Write(60,*) 'Grid cell size (NSIZE): '
Write(60,*) NSIZE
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
Write(60,*) "Number of precipitation stations from Thiessen_P.asc (np):" 
Write(60,*) np	

!****************************************************************************
!PRINT*, 'Number of subwtersheds for discharge output'
DO i=1,4
	READ (50,*)
ENDDO
READ (50,*) help,NQ_SUB					!number of subwtersheds for discharge output
CLOSE (50)
Write(60,*) 'Number of hydrographs to be calculated at subcatchment outlets (NQ_SUB): '
Write(60,*) NQ_SUB
CLOSE (60)

End program
