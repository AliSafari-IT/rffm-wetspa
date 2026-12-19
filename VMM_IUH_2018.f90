Program VMM_IUH_2018 ! Version vmm

! ' MODIFIED BY:	  DATE:            DESCRIPTION:'
! '1.ALI SAFARI	02/01/2007   CORRECTION OF MEMORY ALLOCATIONS'
! '2.ALI SAFARI	24/04/2007   Automatization of the running IUH'
! '3.ALI SAFARI 13/04/2018 optimizing memory allocation'
!       calculate IUH for each cell, subWatershed, and river channel
!		input files from the subdirectory ..\..\arcview\ascii\
	!	1. Watershed.asc, definition of Watershed and subWatersheds
	!	2. Link.asc, definition of streamLinks
	!	3. Runoff_Co.asc, potential runoff coefficient
	!	4. T0_h.asc, flow time to the Watershed outlet from each grid cell
	!	5. Delta_h.asc, standard deviation of T0_h
	!	6. T0_s.asc, flow time to the main river from each grid cell
	!	7. Delta_s.asc, standard deviation of T0_s
!		input files from the subdirectory ..\..\model\input\
	!	8. input.txt, input parameters 
!		output files (stored in the subdirectory ..\..\model\output\)
	!	1. UH_Cell_h.txt, IUH to the Watershed outlet from each grid cell
	!	2. UH_SUB_h.txt, IUH to the Watershed outlet from each subWatershed
	!	3. UH_WATERSHED.txt, IUH of the Watershed
	!	4. UH_Cell_s.txt, IUH to the main river from each grid cell
	!	5. UH_SUB_s.txt, IUH of each subWatershed
	!	6. UH_RIVER.txt, IUH of main river channels 
! *****************************************************************************************
INTEGER, Allocatable 	:: Link(:),Watershed(:),L_Cell(:)
REAL, Allocatable 	:: Runoff_Co(:),Runoff_Sub(:),UH_Cell(:),UH11(:),UH_SUB(:,:)
REAL, Allocatable 	:: UH2(:,:),UH_WATERSHED(:),UH3(:)
REAL, Allocatable 	:: T0(:),Delta(:),UH_RIVER(:,:),UH(:,:)
INTEGER			:: NRows,NCols,NSubs,NCell,RowCols,LChoice,NLink
INTEGER			:: maxt,maxt_sub
REAL			:: Dt
CHARACTER (LEN=13) 	:: HELP
REAL 			:: T1, T2
CHARACTER(len=*), PARAMETER :: fmt_huge='999999'
!------------------------------------------------------------------
!------------------------------------------------------------------
!------------------------------------------------------------------
CALL CPU_TIME(T1)
CALL System ('cls')
Do i=1,6
	PRINT*
ENDDO

PRINT*, ' **** Flow response at a cell level ****'
Do i=1,4
	PRINT*
ENDDO
OPEN (10,FILE='..\..\Arcview\ASCii\Watershed.asc',STATUS='old')
	READ (10,*) HELP, NCols	!number of columns
	READ (10,*) HELP, NRows	!number of rows
	DO i=1,2
		READ (10,*)
	ENDDO
	READ (10,*) HELP, NSize	!cell size
CLOSE (10)

OPEN (10,FILE='..\..\model\input\input.txt',STATUS='old')
	READ (10,*)
	READ (10,*) Dt		!time interval in hours
CLOSE (10)

RowCols=NCols*NRows					!maximum length of IUH

!=============================================================================
Allocate (Watershed(NCols),T0(NCols),Delta(NCols),Runoff_Co(NCols),Link(NCols))
!=============================================================================

OPEN (10,FILE='..\..\arcview\ascii\Watershed.asc',STATUS='old')
OPEN (20,FILE='..\..\arcview\ascii\Link.asc',STATUS='old')

DO i=1,6
	READ (10,*)
	READ (20,*)
ENDDO
NSubs=0		!number of subWatersheds
NCell=0		!number of cells
NLink=0												
DO i=1,NRows
	READ (10,*) (Watershed(k),k=1,NCols)
	READ (20,*) (Link(k),k=1,NCols)
	DO j=1,NCols
		IF (Watershed(j)>0) THEN
			NSubs=MAX(NSubs,Watershed(j))
			NCell=NCell+1
		ENDIF
		IF (Link(j)>0) THEN
			NLink=NLink+1
		ENDIF
	ENDDO
ENDDO
CLOSE (10)
CLOSE (20)
!call header(NRows,NCols,NSubs,NCell,NLink)	!load characteristic values
LChoice=1
PRINT*,"1.Calculating IUH from cell to Watershed outlet"
!call IUH_WATERSHED(NRows,NCols,NSubs,NCell,RowCols,LChoice)

!=============================================================================
Allocate(Runoff_Sub(NSubs),L_Cell(NSubs))
Allocate(UH_Cell(0:RowCols),UH11(0:RowCols),UH_SUB(NSubs,0:RowCols),UH2(NSubs,0:RowCols))
Allocate(UH_RIVER(NSubs,0:RowCols),UH(NSubs,0:RowCols))
Allocate(UH_WATERSHED(0:RowCols),UH3(0:RowCols))
!=============================================================================
		
!IUH of Watershed
DO i=1,2
	PRINT*, ' '
ENDDO 

! Input Data Of Watershed, T0, Delta And Runoff_Co 
1000	CONTINUE
OPEN (10,FILE='..\..\arcview\ascii\Watershed.asc',STATUS='old')
OPEN (20,FILE='..\..\arcview\ascii\Runoff_Co.asc',STATUS='old')

IF (LChoice==1) THEN
	OPEN (30,FILE='..\..\arcview\ascii\T0_h.asc',STATUS='old')
	OPEN (40,FILE='..\..\arcview\ascii\Delta_h.asc',STATUS='old')
	OPEN (50,FILE='..\..\model\output\UH_Cell_h.txt')
	OPEN (60,FILE='..\..\model\output\UH_SUB_h.txt')
	OPEN (70,FILE='..\..\model\output\UH_WATERSHED.txt')
ELSE
	OPEN (30,FILE='..\..\arcview\ascii\T0_s.asc',STATUS='old')
	OPEN (40,FILE='..\..\arcview\ascii\Delta_s.asc',STATUS='old')
	OPEN (50,FILE='..\..\model\output\UH_Cell_s.txt')
	OPEN (60,FILE='..\..\model\output\UH_SUB_s.txt')
ENDIF
! input data
DO i=1,6
	READ (10,*)
	READ (20,*)
	READ (30,*)
	READ (40,*)
ENDDO
! '1.ALI SAFARI	02/01/2007   CORRECTION OF MEMORY ALLOCATIONS:'
!	initialization
DO j=0,RowCols
	UH11(j)=0.0
	UH_Cell(j)=0.0
ENDDO
DO i=1,NSubs
	Runoff_Sub(i)=0.0
	DO j=0,RowCols
		UH_SUB(i,j)=0.0
		UH2(i,j)=0.0
	ENDDO
ENDDO
DO i=0,RowCols
	UH_WATERSHED(i)=0.0
	UH3(i)=0.0
ENDDO
! Calculate IUH for each cell
nc=0													!number of cell										
maxt_sub=0.0											!maximum length of UH_SUB
mint=0
maxt=0
maxT0=0
DO i=1,NRows
	READ (10,*) (Watershed(k),k=1,NCols)
	READ (20,*) (Runoff_Co(k),k=1,NCols)
	READ (30,*) (T0(k),k=1,NCols)
	READ (40,*) (Delta(k),k=1,NCols)
	DO j=1,NCols
		IF (Watershed(j)<0 .or. Runoff_Co(j)<0.0 .or. T0(j)<0) THEN
			GOTO 200
		ENDIF
		nc=nc+1											!cell number
		mint=int(max(0.0,T0(j)-3*Delta(j))+0.5)		!start time of IUH
		maxt=min(int(T0(j)+5*Delta(j)+0.5),NLink)		!end time of IUH
		maxt=max(maxt,1)
		sum_uh=0.0
		DO m=mint,maxt
			ti=MAX(0.01,real(m))						!time step
			Delta0=MAX(0.01,Delta(j))
			T00=MAX(0.01,T0(j))
			UH_Cell(m)=Ti_IUH(Delta0,T00,ti)			!call function IUH_ti
			sum_uh=sum_uh+UH_Cell(m)					!sum of UH_Cell
		ENDDO
		IF (sum_uh==0.0) THEN
			UH_Cell(0)=1.0
			mint=0
			maxt=1
                ELSE
			DO m=mint,maxt
!				make sum of UH_Cell to 1
				UH_Cell(m)=UH_Cell(m)/sum_uh	
				IF (UH_Cell(m)<0.001 .or. UH_Cell(m)>1) THEN
					UH_Cell(m)=0.0
				ENDIF
			ENDDO
                ENDIF
!		Define start and end time of UH_Cell
		DO m=mint,maxt
			IF (UH_Cell(m)>0.0005) THEN
				minT0=m
				GOTO 110
			ENDIF
		ENDDO
110 		CONTINUE
		mint=minT0										!actual start time
		DO m=mint,maxt
			IF (UH_Cell(m)<0.0005) THEN                 
				maxT0=m-1
				GOTO 120
			ENDIF
		ENDDO
120 		CONTINUE
		maxt=max(mint,maxT0)							!actual end time

		maxt_sub=max(maxt_sub,maxt)
!		Cell IUH integration
		IF (INT(Dt) > 1) THEN
			uh_sum=0.0
			DO k=0,int(maxt/INT(Dt))
				DO l=1,INT(Dt)
					UH11(k)=UH11(k)+UH_Cell(k*INT(Dt)+l-1)	
				ENDDO
				uh_sum=uh_sum+UH11(k)
			ENDDO
			minT0=0
			maxT0=int(maxt/INT(Dt))
			DO k=minT0,maxT0
				UH11(k)=UH11(k)/uh_sum
			ENDDO
		ELSE
			DO l=mint,maxt
				UH11(l)=UH_Cell(l)

			ENDDO
			minT0=mint
			maxT0=maxt
		ENDIF
		WRITE(50,'(2I7,'//fmt_huge//'(F8.4))') minT0,maxT0,(UH11(m),m=minT0,maxT0)	

!		SUMMATION OF UH_Cell FOR EACH SUBWATERSHED
		DO m=mint,maxt
			ns=Watershed(j)
			UH_SUB(ns,m)=UH_SUB(ns,m)+UH_Cell(m)*Runoff_Co(j)
		ENDDO
		Runoff_Sub(ns)=Runoff_Sub(ns)+Runoff_Co(j)
200	CONTINUE
	ENDDO
ENDDO
CLOSE (10) 
CLOSE (20)
CLOSE (30)
CLOSE (40)

!	CALCULATE IUH FOR EACH SUBWATERSHED				                
sum_run_co=0.0												
DO i=1,NSubs
	uh_sum=0.0
	DO j=0,maxt_sub
		UH_SUB(i,j)=UH_SUB(i,j)/Runoff_Sub(i)
		IF (UH_SUB(i,j)>=0.001) THEN
			uh_sum=uh_sum+UH_SUB(i,j)
		ENDIF
		UH_WATERSHED(j)=UH_WATERSHED(j)+UH_SUB(i,j)*Runoff_Sub(i)
	ENDDO
	DO j=0,maxt_sub
		IF (UH_SUB(i,j)>0.001) THEN
			mint=j
			GOTO 210
		ENDIF
	ENDDO
210	Continue	
	DO j=mint,maxt_sub
		UH_SUB(i,j)=UH_SUB(i,j)/uh_sum
		IF (UH_SUB(i,j)<0.001) THEN
			maxt=max(mint+1,j-1)
			GOTO 220
		ENDIF
	ENDDO
!	Subcatchment IUH integration
220	Continue	
	IF (INT(Dt) > 1) THEN
		uh_sum=0.0
		DO k=0,int(maxt/INT(Dt))
			DO l=1,INT(Dt)
				UH2(i,k)=UH2(i,k)+UH_SUB(i,k*INT(Dt)+l-1)	
			ENDDO
			uh_sum=uh_sum+UH2(i,k)
		ENDDO
		mint=0
		maxt=int(maxt/INT(Dt))
		DO k=mint,maxt
			UH2(i,k)=UH2(i,k)/uh_sum
		ENDDO
	ELSE
		DO j=mint,maxt
			UH2(i,j)=UH_SUB(i,j)
		ENDDO
	ENDIF
!	write UH of each subWatershed
	write(60,'(2I7,'//fmt_huge//'(F8.4))') mint,maxt,(UH2(i,j),j=mint,maxt)	
		sum_run_co=sum_run_co+Runoff_Sub(i)	!sum of runoff coefficient
ENDDO

LChoice = LChoice +1
IF (LChoice==2) THEN
	PRINT*,"2.Calculating IUH from cell to subWatershed outlet"
ENDIF

! Calculate Watershed IUH	
IF (LChoice==2) THEN
	GOTO 1000
ENDIF
uh_sum=0.0
DO i=0,maxt_sub
	UH_WATERSHED(i)=UH_WATERSHED(i)/sum_run_co
	IF (UH_WATERSHED(i)>=0.001) THEN
		uh_sum=uh_sum+UH_WATERSHED(i)
	ENDIF
ENDDO
DO i=0,maxt_sub
	IF (UH_WATERSHED(i)>0.001) THEN
		mint=i
		GOTO 230
	ENDIF
ENDDO
230	Continue	
DO i=mint,maxt_sub
	UH_WATERSHED(i)=UH_WATERSHED(i)/uh_sum
	IF (UH_WATERSHED(i)<0.001) THEN
		maxt=max(mint,i-1)
		GOTO 240
	ENDIF
ENDDO

!	Watershed IUH integration
240	Continue	
IF (INT(Dt) > 1) THEN
	uh_sum=0.0
	DO k=0,int(maxt/INT(Dt))
		DO l=1,INT(Dt)
			UH3(k)=UH3(k)+UH_WATERSHED(k*INT(Dt)+l-1)	
			ENDDO
			uh_sum=uh_sum+UH3(k)
		ENDDO
		mint=0
		maxt=int(maxt/INT(Dt))
		DO k=mint,maxt
			UH3(k)=UH3(k)/uh_sum
		ENDDO
	else
		DO j=mint,maxt
			UH3(j)=UH_WATERSHED(j)
		ENDDO
	ENDIF

WRITE(70,'(2I7,'//fmt_huge//'(F8.4))') mint,maxt,(UH3(i),i=mint,maxt)	!write Watershed UH	

CLOSE (50)
CLOSE (60)
CLOSE (70)

!call IUH_RIVER(NRows,NCols,NSubs,NLink,RowCols)
!========================================================================!
!		calculate uh for main river
DO i=1,2
	PRINT*, ' '
ENDDO 
PRINT*,"3.Calculating IUH for main river channel"

! Input data of streamLink,T0 and Delta
OPEN (10,FILE='..\..\arcview\Ascii\Link.asc',STATUS='old')
OPEN (20,FILE='..\..\arcview\Ascii\T0_h.asc',STATUS='old')
OPEN (30,FILE='..\..\arcview\Ascii\Delta_h.asc',STATUS='old')
DO i=1,6
	READ (10,*)
	READ (20,*)
	READ (30,*)
ENDDO
OPEN (50,FILE='..\..\model\output\UH_RIVER.txt')	! uh for main river
DO i=1,4
	PRINT*
ENDDO 

! initialization
DO j=0,RowCols
	UH_Cell(j)=0.0	
ENDDO

DO i=1,NSubs
	L_Cell(i)=0.0
	DO j=0,RowCols
		UH_RIVER(i,j)=0.0
		uh(i,j)=0.0
	ENDDO
ENDDO

! Calculate IUH for each river cell
nc=0													!number of cell										
maxt_river=0.0	!maximum length of IUH
mint=0
maxt=0
minT0=0
maxT0=0
DO i=1,NRows
	READ (10,*) (Link(j),j=1,NCols)
	READ (20,*) (T0(j),j=1,NCols)
	READ (30,*) (Delta(j),j=1,NCols)
	DO j=1,NCols
		IF (Link(j)<0) THEN
			GOTO 400
		ENDIF
		nc=nc+1											!cell number
		mint=int(max(0.0,T0(j)-3*Delta(j))+0.5)		!start time of IUH
		maxt=min(int(T0(j)+5*Delta(j)+0.5),RowCols)	!end time of IUH
		maxt=max(maxt,1)
		sum_uh=0.0
		DO m=mint,maxt
		    ti=MAX(0.01,real(m))	!time step
		    Delta0=MAX(0.01,Delta(j))
		    T00=MAX(0.01,T0(j))
		    UH_Cell(m)=Ti_IUH(Delta0,T00,ti)	!call function IUH_ti
		    sum_uh=sum_uh+UH_Cell(m)		!sum of UH_Cell
		ENDDO
		IF (sum_uh==0.0) THEN
			UH_Cell(0)=1.0
			mint=0
			maxt=1
		ELSE
		    DO m=mint,maxt
			UH_Cell(m)=UH_Cell(m)/sum_uh	!make sum of UH_Cell to 1
			IF (UH_Cell(m)<0.001 .or. UH_Cell(m)>1) THEN
				UH_Cell(m)=0.0
			ENDIF
		    ENDDO
		ENDIF
! 		Define start and end time of UH_Cell
		DO m=mint,maxt
			IF (UH_Cell(m)>0.0005) THEN
				minT0=m
				GOTO 310
			ENDIF
		ENDDO
310		mint=minT0										!actual start time
		DO m=mint,maxt
			IF (UH_Cell(m)<0.0005) THEN
				maxT0=m-1
				GOTO 320
			ENDIF
		ENDDO
320		maxt=max(mint,maxT0)							!actual end time
		maxt_river=max(maxt_river,maxt)

! 		Summation of UH_Cell for each streamLink	
		DO m=mint,maxt
			ns=Link(j)
			UH_RIVER(ns,m)=UH_RIVER(ns,m)+UH_Cell(m)
		ENDDO
		L_Cell(ns)=L_Cell(ns)+1
400		CONTINUE
	ENDDO
ENDDO
CLOSE (10)
CLOSE (20)
CLOSE (30)

! Calculate IUH for each streamLink				                
DO i=1,NSubs
	uh_sum=0.0
	DO j=0,maxt_river
		UH_RIVER(i,j)=UH_RIVER(i,j)/L_Cell(i)
		IF (UH_RIVER(i,j)>=0.001) THEN
			uh_sum=uh_sum+UH_RIVER(i,j)
		ENDIF
	ENDDO
	DO j=0,maxt_river
		IF (UH_RIVER(i,j)>0.001) THEN
			mint=j
			GOTO 410
		ENDIF
	ENDDO
410 	CONTINUE
	DO j=mint,maxt_river
		UH_RIVER(i,j)=UH_RIVER(i,j)/uh_sum
		IF (UH_RIVER(i,j)<0.001) THEN
			maxt=max(mint+1,j-1)
			GOTO 420
		ENDIF
	ENDDO
420 	CONTINUE
! 	River IUH integration
	IF (INT(Dt) > 1) THEN
		uh_sum=0.0
		DO k=0,int(maxt/INT(Dt))
			DO l=1,INT(Dt)
				uh(i,k)=uh(i,k)+UH_RIVER(i,k*INT(Dt)+l-1)	
			ENDDO
			uh_sum=uh_sum+uh(i,k)
		ENDDO
		mint=0
		maxt=int(maxt/INT(Dt))
		DO k=mint,maxt
			uh(i,k)=uh(i,k)/uh_sum
		ENDDO
	ELSE
		DO j=mint,maxt
			uh(i,j)=UH_RIVER(i,j)
		ENDDO
	ENDIF

	WRITE(50,'(2I7,'//fmt_huge//'(F8.4))') mint,maxt,(uh(i,j),j=mint,maxt)	!write IUH of each streamLink
ENDDO		
CLOSE (50)

CALL CPU_TIME(T2)

PRINT *, '( Time for running of the program was: ',int(T2-T1), ' seconds.)'
PRINT *
PRINT *

END

!========================================================================!
! calculate IUH for time step ti
FUNCTION Ti_IUH(Delta0,T00,ti)
	HELP1=1/(Delta0*SQRT(2*3.1416*ti**3/T00**3))
	HELP2=(ti-T00)**2/(2.0*Delta0**2*ti/T00)
	Ti_IUH=HELP1*EXP(0.0-HELP2)
END
!========================================================================!
