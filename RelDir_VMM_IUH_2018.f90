                      Program RelDir_VMM_IUH_2018 ! Version vmm

! ' MODIFIED BY:	  DATE:            DESCRIPTION:'
! '1.ALI SAFARI	02/01/2007   CORRECTION OF MEMORY ALLOCATIONS'
! '2.ALI SAFARI	24/04/2007   Automatization of the running IUH'
! '3.ALI SAFARI 13/04/2018 optimizing memory allocation'
!       calculate IUH for each cell, subwatershed, and river channel
!input files from the subdirectory ..\..\arcview\ascii\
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
REAL 			:: T1, T2,Dt
INTEGER			:: NRows,NCols,NSubs,NCell,RowCols,LChoice,NLink
INTEGER			:: maxt,maxt_sub
INTEGER			:: Len_CWD,Len_WetSpa
CHARACTER(len=512) 	:: IUH_Cell_H,IUH_Sub_H,IUH_Watershed_H,IUH_Cell_s,IUH_SUB_s,IUH_River_H
 CHARACTER(len=512) 	:: CWD,WetSpa_WrkDir,IUH_Subbasin_h,filename
CHARACTER (LEN=13) 	:: HELP
CHARACTER(len=*), PARAMETER :: fmt_huge='99999999'
CHARACTER (len=120) :: WatershedName
 CHARACTER (len=64)	:: Mean_Execuable,IUH_Execuable,Model1_Execuable,&
Model2_Execuable, Evalu_Execuable,Thiessen_Execuable
character (LEN=10) :: nCopy
Logical 			:: exist,IsThere,simperiod_exist
!------------------------------------------------------------------
!------------------------------------------------------------------
!------------------------------------------------------------------
CALL CPU_TIME(T1)
CALL GETCWD(CWD)
Len_CWD=Len(Trim(CWD))
Len_WetSpa=Len_CWD-13
WetSpa_WrkDir=CWD(1:Len_WetSpa)
10 Continue
Print *
WRITE (*,*) 	
Print *, Repeat(char(219), 78)
Print *
Print*,Repeat(char(255), 18), "Calculating Instantaneous Unit Hydrographs"
Print*,""
Print*, ' '
Print*, ' Last up-date: Jun. 2018'
Print*, ' Compiled by MinGW/GFortran version: 4.8.1'
Print*, ' '
Print *, Repeat(char(219), 78)
WRITE (*,*) 	

inquire (file=Trim(WetSpa_WrkDir)//'\Model\Input\SimInfo.txt',&
exist=simperiod_exist)
if (simperiod_exist) THEN
	Open(10, file=Trim(WetSpa_WrkDir)//'\Model\Input\SimInfo.txt',&
	status='old',action='Read')
		Read (10,*) help,WatershedName
		Read (10,*)
		Read (10,*)
		Read (10,*) help,Ldate1_Cal,help,Ldate2_Cal
		Read (10,*)
		Read (10,*) help,Ldate1_Val,help,Ldate2_Val
		Read (10,*)
		Read (10,*)
		Read (10,*) Lchoice
		Read (10,*)
		Read (10,*)
		Read (10,*) Help,Mean_Execuable
		Read (10,*) Help,IUH_Execuable
		Read (10,*) Help,Thiessen_Execuable
		Read (10,*) Help,Model1_Execuable
		Read (10,*) Help,Model2_Execuable
		Read (10,*) Help,Evalu_Execuable
	close (10)
else
	Write (*,*) 	
	Write (*,*)
	Write (*,*) "For the very first model run you need to provide the information below, which"
	Write (*,*) "are recorded in a file saved in ..\Model\Input\SimInfo.txt"
	Write (*,*)
	Write(*,'(a)') "What is the catchment name:"
	Write(*,'(2a)',advance='no') " (use '_' instead of space between words)? "
	Read(*,'(a)')  WatershedName
	Open(10, file=Trim(WetSpa_WrkDir)//'\Model\Input\SimInfo.txt',&
	STATUS='new',Action='Write')
	Write(10,'(2A)') "Catchment: ",WatershedName
	Write (10,'(A)') "******************** WetSpa Simulation Periods *********************"
	Write (10,'(A)') "1. Calibration period (Time Format: YYYYMMDDHH):"
	Write (*,'(A)') "******************** WetSpa Simulation Periods *********************"
50	Write (*,'(A)') "With this format YYYYMMDDHH, enter the start of the calibration period:"
	Read(*,'(i10)')  Ldate1_Cal
	if(Ldate1_Cal<1900010100) Goto 50
51	Write (*,'(A)') "With the same format, enter the end time of the calibration period:"
	Read(*,'(i10)')  Ldate2_Cal
	if(Ldate2_Cal<1900010100) Goto 51
	Write (10,'(A,i10,A,i10)') "From: ", Ldate1_Cal,"	To: ",Ldate2_Cal
52	Write (*,'(A)') "For the validation period, enter the start time:"
	Read(*,'(i10)')  Ldate1_Val
	if(Ldate1_Val<1900010100) Goto 52
53	Write (*,'(A)') "and the end time of the validation period:"
	Read(*,'(i10)')  Ldate2_Val
	if(Ldate2_Val<1900010100) Goto 53
	Write (10,'(A)') "2. Validation period (Time Format: YYYYMMDDHH):"
	Write (10,'(A,i10,A,i10)') "From: ", Ldate1_Val,"	To: ",Ldate2_Val
	Write (10,'(A)') Repeat("*",94)
54	Write (*,'(A)') "Choose the distributed modelling mode:"
	Write (*,'(A)') " 1: Cells -> Basin Outlet "
	Write (*,'(A/i1)',advance='no') " 2: Cells -> Main River ->  Basin Outlet "
	Read(*,'(i1)')  Lchoice
	if(Lchoice>2 .or. Lchoice<1) Goto 54
	Write (10,'(A)') "Distributed modelling choice (1: Cells ->  Basin Outlet,  2: Cells ->  Main River ->  Basin Outlet)"
	Write (10,'(1x,i1)') Lchoice
	Write (10,'(A)') Repeat("_",99)
	Write (10,'(A)') "WetSpa Model executable files:"
	Print*
	Write (*,'(A)') " WetSpa Model executable files:"
55	Write (*,'(A/i1)',advance='no') "1. What is the filename of the ''mean'' program for obtaining Mean of Spatial" 
	Write (*,'(A/i1)',advance='no') "Parameters (e.g., Mean.exe): "
	Read(*,'(A)') Mean_Execuable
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
	Read(*,'(A)') IUH_Execuable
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
	Read(*,'(A)') Thiessen_Execuable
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
	Read(*,'(A)') Model1_Execuable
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
	Read(*,'(A)') Model2_Execuable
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
	Read(*,'(A)') Evalu_Execuable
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
Write(*, '(" for the case: ",A)') Trim(WatershedName)	! Progress bar  1
Print *
WRITE (*,*) 	

Open (10,FILE=TRIM(WetSpa_WrkDir)//'\Arcview\ASCii\Watershed.asc',STATUS='old')
	Read (10,*) HELP, NCols	!number of columns
	Read (10,*) HELP, NRows	!number of rows
	DO i=1,2
		Read (10,*)
	ENDDO
	Read (10,*) HELP, NSize	!cell size
CLOSE (10)

Inquire(FILE=Trim(WetSpa_WrkDir)//'\model\input\Input.txt', EXIST=IsThere) 
If (IsThere) then
	Open (10,FILE=TRIM(WetSpa_WrkDir)//'\model\input\input.txt',STATUS='old')
		Read (10,*)
		Read (10,*) Dt		!time interval in hours
	CLOSE (10)
Else 
	Write(*,*) "Input.txt does NOT exist in the model input folder!"
	Write(*,'(a)', advance='no') "What is the modeling time step in hour? "
	read(*,*) Dt
Endif 

RowCols=NCols*NRows					!maximum length of IUH

!=============================================================================
Allocate (Watershed(NCols),T0(NCols),Delta(NCols),Runoff_Co(NCols),Link(NCols))
!=============================================================================

Open (10,FILE=TRIM(WetSpa_WrkDir)//'\arcview\ascii\Watershed.asc',STATUS='old')
Open (20,FILE=TRIM(WetSpa_WrkDir)//'\arcview\ascii\Link.asc',STATUS='old')

DO i=1,6
	Read (10,*)
	Read (20,*)
ENDDO
NSubs=0		!number of subWatersheds
NCell=0		!number of cells
NLink=0												
DO i=1,NRows
	Read (10,*) (Watershed(k),k=1,NCols)
	Read (20,*) (Link(k),k=1,NCols)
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
Print*,"A. Calculating IUH from cell to Watershed outlet"
Print*," output files are:"
Print*
Print*,"                 1. UH_Cell_h.txt"
Print*,"                 2. UH_Sub_h.txt"
Print*,"                 3. UH_Watershed.txt"

!=============================================================================
Allocate(Runoff_Sub(NSubs),L_Cell(NSubs))
Allocate(UH_Cell(0:RowCols),UH11(0:RowCols),UH_SUB(NSubs,0:RowCols),UH2(NSubs,0:RowCols))
Allocate(UH_RIVER(NSubs,0:RowCols),UH(NSubs,0:RowCols))
Allocate(UH_WATERSHED(0:RowCols),UH3(0:RowCols))
!=============================================================================
		
!IUH of Watershed
DO i=1,2
	Print*, ' '
ENDDO 

! Input Data Of Watershed, T0, Delta And Runoff_Co 
1000	CONTINUE
Open (10,FILE=TRIM(WetSpa_WrkDir)//'\arcview\ascii\Watershed.asc',STATUS='old')
Open (20,FILE=TRIM(WetSpa_WrkDir)//'\arcview\ascii\Runoff_Co.asc',STATUS='old')

IUH_Cell_H=TRIM(WetSpa_WrkDir)//'Model\Output\UH_Cell_h.txt'
IUH_Sub_H=TRIM(WetSpa_WrkDir)//'Model\Output\UH_Sub_h.txt'
IUH_Watershed_H=TRIM(WetSpa_WrkDir)//'Model\Output\UH_Watershed.txt'
IUH_Cell_s=TRIM(WetSpa_WrkDir)//'Model\Output\UH_Cell_s.txt'
IUH_SUB_s=TRIM(WetSpa_WrkDir)//'Model\Output\UH_Sub_s.txt'

IF (LChoice==1) THEN
	Open (30,FILE=TRIM(WetSpa_WrkDir)//'\arcview\ascii\T0_h.asc',STATUS='old')
	Open (40,FILE=TRIM(WetSpa_WrkDir)//'\arcview\ascii\Delta_h.asc',STATUS='old')
	Open (50,FILE=TRIM(IUH_Cell_H), Action='Write',STATUS='unknown')
	Open (60,FILE=TRIM(IUH_Sub_H), Action='Write',STATUS='unknown')
	Open (70,FILE=TRIM(IUH_Watershed_H), Action='Write',STATUS='unknown')
ELSE
	Open (30,FILE=TRIM(WetSpa_WrkDir)//'\arcview\ascii\T0_s.asc',STATUS='old')
	Open (40,FILE=TRIM(WetSpa_WrkDir)//'\arcview\ascii\Delta_s.asc',STATUS='old')
	Open (50,FILE=TRIM(IUH_Cell_s), Action='Write',STATUS='unknown')
	Open (60,FILE=TRIM(IUH_SUB_s), Action='Write',STATUS='unknown')
ENDIF
! input data
DO i=1,6
	Read (10,*)
	Read (20,*)
	Read (30,*)
	Read (40,*)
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
nc=0		!number of cell										
maxt_sub=0.0	!maximum length of UH_SUB
mint=0
maxt=0
maxT0=0
DO i=1,NRows
	Read (10,*) (Watershed(k),k=1,NCols)
	Read (20,*) (Runoff_Co(k),k=1,NCols)
	Read (30,*) (T0(k),k=1,NCols)
	Read (40,*) (Delta(k),k=1,NCols)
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
		write(nCopy,'(i10)') (maxt+1)	! Converting number of columns to a character string, nCopy!
		WRITE(50,'(i3,1x,i6,2x,'//nCopy//'(F6.4,1x))') minT0,maxT0,(UH11(m),m=minT0,maxT0)	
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
	write(nCopy,'(i10)') (maxt+1)	! Converting number of columns to a character string, nCopy!
	write(60,'(i3,1x,i6,2x,'//nCopy//'(F6.4,1x))') mint,maxt,(UH2(i,j),j=mint,maxt)	
		sum_run_co=sum_run_co+Runoff_Sub(i)	!sum of runoff coefficient
ENDDO

LChoice = LChoice +1
IF (LChoice==2) THEN
	Print*,"B. Calculating IUH from cell to subWatershed outlet"
	Print*," output files are:"
	Print*
	Print*,"                 1. UH_Cell_s.txt"
	Print*,"                 2. UH_Sub_s.txt"
	GOTO 1000
ENDIF

! Calculate Watershed IUH	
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

WRITE(70,'(i3,1x,i6,2x,'//nCopy//'(F6.4,1x))') mint,maxt,(UH3(i),i=mint,maxt)	!write Watershed UH	

CLOSE (50)
CLOSE (60)
CLOSE (70)

!call IUH_RIVER(NRows,NCols,NSubs,NLink,RowCols)
!========================================================================!
!		calculate uh for main river
DO i=1,2
	Print*, ' '
ENDDO 
	Print*,"C. Calculating IUH for routing water from  subcatchment outlet to the basin outlet"
	Print*," output files are:"
	Print*
	Print*,"                 1. UH_River.txt"

! Input data of streamLink,T0 and Delta
Open (10,FILE=TRIM(WetSpa_WrkDir)//'\arcview\Ascii\Link.asc',STATUS='old')
Open (20,FILE=TRIM(WetSpa_WrkDir)//'\arcview\Ascii\T0_h.asc',STATUS='old')
Open (30,FILE=TRIM(WetSpa_WrkDir)//'\arcview\Ascii\Delta_h.asc',STATUS='old')
DO i=1,6
	Read (10,*)
	Read (20,*)
	Read (30,*)
ENDDO

IUH_River_H=TRIM(WetSpa_WrkDir)//'Model\Output\UH_River.txt'

Open (50,FILE=TRIM(IUH_River_H), Action='Write',STATUS='unknown')	! uh for main river
DO i=1,4
	Print*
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
	Read (10,*) (Link(j),j=1,NCols)
	Read (20,*) (T0(j),j=1,NCols)
	Read (30,*) (Delta(j),j=1,NCols)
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

	WRITE(50,'(i3,1x,i6,2x,'//nCopy//'(F6.4,1x))') mint,maxt,(uh(i,j),j=mint,maxt)	!write IUH of each streamLink
ENDDO		
CLOSE (50)

CALL CPU_TIME(T2)

Print *, '( The program run-time: ',int(T2-T1), ' seconds.)'
Print *
Print *

END

!========================================================================!
! calculate IUH for time step ti
FUNCTION Ti_IUH(Delta0,T00,ti)
	HELP1=1/(Delta0*SQRT(2*3.1416*ti**3/T00**3))
	HELP2=(ti-T00)**2/(2.0*Delta0**2*ti/T00)
	Ti_IUH=HELP1*EXP(0.0-HELP2)
END
!========================================================================!
