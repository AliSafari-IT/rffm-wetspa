                 PROGRAM RelDir_VMM_Mean_Spatial_Parameters
! updated Jun 2018 by Ali Safari in VMM, Brussels.
! Calculated mean parameters used for semi-distributed model
	integer*8	:: Ldate,Ldate1_Cal,Ldate2_Cal, Ldate1_Val,Ldate2_Val	! start and end of calibration and validation periods
integer 	::	i,j,k,nr,nu,np,NSIZE,NQ_SUB,lchoice,NRows,NCols,max_uh,nSubs
integer, parameter	::	dp=kind(0.0d0)
INTEGER*4 TODAY(3), NOW(3)
INTEGER, allocatable :: Thiessen_P_Stations(:,:), Watershed(:,:)
INTEGER 	:: ModelCalls_nr,nRPT
INTEGER		:: Len_CWD,Len_WetSpa

real(dp)	:: start, finish

 CHARACTER(len=512) 	:: CWD,WetSpa_WrkDir,MetaData_M2,Mean_Spatial_Parameters,&
Mean_aerial_Precipitation,IUH_Subbasin_h,filename
 CHARACTER(len=*), PARAMETER :: fmt_huge='999999'
 CHARACTER (LEN=13)	:: HELP
 CHARACTER (len=120)	:: WatershedName,Model_Execuables
 CHARACTER (len=64)	:: Mean_Execuable,IUH_Execuable,Model1_Execuable,&
Model2_Execuable, Evalu_Execuable,Thiessen_Execuable
 CHARACTER(8)		:: DATE,Date_Value
 CHARACTER(6)		:: TIME
 CHARACTER(5)		:: ZONE
 CHARACTER(4)		:: CHARACTER_Year
 CHARACTER(2)		:: CHARACTER_Month,CHARACTER_Day
 INTEGER,DIMENSION(8):: VALUES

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

!"»»»»»»»»»»»»»»»»»»»»»»»»»»»»»»»»»»»» Calculating mean spatial parameters for each subbasin ««««««««««««««««««««««««««««««««««««««««"
WRITE (*,*) 	
WRITE (*,*) 	
WRITE (*,*) 	
10 Continue
Print*, Repeat(char(219), 78)
Print*
	Print '(12x,A)', 'Calculating mean spatial parameters for each subbasin'
	Print*
	Print '(5x,A)',' the output Mean_SP.txt will be used by WetSpa semi-distributed model.'	
	Print*
	Print*
	Print*
	Print*, ' Last up-date: Jun. 2018'
	Print*, ' Compiled by MinGW/GFortran v5.0.3'
	Print*, ' '
Print*, Repeat(char(219), 78)

!CALL ModelCALLs(ModelCalls_nr,WetSpa_WrkDir)
inquire (file=Trim(WetSpa_WrkDir)//'\Model\Input\SimInfo.txt',&
exist=simperiod_exist)
if (simperiod_exist) THEN
	open(10, file=Trim(WetSpa_WrkDir)//'\Model\Input\SimInfo.txt',&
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
	WRITE (*,*) 	
	WRITE (*,*)
	WRITE (*,*) "For the very first model run you need to provide the information below, which"
	WRITE (*,*) "are recorded in the file SimInfo.txt in the model input directory."
	WRITE (*,*)
	write(*,'(a)') "What is the catchment name:"
	write(*,'(2a)',advance='no') " (use '_' instead of space between words)? "
	read(*,'(a)')  WatershedName
	open(10, file=Trim(WetSpa_WrkDir)//'\Model\Input\SimInfo.txt',&
	STATUS='new',Action='write')
	write(10,'(2A)') "Catchment: ",WatershedName
	write (10,'(A)') "******************** WetSpa Simulation Periods *********************"
	write (10,'(A)') "1. Calibration period (Time Format: YYYYMMDDHH):"
	write (*,'(A)') "******************** WetSpa Simulation Periods *********************"
50	write (*,'(A)') "With this format YYYYMMDDHH, enter the start of the calibration period:"
	read(*,'(i10)')  Ldate1_Cal
	if(Ldate1_Cal<1900010100) Goto 50
51	write (*,'(A)') "With the same format, enter the end time of the calibration period:"
	read(*,'(i10)')  Ldate2_Cal
	if(Ldate2_Cal<1900010100) Goto 51
	write (10,'(A,i10,A,i10)') "From: ", Ldate1_Cal,"	To: ",Ldate2_Cal
52	write (*,'(A)') "For the validation period, enter the start time:"
	read(*,'(i10)')  Ldate1_Val
	if(Ldate1_Val<1900010100) Goto 52
53	write (*,'(A)') "and the end time of the validation period:"
	read(*,'(i10)')  Ldate2_Val
	if(Ldate2_Val<1900010100) Goto 53
	write (10,'(A)') "2. Validation period (Time Format: YYYYMMDDHH):"
	write (10,'(A,i10,A,i10)') "From: ", Ldate1_Val,"	To: ",Ldate2_Val
	write (10,'(A)') Repeat("*",94)
54	write (*,'(A)') "Choose the distributed modelling mode:"
	write (*,'(A)') " 1: Cells -> Basin Outlet "
	write (*,'(A/i1)',advance='no') " 2: Cells -> Main River ->  Basin Outlet "
	read(*,'(i1)')  Lchoice
	if(Lchoice>2 .or. Lchoice<1) Goto 54
	write (10,'(A)') "Distributed modelling choice (1: Cells ->  Basin Outlet,  2: Cells ->  Main River ->  Basin Outlet)"
	write (10,'(1x,i1)') Lchoice
	write (10,'(A)') Repeat("_",99)
	write (10,'(A)') "WetSpa Model executable files:"
	Print*
	write (*,'(A)') " WetSpa Model executable files:"
55	write (*,'(A/i1)',advance='no') "1. What is the filename of the ''mean'' program for obtaining Mean of Spatial" 
	write (*,'(A/i1)',advance='no') "Parameters (e.g., Mean.exe): "
	READ(*,'(A)') Mean_Execuable
	filename=TRIM(WetSpa_WrkDir)//'\Model\Program\'//Trim(Mean_Execuable)
	Inquire(FILE=TRIM(filename), EXIST=IsThere) 
	IF(IsThere) then
		write (10,'(2A)') "1. ", Trim(Mean_Execuable)
	else
		Print*
		Print*, "'",Trim(filename),"'"
		Print*, "Such file doesn''t exist. Enter a valid file name again!"
		Print*
		 Goto  55
	Endif
56	write (*,'(A/i1)',advance='no') "2. What is the filename of the ''IUH'' program for obtaining IUH hydrographs" 
	write (*,'(A/i1)',advance='no') "(e.g., IUH.exe): "
	READ(*,'(A)') IUH_Execuable
	filename=TRIM(WetSpa_WrkDir)//'\Model\Program\'//Trim(IUH_Execuable)
	Print*
	Inquire(FILE=TRIM(filename), EXIST=IsThere) 
	IF(IsThere) then
		write (10,'(2A)') "2. ", Trim(IUH_Execuable)
	else
		Print*
		Print*, "'",Trim(filename),"'"
		Print*, "Such file doesn''t exist. Enter a valid file name again!"
		Print*
		 Goto  56
	Endif
57	write (*,'(A/i1)',advance='no') "3. What is the filename of the Thiessen program for obtaining mean aerial" 
	write (*,'(A/i1)') "precipitation, potential evapotranspiration & temperature (e.g., Thiessen.exe):"
	READ(*,'(A)') Thiessen_Execuable
	filename=TRIM(WetSpa_WrkDir)//'\Model\Program\'//Trim(Thiessen_Execuable)
	Print*
	Inquire(FILE=TRIM(filename), EXIST=IsThere) 
	IF(IsThere) then
		write (10,'(2A)') "3. ", Trim(Thiessen_Execuable)
	else
		Print*
		Print*, "'",Trim(filename),"'"
		Print*, "Such file doesn''t exist. Enter a valid file name again!"
		Print*
		 Goto  57
	Endif
58	write (*,'(A/i1)',advance='no') "4. What is the filename of the semi distributed WetSpa Model" 
	write (*,'(A/i1)',advance='no') "(e.g., Model1.exe): "
	READ(*,'(A)') Model1_Execuable
	filename=TRIM(WetSpa_WrkDir)//'\Model\Program\'//Trim(Model1_Execuable)
	Print*
	Inquire(FILE=TRIM(filename), EXIST=IsThere) 
	IF(IsThere) then
		write (10,'(2A)') "4. ", Trim(Model1_Execuable)
	else
		Print*
		Print*, "'",Trim(filename),"'"
		Print*, "Such file doesn''t exist. Enter a valid file name again!"
		Print*
		 Goto  58
	Endif
59	write (*,'(A/i1)',advance='no') "5. What is the filename of the fully distributed WetSpa Model" 
	write (*,'(A/i1)',advance='no') "(e.g., Model2.exe): "
	READ(*,'(A)') Model2_Execuable
	filename=TRIM(WetSpa_WrkDir)//'\Model\Program\'//Trim(Model2_Execuable)
	Print*
	Inquire(FILE=TRIM(filename), EXIST=IsThere) 
	IF(IsThere) then
		write (10,'(2A)') "5. ", Trim(Model2_Execuable)
	else
		Print*
		Print*, "'",Trim(filename),"'"
		Print*, "Such file doesn''t exist. Enter a valid file name again!"
		Print*
		 Goto  59
	Endif
60	write (*,'(A/i1)',advance='no') "6. What is the filename of the model evaluation program" 
	write (*,'(A/i1)',advance='no') "(e.g., Evaluation.exe): "
	READ(*,'(A)') Evalu_Execuable
	filename=TRIM(WetSpa_WrkDir)//'\Model\Program\'//Trim(Evalu_Execuable)
	Print*
	Inquire(FILE=TRIM(filename), EXIST=IsThere) 
	IF(IsThere) then
		write (10,'(2A)') "6. ", Trim(Evalu_Execuable)
	else
		Print*
		Print*, "'",Trim(filename),"'"
		Print*, "Such file doesn''t exist. Enter a valid file name again!"
		Print*
		 Goto  60
	Endif
	write (10,'(A)') Repeat("_",99)
	close (10)
	
	Goto 10
endif
OPEN (1,FILE=TRIM(WetSpa_WrkDir)//'\Arcview\ASCii\Watershed.asc',STATUS='old')
read (1,*) help, ncols			!number of columns
read (1,*) help, nrows			!number of rows
DO I=1,2
	read (1,*) help
END DO
read (1,*) help, nsize
CLOSE (1)
CALL HEADER(nrows,ncols,NSUBS,WetSpa_WrkDir)				!load CHARACTERistic values
CALL SUBMEAN(nrows,ncols,nsize,NSUBS,WetSpa_WrkDir)

CALL CPU_TIME(finish)
RunTime= finish-start

If (RunTime<60.001) Then	
	write(*, 10001) RunTime
Elseif (RunTime>60.001 .and. RunTime<3600.01) Then
	write(*, 10002) RunTime/60.0
Else
	write(*, 10003) RunTime/3600.0
Endif
10001	FORMAT('Run-time was ', F4.1," seconds.")
10002	FORMAT('Run-time was ', F5.2," minutes.")
10003	FORMAT('Run-time was ', F10.2," hours.")
Print*, ' '
	WRITE (*, 10004) date, time
10004	FORMAT("Program started on: ", a," at: ",a)
Print*, ' '
Print*, CHAR(7)
Print*, CHAR(7)

END PROGRAM

!========================================================================!
SUBROUTINE HEADER(nrows,ncols,NSUBS,WetSpa_WrkDir)
!	calculate number of subWatersheds and number of cells
INTEGER :: Watershed(nrows,ncols)						!value of subWatershed
INTEGER :: thiessen_p(nrows,ncols),thiessen_e(nrows,ncols),thiessen_t(nrows,ncols)
CHARACTER(LEN=13) :: help
CHARACTER(len=512) :: WetSpa_WrkDir
CHARACTER (len=82)	:: WatershedName


OPEN (1,FILE=TRIM(WetSpa_WrkDir)//'\Arcview\ASCii\Watershed.asc',STATUS='old')
DO I=1,6
	read (1,*) help
END DO

NSUBS=0													!number of subWatersheds

DO I=1,nrows
	read (1,*) (Watershed(i,j),j=1,ncols)
	do j=1,ncols
		if (Watershed(i,j)>0) then
			NSUBS=MAX(NSUBS,Watershed(i,j))
		end if
	END DO
END DO
CLOSE (1)

Print*, '.. '

RETURN
END

!========================================================================!
!========================================================================!
SUBROUTINE SUBMEAN(nrows,ncols,nsize,NSUBS,WetSpa_WrkDir)
!       calculate mean parameters for each subWatershed
!========================================================================!
REAL 		:: ELEVATION(nrows,ncols)
REAL 		:: RUNOFF_CO(nrows,ncols),SLOPE(nrows,ncols),ROOTDEPTH(nrows,ncols)
REAL 		:: CONDUCTIVITY(nrows,ncols),POROSITY(nrows,ncols),FIELDCAP(nrows,ncols)
REAL 		:: POREINDEX(nrows,ncols),WILTINGPOINT(nrows,ncols),RESIDUAL(nrows,ncols)
REAL 		:: INTERC_MAX(nrows,ncols),INTERC_MIN(nrows,ncols),DEPRESSION(nrows,ncols)
REAL 		:: mean(NSUBS,15), SUBAREA(NSUBS), IMP(NSUBS), k_IMP,kc	!area of each subWatershed !percentage of IMPervious area									!mean values
INTEGER 	:: Watershed(nrows,ncols), cell(NSUBS),mmm									!cell numbers 
INTEGER 	:: station_p(NSUBS),station_e(NSUBS),station_t(NSUBS)		!P E and T stations 
INTEGER 	:: n_p(NSUBS,5000),n_e(NSUBS,5000),n_t(NSUBS,5000)				!number of stations 
CHARACTER(len=512) :: WetSpa_WrkDir,Mean_Spatial_Parameters
CHARACTER(len=13) :: help
CHARACTER(len=101) :: help1,help2
CHARACTER (len=82)			 	:: WatershedName,Model_Execuables
!**********************************************************
OPEN (10, FILE=Trim(WetSpa_WrkDir)//'\Model\Input\SimInfo.txt',STATUS='old')
	READ (10,*) HELP,WatershedName
CLOSE (10)

area=REAL(nsize*nsize)/1000000.0
!		load information
OPEN (101,FILE=TRIM(WetSpa_WrkDir)//'\Arcview\ASCii\Watershed.asc',STATUS='old')
OPEN (102,FILE=TRIM(WetSpa_WrkDir)//'\Arcview\ASCii\RUNOFF_CO.asc',STATUS='old')
OPEN (103,FILE=TRIM(WetSpa_WrkDir)//'\Arcview\ASCii\SLOPE.asc',STATUS='old')
OPEN (104,FILE=TRIM(WetSpa_WrkDir)//'\Arcview\ASCii\CONDUCTIVITY.asc',STATUS='old')
OPEN (105,FILE=TRIM(WetSpa_WrkDir)//'\Arcview\ASCii\POROSITY.asc',STATUS='old')
OPEN (106,FILE=TRIM(WetSpa_WrkDir)//'\Arcview\ASCii\ELEVATION.asc',STATUS='old')
OPEN (107,FILE=TRIM(WetSpa_WrkDir)//'\Arcview\ASCii\POREINDEX.asc',STATUS='old')
OPEN (108,FILE=TRIM(WetSpa_WrkDir)//'\Arcview\ASCii\WILTINGPOINT.asc',STATUS='old')
OPEN (109,FILE=TRIM(WetSpa_WrkDir)//'\Arcview\ASCii\RESIDUAL.asc',STATUS='old')
OPEN (110,FILE=TRIM(WetSpa_WrkDir)//'\Arcview\ASCii\INTERC_MAX.asc',STATUS='old')
OPEN (111,FILE=TRIM(WetSpa_WrkDir)//'\Arcview\ASCii\INTERC_MIN.asc',STATUS='old')
OPEN (112,FILE=TRIM(WetSpa_WrkDir)//'\Arcview\ASCii\DEPRESSION.asc',STATUS='old')
OPEN (113,FILE=TRIM(WetSpa_WrkDir)//'\Arcview\ASCii\ROOTDEPTH.asc',STATUS='old')
OPEN (114,FILE=TRIM(WetSpa_WrkDir)//'\Arcview\ASCii\FIELDCAP.asc',STATUS='old')

DO I=101,114
    DO J=1,6
			READ (I,*)
    END DO
ENDDO

mmm=0
DO I=1,nrows
	If(I>mmm) Then
		mmm=mmm+50
		If (mmm>nrows) mmm=nrows
		Write(*,'(5x,2a,i3)', advance='no') char(13)," %Accomplished: ", int((real(mmm)/REAL(nrows))*100.0)
	ENDIF
	read (101,*) (Watershed(i,j),j=1,ncols)
!	Print*, '.'
	read (102,*) (RUNOFF_CO(i,j),j=1,ncols)
!	Print*, '..'
	read (103,*) (SLOPE(i,j),j=1,ncols)
!	Print*, '...'
	read (104,*) (CONDUCTIVITY(i,j),j=1,ncols)
!	Print*, '....'
	read (105,*) (POROSITY(i,j),j=1,ncols)
!	Print*, '.....'
	read (106,*) (ELEVATION(i,j),j=1,ncols) !(FIELDCAP(i,j),j=1,ncols)
!	Print*, '......'
	read (107,*) (POREINDEX(i,j),j=1,ncols)
!	Print*, '.......'
	read (108,*) (WILTINGPOINT(i,j),j=1,ncols)
!	Print*, '.......'
	read (109,*) (RESIDUAL(i,j),j=1,ncols)
!	Print*, '......'
	read (110,*)(INTERC_MAX(i,j),j=1,ncols)
!	Print*, '.....'
	read (111,*)(INTERC_MIN(i,j),j=1,ncols)
!	Print*, '....'
	read (112,*)(DEPRESSION(i,j),j=1,ncols)
!	Print*, '...'
	read (113,*)(ROOTDEPTH(i,j),j=1,ncols)
!	Print*, '..'
	read (114,*)(FIELDCAP(i,j),j=1,ncols)!(ELEVATION(i,j),j=1,ncols)
!	Print*, '.'
320 Format ("Nr of rows:", i6, ", percent acomplished: ", f6.2)
END DO

CLOSE (101)
CLOSE (102)
CLOSE (103)
CLOSE (104)
CLOSE (105)
CLOSE (106)
CLOSE (107)
CLOSE (108)
CLOSE (109)
CLOSE (110)
CLOSE (111)
CLOSE (112)
CLOSE (113)
CLOSE (114)
Print*, '... '

!	Initialization...
DO I=1,NSUBS
	cell(i)=0
	SUBAREA(i)=0.0
	station_p(i)=0
	station_e(i)=0
	IMP(i)=0.0	
	do j=1,13
		mean(i,j)=0.0
	END DO
END DO
K_IMP=1.0

!       calculate mean parameters for each subWatershed
DO I=1,nrows
	do j=1,ncols
		if (Watershed(i,j)<0 .or. RUNOFF_CO(i,j)<0) then
			goto 100
		end if
		nc=Watershed(i,j)								!cell number					
		cell(nc)=cell(nc)+1			
		mean(nc,1)=mean(nc,1)+RUNOFF_CO(i,j)
		mean(nc,2)=mean(nc,2)+SLOPE(i,j)
		mean(nc,3)=mean(nc,3)+CONDUCTIVITY(i,j)
		mean(nc,4)=mean(nc,4)+POROSITY(i,j)
		mean(nc,5)=mean(nc,5)+FIELDCAP(i,j)
		mean(nc,6)=mean(nc,6)+POREINDEX(i,j)
		mean(nc,7)=mean(nc,7)+WILTINGPOINT(i,j)
		mean(nc,8)=mean(nc,8)+RESIDUAL(i,j)
		mean(nc,9)=mean(nc,9)+INTERC_MAX(i,j)
		mean(nc,10)=mean(nc,10)+INTERC_MIN(i,j)
		mean(nc,11)=mean(nc,11)+DEPRESSION(i,j)
		mean(nc,12)=mean(nc,12)+ROOTDEPTH(i,j)
		mean(nc,13)=mean(nc,13)+ELEVATION(i,j)
		if (RUNOFF_CO(i,j)<1.0 .and. INTERC_MAX(i,j)<0.01) then
			IMP(nc)=IMP(nc)+1.0
			if (RUNOFF_CO(i,j)<k_IMP) then
				k_IMP=RUNOFF_CO(i,j)
				kc=CONDUCTIVITY(i,j)
			end if
		end if
100				continue
	END DO
END DO	
Print*, '.... '
Print*, 'Writing the mean values for the spatial parameters to the file:'
Print*,'..\OUTPUT\Mean_Spatial_Parameters_'//TRIM(WatershedName)//'.txt'
Print*, ''

if (kc>100.0) then
	cg=0.14
else if (kc>50.0) then
	cg=0.18
else if (kc>20.0) then
	cg=0.21
else if (kc>10.0) then
	cg=0.24
else if (kc>5.0) then
	cg=0.28
else if (kc>4.0) then
	cg=0.31
else if (kc>3.0) then
	cg=0.34
else if (kc>2.0) then
	cg=0.38
else if (kc>1.3) then
	cg=0.41
else if (kc>1.0) then
	cg=0.44
else if (kc>0.5) then
	cg=0.48
else
	cg=0.51
end if
k_IMP=int((k_IMP-cg)/(1.0-cg)*100)/100.0	


DO I=1,NSUBS
	do j=1,13
		mean(i,j)=mean(i,j)/cell(i)
	END DO
	IMP(i)=IMP(i)/cell(i)*k_IMP
	SUBAREA(i)=area*Cell(i)
END DO

Print*, '.....'
Print*, '....'
Print*, '...'
Print*, '..'
Print*, '.'
Print*, '..'
Print*, '...'
Print*, '....'
Print*, '.....'
Print*, '......'

Mean_Spatial_Parameters=TRIM(WetSpa_WrkDir)//'Model\Output\Mean_SP.txt'
OPEN (20,FILE=TRIM(Mean_Spatial_Parameters),Status='unknown', Action='Write')
help1="Subbasin RUNOFF_CO SLOPE(%) Conduc(mm/hr) POROSITY FIELDCAP POREINDEX WiltingPnt  RESIDUAL INTERC_MAX"  
help2=" INTERC_MIN DEPRESSION ROOTDEPTH IMP.Area Area(km2) ELEVATION(m)"
write (20,50) help1//help2
50	FORMAT(a165)

DO I=1,NSUBS
	write(20,200) i,(mean(i,j),j=1,12),IMP(i),SUBAREA(i),mean(i,13)		
END DO

200	FORMAT(i5,f11.4,f10.4,f12.4,f11.4,f9.4,f10.4,f10.4,f11.4,f10.4,f11.4,f11.4,f10.3,f10.4,f12.4,f9.3)
CLOSE (20)
RETURN
end
!========================================================================!

