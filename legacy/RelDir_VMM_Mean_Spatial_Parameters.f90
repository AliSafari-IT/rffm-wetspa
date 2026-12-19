                 PROGRAM RelDir_VMM_Mean_Spatial_Parameters
! updated Jun 2018 by Ali Safari in VMM, Brussels.
! Calculated mean parameters used for semi-distributed model
! input files (stored in the subdirectory ..\..\Arcview\ASCii\)

!  Output files (stored in the subdirectory ..\..\WetSpa\model\output\)
 ! 1. Mean.txt, mean parameters for each subWatershed

!  read rows, columns and cell size from Watershed.asc
! *******************************************************************************************
! *******************************************************************************************
REAL 			:: start, finish,RunTime
CHARACTER(5)  		:: zone
CHARACTER(8)  		:: date
CHARACTER(10) 		:: time
CHARACTER (LEN=13) 	:: help
CHARACTER(len=512) 	:: CWD,WetSpa_WrkDir
CHARACTER (len=82)	:: WatershedName

INTEGER			:: Len_CWD,Len_WetSpa
INTEGER,dimension(8) 	:: values
! *******************************************************************************************

CALL CPU_TIME(start)
CALL GETCWD(CWD)
Len_CWD=Len(Trim(CWD))
Len_WetSpa=Len_CWD-13
WetSpa_WrkDir=CWD(1:Len_WetSpa)
! using keyword arguments
CALL DATE_AND_TIME(date,time,zone,values)
CALL DATE_AND_TIME(DATE=date,ZONE=zone)
CALL DATE_AND_TIME(TIME=time)
CALL DATE_AND_TIME(VALUES=values)

OPEN (10, FILE=Trim(WetSpa_WrkDir)//'\Model\Input\Simulation_Periods.txt',STATUS='old')
	READ (10,*) HELP,WatershedName
CLOSE (10)


CALL Execute_Command_Line ("CLS")
WRITE (*,*) 	
Print *, Repeat(char(219), 78)
Print *

PRINT*,"            Calculating mean spatial parameters for each subbasin"
PRINT*,""
PRINT*, ' '
PRINT*, ' Last up-date: Jun. 2018'
PRINT*, ' Compiled by MinGW/GFortran v5.0.3'
PRINT*, ' '
Print *, Repeat(char(219), 78)
WRITE (*,*) 	
Print*, 'Study area: ',WatershedName
WRITE (*,*) 	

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
PRINT*, ' '
	WRITE (*, 10004) date, time
10004	FORMAT("Program started on: ", a," at: ",a)
PRINT*, ' '
PRINT*, CHAR(7)
PRINT*, CHAR(7)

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

PRINT*, '.. '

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
OPEN (10, FILE=Trim(WetSpa_WrkDir)//'\Model\Input\Simulation_Periods.txt',STATUS='old')
	READ (10,*) HELP,WatershedName
CLOSE (10)

Mean_Spatial_Parameters=TRIM(WetSpa_WrkDir)//'Model\Output\Mean_Spatial_Parameters_'//TRIM(WatershedName)//'.txt'
OPEN (20,FILE=TRIM(Mean_Spatial_Parameters),Status='unknown', Action='Write')
help1="Subbasin RUNOFF_CO SLOPE(%) Conduc(mm/hr) POROSITY FIELDCAP POREINDEX WiltingPnt  RESIDUAL INTERC_MAX"  
help2=" INTERC_MIN DEPRESSION ROOTDEPTH IMP.Area Area(km2) ELEVATION(m)"
write (20,50) help1//help2
area=REAL(nsize*nsize)/1000000.0
50	FORMAT(a165)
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
	If(I>mmm .or. mmm>(nrows-5)) Then
!		CALL SYSTEM('CLS')
		Write(*,3204) i, REAL(i)/REAL(nrows)*100.0
		mmm=mmm+50
	ENDIF
	read (101,*) (Watershed(i,j),j=1,ncols)
!	PRINT*, '.'
	read (102,*) (RUNOFF_CO(i,j),j=1,ncols)
!	PRINT*, '..'
	read (103,*) (SLOPE(i,j),j=1,ncols)
!	PRINT*, '...'
	read (104,*) (CONDUCTIVITY(i,j),j=1,ncols)
!	PRINT*, '....'
	read (105,*) (POROSITY(i,j),j=1,ncols)
!	PRINT*, '.....'
	read (106,*) (ELEVATION(i,j),j=1,ncols) !(FIELDCAP(i,j),j=1,ncols)
!	PRINT*, '......'
	read (107,*) (POREINDEX(i,j),j=1,ncols)
!	PRINT*, '.......'
	read (108,*) (WILTINGPOINT(i,j),j=1,ncols)
!	PRINT*, '.......'
	read (109,*) (RESIDUAL(i,j),j=1,ncols)
!	PRINT*, '......'
	read (110,*)(INTERC_MAX(i,j),j=1,ncols)
!	PRINT*, '.....'
	read (111,*)(INTERC_MIN(i,j),j=1,ncols)
!	PRINT*, '....'
	read (112,*)(DEPRESSION(i,j),j=1,ncols)
!	PRINT*, '...'
	read (113,*)(ROOTDEPTH(i,j),j=1,ncols)
!	PRINT*, '..'
	read (114,*)(FIELDCAP(i,j),j=1,ncols)!(ELEVATION(i,j),j=1,ncols)
!	PRINT*, '.'
3204 Format ("Nr of rows:", i6, ", percent acomplished: ", f6.2)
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
PRINT*, '... '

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
PRINT*, '.... '
PRINT*, 'Writing the mean values for the spatial parameters to the file:'
PRINT*,'..\OUTPUT\Mean_Spatial_Parameters_'//TRIM(WatershedName)//'.txt'
PRINT*, ''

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


PRINT*, '.....'
PRINT*, '....'
PRINT*, '...'
PRINT*, '..'
PRINT*, '.'
PRINT*, '..'
PRINT*, '...'
PRINT*, '....'
PRINT*, '.....'
PRINT*, '......'

DO I=1,NSUBS
	write(20,200) i,(mean(i,j),j=1,12),IMP(i),SUBAREA(i),mean(i,13)		
END DO

200	FORMAT(i5,f11.4,f10.4,f12.4,f11.4,f9.4,f10.4,f10.4,f11.4,f10.4,f11.4,f11.4,f10.3,f10.4,f12.4,f9.3)
CLOSE (20)
RETURN
end
!========================================================================!

