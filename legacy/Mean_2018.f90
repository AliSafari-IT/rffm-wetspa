PROGRAM MEAN_2018
!		calculated mean parameters used for semi-distributed model
!		input files (stored in the subdirectory ..\..\Arcview\ASCii\)
	!   1. Watershed.asc, definition of Watershed and subWatersheds
	!	2. runoff_co.asc, potential runoff coefficient
	!	3. slope.asc, slope
	!	4. conductivity.asc, saturation conductivity
	!	5. porosity.asc, soil porosity
	!	6. fieldcap.asc, field capacity
	!	7. poreindex.asc, soil pore size distribution index
	!	8. wiltingpoint.asc, moisture content at plant wilting point
	!	9. residual.asc, residual soil moisture content
	!	10. interc_max.asc, maximum interception storage capacity
	!	11. interc_min.asc, minimum interception storage capacity
	!	12. depression.asc, depression storage capacity
	!	13. rootdepth.asc, root depth
	!	14. thiessen_p.asc, Thiessen polygon for precipitation
	!	15. thiessen_e.asc, Thiessen polygon for potential evapotranspiration
	!	16. thiessen_t.asc, Thiessen polygon for temperature
!		output files (stored in the subdirectory ..\..\WetSpa\model\output\)
	!	1. mean.txt, mean parameters for each subWatershed

!       read rows, columns and cell size from Watershed.asc
CHARACTER (LEN=13) :: help
REAL :: start, finish,RunTime
CHARACTER(8)  :: date
CHARACTER(10) :: time
CHARACTER(5)  :: zone
INTEGER,dimension(8) :: values

	CALL CPU_TIME(start)

    ! using keyword arguments
    CALL DATE_AND_TIME(date,time,zone,values)
    CALL DATE_AND_TIME(DATE=date,ZONE=zone)
    CALL DATE_AND_TIME(TIME=time)
    CALL DATE_AND_TIME(VALUES=values)


DO I=1,10
	PRINT*, ' '
END DO

PRINT*,"          Calculating mean spatial parameters for each subWatershed"
PRINT*,""
PRINT*, ' '
PRINT*, ' '
PRINT*, ' '
PRINT*, ' '
PRINT*, ' '
PRINT*, ' '
PRINT*, ' '
PRINT*, ' '
PRINT*, ' Last up-date: Feb. 2009'
PRINT*, ' '
PRINT*, ' '
PRINT*, '. '

	OPEN (1,FILE='..\..\Arcview\ASCii\Watershed.asc',STATUS='old')
	read (1,*) help, ncols									!number of columns
	read (1,*) help, nrows									!number of columns
	DO I=1,2
		read (1,*) help
	END DO
	read (1,*) help, nsize
	CLOSE (1)
		CALL HEADER(nrows,ncols,NSUBS)				!load CHARACTERistic values
		CALL SUBMEAN(nrows,ncols,nsize,NSUBS)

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
SUBROUTINE HEADER(nrows,ncols,NSUBS)
!	calculate number of subWatersheds and number of cells
INTEGER :: Watershed(nrows,ncols)						!value of subWatershed
INTEGER :: thiessen_p(nrows,ncols),thiessen_e(nrows,ncols),thiessen_t(nrows,ncols)
CHARACTER(LEN=13) :: help


OPEN (1,FILE='..\..\Arcview\ASCii\Watershed.asc',STATUS='old')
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
SUBROUTINE SUBMEAN(nrows,ncols,nsize,NSUBS)
!       calculate mean parameters for each subWatershed
!========================================================================!
REAL 		:: elevation(nrows,ncols)
REAL 		:: runoff_co(nrows,ncols),slope(nrows,ncols),rootdepth(nrows,ncols)
REAL 		:: conductivity(nrows,ncols),porosity(nrows,ncols),fieldcap(nrows,ncols)
REAL 		:: poreindex(nrows,ncols),wiltingpoint(nrows,ncols),residual(nrows,ncols)
REAL 		:: interc_max(nrows,ncols),interc_min(nrows,ncols),depression(nrows,ncols)
REAL 		:: mean(NSUBS,15), subarea(NSUBS), imp(NSUBS), k_imp,kc	!area of each subWatershed !percentage of impervious area									!mean values
INTEGER 	:: Watershed(nrows,ncols), cell(NSUBS),mmm									!cell numbers 
INTEGER 	:: station_p(NSUBS),station_e(NSUBS),station_t(NSUBS)		!P E and T stations 
INTEGER 	:: n_p(NSUBS,5000),n_e(NSUBS,5000),n_t(NSUBS,5000)				!number of stations 
CHARACTER(len=13) :: help
CHARACTER(len=101) :: help1,help2
!**********************************************************

		OPEN (20,FILE='..\..\model\output\Mean.TXT')
		help1="Subbasin Runoff_co Slope(%) Conduc(mm/hr) Porosity FieldCap Poreindex WiltingPnt  Residual Interc_max"  
		help2=" Interc_min Depression RootDepth Imp.Area Area(km2) Elevation(m)"
		write (20,50) help1//help2
		area=REAL(nsize*nsize)/1000000
50		format(a165)
!		load information
OPEN (101,FILE='..\..\Arcview\ASCii\Watershed.asc',STATUS='old')
OPEN (102,FILE='..\..\Arcview\ASCii\runoff_co.asc',STATUS='old')
OPEN (103,FILE='..\..\Arcview\ASCii\slope.asc',STATUS='old')
OPEN (104,FILE='..\..\Arcview\ASCii\conductivity.asc',STATUS='old')
OPEN (105,FILE='..\..\Arcview\ASCii\porosity.asc',STATUS='old')
OPEN (106,FILE='..\..\Arcview\ASCii\elevation.asc',STATUS='old')
OPEN (107,FILE='..\..\Arcview\ASCii\poreindex.asc',STATUS='old')
OPEN (108,FILE='..\..\Arcview\ASCii\wiltingpoint.asc',STATUS='old')
OPEN (109,FILE='..\..\Arcview\ASCii\residual.asc',STATUS='old')
OPEN (110,FILE='..\..\Arcview\ASCii\interc_max.asc',STATUS='old')
OPEN (111,FILE='..\..\Arcview\ASCii\interc_min.asc',STATUS='old')
OPEN (112,FILE='..\..\Arcview\ASCii\depression.asc',STATUS='old')
OPEN (113,FILE='..\..\Arcview\ASCii\rootdepth.asc',STATUS='old')
OPEN (114,FILE='..\..\Arcview\ASCii\fieldcap.asc',STATUS='old')

DO I=101,114
    DO J=1,6
			READ (I,*)
    END DO
ENDDO

mmm=5
DO I=1,nrows
	If(I>mmm .or. mmm>(nrows-15)) Then
		CALL SYSTEM('CLS')
		Write(*,3204) i, REAL(i)/REAL(nrows)*100.0
		mmm=mmm+10
	ENDIF
	read (101,*) (Watershed(i,j),j=1,ncols)
	PRINT*, '.'
	read (102,*) (runoff_co(i,j),j=1,ncols)
	PRINT*, '..'
	read (103,*) (slope(i,j),j=1,ncols)
	PRINT*, '...'
	read (104,*) (conductivity(i,j),j=1,ncols)
	PRINT*, '....'
	read (105,*) (porosity(i,j),j=1,ncols)
	PRINT*, '.....'
	read (106,*) (elevation(i,j),j=1,ncols) !(fieldcap(i,j),j=1,ncols)
	PRINT*, '......'
	read (107,*) (poreindex(i,j),j=1,ncols)
	PRINT*, '.......'
	read (108,*) (wiltingpoint(i,j),j=1,ncols)
	PRINT*, '.......'
	read (109,*) (residual(i,j),j=1,ncols)
	PRINT*, '......'
	read (110,*)(interc_max(i,j),j=1,ncols)
	PRINT*, '.....'
	read (111,*)(interc_min(i,j),j=1,ncols)
	PRINT*, '....'
	read (112,*)(depression(i,j),j=1,ncols)
	PRINT*, '...'
	read (113,*)(rootdepth(i,j),j=1,ncols)
	PRINT*, '..'
	read (114,*)(fieldcap(i,j),j=1,ncols)!(elevation(i,j),j=1,ncols)
	PRINT*, '.'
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

!		initialization
		DO I=1,NSUBS
			cell(i)=0
			subarea(i)=0.0
			station_p(i)=0
			station_e(i)=0
			imp(i)=0.0	
			do j=1,13
				mean(i,j)=0.0
			END DO
		END DO
		k_imp=1.0

!       calculate mean parameters for each subWatershed
		DO I=1,nrows
			do j=1,ncols
				if (Watershed(i,j)<0 .or. runoff_co(i,j)<0) then
					goto 100
				end if
				nc=Watershed(i,j)								!cell number					
				cell(nc)=cell(nc)+1			
				mean(nc,1)=mean(nc,1)+runoff_co(i,j)
				mean(nc,2)=mean(nc,2)+slope(i,j)
				mean(nc,3)=mean(nc,3)+conductivity(i,j)
				mean(nc,4)=mean(nc,4)+porosity(i,j)
				mean(nc,5)=mean(nc,5)+fieldcap(i,j)
				mean(nc,6)=mean(nc,6)+poreindex(i,j)
				mean(nc,7)=mean(nc,7)+wiltingpoint(i,j)
				mean(nc,8)=mean(nc,8)+residual(i,j)
				mean(nc,9)=mean(nc,9)+interc_max(i,j)
				mean(nc,10)=mean(nc,10)+interc_min(i,j)
				mean(nc,11)=mean(nc,11)+depression(i,j)
				mean(nc,12)=mean(nc,12)+rootdepth(i,j)
				mean(nc,13)=mean(nc,13)+elevation(i,j)
				if (runoff_co(i,j)<1.0 .and. interc_max(i,j)<0.01) then
					imp(nc)=imp(nc)+1.0
					if (runoff_co(i,j)<k_imp) then
						k_imp=runoff_co(i,j)
						kc=conductivity(i,j)
					end if
				end if
100				continue
			END DO
		END DO	
		PRINT*, '.... '
		PRINT*, 'Writing the mean values for the spatial parameters to the file Mean.TXT'
		PRINT*, 'See the results in ..\model\output\Mean.TXT'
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
		k_imp=int((k_imp-cg)/(1.0-cg)*100)/100.0	


		DO I=1,NSUBS
			do j=1,13
				mean(i,j)=mean(i,j)/cell(i)
			END DO
			imp(i)=imp(i)/cell(i)*k_imp
			subarea(i)=area*Cell(i)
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
			write(20,200) i,(mean(i,j),j=1,12),imp(i),subarea(i),mean(i,13)		
		END DO

200		format(i5,f11.4,f10.4,f12.4,f11.4,f9.4,f10.4,f10.4,f11.4,f10.4,f11.4,f11.4,f10.3,f10.4,f10.2,f11.3)
		CLOSE (20)
		RETURN
        end
!========================================================================!

