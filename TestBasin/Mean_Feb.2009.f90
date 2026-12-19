        Program mean
!		calculated mean parameters used for semi-distributed model
!		input files (stored in the subdirectory ..\..\arcview\ascii\)
	!   1. watershed.asc, definition of watershed and subwatersheds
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
	!	1. mean.txt, mean parameters for each subwatershed

!       read rows, columns and cell size from watershed.asc
        character (len=13) :: help
        do i=1,10
			print*, ' '
		end do
        print*,"              Calculating mean parameter of each subwatershed"
        print*,""
 			print*, ' '
			print*, ' '
			print*, ' '
			print*, ' '
			print*, ' '
			print*, ' '
			print*, ' '
			print*, ' '
			print*, ' Last up-date: Feb. 2009'
			print*, ' '
			print*, ' '
			print*, ' '
       open (1,FILE='..\..\arcview\ascii\watershed.asc',STATUS='old')
        read (1,*) help, ncols									!number of columns
        read (1,*) help, nrows									!number of columns
        do i=1,2
			read (1,*) help
        end do
        read (1,*) help, nsize
		close (1)
		call header(nrows,ncols,nsubs)				!load characteristic values
        call submean(nrows,ncols,nsize,nsubs)
        End program

!========================================================================!
		subroutine header(nrows,ncols,nsubs)
!		calculate number of subwatersheds and number of cells
        integer :: watershed(nrows,ncols)						!value of subwatershed
		integer :: thiessen_p(nrows,ncols),thiessen_e(nrows,ncols),thiessen_t(nrows,ncols)
        character(LEN=13) :: help
        open (1,FILE='..\..\arcview\ascii\watershed.asc',STATUS='old')
        do i=1,6
				read (1,*) help
        end do
		nsubs=0													!number of subwatersheds
        do i=1,nrows
			read (1,*) (watershed(i,j),j=1,ncols)
   			do j=1,ncols
				if (watershed(i,j)>0) then
					nsubs=MAX(nsubs,watershed(i,j))
				end if
			end do
        end do
		close (1)
		return
        end

!========================================================================!
        subroutine submean(nrows,ncols,nsize,nsubs)
!       calculate mean parameters for each subwatershed
		real :: elevation(nrows,ncols)
        real :: runoff_co(nrows,ncols),slope(nrows,ncols),rootdepth(nrows,ncols)
		real :: conductivity(nrows,ncols),porosity(nrows,ncols),fieldcap(nrows,ncols)
		real :: poreindex(nrows,ncols),wiltingpoint(nrows,ncols),residual(nrows,ncols)
        real :: interc_max(nrows,ncols),interc_min(nrows,ncols),depression(nrows,ncols)
        integer :: watershed(nrows,ncols)
		real :: mean(nsubs,15)									!mean values
		real :: subarea(nsubs)									!area of each subwatershed
		real :: imp(nsubs), k_imp,kc							!percentage of impervious area
		integer :: cell(nsubs)									!cell numbers 
		integer :: station_p(nsubs),station_e(nsubs),station_t(nsubs)		!P E and T stations 
		integer :: n_p(nsubs,5000),n_e(nsubs,5000),n_t(nsubs,5000)				!number of stations 
        character(len=13) :: help
		character(len=101) :: help1,help2
		open (20,FILE='..\..\model\output\Mean.txt')
		help1="Subbasin Runoff_co Slope(%) Conduc(mm/hr) Porosity FieldCap Poreindex WiltingPnt  Residual Interc_max"  
		help2=" Interc_min Depression RootDepth Imp.Area Area(km2) Elevation(m)"
		write (20,50) help1//help2
		area=real(nsize*nsize)/1000000
50		format(a165)

!		load information
        open (1,FILE='..\..\arcview\ascii\watershed.asc',STATUS='old')
        open (2,FILE='..\..\arcview\ascii\runoff_co.asc',STATUS='old')
        open (3,FILE='..\..\arcview\ascii\slope.asc',STATUS='old')
        open (4,FILE='..\..\arcview\ascii\conductivity.asc',STATUS='old')
        open (5,FILE='..\..\arcview\ascii\porosity.asc',STATUS='old')
        open (6,FILE='..\..\arcview\ascii\fieldcap.asc',STATUS='old')
        open (7,FILE='..\..\arcview\ascii\poreindex.asc',STATUS='old')
        open (8,FILE='..\..\arcview\ascii\wiltingpoint.asc',STATUS='old')
        open (9,FILE='..\..\arcview\ascii\residual.asc',STATUS='old')
        open (10,FILE='..\..\arcview\ascii\interc_max.asc',STATUS='old')
        open (11,FILE='..\..\arcview\ascii\interc_min.asc',STATUS='old')
        open (12,FILE='..\..\arcview\ascii\depression.asc',STATUS='old')
        open (13,FILE='..\..\arcview\ascii\rootdepth.asc',STATUS='old')
        open (14,FILE='..\..\arcview\ascii\elevation.asc',STATUS='old')

        do i=1,14
            do j=1,6
				read (i,*) help
            end do
        enddo
        do i=1,nrows
			read (1,*) (watershed(i,j),j=1,ncols)
			read (2,*) (runoff_co(i,j),j=1,ncols)
			read (3,*) (slope(i,j),j=1,ncols)
			read (4,*) (conductivity(i,j),j=1,ncols)
			read (5,*) (porosity(i,j),j=1,ncols)
			read (6,*) (fieldcap(i,j),j=1,ncols)
			read (7,*) (poreindex(i,j),j=1,ncols)
			read (8,*) (wiltingpoint(i,j),j=1,ncols)
			read (9,*) (residual(i,j),j=1,ncols)
			read (10,*)(interc_max(i,j),j=1,ncols)
			read (11,*)(interc_min(i,j),j=1,ncols)
			read (12,*)(depression(i,j),j=1,ncols)
			read (13,*)(rootdepth(i,j),j=1,ncols)
			read (14,*)(elevation(i,j),j=1,ncols)
        end do
        close (1)
        close (2)
        close (3)
        close (4)
        close (5)
        close (6)
        close (7)
        close (8)
        close (9)
        close (10)
        close (11)
        close (12)
        close (13)
		close (14)

!		initialization
		do i=1,nsubs
			cell(i)=0
			subarea(i)=0.0
			station_p(i)=0
			station_e(i)=0
			imp(i)=0.0	
			do j=1,13
				mean(i,j)=0.0
			end do
		end do
		k_imp=1.0

!       calculate mean parameters for each subwatershed
		do i=1,nrows
			do j=1,ncols
				if (watershed(i,j)<0 .or. runoff_co(i,j)<0) then
					goto 100
				end if
				nc=watershed(i,j)								!cell number					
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
			end do
		end do	
		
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
		do i=1,nsubs
			do j=1,13
				mean(i,j)=mean(i,j)/cell(i)
			end do
			imp(i)=imp(i)/cell(i)*k_imp
			subarea(i)=area*Cell(i)
		end do

		do i=1,nsubs
			write(20,200) i,(mean(i,j),j=1,12),imp(i),subarea(i),mean(i,13)		
		end do

200		format(i5,f11.4,f10.4,f12.4,f11.4,f9.4,f10.4,f10.4,f11.4,f10.4,f11.4,f11.4,f10.3,f10.4,f10.2,f11.3)
		close (20)
		return
        end
!========================================================================!

