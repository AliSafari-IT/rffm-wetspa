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
!		output files (stored in the subdirectory ..\..\model\output\)
	!	1. mean.txt, mean parameters for each subwatershed

!       read rows, columns and cell size from watershed.asc
        character (len=13) :: help
        do i=1,10
			print*, ' '
		end do
        print*,"              Calculating mean parameter of each subwatershed"
        open (1,FILE='..\..\..\arcview\ascii\watershed.asc',STATUS='old')
        read (1,*) help, ncols									!number of columns
        read (1,*) help, nrows									!number of columns
        do i=1,2
			read (1,*) help
        end do
        read (1,*) help, nsize
		close (1)
		call header(nrows,ncols,nsubs,max_p,max_e,max_t)				!load characteristic values
        call submean(nrows,ncols,nsize,nsubs,max_p,max_e,max_t)
        End program

!========================================================================!
		subroutine header(nrows,ncols,nsubs,max_p,max_e,max_t)
!		calculate number of subwatersheds and number of cells
        integer :: watershed(nrows,ncols)						!value of subwatershed
		integer :: thiessen_p(nrows,ncols),thiessen_e(nrows,ncols),thiessen_t(nrows,ncols)
        character(LEN=13) :: help
        open (1,FILE='..\..\arcview\ascii\watershed.asc',STATUS='old')
        open (2,FILE='..\..\arcview\ascii\thiessen_p.asc',STATUS='old')
        open (3,FILE='..\..\arcview\ascii\thiessen_e.asc',STATUS='old')
        open (4,FILE='..\..\arcview\ascii\thiessen_t.asc',STATUS='old')
        do i=1,6
			do j=1,4
				read (j,*) help
			end do
        end do
		nsubs=0													!number of subwatersheds
		max_p=0													!precipitation stations
		max_e=0
		max_t=0												!evaporation stations
        do i=1,nrows
			read (1,*) (watershed(i,j),j=1,ncols)
			read (2,*) (thiessen_p(i,j),j=1,ncols)
			read (3,*) (thiessen_e(i,j),j=1,ncols)
			read (4,*) (thiessen_t(i,j),j=1,ncols)
   			do j=1,ncols
				if (watershed(i,j)>0) then
					nsubs=MAX(nsubs,watershed(i,j))
					max_p=max(max_p,thiessen_p(i,j))
					max_e=max(max_e,thiessen_e(i,j))
					max_t=max(max_t,thiessen_t(i,j))
				end if
			end do
        end do
		close (1)
		close (2)
		close (3)
		return
        end

!========================================================================!
        subroutine submean(nrows,ncols,nsize,nsubs,max_p,max_e,max_t)
!       calculate mean parameters for each subwatershed
		real :: elevation(nrows,ncols)
        real :: runoff_co(nrows,ncols),slope(nrows,ncols),rootdepth(nrows,ncols)
		real :: conductivity(nrows,ncols),porosity(nrows,ncols),fieldcap(nrows,ncols)
		real :: poreindex(nrows,ncols),wiltingpoint(nrows,ncols),residual(nrows,ncols)
        real :: interc_max(nrows,ncols),interc_min(nrows,ncols),depression(nrows,ncols)
        integer :: watershed(nrows,ncols),thiessen_p(nrows,ncols),thiessen_e(nrows,ncols),thiessen_t(nrows,ncols)
		real :: mean(nsubs,15)									!mean values
		real :: subarea(nsubs)									!area of each subwatershed
		real :: imp(nsubs), k_imp,kc							!percentage of impervious area
		integer :: cell(nsubs)									!cell numbers 
		integer :: station_p(nsubs),station_e(nsubs),station_t(nsubs)		!P E and T stations 
		integer :: n_p(nsubs,50),n_e(nsubs,50),n_t(nsubs,50)				!number of stations 
        character(len=13) :: help
		character(len=75) :: help1,help2
		open (20,FILE='..\..\model\output\mean.txt')
		help1="     No   runoff slope   conduc   poroci  fieldc  porein  wilting residu"  
		help2="in_max  in_min  depres  rootde Thie_p Thie_e Thie_t  imp  area  elevation"
		write (20,50) help1//help2
		area=real(nsize*nsize)/1000000
50		format(a149)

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
	    open (14,FILE='..\..\arcview\ascii\thiessen_p.asc', STATUS='old')
        open (15,FILE='..\..\arcview\ascii\thiessen_e.asc',STATUS='old')
        open (16,FILE='..\..\arcview\ascii\thiessen_t.asc',STATUS='old')
        open (17,FILE='..\..\arcview\ascii\elevation.asc',STATUS='old')

        do i=1,17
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
			read (14,*)(thiessen_p(i,j),j=1,ncols)
			read (15,*)(thiessen_e(i,j),j=1,ncols)
			read (16,*)(thiessen_t(i,j),j=1,ncols)
			read (17,*)(elevation(i,j),j=1,ncols)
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
		close (15)
		close (16)
		close (17)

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
			do j=1,max_p
				n_p(i,j)=0
			end do
			do j=1,max_e
				n_e(i,j)=0
			end do
			do j=1,max_t
				n_t(i,j)=0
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
				do m=1,max_p
					if (thiessen_p(i,j)==m) then
						n_p(nc,m)=n_p(nc,m)+1
					end if
				end do

				do m=1,max_e
					if (thiessen_e(i,j)==m) then
						n_e(nc,m)=n_e(nc,m)+1
					end if
				end do

				do m=1,max_t
					if (thiessen_t(i,j)==m) then
						n_t(nc,m)=n_t(nc,m)+1
					end if
				end do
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
			subarea(i)=area*cell(i)
		end do

!		define rainfall and evaporation station for each subwatershed
		do i=1,nsubs
			do j=1,max_p
				if (n_p(i,j)>station_p(i)) then
					station_p(i)=j
				end if
			end do
			do j=1,max_e
				if (n_e(i,j)>station_e(i)) then
					station_e(i)=j
				end if
			end do
			do j=1,max_t
				if (n_t(i,j)>station_t(i)) then
					station_t(i)=j
				end if

			end do
		write(20,200) i,(mean(i,j),j=1,12),station_p(i),station_e(i),station_t(i),imp(i),subarea(i),mean(i,13)		
		end do
200		format(i7,12f8.3,3i7,2f8.3,f9.3)
		close (20)
		return
        end
!========================================================================!

