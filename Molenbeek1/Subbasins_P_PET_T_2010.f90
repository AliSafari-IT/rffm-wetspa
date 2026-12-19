        Program Thieesen_P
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


		character (LEN=13) :: help
		real :: help1(15)
	    integer*4 today(3), now(3)
print*
 ! ------------------------------------------------------------------------------------
      call idate (today)   ! today(1)=day, (2)=month, (3)=year
      call itime (now)     ! now(1)=hour, (2)=minute, (3)=second
! -------------------------------------------------------------------------------------


Open (1, FILE='..\..\arcview\ascii\watershed.asc',STATUS='old')
	read (1,*) help, ncols								!number of columns
	read (1,*) help, nrows								!number of rows
	do i=1,2
	read (1,*) help
	end do
	read (1,*) help, nsize								!cell size
close (1)

        print*, ''
        print*, 'Mean areal precipitation, evapotranspiration (and Temperature) over subbasins!'
        print*, ''
        print*, ''
        print*, '                       by applying Thiessen polygon method'
        print*, ''
        print*, ''
        print*, ''
        print*, ''
		print *, 'Last up-date: Feb. 2009'		

		call Counting_Nr_of_Watershed_cells_and_Nr_of_Subbasins_and_stations (nrows, ncols, nsize,basincells, nsubs, NPS, NES, NTS,nr)
		call Thiessen_Polygons (nrows, ncols, nsize,basincells, nsubs, NPS, NES, NTS,nr)
continue

print*, "-----------------------------------------------------------------"
      write ( *, 1000 )  today(2), today(1), today(3), now
 1000 format ( 'Program started: Date ', i2.2, '/', i2.2, '/', i4.4, '; Time ',i2.2, ':', i2.2, ':', i2.2 )
print*
      call idate (today)   ! today(1)=day, (2)=month, (3)=year
      call itime (now)     ! now(1)=hour, (2)=minute, (3)=second
      write ( *, 1001 )  today(2), today(1), today(3), now
 1001 format ( '& program ended: Date ', i2.2, '/', i2.2, '/', i4.4, '; time ',i2.2, ':', i2.2, ':', i2.2 )
print*, "-----------------------------------------------------------------"
print*
print*
End program
!*********************************************************************************

Subroutine Counting_Nr_of_Watershed_cells_and_Nr_of_Subbasins_and_stations (nrows, ncols, nsize,basincells, nsubs, NPS, NES, NTS,nr)
Integer :: watershed(nrows,ncols),thiessen_p(nrows,ncols),thiessen_e(nrows,ncols),thiessen_t(nrows,ncols)
Character (LEN=13) :: help

Open (1,FILE='..\..\arcview\ascii\watershed.asc', STATUS='old')
Open (2,FILE='..\..\arcview\ascii\thiessen_p.asc',STATUS='old')
Open (3,FILE='..\..\arcview\ascii\thiessen_e.asc',STATUS='old')
Open (4,FILE='..\..\arcview\ascii\thiessen_t.asc',STATUS='old')
	do i=1,6
		read (1,*) help
		read (2,*) help
		read (3,*) help
		read (4,*) help
	end do
	basincells=0    ! nr of grid cells in the watershed
	nsubs=0	        ! nr of subbasins
	NPS=0	!nr of precipitation stations
	NES=0 !nr of evaporation stations
	NTS=0	!nr of temperature stations
	do i=1,nrows
		read (1,*) (watershed(i,j),j=1,ncols)
		read (2,*) (thiessen_p(i,j),j=1,ncols)
		read (3,*) (thiessen_e(i,j),j=1,ncols)
		read (4,*) (thiessen_t(i,j),j=1,ncols)
		do j=1,ncols
			if (watershed(i,j)>0) then
				basincells=basincells+1
				nsubs=max(nsubs,watershed(i,j))
				NPS=max(NPS,thiessen_p(i,j))
				NES=max(NES,thiessen_e(i,j))
				NTS=max(NTS,thiessen_t(i,j))
			end if
		end do
	end do
close (1)
close (2)
close (3)
close (4)


Open (2, FILE='..\..\model\input\P.txt',STATUS='old')

	nr=0	! nr=length of rainfall series
	read (2,*) help
	do i=1,1000000
	read (2,*,end=5) help
	end do
5	nr=i-1
	close (2)
return
End
!************************************************************************

Subroutine Thiessen_Polygons (nrows, ncols, nsize,basincells, nsubs, NPS, NES, NTS,nr)
integer :: n_p(nsubs,NPS),n_e(nsubs,NES),n_t(nsubs,NTS)				!number of stations 
real :: P_sub(nr,nsubs), PET_sub(nr,nsubs),T_sub(nr,nsubs), Subbasincells(nsubs)
real :: weight_p(nsubs,NPS),weight_e(nsubs,NES), weight_t(nsubs,NTS)		!weight of P, PET and T polygons
integer :: watershed(nrows,ncols), P_Thissen_nr(nrows,ncols), Pet_Thissen_nr(nrows,ncols), T_Thissen_nr(nrows,ncols)
integer :: year(nr),month(nr),day(nr),hour(nr), Subbasin(nsubs)
real :: elevation(nsubs),eleva_t(NTS)		!mean elevation & elevation of the temperature station
real :: p(nr,NPS),pet(nr,NES),t(nr,NTS)		!rainfall, potential evapotranspiration and teperature
Character (LEN=13) :: help

open (1,FILE='..\..\model\input\input.txt',STATUS='old')
	read (1,*) help
	read (1,*) dt	!time interval in hour
	read (1,*) help
	read (1,*) help,help,help,help,help,help,help,k_snow,help,help,help
close (1)


Open (1,FILE='..\..\arcview\ascii\watershed.asc', STATUS='old')
Open (2,FILE='..\..\arcview\ascii\thiessen_p.asc',STATUS='old')
Open (3,FILE='..\..\arcview\ascii\thiessen_e.asc',STATUS='old')
Open (4,FILE='..\..\arcview\ascii\thiessen_t.asc',STATUS='old')
	do i=1,6
		read(1,*) help
		read(2,*) help
		read(3,*) help
		read(4,*) help
	end do
 	do i=1,nsubs
		Subbasincells(i)=0.0
	enddo
	do i=1,nrows
		read (1,*) (watershed(i,j),j=1,ncols)
		read (2,*) (P_Thissen_nr(i,j),j=1,ncols)
		read (3,*) (Pet_Thissen_nr(i,j),j=1,ncols)
		if (k_snow < 0.0) then
			goto 1000
		else
			read (4,*) (T_Thissen_nr(i,j),j=1,ncols)
		end if

1000	do j=1,ncols
			if (watershed(i,j)>0) then
				nc = watershed(i,j)								!cell number					
				Subbasincells(nc) = Subbasincells(nc) + 1.0
				do m=1,NPS
					if (P_Thissen_nr(i,j)==m) then
						n_p(nc,m)=n_p(nc,m)+1
					end if
				end do
				do m=1,NES
					if (Pet_Thissen_nr(i,j)==m) then
						n_e(nc,m)=n_e(nc,m)+1
					end if
				end do
				do m=1,NTS
					if (T_Thissen_nr(i,j)==m) then
						n_t(nc,m)=n_t(nc,m)+1
					end if
				end do

			end if
		end do			
	end do
close (1)
close (2)
close (3)
close (4)

!		weight of precipitation Thiessen polygon
do ii=1,nsubs
	do i=1,NPS
		weight_p(ii,i)=0.0
	enddo
enddo

do i=1,nsubs
	do j=1,NPS
		weight_p(i,j)=n_p(i,j)/Subbasincells(i)
	end do			
end do

!		weight of evaporation Thiessen polygon
do ii=1,nsubs
	do i=1,NES
		weight_e(ii,i)=0.0
	enddo
enddo

do i=1,nsubs
	do j=1,NES
		weight_e(i,j)=n_e(i,j)/Subbasincells(i)
	end do			
end do


!		weight of Temperature Thiessen polygon
If (k_snow >= 0.0) then
	do ii=1,nsubs
		do i=1,NTS
			weight_t(ii,i)=0.0
		enddo
	enddo

	do i=1,nsubs
		do j=1,NTS
			weight_t(i,j)=n_t(i,j)/Subbasincells(i)
		end do			
	end do
end if


open (1,FILE='..\..\model\input\p.txt',STATUS='old')
open (2,FILE='..\..\model\input\pet.txt',STATUS='old')
	if (k_snow >= 0.0) then
		open (3,FILE='..\..\model\input\t.txt',STATUS='old')
	end if
read(1,*) help
read(2,*) help
if (k_snow >= 0.0) then
	read(3,*) help
end if


do i=1,nr
	do j=1,nsubs
		P_sub(i,j)=0.0
	enddo
enddo

do i=1,nr
	do j=1,nsubs
		PET_sub(i,j)=0.0
	enddo
enddo

if (k_snow >= 0.0) then
	do i=1,nr
		do j=1,nsubs
			T_sub(i,j)=0.0
		enddo
	enddo
end if


Do i=1,nr	! nr=length of rainfall series
	read (1,*) year(i),month(i),day(i),hour(i),(p(i,j),j=1,NPS)
	read (2,*) help,help,help,help,(pet(i,j),j=1,NES)
	if (k_snow>=0.0) then
		read (3,*) help,help,help,help,(t(i,j),j=1,NTS)
	end if

	do ii=1,nsubs
		do jj=1,NPS
			P_sub(i,ii)=P_sub(i,ii)+p(i,jj)*weight_p(ii,jj)
		enddo
	enddo
	do ii=1,nsubs
		do jj=1,NES
			Pet_sub(i,ii)=Pet_sub(i,ii)+pet(i,jj)*weight_e(ii,jj)
		enddo
	enddo
	if (k_snow >= 0.0) then
		do ii=1,nsubs
			do jj=1,NTS
				T_sub(i,ii)=T_sub(i,ii)+t(i,jj)*weight_t(ii,jj)
			enddo
		enddo
	end if

End do


close(1)
close(2)
if (k_snow >= 0.0) then
	close(3)
end if

Open (1, FILE='..\..\model\output\Subbasin_P.txt')
Open (2, FILE='..\..\model\output\Subbasin_E.txt')
if (k_snow >= 0.0) then
	Open (3, FILE='..\..\model\output\Subbasin_T.txt')
end if

do i=1, nsubs
	Subbasin(i)=i
end do

write (1,10)"year month day hour", (Subbasin(j),j=1,nsubs)
write (2,10)"year month day hour", (Subbasin(j),j=1,nsubs)
if (k_snow >= 0.0) then
	write (3,10)"year month day hour", (Subbasin(j),j=1,nsubs)
end if
10   format (a19,99999i9)

Do i=1, nr
	write (1,20) year(i),month(i),day(i),hour(i),(P_sub(i,j),j=1,nsubs)
	write (2,20) year(i),month(i),day(i),hour(i),(Pet_sub(i,j),j=1,nsubs)
	if (k_snow >= 0.0) then
		write (3,20) year(i),month(i),day(i),hour(i),(T_sub(i,j),j=1,nsubs)
	end if
End do
20 format (i4,2X,i2,3X,i2,2X,i2,2X,99999f9.3)

Close(1)
Close(2)
if (k_snow >= 0.0) then
	close(3)
end if


return
End 
!************************************************************************

