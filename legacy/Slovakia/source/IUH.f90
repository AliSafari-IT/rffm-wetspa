     	Program IUH
!       calculate IUH for each cell, subwatershed, and river channel
!		input files from the subdirectory ..\..\arcview\ascii\
	!	1. watershed.asc, definition of watershed and subwatersheds
	!	2. link.asc, definition of streamlinks
	!	3. runoff_co.asc, potential runoff coefficient
	!	4. t0_h.asc, flow time to the watershed outlet from each grid cell
	!	5. delta_h.asc, standard deviation of t0_h
	!	6. t0_s.asc, flow time to the main river from each grid cell
	!	7. delta_s.asc, standard deviation of t0_s
!		input files from the subdirectory ..\..\model\input\
	!	8. input.txt, input parameters 
!		output files (stored in the subdirectory ..\..\model\output\)
	!	1. uh_cell_h.txt, IUH to the watershed outlet from each grid cell
	!	2. uh_sub_h.txt, IUH to the watershed outlet from each subwatershed
	!	3. uh_watershed.txt, IUH of the watershed
	!	4. uh_cell_s.txt, IUH to the main river from each grid cell
	!	5. uh_sub_s.txt, IUH of each subwatershed
	!	6. uh_river.txt, IUH of main river channels 
        character (LEN=13) :: help
		REAL T1, T2
		CALL CPU_TIME(T1)


        open (1,FILE='..\..\arcview\ascii\watershed.asc',STATUS='old')
        read (1,*) help, ncols		!number of columns
        read (1,*) help, nrows		!number of rows


        open (2,FILE='..\..\model\input\input.txt',STATUS='old')
        read (2,*) help, dt		!time interval in hours
        close (2)


					

		call header(nrows,ncols,nsubs,ncell,nlink)	!load characteristic values
lchoice=1
		print*,"1.Calculating IUH from cell to watershed outlet"
        call IUH_watershed(nrows,ncols,nsubs,ncell,dt,mt,lchoice)
lchoice=2
		print*,"2.Calculating IUH from cell to subwatershed outlet"
        call IUH_watershed(nrows,ncols,nsubs,ncell,dt,mt,lchoice)
lchoice=3
		print*,"3.Calculating IUH for main river channel"
        call IUH_river(nrows,ncols,nsubs,nlink,dt,mt)


		CALL CPU_TIME(T2)
print *, '( Average time spent on running the program: ',int(T2-T1), ' seconds.)'


    	End program

!========================================================================!
		subroutine header(nrows,ncols,nsubs,ncell,nlink, mt)
!		calculate number of subwatersheds and number of cells
        integer :: watershed(nrows,ncols)						!value of subwatershed
		integer :: link(nrows,ncols)							!value of streamlink
        real :: flowtime(nrows,ncols)
        character(LEN=13) :: help

! reading Flow Travel Time
Open (1,FILE='..\..\arcview\ascii\t0_h.asc',STATUS='old')
mt=0.0
do i= 1,6
read (1,*) help
end do

do i=1,nrows
	do j=1,ncols
		read (1,*) flowtime(i,j)
		mt=MAX(mt,flowtime(i,j))
	end do
 end do

mt = int(mt + 25.0)	!Flow Travel Time




        open (1,FILE='..\..\arcview\ascii\watershed.asc',STATUS='old')
        open (2,FILE='..\..\arcview\ascii\link.asc',STATUS='old')
        do i=1,6
			read (1,*) help
			read (2,*) help
        end do
		nsubs=0		!number of subwatersheds
		ncell=0		!number of cells
		nlink=0												
        do i=1,nrows
			read (1,*) (watershed(i,j),j=1,ncols)
			read (2,*) (link(i,j),j=1,ncols)
   			do j=1,ncols
				if (watershed(i,j)>0) then
					nsubs=MAX(nsubs,watershed(i,j))
					ncell=ncell+1
				end if
				if (link(i,j)>0) then
					nlink=nlink+1
				end if
			end do
        end do
		close (1)
		close (2)
		return
        end

!========================================================================!
        subroutine IUH_watershed(nrows,ncols,nsubs,ncell,dt,mt,lchoice)
!		subroutine for IUH calculation
		character (LEN=13) :: help								!help variable
        integer :: watershed1(ncols)						!value of subcatchment 
        real:: t01(ncols)									!flow time 
		real :: delta1(ncols)								!standard deviation of flow time		
		real :: runoff_co1(ncols)							!potential runoff coefficient
		real :: runoff_sub(nsubs)								!subwatershed runoff coefficient
        real:: uh_cell(0:mt),uh11(0:mt)				!IUH from cell to watershed outlet
		real:: uh_sub(nsubs,0:mt),uh2(nsubs,0:mt)				!IUH from each subwatershed
		real:: uh_watershed(0:mt),uh3(0:mt)						!IUH of watershed
		do i=1,12
		print*, ' '
		end do 

!       input data of watershed, t0, delta and runoff_co 
        open (1,FILE='..\..\arcview\ascii\watershed.asc',STATUS='old')
        open (2,FILE='..\..\arcview\ascii\runoff_co.asc',STATUS='old')
		if (lchoice==1) then
			open (3,FILE='..\..\arcview\ascii\t0_h.asc',STATUS='old')
			open (4,FILE='..\..\arcview\ascii\delta_h.asc',STATUS='old')
			open (5,FILE='..\..\model\output\uh_cell_h.txt')
			open (6,FILE='..\..\model\output\uh_sub_h.txt')
			open (7,FILE='..\..\model\output\uh_watershed.txt')
		else
			open (3,FILE='..\..\arcview\ascii\t0_s.asc',STATUS='old')
			open (4,FILE='..\..\arcview\ascii\delta_s.asc',STATUS='old')
			open (5,FILE='..\..\model\output\uh_cell_s.txt')
			open (6,FILE='..\..\model\output\uh_sub_s.txt')
		end if

!		input data
        do i=1,6
            do j=1,4
				read (j,*) help
            end do
        end do
!        do i=1,nrows
!			read (1,*) watershed1
!			read (2,*) (runoff_co(i,j),j=1,ncols)
!			read (3,*) (t0(i,j),j=1,ncols)
!			read (4,*) (delta(i,j),j=1,ncols)
!		end do
!		close (1) 
!		close (2)
!		close (3)
!		close (4)

!		initialization
		do j=0,mt
		
			uh11(j)=0.0
				
			uh_cell(j)=0.0
					
			
		end do

		do i=1,nsubs
			runoff_sub(i)=0.0
			do j=0,mt
				uh_sub(i,j)=0.0
				uh2(i,j)=0.0
			end do
		end do
		do i=0,mt
			uh_watershed(i)=0.0
			uh3(i)=0.0
		end do
		
!		calculate IUH for each cell
		nc=0													!number of cell										
		maxt_sub=0.0											!maximum length of uh_sub

		do i=1,nrows
!		print*, I
		 read (1,*) (watershed1(j),j=1,ncols)
		 read (3,*) (t01(j),j=1,ncols)
		 read (2,*) (runoff_co1(j),j=1,ncols)
		 read (4,*) (delta1(j),j=1,ncols)
		 do j=1,ncols
								
				if (watershed1(j)<0 .or. runoff_co1(j)<0.0) then
					goto 200
				end if
				nc=nc+1											!cell number
				mint=int(max(0.0,t01(j)-3*delta1(j))+0.5)		!start time of IUH
		        maxt=min(int(t01(j)+5*delta1(j)+0.5),mt)		!end time of IUH
				maxt=max(maxt,1)
			    sum_uh=0.0

                do m=mint,maxt
                    ti=MAX(0.01,real(m))						!time step
                    delta0=MAX(0.01,delta1(j))
                    t00=MAX(0.01,t01(j))
                    
					uh_cell(m)=ti_IUH(delta0,t00,ti)			!call function IUH_ti
                    
                    sum_uh=sum_uh+uh_cell(m)					!sum of uh_cell

                

                end do

				if (sum_uh==0.0) then
					uh_cell(0)=1.0
                  
					mint=0
					maxt=1
                else
                    do m=mint,maxt
						uh_cell(m)=uh_cell(m)/sum_uh		!make sum of uh_cell to 1
                        
						if (uh_cell(m)<0.001 .or. uh_cell(m)>1) then
                       
							uh_cell(m)=0.0
                          


						end if
                    end do
                end if

!		define start and end time of uh_cell
				do m=mint,maxt
					if (uh_cell(m)>0.0005) then
                    
						mint0=m
						goto 110
					end if
				end do
110				mint=mint0										!actual start time
				do m=mint,maxt
					if (uh_cell(m)<0.0005) then                 
						maxt0=m-1
						goto 120
					end if
				end do
120				maxt=max(mint,maxt0)							!actual end time
				maxt_sub=max(maxt_sub,maxt)

!		Cell IUH integration
				if (dt > 1) then
					uh_sum=0.0
					do k=0,int(maxt/dt)
						do l=1,dt
							uh11(k)=uh11(k)+uh_cell(k*dt+l-1)	
						end do
						uh_sum=uh_sum+uh11(k)
					end do
					mint0=0
					maxt0=int(maxt/dt)
					do k=mint0,maxt0
					uh11(k)=uh11(k)/uh_sum
					end do
				else
					do l=mint,maxt
						uh11(l)=uh_cell(l)

					end do
					mint0=mint
					maxt0=maxt
				end if
				write(5,150) mint0,maxt0,(uh11(m),m=mint0,maxt0)	!write uh_cell
150				format(2i7,1000f7.3)

!		summation of uh_cell for each subwatershed

	
				do m=mint,maxt
					ns=watershed1(j)
					uh_sub(ns,m)=uh_sub(ns,m)+uh_cell(m)*runoff_co1(j)
				end do
				runoff_sub(ns)=runoff_sub(ns)+runoff_co1(j)
200				continue
			end do
		end do
		close (1) 
		close (3)
		close (2)
		close (4)



!		calculate IUH for each subwatershed				                
		sum_run_co=0.0												
		do i=1,nsubs
			uh_sum=0.0
			do j=0,maxt_sub
				uh_sub(i,j)=uh_sub(i,j)/runoff_sub(i)
				if (uh_sub(i,j)>=0.001) then
					uh_sum=uh_sum+uh_sub(i,j)
				end if
				uh_watershed(j)=uh_watershed(j)+uh_sub(i,j)*runoff_sub(i)
			end do
			do j=0,maxt_sub
				if (uh_sub(i,j)>0.001) then
					mint=j
					goto 210
				end if
			end do
210			do j=mint,maxt_sub
				uh_sub(i,j)=uh_sub(i,j)/uh_sum
				if (uh_sub(i,j)<0.001) then
					maxt=max(mint+1,j-1)
					goto 220
				end if
			end do

!		Subcatchment IUH integration
220			if (dt > 1) then
				uh_sum=0.0
				do k=0,int(maxt/dt)
					do l=1,dt
						uh2(i,k)=uh2(i,k)+uh_sub(i,k*dt+l-1)	
					end do
					uh_sum=uh_sum+uh2(i,k)
				end do
				mint=0
				maxt=int(maxt/dt)
				do k=mint,maxt
					uh2(i,k)=uh2(i,k)/uh_sum
				end do
			else
				do j=mint,maxt
					uh2(i,j)=uh_sub(i,j)
				end do
			end if

		write(6,150) mint,maxt,(uh2(i,j),j=mint,maxt)	!write UH of each subwatershed
			sum_run_co=sum_run_co+runoff_sub(i)					!sum of runoff coefficient
		end do		

!		calculate watershed IUH	
		if (lchoice==2) then
			goto 250
		end if
		uh_sum=0.0
		do i=0,maxt_sub
			uh_watershed(i)=uh_watershed(i)/sum_run_co
			if (uh_watershed(i)>=0.001) then
				uh_sum=uh_sum+uh_watershed(i)
			end if
		end do
		do i=0,maxt_sub
			if (uh_watershed(i)>0.001) then
				mint=i
				goto 230
			end if
		end do
230		do i=mint,maxt_sub
			uh_watershed(i)=uh_watershed(i)/uh_sum
			if (uh_watershed(i)<0.001) then
				maxt=max(mint,i-1)
				goto 240
			end if
		end do

!		Watershed IUH integration
240		if (dt > 1) then
			uh_sum=0.0
			do k=0,int(maxt/dt)
				do l=1,dt
					uh3(k)=uh3(k)+uh_watershed(k*dt+l-1)	
					end do
					uh_sum=uh_sum+uh3(k)
				end do
				mint=0
				maxt=int(maxt/dt)
				do k=mint,maxt
					uh3(k)=uh3(k)/uh_sum
				end do
			else
				do j=mint,maxt
					uh3(j)=uh_watershed(j)
				end do
			end if

		write(7,150) mint,maxt,(uh3(i),i=mint,maxt)	!write watershed UH	
		close (7)
250		close (5)
		close (6)
		return
        end

!========================================================================!
        subroutine IUH_river(nrows,ncols,nsubs,nlink,dt,mt)

!       MODIFICATION            DATE                DESCRIPTION

!       ALIREZA SAFARI         2/1/2007             CORRECTION OF MEMORY ALLOCATIONS
		
!       calculate uh for main river
	    integer :: link(ncols),l_cell(nsubs)				!streamlink and cell numbers of each link
        real:: t0(ncols),delta(ncols) 
		real :: uh_cell(0:mt),uh_river(nsubs,0:mt)		!IUH of river cell and main river
        real:: uh(nsubs,0:mt)
		CHARACTER(LEN=13) :: help
        open (5,FILE='..\..\model\output\uh_river.txt')
		do i=1,12
			print*, ' '
		end do 

!       input data of streamlink,t0 and delta
        open (1,FILE='..\..\arcview\Ascii\link.asc',STATUS='old')
        open (2,FILE='..\..\arcview\Ascii\t0_h.asc',STATUS='old')
        open (3,FILE='..\..\arcview\Ascii\delta_h.asc',STATUS='old')
        do i=1,6
            do j=1,3
				read (j,*) help
            end do
        end do

!		initialization
	
			do j=0,mt
				uh_cell(j)=0.0	
			end do
	
		do i=1,nsubs
			l_cell(i)=0.0
			do j=0,mt
				uh_river(i,j)=0.0
				uh(i,j)=0.0
			end do
		end do

!		calculate IUH for each river cell
		nc=0													!number of cell										
		maxt_river=0.0											!maximum length of IUH
		do i=1,nrows
			read (1,*) (link(j),j=1,ncols)
			read (2,*) (t0(j),j=1,ncols)
			read (3,*) (delta(j),j=1,ncols)

			do j=1,ncols
				if (link(j)<0) then
					goto 400
				end if
				nc=nc+1											!cell number
				mint=int(max(0.0,t0(j)-3*delta(j))+0.5)		!start time of IUH
		        maxt=min(int(t0(j)+5*delta(j)+0.5),mt)		!end time of IUH
				maxt=max(maxt,1)
			    sum_uh=0.0
                do m=mint,maxt
                    ti=MAX(0.01,real(m))						!time step
                    delta0=MAX(0.01,delta(j))
                    t00=MAX(0.01,t0(j))
                    uh_cell(m)=ti_IUH(delta0,t00,ti)		!call function IUH_ti
                    sum_uh=sum_uh+uh_cell(m)				!sum of uh_cell
                end do
				if (sum_uh==0.0) then
					uh_cell(0)=1.0
					mint=0
					maxt=1
                else
                    do m=mint,maxt
						uh_cell(m)=uh_cell(m)/sum_uh	!make sum of uh_cell to 1
						if (uh_cell(m)<0.001 .or. uh_cell(m)>1) then
							uh_cell(m)=0.0
						end if
                    end do
                end if

!		define start and end time of uh_cell
				do m=mint,maxt
					if (uh_cell(m)>0.0005) then
						mint0=m
						goto 310
					end if
				end do
310				mint=mint0										!actual start time
				do m=mint,maxt
					if (uh_cell(m)<0.0005) then
						maxt0=m-1
						goto 320
					end if
				end do
320				maxt=max(mint,maxt0)							!actual end time
				maxt_river=max(maxt_river,maxt)

!		summation of uh_cell for each streamlink	
				do m=mint,maxt
					ns=link(j)
					uh_river(ns,m)=uh_river(ns,m)+uh_cell(m)
				end do
				l_cell(ns)=l_cell(ns)+1
400				continue
			end do
		end do
        close (1)
        close (2)
        close (3)

!		calculate IUH for each streamlink				                
		do i=1,nsubs
			uh_sum=0.0
			do j=0,maxt_river
				uh_river(i,j)=uh_river(i,j)/l_cell(i)
				if (uh_river(i,j)>=0.001) then
					uh_sum=uh_sum+uh_river(i,j)
				end if
			end do
			do j=0,maxt_river
				if (uh_river(i,j)>0.001) then
					mint=j
					goto 410
				end if
			end do
410			do j=mint,maxt_river
				uh_river(i,j)=uh_river(i,j)/uh_sum
				if (uh_river(i,j)<0.001) then
					maxt=max(mint+1,j-1)
					goto 420
				end if
			end do

!		River IUH integration
420			if (dt > 1) then
				uh_sum=0.0
				do k=0,int(maxt/dt)
					do l=1,dt
						uh(i,k)=uh(i,k)+uh_river(i,k*dt+l-1)	
					end do
					uh_sum=uh_sum+uh(i,k)
				end do
				mint=0
				maxt=int(maxt/dt)
				do k=mint,maxt
					uh(i,k)=uh(i,k)/uh_sum
				end do
			else
				do j=mint,maxt
					uh(i,j)=uh_river(i,j)
				end do
			end if

			write(5,450) mint,maxt,(uh(i,j),j=mint,maxt)	!write IUH of each streamlink
		end do		
450		format(2i7,5000f7.3)
		return
        end

!========================================================================!
        function ti_IUH(delta0,t00,ti)
!		calculate IUH for time step ti
        help1=1/(delta0*SQRT(2*3.1416*ti**3/t00**3))
        help2=(ti-t00)**2/(2.0*delta0**2*ti/t00)
        ti_IUH=help1*EXP(0.0-help2)
        end
!========================================================================!
