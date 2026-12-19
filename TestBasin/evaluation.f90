		Program evaluation
!       evaluate model performance
!		input files
!		from subdirectory ..\..\model\input\       
	!	1. p.txt, rainfall measurments
	!	2. pet.txt, potential evapotranspiration series
	!	3. q.txt, discharge measurments
	!	4. input.txt, input parameters
!		from subdirectory ..\..\model\output\
	!	4. q_tot.txt, simulated outflow hydrograph
	!	5. balance.txt, simulated watershed water balance
!		from subdirectory ..\..\arcviewl\ascii\
	!	6. watershed.asc, definition of subwatershed
	!	7. thiessen_p.asc, thiessen polygon for precipitation
	!	8. thiessen_e.asc, thiessen polygon for evaporation
!		output files (stored in the subdirectory ..\..\model\output\)
	!	1. evaluation.txt, results of model evaluation

		character (len=15) :: help
        open (1,FILE='..\..\arcview\ascii\watershed.asc',STATUS='old')
        read (1,*) help, ncols								!number of columns
        read (1,*) help, nrows								!number of rows
        do i=1,2
        read (1,*) help
        end do
        read (1,*) help, nsize								!cell size
        close (1)
        open (2,FILE='..\..\model\input\input.txt',STATUS='old')
		read (2,*) help
		read (2,*) dt										!time interval
		call header(nrows,ncols,nt,np,ne,ly1,ly2,lm1,lm2,ld1,ld2,lh1,lh2,lc)
        if (lc<3 .and. lc>=1) then
			call performance(ncols,nrows,nsize,nt,np,ne,dt,ly1,ly2,lm1,lm2,ld1,ld2,lh1,lh2)
		end if
		End program

!========================================================================!
        subroutine header(nrows,ncols,nt,np,ne,ly1,ly2,lm1,lm2,ld1,ld2,lh1,lh2,lc)
!		calculate data length and station numbers
		character (len=15) :: help
		integer :: thiessen_p(nrows,ncols),thiessen_e(nrows,ncols)
        open (1, FILE='..\..\model\input\q.txt',STATUS='old')
        open (2, FILE='..\..\model\input\p.txt',STATUS='old')
		nq=0													!length of discharge data
		read (1,*) help
		do i=1,1000000
			read (1,*,end=50) help
		end do
50		nq=i-1
		np=0													!length of precipitation data
		read (2,*) help
		read (2,*) ly1,lm1,ld1,lh1,help
		do i=2,1000000
			read (2,*,end=60) ly2,lm2,ld2,lh2,help
		end do
60		np=i-1
		nt=min(nq,np)

	    do i=1,5
			print*, ' '
		end do
        print*, '				Model evaluation'
        print*, ' ' 
        print*, '              -----------------------------------------------'
        print*, ' '
        print*, '                1. Evaluation for the whole simulation period'
        print*, ' '
        print*, '                2. Evaluation for a certain period'
        print*, ' '
        print*, '                3. Exit'
        print*, ' '
        print*, '              ------------------------------------------------'
        print*, ' '
        print*, '                Your Choice (1/2/3):'
        read (*,*) lc
        if (lc>=3 .or. lc<1) then
			goto 70
        else if (lc==2) then
			do i=1,30
				print*, ' '
			end do
			print*,"Year   Month   day     Hour    (start)"
			read(*,*) ly1,lm1,ld1,lh1
			print*, ' '
			print*,"Year   Month   day     Hour    (end)"
			read(*,*) ly2,lm2,ld2,lh2
        end if

		close (1)
		close (2)

        open (3,FILE='..\..\arcview\ascii\thiessen_p.asc',STATUS='old')
        open (4,FILE='..\..\arcview\ascii\thiessen_e.asc',STATUS='old')
		np=0
		ne=0
		do i=1,6
			read (3,*) help
			read (4,*) help
		end do
		do i=1, nrows
			read (3,*) (thiessen_p(i,j),j=1,ncols)
			read (4,*) (thiessen_e(i,j),j=1,ncols)
			do j=1,ncols
				np=max(np,thiessen_p(i,j))
				ne=max(ne,thiessen_e(i,j))
			end do
		end do
		close (3)
		close (4)
70      return
        end

!========================================================================!
        subroutine performance(ncols,nrows,nsize,nt,np,ne,dt,ly1,ly2,lm1,lm2,ld1,ld2,lh1,lh2)
!		evaluate model performance
		real :: rain(nt,np),pet(nt,ne)		!measured precipitation and pet
		real :: weight_p(np),weight_e(ne)	!weight of rainfall and pet polygon
        real :: pm(nt),em(nt)				!mean precipitation and pet 
		real :: qc(nt),qm(nt)				!calculated and measured discharge
        real :: rs(nt),ri(nt),rg(nt)		!surface runoff, interflow and baseflow
		real :: rt(nt),gt(nt)				!total runoff and groundwater storage
        real :: interc(nt),sm(nt)			!interception and soil moisture
		real :: infil(nt),ec(nt)			!infiltration and evaprotranspiration
		real :: perco(nt)					!percolation
		integer :: shed(nrows,ncols)		!watershed
        integer :: year(nt),month(nt),day(nt),hour(nt)
        character(len=15) :: help
 
		ldate1=ly1*1000000+lm1*10000+ld1*100+lh1
		ldate2=ly2*1000000+lm2*10000+ld2*100+lh2
        open (1,FILE='..\..\arcview\ascii\watershed.asc',STATUS='old')
        open (2,FILE='..\..\arcview\ascii\thiessen_p.asc',STATUS='old')
        open (3,FILE='..\..\arcview\ascii\thiessen_e.asc',STATUS='old')
        open (4,FILE='..\..\model\input\p.txt',STATUS='old')
        open (5,FILE='..\..\model\input\pet.txt',STATUS='old')
        open (6,FILE='..\..\model\input\q.txt',STATUS='old')
        open (7,FILE='..\..\model\output\balance.txt',STATUS='old')
        open (8,FILE='..\..\model\output\q_tot.txt',STATUS='old')
        open (9,FILE='..\..\model\output\evaluation.txt')

!		watershed area
		cell=0.0
		do i=1,6
			read(1,*) help
		end do
		do i=1,nrows
			read (1,*) (shed(i,j),j=1,ncols)
			do j=1,ncols
				if (shed(i,j)>0) then
					cell=cell+1.0
				end if
			end do			
		end do
		t_area=cell*nsize*nsize/1000000.0			!watershed area
        write (9,*) "area of the catchment (km^2)"
        write (9,120) t_area
        WRITE (9,*)
120     format (f10.2)
        close (1)

!		weight of precipitation Thiessen polygon
		do i=1,np
			weight_p(i)=0.0
		end do
		do i=1,6
			read(2,*) help
		end do
		do i=1,nrows
			read (2,*) (shed(i,j),j=1,ncols)
			do j=1,ncols
				if (shed(i,j)>0) then
					weight_p(shed(i,j))=weight_p(shed(i,j))+1.0
				end if
			end do			
		end do
		do i=1,np
			weight_p(i)=weight_p(i)/cell
		end do
		close (2)

!		weight of evaporation Thiessen polygon
		do i=1,ne
			weight_e(i)=0.0
		end do
		do i=1,6
			read(3,*) help
		end do
		do i=1,nrows
			read (3,*) (shed(i,j),j=1,ncols)
			do j=1,ncols
				if (shed(i,j)>0) then
					weight_e(shed(i,j))=weight_e(shed(i,j))+1.0
				end if
			end do			
		end do
		do i=1,ne
			weight_e(i)=weight_e(i)/cell
		end do
		close (3)

!		read measured data		
        read(4,*) help
        read(5,*) help
        read(6,*) help
		do i=1,nt
			pm(i)=0.0
			em(i)=0.0
			read (4,*) year(i), month(i), day(i), hour(i), (rain(i,j),j=1,np)
			read (5,*) help,help,help,help,(pet(i,j),j=1,ne)
			read (6,*) help, help, help, help, qm(i)
			ldate=year(i)*1000000+month(i)*10000+day(i)*100+hour(i)
			if (ldate==ldate1) then
				nt1=i
			end if
			if (ldate==ldate2) then
				nt2=i
			end if
			do j=1,np
				pm(i)=pm(i)+rain(i,j)*weight_p(j)
			end do
			do j=1,ne
				em(i)=em(i)+pet(i,j)*weight_e(j)
			end do
		end do
		close (4)
		close (5)
		close (6)

!       analysis of measured data
        write (9,*) "Period of missing discharge data"
        t_pm=0.0									!total rainfall
        t_em=0.0									!total pet
        t_qm=0.0									!total discharge
        pmax=0.0									!maximum rainfall
        emax=0.0									!maximum pet
        qmax=0.0									!maxmum discharge
		nt0=0										!actual time steps
		do i=1,nt
			ldate=year(i)*1000000+month(i)*10000+day(i)*100+hour(i)
			if (ldate>=ldate1 .and. ldate<=ldate2) then
				nt0=nt0+1
				pmax=MAX(pmax,pm(i))						
				emax=MAX(emax,em(i))
				qmax=MAX(qmax,qm(i))
				if (qm(i)>0.0) then						!missing discharge data
					if (qm(i-1)<=0.0 .and. i>1 .and. ncount>24) then
						my2=year(i-1)
						mm2=month(i-1)
						md2=day(i-1)
						mh2=hour(i-1)
						write (9,210) md1,mm1,my1,mh1,md2,mm2,my2,mh2
					end if
					t_pm=t_pm+pm(i)
					t_em=t_em+em(i)
					t_qm=t_qm+qm(i)
				else
					if (qm(i-1)>0.0) then
 						my1=year(i)
						mm1=month(i)
						md1=day(i)
						mh1=hour(i)
						ncount=0
					end if
					ncount=ncount+1
				end if
			end if
		end do
        WRITE (9,*)
        write (9,*) "Period of simulation"
        write (9,210) ld1,lm1,ly1,lh1,ld2,lm2,ly2,lh2
        WRITE (9,*)
210     format ( "   ",i2,"/",i2,"/",i4," :",i2," - ",i2,"/",i2,"/",i4," :",i2)

        em_perc=t_em/t_pm*100.0						!pet percentage of P
        pm_mean=t_pm/nt0								!mean precipitation
        em_mean=t_em/nt0								!mean pet
        qm_mean=t_qm/nt0
        t_qmh=t_qm/t_area/1000.0*3600.0*dt
        qmh_perc=t_qmh/t_pm*100.0					!dischage percentage of p	
        qmh_mean=qm_mean/t_area/1000.0*3600.0*dt	!mean discharge
        qmh_max=qmax/t_area/1000.0*3600.0*dt		!maximum discharge in mm
        write (9,*) "Measured precipitation, evaporation and discharge"
        WRITE (9,*) "              P         Em        Qm            Qm"
        WRITE (9,*) "  unit      (mm)       (mm)      (mm)        (m3/s)"
        WRITE (9,220) t_pm,t_em,t_qmh,t_qm
        WRITE (9,230) em_perc,qmh_perc
        WRITE (9,240) pm_mean,em_mean,qmh_mean,qm_mean
        WRITE (9,250) pmax,emax,qmh_max,qmax
        WRITE (9,*)
220     format ("  sum   ",3f10.2,f14.2)
230     format (" % of P ","          ",2f10.2)
240     format ("  mean  ",3f10.2,f14.2)
250     format ("  max   ",3f10.2,f14.2)

!       balance analysis for model simulation
        t_pm=0.0							!total precipitation
        t_ic=0.0							!total interception
        t_sc=0.0							!soil moisture
        t_fc=0.0							!total infiltration
        t_ec=0.0							!total evapotranspiration
        t_per=0.0							!total percolation
        t_rs=0.0							!total surface runoff
        t_ri=0.0							!total interflow
        t_rg=0.0							!total groundwater flow
        t_rc=0.0							!total runoff
        t_gc=0.0							!groundwater storage
        d_pmax=0.0							!maximum precipitation
        d_imax=0.0							!maximum interception
        d_smax=0.0							!maximum soil moisture
        d_fmax=0.0							!maximum infiltration
        d_emax=0.0							!maximum evapotranspiration
        d_permax=0.0						!maximum percolation
        d_rsmax=0.0							!maxmum surface runoff
        d_rimax=0.0							!maxmum interflow
        d_rgmax=0.0							!maximum groundwater flow
        d_rcmax=0.0							!maximum runoff
        d_gcmax=0.0							!maximum groundwater storage

        read (7,*) help
        do i=1,nt
			read (7,*) help,help,help,help,pm(i),interc(i),sm(i),infil(i),ec(i),perco(i),rs(i),ri(i),rg(i),rt(i),gt(i)
			ldate=year(i)*1000000+month(i)*10000+day(i)*100+hour(i)
			if (ldate>=ldate1 .and. ldate<=ldate2) then
		        t_pm=t_pm+pm(i)
			    t_ic=t_ic+interc(i)
				t_sc=t_sc+sm(i)
				t_fc=t_fc+infil(i)
			    t_ec=t_ec+ec(i)
				t_per=t_per+perco(i)
			    t_rs=t_rs+rs(i)
				t_ri=t_ri+ri(i)
				t_rg=t_rg+rg(i)
		        t_rc=t_rc+rt(i)
			    t_gc=t_gc+gt(i)
	
			    d_pmax=MAX(d_pmax,pm(i))
				d_imax=MAX(d_imax,interc(i))
			    d_smax=MAX(d_smax,sm(i))
				d_fmax=MAX(d_fmax,infil(i))
				d_emax=MAX(d_emax,ec(i))
		        d_permax=MAX(d_permax,perco(i))
			    d_rsmax=MAX(d_rsmax,rs(i))
				d_rimax=MAX(d_rimax,ri(i))
		        d_rgmax=MAX(d_rgmax,rg(i))
			    d_rcmax=MAX(d_rcmax,rt(i))
				d_gcmax=MAX(d_gcmax,gt(i))
			end if
        end do

        delta_s=sm(nt2)-sm(nt1)					!soil moisture difference
        delta_g=gt(nt2)-gt(nt1)					!groundwater storage difference
        perc_ic=t_ic/t_pm*100.0					!percentage of interception
        perc_sc=delta_s/t_pm*100.0				!percentage of moisture difference
        perc_fc=t_fc/t_pm*100.0					!percentage of infiltration
        perc_ec=t_ec/t_pm*100.0					!percentage of evaprotranspiration
        perc_per=t_per/t_pm*100.0				!percentage of percolation
        perc_rs=t_rs/t_pm*100.0					!percentage of surface runoff
        perc_ri=t_ri/t_pm*100.0					!percentage of interflow
        perc_rg=t_rg/t_pm*100.0					!percentage of groundwater flow
        perc_rc=t_rc/t_pm*100.0					!percentage of runoff
        perc_gc=delta_g/t_pm*100.0				!percentage of groundwater storage

        av_pm=t_pm/nt0							!average precipitation
        av_ic=t_ic/nt0							!average interception
        av_sc=t_sc/nt0							!average soil moisture
        av_fc=t_fc/nt0							!average infiltration
        av_ec=t_ec/nt0							!average evapotranspiration
        av_per=t_per/nt0							!average precolation
        av_rs=t_rs/nt0							!average surface runoff
        av_ri=t_ri/nt0							!average interflow
        av_rg=t_rg/nt0							!average groundwater flow
        av_rc=t_rc/nt0							!average runoff
        av_gc=t_gc/nt0							!average groundwater storage

        write (9,*) "Calculated water balance during the simulation period"
        WRITE (9,310) "             P        I        DS       F        E       PERC     RS       RI       RG       R       DG"
        WRITE (9,310) "  unit      (mm)     (mm)     (mm)     (mm)     (mm)     (mm)    (mm)     (mm)     (mm)     (mm)    (mm)"
        WRITE (9,320) t_pm,t_ic,delta_s,t_fc,t_ec,t_per,t_rs,t_ri,t_rg,t_rc,delta_g
        WRITE (9,330) perc_ic,perc_sc,perc_fc,perc_ec,perc_per,perc_rs,perc_ri,perc_rg,perc_rc,perc_gc
        WRITE (9,340) av_pm,av_ic,av_sc,av_fc,av_ec,av_per,av_rs,av_ri,av_rg,av_rc,av_gc
        WRITE (9,350) d_pmax,d_imax,d_smax,d_fmax,d_emax,d_permax,d_rsmax,d_rimax,d_rgmax,d_rcmax,d_gcmax
        WRITE (9,*)
310		format (a104)
320     format ("  sum  ",12f9.2)
330     format (" % of P","         ",12f9.2)
340     format ("  mean ",12f9.3)
350     format ("  max  ",12f9.3)
        close (7)

!       model evaluation
        sum1=0.0
        sum2=0.0
        sum3=0.0
        sum4=0.0
        sum5=0.0
        sum6=0.0
        sum7=0.0
        sum8=0.0
		sum9=0.0
        read (8,*) help
        do i=1,nt
			read (8,*) help,help,help,help,help,help,help,help,qc(i)
			ldate=year(i)*1000000+month(i)*10000+day(i)*100+hour(i)
			if (qm(i)>0.0 .and.ldate>=ldate1 .and. ldate<=ldate2) then
				sum1=sum1+qc(i)
				sum2=sum2+qm(i)
				sum3=sum3+(qc(i)-qm(i))**2
				sum4=sum4+(qm(i)-qm_mean)**2
				sum5=sum5+(log(qc(i)+0.001)-log(qm(i)+0.001))**2
				sum6=sum6+(LOG(qm(i)+0.001)-LOG(qm_mean+0.001))**2
				sum7=sum7+(qm(i)+qm_mean)*(qc(i)-qm(i))**2
				sum8=sum8+(qm(i)+qm_mean)*(qm(i)-qm_mean)**2
				sum9=sum9+(qc(i)-qm_mean)**2
			end if
        end do

        c1=sum1/sum2-1.0					!model bias
		c2=sum9/sum4						!model determination coefficient
        c3=1.0-sum3/sum4					!model efficiency for the time evolution				
        c4=1.0-sum5/sum6					!model efficiency for low flows
        c5=1.0-sum7/sum8					!model efficiency for hyflows
        write (9,*) "model evaluation (excluding the period of missing discharge)"
        WRITE (9,*) "       C1        C2        C3        C4        C5"
        write (9,400) c1,c2,c3,c4,c5
400     format (5f10.3)
        close (8)
        close (9)
	    return
        end
!========================================================================!
