        Program model1_option1

		character (LEN=13) :: help
		real :: help1(15)

REAL T1, T2
     ! First chunk of code to be timed
CALL CPU_TIME(T1)


        open (1, FILE='..\..\model\output\mean.txt',STATUS='old')
        open (2, FILE='..\..\model\input\p.txt',STATUS='old')
		open (3, FILE='..\..\model\output\uh_sub_h.txt',STATUS='old')
		open (4, FILE='..\..\arcview\ascii\watershed.asc',STATUS='old')
        open (5, FILE='..\..\model\input\input.txt',STATUS='old')
 
 
 
!****************************************************************************
!print*, 'number of subcatchment and rainfall,evaporation & temperature stations'

	! from ..\..\model\output\mean.txt

        read (1,*) help
		nsubs=0		
		np=0		
		ne=0		
		ntm=0		 											
		do i=1,10000000
			read (1,*,end=50) (help1(j),j=1,13),n1,n2,n3
			np=max(np,n1)
			ne=max(ne,n2)
			ntm=max(ntm,n3)
		end do
50		nsubs=i-1
		close (1)

!****************************************************************************
!print*, 'length of rainfall series from ..\..\model\input\p.txt'

		nr=0	! nr=length of rainfall series
		read (2,*) help
		do i=1,1000000
		read (2,*,end=60) help
		end do
60		nr=i-1
		close (2)

!****************************************************************************
!print*, 'maximum number of UH unit from ..\..\model\output\uh_sub_h.txt'

		nu=0											
		do i=1,90000000
			read (3,*,end=70) help,max_uh
			nu=max(nu,max_uh)
		end do
70		continue
		close (3)
		
!****************************************************************************
!print*, 'reading cell size from ..\..\arcview\ascii\watershed.asc'

		do i=1,4
			read (4,*) help
		end do
		read (4,*) help,nsize							
		close (4)

!****************************************************************************
!print*, 'number of subwtersheds for discharge output'
		do i=1,4
			read (5,*) help
		end do
		read (5,*) help,nq_sub					
		close (5)
!****************************************************************************

        do i=1,5
			print*, ' '
 		end do
        print*, '               Model simulation on small subcatchment scale'
        print*, '                    Simulating outflow at basin outlet ' 
		print*, ' '
        print*, '               Running Option: Semi-Distributed'
        print*, '               Date: MAY 2007'
		print*, ' '
        print*, '              ------------------------------------------------'
        print*, '                Department of Hydrology and Hydraulic Engineering'
        print*, '                Faculty of Engineering '
        print*, '                Vrije Universiteit Brussel '
        print*, '                Pleinlaan 2, 1050 Brussels, Belgium'
        print*, '              ------------------------------------------------'
        print*, ' '
        print*, ' '
        print*, ' '
        print*, ' '
        print*, ' '
        print*, ' '

		print*, '			   Model output preparation'

		lchoice=1
		if (nsubs>nn) then
			nn=nsubs
		end if

        call semimodel(nsubs,nr,nu,np,ne,ntm,nsize,nq_sub,lchoice)
100		continue

       ! Second chunk of code to be timed
CALL CPU_TIME(T2)


print *, '          Average time spent on running the program: ',int(T2-T1), ' seconds.'
print *, ''		
        End program

!========================================================================!
        subroutine semimodel(nsubs,nr,nu,np,ne,ntm,nsize,nq_sub,lchoice)
!		Semi-distributed model on small subcatchment scale
        real :: ki_sub								!interflow scaling factor
		real :: kg_tot								!groundwater flow recession coefficient
		real :: k_ss								!intial soil moisture vs field capacity
		real :: k_ep								!plant coefficient
		real :: g0									!initial groundwater storage
		real :: g_max								!maximum groundwater storage
		real :: k_snow,k_rain						!temperature and rainfall coefficient for snow melt
		real :: k_run								!rainfall intensity adjusting coefficient for runoff coefficient	 
		real :: p_max								!maximum rainfall intensity used for calculating runoff coefficient
		real :: T0									!temperature shreshold for calculating snowmelt
		real :: p(nr,np),pet(nr,ne),t(nr,ntm)		!rainfall, potential evapotranspiration and teperature
		real :: elevation(nsubs),eleva_t(ntm)		!mean elevation & elevation of the temperature station
		real :: runoff_co(nsubs),slope(nsubs)		!potential runoff coefficient and slope
		real :: conductivity(nsubs),porosity(nsubs)	!conductivity and porosity
		real :: fieldcap(nsubs),poreindex(nsubs)	!field capacity and pore distribution index
		real :: wilting(nsubs),residual(nsubs)		!wilting point and residual moisture
		real :: interc_max(nsubs),interc_min(nsubs)	!maximum and minimum interception capacity
		real :: depression(nsubs),rootdepth(nsubs)	!depression capacity and root depth
		real :: imp(nsubs),area_sub(nsubs)			!percentage of impervious area and subarea
		real :: uh(nsubs,0:nu),uh_river(nsubs,0:nu)	!IUH of subwatershed and river
		real :: qs(nr),qi(nr),qg(nr)				!overland flow, interflow and groundwater flow
		real :: qs_sub(nr),qi_sub(nr),qg_sub(nr)	!qs, qi and qg of subwatershed
		real :: qsr_sub(nr),qir_sub(nr)				!qs and qi of main river
		real :: rain(nr),interc(nr),temp(nr)		!watershed average rainfall, interception and temperature
		real :: ss(nr),infil(nr)					!watershed soil moisture and infiltration
		real :: et(nr),perco(nr)					!watershed evapotranspiration and percolation
		real :: rs(nr),ri(nr)						!watershed surface runoff and interflow
		real :: rg(nr),gt(nr)						!watershed groundwater flow and storage
		real :: q_sub(nq_sub,nr)					!discharge at subwatershed outlet
		real :: mon(12),nd(nr)						!month and date of the year
		real :: weight(nsubs)						!weight of each subwatershed
		real :: ki(nsubs),kg(nsubs)					!interflow factor and baseflow recession coefficient
		integer :: thiessen_p(nsubs),thiessen_e(nsubs),thiessen_t(nsubs)	!Thiessen number of P, E and T
		integer :: no_sub(nsubs)					!number of subwatersheds for discharge output
		integer :: uh_max(nsubs),uh_min(nsubs)		!start and end time of IUH
		integer :: uhr_max(nsubs),uhr_min(nsubs)	!start and end time of IUH river
		integer :: year(nr),month(nr),day(nr),hour(nr)
        character(len=10) help

 
        data (mon(i),i=1,12)/31,28,31,30,31,30,31,31,30,31,30,31/
!****************************************************************************
!print*, 'input global parameters '

        open (1,FILE='..\..\model\input\input.txt',STATUS='old')
		read (1,*) help
		read (1,*) dt	!time interval in hour
		read (1,*) help
		read (1,*) ki_sub,kg_tot,k_ss,k_ep,g0,g_max,T0,k_snow,k_rain,k_run ,p_max
		read (1,*) help, nq_sub						
		if (nq_sub>0) then
			read (1,*) (no_sub(i),i=1,nq_sub)
		end if
		close (1)


!****************************************************************************
!print*, 'input spatial parameters'

 open (2, FILE='..\..\model\output\mean.txt',STATUS='old')
        area_watershed=0.0	!watershed area
		slope_tot=0.0										
        read (2,*) help
        do i=1,nsubs
			read (2,*) help,runoff_co(i),slope(i),conductivity(i),porosity(i),fieldcap(i),&
					poreindex(i),wilting(i),residual(i),interc_max(i),interc_min(i), &
					depression(i),rootdepth(i),thiessen_p(i),thiessen_e(i),thiessen_t(i), &
					imp(i),area_sub(i),elevation(i)
			area_sub(i)=max(real(nsize*nsize), area_sub(i)*1000000.0)

			fieldcap(i)=fieldcap(i)*rootdepth(i)*1000.0
			porosity(i)=porosity(i)*rootdepth(i)*1000.0
			depression(i)=max(0.01,depression(i))
	        wilting(i)=wilting(i)*rootdepth(i)*1000.0
			residual(i)=residual(i)*rootdepth(i)*1000.0
			conductivity(i)=conductivity(i)*dt
			slope(i)=slope(i)/100.0
			slope_tot=slope_tot+slope(i)*area_sub(i)
	        area_watershed=area_watershed+area_sub(i)
        end do

!****************************************************************************
!print*, 'baseflow flow recession coefficient for each subcatchment'

		slope_tot=slope_tot/area_watershed
		do i=1,nsubs
			weight(i)=area_sub(i)/area_watershed
	    	ki(i)=ki_sub		!interflow scaling factor
	        kg(i)=kg_tot*(slope(i)/slope_tot)**1.0	 			
		end do
 close (2)

!****************************************************************************
!print*, ' input IUH'


        if (lchoice==1) then
!			print*,"             Calculate outflow at basin outlet"
			open (3, FILE='..\..\model\output\uh_sub_h.txt',STATUS='old')
        else
			print*,"        Calculate outflow at basin and subbasin outlet"
			open (3, FILE='..\..\model\output\uh_sub_s.txt',STATUS='old')
	        open (8,FILE='..\..\model\output\q_sub.txt')
        end if
		do i=1,nsubs
			read (3,*) uh_min(i),uh_max(i),(uh(i,j),j=uh_min(i),uh_max(i))
		end do
		close (3)
		open (4, FILE='..\..\model\output\uh_river.txt',STATUS='old')
		do i=1,nsubs
			read (4,*) uhr_min(i),uhr_max(i),(uh_river(i,j),j=uhr_min(i),uhr_max(i))
			do j=1,uhr_min(i)-1
				uh_river(i,j)=0.0
			end do
		end do
		close (4)

!****************************************************************************
!print*, 'input rainfall, potential evapotranspiration data and temperature data'


        open (1,FILE='..\..\model\input\p.txt',STATUS='old')
        open (2,FILE='..\..\model\input\pet.txt',STATUS='old')
		if (k_snow >= 0.0) then
	        open (3,FILE='..\..\model\input\t.txt',STATUS='old')
			read (3,*) help,help,help,help,(eleva_t(i),i=1,ntm)
		end if
		read(1,*) help
		read(2,*) help
do i=1,nr	! nr=length of rainfall series
			read (1,*) year(i),month(i),day(i),hour(i),(p(i,j),j=1,np)
			read (2,*) help,help,help,help,(pet(i,j),j=1,ne)
			if (k_snow>=0.0) then
				read (3,*) help,help,help,help,(t(i,j),j=1,ntm)
			end if

		!*****************************************************************
		!calculate the date of the year

			if (i>1 .and. year(i)==year(i-1)) then
				GOTO 110
			end if
			nxx=1900
			do ny=1900,year(i)
				if (ny==nxx+4) then
					nxx=ny
				end if
			end do
			if (year(i)==nxx) then			!test the date in February
				mon(2)=29
			end if
110			nd(i)=0
			
			if (month(i)==1) then
				nd(i)=day(i)
			else
				do j=1,month(i)-1
					nd(i)=nd(i)+mon(j)
				end do
				nd(i)=nd(i)+day(i)
			end if
end do

close (1)
	close (2)
		close (3)


!****************************************************************************
!print*, 'initialization................................'

        do i=1,nr	! nr=length of rainfall series
			rain(i)=0.0
			temp(i)=0
			interc(i)=0.0
			ss(i)=0.0
			infil(i)=0.0
			et(i)=0.0 
			perco(i)=0.0
			rs(i)=0.0
			ri(i)=0.0
			rg(i)=0.0
			gt(i)=0.0
			qs(i)=0.0
			qi(i)=0.0
			qg(i)=0.0
				if (nq_sub>0) then
					do j=1,nq_sub
						q_sub(j,i)=0.0
					end do
				end if
        end do
  
        do i=1,12
		    print*, ' '
		end do

!****************************************************************************
!print*, 'model simulation'
        open (6,FILE='..\..\model\output\balance.txt') 
        open (7,FILE='..\..\model\output\q_tot.txt')
			if (k_snow>=0.0) then
				write (6,125)
			    write (7,135)
			else
				write (6,120)
				write (7,130)
			end if

120     format ("    year   month      day     hour   rain      inte     s_mo       infi      evap      ",&
                "perc      RS        RI        RG        R        GT")
125     format ("    year   month      day     hour   rain      inte     s_mo       infi      evap      ",&
                "perc      RS        RI        RG        R        GT        temp")
130     format ("    year   month      day     hour   rain       Qs        Qi       Qg         Q")
135     format ("    year   month      day     hour   rain       Qs        Qi       Qg         Q        temp")

		do i=1,nsubs

!             description of state variables and their initial values  			
			v_ss=fieldcap(i)*k_ss	!soil moisture
	!		v_ss1=0.0				!virtual soil moisture
			v_sint=0.0				!interception storage
			v_sdep=0.0				!depression storage
			v_gt=g0					!groundwater storage
			v_rain=0.0				!rainfall
			v_pet=0.0				!potential evapotranspiration
			v_netp=0.0				!net precipitation
			v_infil=0.0				!infiltration
			v_rs=0.0				!excess rainfall
			v_crain=0.0				!cumulative excess rainfall
			v_depre=0.0				!depression
			v_interc=0.0			!interception
			v_run=0.0				!v_run=actual runoff coefficient
			v_ei=0.0				!evaporation from interception storage
			v_ed=0.0				!evaporation from depression storage
			v_es=0.0				!evapotranspiration from soil
			v_eg=0.0				!evapotranspiration from groundwater storage				
			v_perco=0.0				!percolation
			v_ri=0.0				!interflow 
			v_rg=0.0				!groundwater flow in mm
			v_qg=0.0				!groundwater flow in m^3/s
			v_sm=0.0				!snowmelt mm
	
			do m=1,nr
				qs_sub(m)=0.0
				qi_sub(m)=0.0
				qg_sub(m)=0.0
				if (lchoice==2) then
					qsr_sub(m)=0.0
					qir_sub(m)=0.0
				end if
			end do

			if (month(1)==11) then
				v_snow=15.0
			else if (month(1)==12) then
				v_snow=25.0
			else if (month(1)==1) then
				v_snow=35.0
			else if (month(1)==2) then
				v_snow=45.0
			else
				v_snow=0.0
			end if


			do j=1,nr   ! nr=length of rainfall series  

!****************************************************************************
!				v_rain=p(j,thiessen_p(i))				!subwatershed rainfall 
				v_rain=p(j,thiessen_p(i))				!Optimised for the ........... Watershed
				v_pet=pet(j,thiessen_e(i))*k_ep			!subwatershed potential evapotranspiration
!****************************************************************************
! 'Snowmelt'
				if (k_snow < 0.0) then
					v_sm=0.0	!snowmelt mm
					goto 152
				else
					t_sub=t(j,thiessen_t(i))+(eleva_t(thiessen_t(i))-elevation(i))*0.55/100.0
				end if

				if (t_sub<=T0) then
					v_sm=0.0
					v_snow=v_snow+v_rain		
					v_ei=0.0
					v_interc=0.0
					v_sint=0.0
					v_netp=0.0 !net precipitation
					v_rs=0.0
					v_infil=0.0
					v_ed=0.0
					v_depre=0.0
					v_sdep=0.0
					v_es=0.0
					v_ri=0.0
					v_perco=0.0
					goto 155
				else if (v_snow<=0.0) then
					v_sm=0.0
					goto 152 
				else
					v_sm=min((k_snow*(t_sub-T0)*dt/24+k_rain*v_rain*(t_sub-T0)*dt/24),v_snow) !snowmelt mm
					v_snow=v_snow-v_sm
				end if


!****************************************************************************
! print*, ' interception'
152				if (v_rain>0.0 .or. v_sint>0.0) then
					c_max=interc_max(i)
					c_min=interc_min(i)
					nd0=nd(j)
					cap_i=capacity_i(nd0,c_max,c_min)		!calculate interception capacity
					if (v_pet<v_sint) then
						v_ei=v_pet							
					else
						v_ei=v_sint
					end if
					if (v_rain<=(cap_i-v_sint)) then
						v_interc=v_rain
					else
						v_interc=max(0.0,cap_i-v_sint)
					end if
					v_sint=MAX(0.0,v_sint+v_interc-v_ei)
					v_netp=v_rain-v_interc !v_netp=net precipitation
				else
					v_ei=0.0
					v_interc=0.0
					v_sint=0.0
					v_netp=0.0  !net precipitation
				end if



!****************************************************************************
!print*, 'Rainfall excess and infiltration'
				
				v_netp=v_netp+v_sm			!v_netp=net precipitation   !v_sm: snowmelt mm
				if (v_netp>0.0) then
					if (v_netp>=p_max) then
						cp=1.0
					else
						cp=k_run-(k_run-1.0)*v_rain/p_max
					end if

			v_run=imp(i)+(runoff_co(i)-imp(i))*(v_ss/porosity(i))**cp	 !v_run: actual runoff coefficient
					v_rs=v_netp*v_run				! V_rs: excess rainfall
					v_infil=v_netp*(1-v_run)
					if (v_ss>0.9*porosity(i)) then		!for saturation overland flow
						v_rs=v_netp
						v_infil=0.0
					end if
				else
					v_rs=0.0
					v_infil=0.0
				end if


!****************************************************************************
!print*, 'depression and overland flow'
				if (v_rs>0.0) then
					if ((v_pet-v_ei)<v_sdep) then
						v_ed=v_pet-v_ei
					else
						v_ed=v_sdep
					end if
					v_sdep1=v_sdep
					v_crain=v_rs-depression(i)*LOG(1.0-v_sdep/depression(i))
					v_depre=v_rs*EXP(0.0-v_crain/depression(i))
					v_sdep=MAX(0.0,v_sdep+v_depre-v_ed)
					if (v_sdep>=depression(i)) then
						v_depre=depression(i)-v_sdep1
						v_sdep=depression(i)
					end if
					v_rs=v_rs-v_depre
				else if (v_sdep>0.0) then
					if ((v_pet-v_ei)<v_sdep) then
						v_ed=v_pet-v_ei
					else
						v_ed=v_sdep
					end if
					v_run=runoff_co(i)*v_ss/porosity(i)		!v_run=actual runoff coefficient       
					v_infil=max(0.0,(v_sdep-v_ed)*(1-v_run))
					v_depre=0.0
					v_sdep=v_sdep-v_ed-v_infil
					v_rs=0.0
				else
					v_ed=0.0
					v_depre=0.0
					v_sdep=0.0
					v_rs=0.0
				end if

!****************************************************************************
!print*, 'evapotranspiration from soil'
				if (v_ss>residual(i)) then
					if (v_ss<fieldcap(i)) then
						v_es=(v_pet-v_ei-v_ed)*((v_ss-wilting(i))/(fieldcap(i)-wilting(i)))
					else
						v_es=max(0.0,v_pet-v_ei-v_ed)
					end if
				else
					v_es=0.0
				endif
		 		if (imp(i)>0.0) then
					v_es=v_es*(1-imp(i))
				end if

!****************************************************************************
!print*, 'groundwater recharge and interflow'

       			temp1=porosity(i)-residual(i)

!                    v_ss=fieldcap(i)*k_ss	  ===> v_ss: soil moisture

!				if (v_ss>residual(i)) then

 				if ((v_ss-v_es)>fieldcap(i)) then
					v_perco=conductivity(i)*((v_ss-v_es-residual(i))/temp1)**poreindex(i) !percolation
				else
					v_perco=0.0
				end if

				temp2=v_ss-v_es-v_perco-residual(i)
				if ((v_ss-v_es-v_perco)>fieldcap(i)) then
					v_ri=ki(i)*slope(i)*conductivity(i)*(temp2/temp1)**poreindex(i)  !interflow
				else
					v_ri=0.0
				end if



!****************************************************************************
!print*, 'groundwater reservoir'
155				continue
				v_rg=kg(i)*v_gt**1.0
				v_qg=v_rg*area_sub(i)/1000/dt/3600				
				v_eg=(v_pet-v_ei-v_ed-v_es)*v_gt/g_max
    			v_gt=v_gt+v_perco-v_rg-v_eg


!****************************************************************************
!print*, 'Water balance'
				v_ss=v_ss+v_infil-v_es-v_perco-v_ri
				rain(j)=rain(j)+v_rain*weight(i)
				if (k_snow>=0.0) then
					temp(j)=temp(j)+t_sub*weight(i)
				end if
				interc(j)=interc(j)+v_interc*weight(i)
				ss(j)=ss(j)+v_ss*weight(i)
				infil(j)=infil(j)+v_infil*weight(i)
				et(j)=et(j)+(v_ei+v_ed+v_es+v_eg)*weight(i)
				perco(j)=perco(j)+v_perco*weight(i)
				rs(j)=rs(j)+v_rs*weight(i)
				ri(j)=ri(j)+v_ri*weight(i)
				rg(j)=rg(j)+v_rg*weight(i)
				gt(j)=gt(j)+v_gt*weight(i)		


!****************************************************************************
!print*, 'flow routing'
				if (v_rs>0.0) then			!surface runoff
					do k=uh_min(i),uh_max(i)
						nt=k+j+1			!time step 
						if (nt>nr) then
							goto 160
						end if
						qs_sub(nt)=qs_sub(nt)+v_rs/1000.0*uh(i,k)*area_sub(i)/dt/3600.0
					end do
				end if

160				if (v_ri>0.0) then			!interflow
					do k=uh_min(i),uh_max(i)
						nt=k+j+1			!time step 
						if (nt>nr) then
							goto 165
						end if
						qi_sub(nt)=qi_sub(nt)+v_ri/1000.0*uh(i,k)*area_sub(i)/dt/3600.0
					end do
				end if	
												
165				do k=uhr_min(i),uhr_max(i)	!groundwater flow
					nt=k+j	
					if (nt>nr) then
						goto 170
					end if
					qg_sub(nt)=qg_sub(nt)+v_qg*uh_river(i,k)
				end do

170				if (lchoice==2) then						
					if (nq_sub>0) then		!give output of subwatershed flow 						
						do m=1,nq_sub
							if (i==no_sub(m)) then
								q_sub(m,j)=qs_sub(j)+qi_sub(j)+v_qg
							end if
						end do
					end if
					
					do k=uhr_min(i),uhr_max(i)	!river damping
           				nt=k+j								
						if (nt>nr) then
							goto 180
						end if
           				qsr_sub(nt)=qsr_sub(nt)+qs_sub(j)*uh_river(i,k)
           				qir_sub(nt)=qir_sub(nt)+qi_sub(j)*uh_river(i,k)
  					end do
180				end if

				if (lchoice==1) then			!summation of qs, qi, qg
					qs(j)=qs(j)+qs_sub(j)
					qi(j)=qi(j)+qi_sub(j)
					qg(j)=qg(j)+qg_sub(j)
				else
					qs(j)=qs(j)+qsr_sub(j)
					qi(j)=qi(j)+qir_sub(j)
					qg(j)=qg(j)+qg_sub(j)
				end if
			end do
		end do



!****************************************************************************
!print*, 'Model output preparation', TIME
	
		do i=1,nr
			if (k_snow>=0.0) then
				WRITE(7,200) year(i),month(i),day(i),hour(i),rain(i),qs(i), &
					qi(i),qg(i),qs(i)+qi(i)+qg(i),temp(i)
				WRITE(6,200) year(i),month(i),day(i),hour(i),rain(i),interc(i),ss(i),infil(i), &
		       		et(i),perco(i),rs(i),ri(i),rg(i),rs(i)+ri(i)+rg(i),gt(i),temp(i)
			else
				WRITE(7,200) year(i),month(i),day(i),hour(i),rain(i),qs(i), &
					qi(i),qg(i),qs(i)+qi(i)+qg(i)
				WRITE(6,200) year(i),month(i),day(i),hour(i),rain(i),interc(i),ss(i),infil(i),et(i),perco(i), &
		       		rs(i),ri(i),rg(i),rs(i)+ri(i)+rg(i),gt(i)
			end if
!Print*, 'nrows:	   ' ,i
		end do
200     format (4i8,25f10.3)
		close (6)
		close (7)
		if (lchoice==2 .and. nq_sub>0) then
			write(8,230) (no_sub(i),i=1,nq_sub)
			do i=1,nr
				WRITE(8,250) year(i),month(i),day(i),hour(i),(q_sub(j,i),j=1,nq_sub)
			end do
			close (8)
		end if
230		format("    year   month      day     hour",10000i8)
250		format(4i8,10000f10.3)		
300     return
 
 print*, ' The program successfully terminated'
!****************************************************************************

        end

!========================================================================!
        function capacity_i(nd0,c_max,c_min)
        parameter (pi=3.1415926535897932384626433832795)
            help0=(1.0+SIN(2.0*pi*(nd0-87.0)/365.0))**1.35
	        capacity_i=c_min+(c_max-c_min)*help0/2.55
        end
!========================================================================!
