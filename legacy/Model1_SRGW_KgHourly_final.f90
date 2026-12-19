        Program model1_version2
	! a new parameter added to adjust runoff coefficient over the basin
	!		WetSpa Extension, Semi-distributed model on small subcatchment scale
	!		input files
	!		from subdirectory ..\..\model\input\       
	!	1. P.txt, rainfall series
	!	2. Pet.txt, potential evapotranspiration series
	!	3. ModelParameters.txt, input lumped parameters
	!		from subdirectory ..\..\model\output\
	!	4. MeanSP.txt, mean parameters of each subwatershed
	!	5. uh_sub_h.txt, IUH to the watershed outlet from each subwatershed
	!	6. uh_sub_s.txt, IUH of each subwatershed
	!	7. uh_river.txt, IUH of main rivers
	!		from subdirectory ..\..\arcviewl\ascii\
	!	8. watershed.asc, definition of subwatershed
	!		output files (stored in the subdirectory ..\..\model\output\)
	!	1. Q_tot.txt, predicted watershed outflow hydrograph
	!	2. Q_sub.txt, predicted subwatershed outflow hydrograph
	!	3. Balace.txt, water balance for the simulation period


character (LEN=13) :: help
integer*4 today(3), now(3)

! ------------------------------------------------------------------------------------
      call idate (today)   ! today(1)=day, (2)=month, (3)=year
      call itime (now)     ! now(1)=hour, (2)=minute, (3)=second
! -------------------------------------------------------------------------------------

!****************************************************************************
open (1, FILE='..\..\model\output\meanSP.txt',STATUS='old')
open (2, FILE='..\..\model\input\p.txt',STATUS='old')
open (3, FILE='..\..\model\output\uh_sub_h.txt',STATUS='old')
open (4, FILE='..\..\arcview\ascii\watershed.asc',STATUS='old')
open (5, FILE='..\..\model\input\Input.txt',STATUS='old')
!****************************************************************************
nsubs=0			!number of subcatchment
do while (.true.)
	read(1,*,end=50) help
	nsubs = nsubs + 1
end do
50 nsubs = nsubs - 1
close (1)
!****************************************************************************
!print*, 'length of rainfall series from ..\..\model\input\p.txt'

nr=0	! nr=length of rainfall series
do while (.true.)
	read(2,*,end=60) help
	nr = nr + 1
end do
60 nr = nr - 1
close (2)
!****************************************************************************
!print*, 'maximum number of UH unit from ..\..\model\output\uh_sub_h.txt'

nu=0											
do while (.true.)
	read(3,*,end=70) help,max_uh
	nu=max(nu,max_uh)
end do
70		continue
close (3)
!****************************************************************************
!print*, 'reading cell size from ..\..\arcview\ascii\watershed.asc'

read (4,*) help, ncols								!number of columns
read (4,*) help, nrows								!number of rows
do i=1,2
	read (4,*) help
end do
read (4,*) help, nsize								!cell size
close (4)
!****************************************************************************
!print*, 'number of subwtersheds for discharge output'
do i=1,4
	read (5,*) help
end do
read (5,*) help,nq_sub					!number of subwtersheds for discharge output
close (5)
!****************************************************************************

do i=1,2
print*
end do
print*, '               Model simulation on small subcatchment scale'
print*, ' '
print*, '  * Last update: Oct. 2009, Modification on peak flow discharges by Ali Safari'
print*, '                Department of Hydrology and Hydraulic Engineering'
print*, '                Faculty of Engineering '
print*, '                Vrije Universiteit Brussel '
print*, '                Pleinlaan 2, 1050 Brussels, Belgium'
print*, '                Website: http://www.vub.ac.be/WetSpa/'
print*, '              ------------------------------------------------'
print*, ' '
print*, ' '

lchoice=1
if (nsubs>nn) then
	nn=nsubs
end if

call semimodel(nsubs,nr,nu,nsize,nq_sub,lchoice)

! ------------------------------------------------------------------------------------
       write ( *, 1000 )  today(2), today(1), today(3), now
 1000 format ( 'Program started: Date ', i2.2, '/', i2.2, '/', i4.4, '; time ',i2.2, ':', i2.2, ':', i2.2 )
     call idate (today)   ! today(1)=day, (2)=month, (3)=year
      call itime (now)     ! now(1)=hour, (2)=minute, (3)=second
      write ( *, 1001 )  today(2), today(1), today(3), now
 1001 format ( '& program ended: Date ', i2.2, '/', i2.2, '/', i4.4, '; time ',i2.2, ':', i2.2, ':', i2.2 )
! -------------------------------------------------------------------------------------
print*
print*
End program

!========================================================================!
        subroutine semimodel(nsubs,nr,nu,nsize,nq_sub,lchoice)
!		Semi-distributed model on small subcatchment scale
        real :: ki_sub								!interflow scaling factor
		real :: Tr									!Aquiufer Tr, which is K.H, where K is aquifer hydr. conduc. and H is aquifer depth
		real :: k_ss								!intial soil moisture vs field capacity
		real :: k_ep								!plant coefficient
		real :: g0									!initial groundwater storage
		real :: g_max								!maximum groundwater storage
		real :: k_snow,k_rain						!temperature and rainfall coefficient for snow melt
		real :: k_run								!rainfall intensity adjusting coefficient for runoff coefficient	 
		real :: p_max								!maximum rainfall intensity used for calculating runoff coefficient
		real :: T0									!temperature shreshold for calculating snowmelt
		real :: H_CR, Alpha,cp ! runoff coefficient adjuster
		real :: elevation(nsubs)		!mean elevation
		real :: runoff_co(nsubs),slope(nsubs)		!potential runoff coefficient and slope
		real :: conductivity(nsubs),porosity(nsubs)	!conductivity and porosity
		real :: fieldcap(nsubs),poreindex(nsubs)	!field capacity and pore distribution index
		real :: wilting(nsubs),residual(nsubs)		!wilting point and residual moisture
		real :: interc_max(nsubs),interc_min(nsubs)	!maximum and minimum interception capacity
		real :: depression(nsubs),rootdepth(nsubs)	!depression capacity and root depth
		real :: imp(nsubs),area_sub(nsubs)			!percentage of impervious area and subarea
		real :: MainStreamLength(nsubs)				!subbasin's Main Stream Length in meter (l) l: Length of subbasin's main stream channel
		real :: AquiferWidth						!subbasin's  Aquifer Width in meter (A/2.l)  l: Length, and A: subbasin area
		real :: EffectivePorosity(nsubs)			! EffectivePorosity = porosity - fieldcapsity
		real :: uh(nsubs,0:nu),uh_river(nsubs,0:nu)	!IUH of subwatershed and river
		real :: qs(nr),qi(nr),qg(nr)				!overland flow, interflow and groundwater flow
		real :: qs_sub(nr),qi_sub(nr),qg_sub(nr)	!qs, qi and qg of subwatershed
		real :: qsr_sub(nr),qir_sub(nr)				!qs and qi of main river
		real :: rain(nr),interc(nr),temp(nr),v_crain_dt(nr)		!watershed average rainfall, interception and temperature
		real :: ss(nr),infil(nr)					!watershed soil moisture and infiltration
		real :: et(nr),perco(nr)					!watershed evapotranspiration and percolation
		real :: rs(nr),ri(nr)						!watershed surface runoff and interflow
		real :: rg(nr),gt(nr)						!watershed groundwater flow and storage
		real :: q_sub(nq_sub,nr)					!discharge at subwatershed outlet
		real :: mon(12),nd(nr)						!month and date of the year
		real :: weight(nsubs)						!weight of each subwatershed
		real :: ki(nsubs),Alfa(nsubs)				!interflow factor and baseflow recession coefficient
		integer :: no_sub(nsubs)					!number of subwatersheds for discharge output
		integer :: uh_max(nsubs),uh_min(nsubs)		!start and end time of IUH
		integer :: uhr_max(nsubs),uhr_min(nsubs)	!start and end time of IUH river
		integer :: year(nr),month(nr),day(nr),hour(nr)
		real :: P_sub(nr,nsubs), PET_sub(nr,nsubs),Temp_sub(nr,nsubs)
		real :: VRS_sub(nr,nsubs)
		real :: VDS_sub (nr,nsubs)			!weight of rainfall and pet polygon
        real :: BB,k_pore
		real :: TotalFlow  !Soil Saturation adjuster, Saturation limit, and average basin runoff coefficient
		real :: K_run2
		character(len=10) help

 
        data (mon(i),i=1,12)/31,28,31,30,31,30,31,31,30,31,30,31/

!****************************************************************************
!print*, 'input global parameters '

        open (1,FILE='..\..\model\input\Input.txt',STATUS='old')
		read (1,*) 
		read (1,*) dt  !time interval in hour
		read (1,*) help
		read (1,*) ki_sub,Tr,k_ss,k_ep,g0,g_max,T0,k_snow,k_rain,k_run,p_max,H_CR,K_run2
		read (1,*) help, nq_sub						
		if (nq_sub>0) then
			read (1,*) (no_sub(i),i=1,nq_sub)
		end if
		close (1)
		k_run = max(1.0, k_run)
!****************************************************************************
!print*, 'input spatial parameters'

 open (2, FILE='..\..\model\output\MeanSP.txt',STATUS='old')
        area_watershed=0.0	!watershed area
		slope_tot=0.0										
		poros_tot=0.0										
		read (2,*) help
        do i=1,nsubs
			read (2,*) help,runoff_co(i),slope(i),conductivity(i),porosity(i),fieldcap(i),&
				poreindex(i),wilting(i),residual(i),interc_max(i),interc_min(i), &
				depression(i),rootdepth(i),imp(i),area_sub(i),elevation(i),MainStreamLength(i)
			area_sub(i)=max(real(nsize*nsize), area_sub(i)*1000000.0)
			fieldcap(i)=fieldcap(i)*rootdepth(i)*1000.0
			porosity(i)=porosity(i)*rootdepth(i)*1000.0
			depression(i)=max(0.01,depression(i))
			wilting(i)=wilting(i)*rootdepth(i)*1000.0
			residual(i)=residual(i)*rootdepth(i)*1000.0
			conductivity(i)=conductivity(i)*dt
			poros_tot=poros_tot+porosity(i)*area_sub(i)
			slope(i)=slope(i)/100.0
			slope_tot=slope_tot+slope(i)*area_sub(i)
	        area_watershed=area_watershed+area_sub(i)
			MainStreamLength(i)=MainStreamLength(i)
			EffectivePorosity(i) = (porosity(i) - fieldcap(i)) / 1000.0   ! in meter
		end do

!****************************************************************************
!print*, 'baseflow flow recession coefficient for each subcatchment'

		poros_tot=poros_tot/area_watershed !average porosity of the basin
		slope_tot=slope_tot/area_watershed !average slope of the basin in m/m
		do i=1,nsubs
			weight(i)=area_sub(i)/area_watershed
	    	ki(i)=ki_sub
			AquiferWidth = area_sub(i) / (2.0*MainStreamLength(i))   ! in m
			Alfa(i) = (9.869605 * Tr)/(4.0*EffectivePorosity(i) * (AquiferWidth**2.0))   ! baseflow recession coefficient
			Alfa(i) = Alfa(i) * dt/24.0   ! baseflow recession coefficient in 1/hour

!	        kg(i)=kg_tot*(slope(i)/slope_tot)**2.0   ! Liu 2004
!	        kg(i) = kg_tot * (slope(i) / slope_tot) * weight(i)   ! Based on the WetSpa manual
		end do
 close (2)

!****************************************************************************
!print*, ' input IUH'


        if (nq_sub==0) then
			print*, '                             Simulating outflow' 
			print*, '                                      at' 
			print*, '                                 basin outlet' 
			open (3, FILE='..\..\model\output\uh_sub_h.txt',STATUS='old')
        else
			print*, '                             Simulating outflow' 
			print*, '                                      at' 
			print*, '                         basin and subbasins outlets' 
			open (3, FILE='..\..\model\output\uh_sub_s.txt',STATUS='old')
	        open (8,FILE='..\..\model\output\Q_sub.txt')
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
do i=1,3
print*
end do
print*, '			        Please wait...'

!*****************************************************************
!calculate the date of the year
        open (1,FILE='..\..\model\input\p.txt',STATUS='old')
		read(1,*) help

		do i=1,nr	! nr=length of rainfall series
			read (1,*) year(i),month(i),day(i),hour(i)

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

!****************************************************************************
!print*, 'initialization................................'

        do i=1,nr	! nr=length of rainfall series
			rain(i)=0.0
			temp(i)=0.0
			interc(i)=0.0
            v_crain_dt(i)=0.0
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
  
        do i=1,3
		    print*, ' '
		end do

!****************************************************************************
!print*, 'model simulation'
        open (6,FILE='..\..\model\output\Balance.txt') 
        open (7,FILE='..\..\model\output\Q_tot.txt')
			if (k_snow>=0.0) then
				write (6,125)
			    write (7,135)
			else
				write (6,120)
				write (7,130)
			end if

120     format ("YYYY MM DD HH  Rainfall Interception SoilMoisture Infiltration Evapotrans." &
		&, "Percolation SurfaceRunoff InterFlow  GroundWater TotalRunoff GWStorage CumulativeExcessRainfall")
125     format ("YYYY MM DD HH  Rainfall Interception SoilMoisture Infiltration Evapotrans. " &
		&, "Percolation SurfaceRunoff InterFlow  GroundWater TotalRunoff GWStorage  T(°c)")
130     format ("YYYY MM DD HH  Rainfall SurfaceRunoff InterFlow  GW.Flow     TotalFlow")
135     format ("YYYY MM DD HH  Rainfall SurfaceRunoff InterFlow  GW.Flow     TotalFlow     T(°c)")

	open (666,FILE='..\..\model\output\Subbasin_P.txt',STATUS='old') 
	open (777,FILE='..\..\model\output\Subbasin_E.txt',STATUS='old') 
	read (666,*) help
	read (777,*) help
	If (k_snow >= 0.0) then
		open (888,FILE='..\..\model\output\Subbasin_T.txt',STATUS='old') 
	read (888,*) help
	End if
Do i=1,nr
		read (666,*) help,help,help,help,(P_sub(i,j),j=1,nsubs)
		read (777,*) help,help,help,help,(Pet_sub(i,j),j=1,nsubs)
		If (k_snow >= 0.0) then
			read (888,*) help,help,help,help,(Temp_sub(i,j),j=1,nsubs)
		End if
end do
	close (666)
	close (777)
	If (k_snow >= 0.0) then
		close (888)
	End if

Do i=1,nsubs
! description of state variables and their initial values  			
	v_ss=fieldcap(i)*k_ss	!soil moisture
	v_sint=0.0				!interception storage
	v_sdep=0.0				!depression storage
	v_gt=g0					!groundwater storage
	v_rain=0.0				!rainfall
	v_pet=0.0				!potential evapotranspiration
	v_netp=0.0				!net precipitation
	v_infil=0.0				!infiltration
	v_rs=0.0				!excess rainfall = surface runoff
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
		v_snow=0.0
	else if (month(1)==12) then
		v_snow=0.0
	else if (month(1)==1) then
		v_snow=0.0
	else if (month(1)==2) then
		v_snow=0.0
	else
		v_snow=0.0
	end if

	do j=1,nr
		VRS_sub(j,i) = 0.0
		VDS_sub (j,i) = 0.0
	end do

	do j=1,nr   ! nr=length of rainfall series  

		!****************************************************************************
		!precipitation and potential evapotranspiration for each subwatershed
		v_rain=P_sub(j,i)			!subwatershed rainfall 
		v_pet=Pet_sub(j,i)*k_ep		!subwatershed potential evapotranspiration
		!****************************************************************************
		! 'Snowmelt'
		if (k_snow < 0.0) then
			v_sm=0.0	!snowmelt mm
			goto 152
		else
			t_sub=Temp_sub(j,i)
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
			v_sm=min((k_snow*(t_sub-T0)*dt/24.0+k_rain*v_rain*(t_sub-T0)*dt/24.0),v_snow) !snowmelt mm
			v_snow=v_snow-v_sm
		end if
		!****************************************************************************
		! print*, ' interception'
152				if (v_rain > 0.0 .or. v_sint > 0.0) then
			c_max=interc_max(i)
			c_min=interc_min(i)
			nd0=nd(j)
			BB = 1.35    ! Liu 2004
			cap_i=capacity_i(nd0,c_max,c_min,BB)		!calculate interception capacity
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
		if (j > 1) then
			v_crain = Max(0.0, VRS_sub(j-1,i) - depression(i) * LOG(1.0 - min(0.9999, VDS_sub (j-1,i) / depression(i))))
		else
			v_crain = 0.0
		end if
		if (v_netp > 0.0) then
			cp = k_run + (1.0 - k_run) * ((v_rain + v_crain) / P_max) 
!			cp = k_run + (1.0 - k_run) * (v_rain / P_max) 
			Alpha = max(1.0, cp)
			if (v_crain >= H_CR) then
				v_run = 1.0 - EXP(0.0 - (v_rain / K_run2))
				! print*,v_run
			else
				v_run = imp(i) + (runoff_co(i) - imp(i)) * (v_ss / porosity(i)) ** Alpha	!v_run: actual runoff coefficient , v_ss: soil moisture
			end if
			if (v_ss > 0.9 * porosity(i)) then
				v_run = 1.0
			end if
			v_run = MIN(v_run, 1.0)
			v_rs = v_netp  * v_run    ! V_rs: excess rainfall
			v_infil = v_netp * (1.0 - v_run)
		else
			v_rs = 0.0
			v_infil = 0.0
		end if
		!****************************************************************************
		!print*, 'depression and overland flow'
		if (v_rs > 0.0) then
			if ((v_pet - v_ei) < v_sdep) then
				v_ed = v_pet - v_ei
			else
				v_ed = v_sdep
			end if
			v_crain = Max(0.0, v_rs - depression(i) * LOG(1.0 - min(0.9999, v_sdep / depression(i))))   ! Liu 2004
 			v_depre = v_rs * EXP(0.0 - v_crain / depression(i))      ! Liu 2004
			v_sdep1 = v_sdep
			v_sdep = MAX(0.0, v_sdep + v_depre - v_ed)
			if (v_sdep >= depression(i)) then
				v_depre = MAX(0.0, (depression(i) - v_sdep1))
				v_sdep = depression(i)
			end if
			v_rs = Max(0.0, v_rs - v_depre)
		else if (v_sdep > 0.0) then
			if ((v_pet - v_ei) < v_sdep) then
				v_ed = v_pet - v_ei
			else
				v_ed = v_sdep
			end if 
			v_run= runoff_co(i)*(v_ss/porosity(i))             !v_run=actual runoff coefficient       
			v_infil = max(0.0, (v_sdep - v_ed)*(1.0 - v_run))
			v_depre = 0.0
			v_sdep = MAX(0.0, v_sdep - v_ed - v_infil)
			v_rs = 0.0
		else
			v_ed = 0.0
			v_depre = 0.0
			v_sdep = 0.0
			v_rs = 0.0
		end if

!****************************************************************************
!print*, 'evapotranspiration from soil'
		if (v_ss > residual(i)) then
			if (v_ss < fieldcap(i)) then
				v_es = (v_pet - v_ei - v_ed) * ((v_ss - wilting(i)) / (fieldcap(i) - wilting(i)))
			else
				v_es = MAX(0.0, v_pet - v_ei - v_ed)
			end if
		else
			v_es = 0.0
		endif
		if (imp(i) > 0.0) then
			v_es = v_es * (1.0 - imp(i))
		end if

!****************************************************************************
!print*, 'groundwater recharge and interflow'

		k_pore = (2.0 + 3.0 * poreindex(i)) / poreindex(i) ! K_pore is the pore disconnectedness index as a function of pore size distribution index
       	temp1 = porosity(i) - residual(i)
 		if ((v_ss-v_es) > fieldcap(i)) then
			v_perco = conductivity(i) * ((v_ss - v_es - residual(i)) / temp1) ** k_pore			!percolation
		else
			v_perco = 0.0
		end if

		temp2 = v_ss - (v_es + v_perco + residual(i))
		if ((v_ss - v_es - v_perco) > fieldcap(i)) then
			v_ri = ki(i) * slope(i) * conductivity(i) * (temp2 / temp1) ** k_pore  !interflow
		else
			v_ri = 0.0
		end if
		
!****************************************************************************
!print*, 'groundwater reservoir'
155				continue
!		v_rg = kg(i) * v_gt ** 1.0
		v_rg=Alfa(i)*v_gt**1.0
		v_qg = v_rg * area_sub(i) / 1000.0 / dt / 3600.0				
		v_eg = (v_pet - v_ei - v_ed - v_es) * v_gt / g_max
    	v_gt = MAX(0.0, v_gt + v_perco - (v_rg + v_eg))


!****************************************************************************
!print*, 'Water balance'
		v_ss = MAX(0.0, v_ss + v_infil - v_es - v_perco - v_ri)
		rain(j) = rain(j) + v_rain * weight(i)
		if (k_snow >= 0.0) then
			temp(j) = temp(j) + t_sub * weight(i)
		end if
		interc(j) = interc(j) + v_interc * weight(i)
		ss(j) = ss(j) + v_ss * weight(i)
		infil(j) = infil(j) + v_infil * weight(i)
		et(j) = et(j) + (v_ei + v_ed + v_es + v_eg) * weight(i)
		perco(j) = perco(j) + v_perco * weight(i)
		rs(j) =rs(j) + v_rs * weight(i)
		ri(j) =ri(j) + v_ri * weight(i)
		rg(j) =rg(j) + v_rg * weight(i)
		gt(j) =gt(j) + v_gt * weight(i)
        v_crain_dt(j) = v_crain_dt(j) + v_crain * weight(i)		
!****************************************************************************
		VRS_sub(j,i) = v_rs
		VDS_sub (j,i) = v_sdep
!****************************************************************************
!print*, 'flow routing'
		if (v_rs>0.0) then			!surface runoff
			do k=uh_min(i),uh_max(i)
				nt=k+j+1			!time step 
				if (nt > nr) then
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

170				if (nq_sub>0) then						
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
            180  continue
			end if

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
			TotalFlow = (qs(i)+qi(i)+qg(i))
			if(TotalFlow < 0.001) then
				TotalFlow = 0.001
			else if (TotalFlow > 999999.0) then
				TotalFlow = 999999.0
			end if
			if (k_snow>=0.0) then
				WRITE(7,190) year(i),month(i),day(i),hour(i),rain(i),qs(i), &
					qi(i),qg(i),TotalFlow,temp(i)
				WRITE(6,200) year(i),month(i),day(i),hour(i),rain(i),interc(i),ss(i),infil(i), &
		       		et(i),perco(i),rs(i),ri(i),rg(i),rs(i)+ri(i)+rg(i),gt(i),temp(i)
			else
				WRITE(7,190) year(i),month(i),day(i),hour(i),rain(i),qs(i), &
					qi(i),qg(i),TotalFlow
				WRITE(6,200) year(i),month(i),day(i),hour(i),rain(i),interc(i),ss(i),infil(i),et(i),perco(i), &
		       		rs(i),ri(i),rg(i),rs(i)+ri(i)+rg(i),gt(i), v_crain_dt(i)
			end if
		end do
190     Format (I4,1X,I2,1X,I2,1X,I2,1X,F7.3,1X,F11.4,1X,F11.4,1X,F10.4,1X,F15.4,1X,F7.2)
200     Format (I4,1X,I2,1X,I2,1X,I2,1X,F7.3,1X,F10.4,1X,F13.3,1X,F12.4,1X,F11.4,1X,F11.4, &
		& 1X,F12.4,1X,F11.4,1X,F11.4,1X,F11.4,1X,F10.3,1X,F7.3,1X,F8.4)
		close (6)
		close (7)

		if (nq_sub>0) then
			write(8,230) (no_sub(i),i=1,nq_sub)
			do i=1,nr
				Q_tot = qs(i)+qi(i)+qg(i)
				WRITE(8,250) year(i),month(i),day(i),hour(i),(q_sub(j,i),j=1,nq_sub), Q_tot
			end do
			close (8)
		end if
230		format("YYYY MM DD HH",100000i12, "      TotalFlow(at basin outlet in m3/s)")
250		format(1i4,1x,1i2,1i2,1x,1i2,3x,100000f12.4)		
	    return
 
!****************************************************************************

        end

!========================================================================!
        function capacity_i(nd0,c_max,c_min,BB)
!        function capacity_i(nd0,c_max,c_min)
        parameter (pi=3.14159265)
			
!           help0=(1.0+SIN(2.0*pi*(nd0-87.0)/365.0))**1.35
!	        capacity_i=c_min+(c_max-c_min)*help0/2.55
            help0=(1.0+SIN(2.0*pi*(nd0-87.0)/365.0))**BB
	        capacity_i=c_min+(c_max-c_min)*help0/(2.0 ** BB)
        end
!========================================================================!
