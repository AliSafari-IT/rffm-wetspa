Program model2
!------------------------------------------------------------------------------------------
!------------------------------------------------------------------------------------------
Real				:: T1, T2
character(8)  		:: date,Time_call,Time_call_end
character(10) 		:: time,Date_call,Date_call_end
INTEGER				:: Len_CWD,Len_WetSpa,nRPT,nCell,ncols,nrows
INTEGER				:: start_time,end_time,current_time
CHARACTER(len=512) 	:: CWD,WetSpa_WrkDir,WatershedName
character(LEN=77) :: help_1, help_2			!help variables
CHARACTER(LEN=13) :: HELP1(6), HELP2(6), HELP	!HELP variables
!------------------------------------------------------------------------------------------
CALL CPU_TIME (T1)
Call System_Clock (start_time)
CALL GETCWD(CWD)
Len_CWD=Len(Trim(CWD))
Len_WetSpa=Len_CWD-13
WetSpa_WrkDir=CWD(1:Len_WetSpa)
nRPT=78
open (1,FILE='..\..\arcview\ascii\watershed.asc',STATUS='old')
read (1,*) help, ncols			!number of columns
read (1,*) help, nrows			!number of rows
do i=1,2
	read (1,*) help
end do
read (1,*) help, nsize		!cell size
close (1)

OPEN (10, FILE=Trim(WetSpa_WrkDir)//'\Model\Input\Simulation_Periods.txt',STATUS='old')
	READ (10,*) HELP,WatershedName
CLOSE (10)

WRITE (*,*) 	
WRITE (*,*) 	
WRITE (*,*) 	
Print *, Repeat(char(219), 78)
Print *
print*, '              WetSpa Model 2 simulation on grid scale'
print*, ' '
print*, '     Calculates outflow at basin outlet  (Cells --->Basin Outlet)'
Print *
Print *, Repeat(char(219), 78)
WRITE (*,*) 	

lchoice=1

CALL header(nrows,ncols,nsubs,ncell,np,ne,ntt,nr,nu,nq_sub,n1,n2,n3,n4,n5)	
if (nsubs>nn) then
	nn=nsubs
end if
n6=max(n1,n2,n3,n4,n5)
CALL fullmodel(nsubs,ncols,nrows,nsize,ncell,nr,nu,np,ne,ntt,nq_sub,lchoice,n1,n2,n3,n4,n5,n6,start_time)
100	continue
Print *
PRINT *
PRINT *
PRINT *, 'WetSpa-Fully Distributed Model Program terminated successfully!'
CALL CPU_TIME(T2)
If ((T2-T1)<60.001) THEN	
	WRITE(*, 10001) (T2-T1)
ELSEIF ((T2-T1)>60.001 .and. (T2-T1)<3600.01) THEN
	WRITE(*, 10002) (T2-T1)/60.0
ELSE
	WRITE(*, 10003) (T2-T1)/3600.0
ENDIF
10001	FORMAT('    Run-time:', F4.1," seconds.")
10002	FORMAT('    Run-time:', F5.2," minutes.")
10003	FORMAT('    Run-time:', F10.2," hours.")

CALL ModelRunTime(T1,T2,WetSpa_WrkDir,ModelCalls_nr,Date_call,Time_call,start_time)

PRINT*
Print *, Repeat(CHAR(220), 78)
PRINT*, CHAR(7)
PRINT *

End program
!------------------------------------------------------------------------------------------
!------------------------------------------------------------------------------------------
!------------------------------------------------------------------------------------------
subroutine header(nrows,ncols,nsubs,ncell,np,ne,ntt,nr,nu,nq_sub,n1,n2,n3,n4,n5)
!		read characteristic values
INTEGER :: no1(nrows,ncols),no2(nrows,ncols),no3(nrows,ncols),no4(5),no5(nrows,ncols)
CHARACTER(LEN=15) :: help
!------------------------------------------------------------------------------------------
!------------------------------------------------------------------------------------------
!------------------------------------------------------------------------------------------
open (1,FILE='..\..\arcview\ascii\watershed.asc',STATUS='old')
open (2,FILE='..\..\arcview\ascii\thiessen_p.asc',STATUS='old')
open (3,FILE='..\..\arcview\ascii\thiessen_e.asc',STATUS='old')
do i=1,6
		do j=1,3
			read (j,*) help
		end do
end do
nsubs=0												!number of subcatchment
np=0												!number of rainfall stations
ne=0												!number of evaporation stations
do i=1,nrows
read (1,*) (no1(i,j),j=1,ncols)
read (2,*) (no2(i,j),j=1,ncols)
read (3,*) (no3(i,j),j=1,ncols)
    do j=1,ncols
	nsubs=MAX(nsubs,no1(i,j))
	np=MAX(np,no2(i,j))
	ne=MAX(ne,no3(i,j))
    end do
end do
close (1)
close (2)
close (3)

open (1,FILE='..\..\model\input\p.txt',STATUS='old')
nr=0												!length of rainfall series	
do
	read (1,*,end=50) 
	nr=nr+1
end do
50	nr=nr-1
close (1)

open (1, FILE='..\..\model\output\uh_cell_h.txt',STATUS='old')
nu=0												!maximum length of IUH
ncell=0												!number of cells
do
	read (1,*,end=70) help,max_uh
	nu=max(nu,max_uh)
	ncell=ncell+1
end do
70	close (1)

open (1,FILE='..\..\model\input\input.txt',STATUS='old')
read (1,*) help
read (1,*) help								
read (1,*) help
read (1,*) help,help,help,help,help,help,help,k_snow
read (1,*) help, nq_sub						

if (k_snow>=0.0) then
	open (4,FILE='..\..\arcview\ascii\thiessen_t.asc',STATUS='old')
	do i=1,6
		read (4,*)
	end do
	ntt=0
	do i=1,nrows
		read (4,*) (no5(i,j),j=1,ncols)
		do j=1,ncols
			ntt=MAX(ntt,no5(i,j))
		end do
	end do
	close (4)
else
	ntt=0
end if
if (nq_sub>0) then
	read (1,*)
end if
do i=1,5
	read (1,*) help
	read (1,*) no4(i)
	if (no4(i)>0) then
		do j=1,no4(i)
			read (1,*) help
		enddo
	end if
enddo
n1=no4(1)+1
n2=no4(2)+1
n3=no4(3)+1
n4=no4(4)+1
n5=no4(5)+1
CLOSE (1)

RETURN
END
!--------------------------------------------------------------------------------------------------------
!--------------------------------------------------------------------------------------------------------
!--------------------------------------------------------------------------------------------------------
SUBROUTINE fullmodel(nsubs,ncols,nrows,nsize,ncell,nr,nu,np,ne,ntt,nq_sub,lchoice,n1,n2,n3,n4,n5,n6,start_time)
!       fully distributed model on grid scale
real :: ki,kg			!interflow scaling facter and baseflow recession coefficient
real :: k_ss,k_ep		!intial soil moisture vs field capacity and plant coefficient
real :: g0,g_max		!initial and maximum groundwater storage
real :: k_imp,kc,cg							!impervious percentage for urban areas
real :: k_snow,k_rain						!temperature and rainfall coefficient for snow melt
real :: k_run								!rainfall intensity adjusting coefficient for runoff coefficient	 
real :: p_max								!maximum rainfall intensity used for calculating runoff coefficient
real :: T0									!temperature shreshold for calculating snowmelt
real :: p(np,nr),pet(ne,nr),t(ntt,nr)								!rainfall and potential evapotranspiration
real :: elevation(nrows,ncols),eleva_t(ntt)				!cell elevation and elevation of temperature stations
real :: eleva_p(np),eleva_e(ne)			  			!elevation of precipitation and PET stations
real :: runoff_co(nrows,ncols),slope(nrows,ncols)		!potential runoff coefficient and slope
real :: conductivity(nrows,ncols),porosity(nrows,ncols)	!conductivity and porasity
real :: fieldcap(nrows,ncols),poreindex(nrows,ncols)	!field capacity and pore distribution index
real :: wilting(nrows,ncols),residual(nrows,ncols)		!wilting point and residual moisture
real :: interc_max(nrows,ncols),interc_min(nrows,ncols)	!maximum and minimum interception capacity
real :: depression(nrows,ncols),rootdepth(nrows,ncols)	!depression capacity and root depth
real :: s_int(nrows,ncols),s_dep(nrows,ncols)			!interception and depression storage
real :: uh(ncell,0:nu),uh_river(nsubs,0:nu)				!IUH of grid cell and river
real :: qs_cell(nr),qi_cell(nr)				!cell overland flow, interflow 
real :: qs(nr),qi(nr),qg(nr)				!overland flow, interflow and groundwater flow
real :: sm(nrows,ncols),v_eg(nsubs)			!soil moisture and GW evapotranspiration
real :: et(nrows,ncols),kg_sub(nsubs),slope_sub(nsubs)		!evapotranspiration	and subwatershed kg, slope
real :: rain_h(nr),interc_h(nr),temp(nr)	!watershed average rainfall, interception and temperature
real :: sm_h(nr),infil_h(nr)				!watershed soil moisture and infiltration
real :: et_h(nr),perco_h(nr)				!watershed evapotranspiration and percolation
real :: rs_h(nr),ri_h(nr)					!watershed surface runoff and interflow
real :: rg_h(nr),gt_h(nr),qg_s(nr,nsubs)	!watershed groundwater flow and storage
real :: snow(nrows,ncols)					!snow storage
real :: perco_s(nr,nsubs),gt_s(0:nr,nsubs)	!subwatershed percolation and storage
real :: qs_s(nr,nsubs),qi_s(nr,nsubs)		!subwatershed qs and qi
real :: pet_s(nr,nsubs),et_s(nr,nsubs)		!potential and actual subwatershed evapotranspiration
real :: out_rs(n1,nrows,ncols),out_ri(n2,nrows,ncols),out_rg(n3,nrows,ncols)
real :: out_sm(n4,nrows,ncols),out_et(n5,nrows,ncols)
real :: lapse_rate(3,12),progress,T1,T2,T3,T4,TimeLeft,Q_tot
Real :: Rate,Total_RunT

integer :: shed(nrows,ncols)				!subwatersheds 
integer :: cell_sub(nsubs)					!subwatershed cell account
integer :: no_sub(nsubs)					!number of subwatersheds for discharge output
integer :: uh_max(ncell),uh_min(ncell)		!start and end time of IUH
integer :: uhr_max(ncell),uhr_min(ncell)	!start and end time of IUH river
integer :: thiessen_p(nrows,ncols),thiessen_e(nrows,ncols),thiessen_t(nrows,ncols)
integer :: year(nr),month(nr),day(nr),hour(nr),mon(12),nd(nr)
integer :: output(5,n6,8),tt(5,n6,2),tt0,nsp(5),nsm(n4)		!numbers and time for spatial output	
integer :: mmm,timestep,runtime,chunks
INTEGER	:: start_time,end_time,current_time
INTEGER	:: Cr	! system_clock count rate
INTEGER	:: Cm	! system_clock count max

INTEGER 		:: np,ModelCalls_nr,TimePassed
INTEGER			:: Len_CWD,Len_WetSpa,nRPT,nCell
CHARACTER(len=512) 	:: CWD,WetSpa_WrkDir,MetaData_M2,Mean_Spatial_Parameters
CHARACTER(len=512) 	:: Mean_aerial_Precipitation,IUH_Cell_h
CHARACTER(LEN=13) :: HELP1(6),HELP2(6),HELP	!HELP variables
CHARACTER (LEN=10) :: HELP3
!CHARACTER :: name1*1				!file names for spatial OUTPUT
!CHARACTER :: name2*2			!file names for spatial OUTPUT
CHARACTER :: name3*3		!file names for spatial OUTPUT
CHARACTER :: name4*4	!file names for spatial OUTPUT
CHARACTER(len=*), PARAMETER :: fmt_huge='999999'
CHARACTER(len=10), ALLOCATABLE 	:: WGParName(:) 	!WetSpa Global Parameter names 
DOUBLE PRECISION, ALLOCATABLE	:: Pi,WetSpaGParVal(:),SUM_Sqrd_Residuals	!WetSpa Global Parameter Values 
CHARACTER (len=82)			 	:: WatershedName,Model_Execuables
CHARACTER(8)		:: DATE,Date_Value
CHARACTER(6)		:: TIME
CHARACTER(5)		:: ZONE
CHARACTER(4)		:: CHARACTER_Year
CHARACTER(2)		:: CHARACTER_Month,CHARACTER_Day

LOGICAL :: exist,IsThere
character name1(9)*1,name2(31)*2			!file names for spatial output

DATA (name1(i),i=1,9) /"1","2","3","4","5","6","7","8","9"/
DATA (name2(i),i=10,31) /"10","11","12","13","14","15",&
"16","17","18","19","20","21","22","23","24","25","26",&
"27","28","29","30","31"/
DATA (mon(i),i=1,12) /31,28,31,30,31,30,31,31,30,31,30,31/
! \\ =========== Fully Distributed Model on Grid Scale =========== //
!========================================================================!
!--------------------------------------------------------------------------------------------------------
!--------------------------------------------------------------------------------------------------------
!--------------------------------------------------------------------------------------------------------
CALL GETCWD(CWD)
Len_CWD=Len(Trim(CWD))
Len_WetSpa=Len_CWD-13
WetSpa_WrkDir=CWD(1:Len_WetSpa)
nRPT=78
CALL ModelCalls(ModelCalls_nr,WetSpa_WrkDir)

! Call Execute_Command_Line ("CLS")
OPEN (10, FILE=Trim(WetSpa_WrkDir)//'\Model\Input\Simulation_Periods.txt',STATUS='old')
	READ (10,*) HELP,WatershedName
CLOSE (10)
! cell area
AREA=REAL(nsize*nsize)
! input global parameters 
open (1,FILE='..\..\model\input\input.txt',STATUS='old')
read (1,*) help
read (1,*) dt											!time interval
read (1,*) help
read (1,*) ki,kg,k_ss,k_ep,g0,g_max,T0,k_snow,k_rain,k_run,p_max	!global parameters
read (1,*) help,nq_sub	
if (nq_sub>0) then
	read (1,*) (no_sub(i),i=1,nq_sub)
end if

!		input the date and hours for spatial output
do i=1,5
	read (1,*) help
	read (1,*) nsp(i)
	if (nsp(i)>0) then
		do j=1,nsp(i)
			read (1,*) (output(i,j,k), k=1,8)
			tt(i,j,1)=output(i,j,1)*1000000+output(i,j,2)*10000+output(i,j,3)*100+output(i,j,4)
			tt(i,j,2)=output(i,j,5)*1000000+output(i,j,6)*10000+output(i,j,7)*100+output(i,j,8)
		enddo
	end if
enddo
close (1)
!	input spatial parameters
open (10,FILE='..\..\arcview\ascii\runoff_co.asc',STATUS="old",action="read")
open (20,FILE='..\..\arcview\ascii\fieldcap.asc',STATUS="old",action="read")
open (30,FILE='..\..\arcview\ascii\porosity.asc',STATUS="old",action="read")
open (40,FILE='..\..\arcview\ascii\conductivity.asc',STATUS="old",action="read")
open (50,FILE='..\..\arcview\ascii\poreindex.asc',STATUS="old",action="read")
open (60,FILE='..\..\arcview\ascii\depression.asc',STATUS="old",action="read")
open (70,FILE='..\..\arcview\ascii\interc_max.asc',STATUS="old",action="read")
open (80,FILE='..\..\arcview\ascii\interc_min.asc',STATUS="old",action="read")
open (90,FILE='..\..\arcview\ascii\residual.asc',STATUS="old",action="read")
open (100,FILE='..\..\arcview\ascii\rootdepth.asc',STATUS="old",action="read")
open (110,FILE='..\..\arcview\ascii\slope.asc',STATUS="old",action="read")
open (120,FILE='..\..\arcview\ascii\wiltingpoint.asc',STATUS="old",action="read")
open (130,FILE='..\..\arcview\ascii\thiessen_p.asc',STATUS="old",action="read")
open (140,FILE='..\..\arcview\ascii\thiessen_e.asc',STATUS="old",action="read")
open (150,FILE='..\..\arcview\ascii\watershed.asc',STATUS="old",action="read")
open (160,FILE='..\..\arcview\ascii\elevation.asc',STATUS="old",action="read")

do i=1,nsubs
	cell_sub(i)=0.0
	slope_sub(i)=0.0
end do
slope_tot=0.0
k_imp=1.0
do i=10,160,10
    do j=1,6
    	read (i,*) help1(j), help2(j)
    end do
enddo
WRITE (*,*) 	
Print *
print*, ' Loading input spatial parameters ...'
print*, ' '
WRITE (*,*) 	
mmm=0
If (nrows>5000) timestep=int(real(nrows)/200)
If (nrows>2500) timestep=int(real(nrows)/100)
If (nrows>1000) timestep=int(real(nrows)/80)
If (nrows>750) timestep=int(real(nrows)/60)
If (nrows>500) timestep=int(real(nrows)/50)
If (nrows>300) timestep=int(real(nrows)/40)
If (nrows>150) timestep=int(real(nrows)/30)
If (nrows<100) timestep=int(real(nrows)/20)
chunks=0
do m=1,nrows
	if (m>mmm) then
		mmm=mmm+timestep
		chunks=chunks+1
	endif
enddo
print*, ' '
write (*,'(28x,a)') "% Progress      NRows"
write (*,'(26x,a)') Repeat(char(219), 28)

mmm=0
runtime=0
do i=1,nrows
	if (i>mmm) then
		mmm=mmm+timestep
		runtime=runtime+1
		progress=(real(runtime)/real(chunks))*100.0
		write(*,'(26x,a1,2x,i6,4x,a1,3x,i6,4x,a1)') Char(219),int(progress),Char(219),i,Char(219)
	endif
	read (10,*) (runoff_co(i,j),j=1,ncols)
	read (20,*) (fieldcap(i,j),j=1,ncols)
	read (30,*) (porosity(i,j),j=1,ncols)
	read (40,*) (conductivity(i,j),j=1,ncols)
	read (50,*) (poreindex(i,j),j=1,ncols)
	read (60,*) (depression(i,j),j=1,ncols)
	read (70,*) (interc_max(i,j),j=1,ncols)
	read (80,*) (interc_min(i,j),j=1,ncols)
	read (90,*) (residual(i,j),j=1,ncols)
	read (100,*) (rootdepth(i,j),j=1,ncols)
	read (110,*) (slope(i,j),j=1,ncols)
	read (120,*) (wilting(i,j),j=1,ncols)
	read (130,*) (thiessen_p(i,j),j=1,ncols)
	read (140,*) (thiessen_e(i,j),j=1,ncols)
	read (150,*) (shed(i,j),j=1,ncols)
	read (160,*) (elevation(i,j),j=1,ncols)
	 do j=1,ncols
		if (runoff_co(i,j)>0.0 .and. depression(i,j)<0.1) then
			k_imp=min(k_imp, runoff_co(i,j))
			kc=conductivity(i,j)
		end if
		if (shed(i,j)>0 .and. rootdepth(i,j)>0 .and.runoff_co(i,j)>0) then
			fieldcap(i,j)=fieldcap(i,j)*rootdepth(i,j)*1000.0
			porosity(i,j)=porosity(i,j)*rootdepth(i,j)*1000.0
			wilting(i,j)=wilting(i,j)*rootdepth(i,j)*1000.0
			residual(i,j)=residual(i,j)*rootdepth(i,j)*1000.0
			conductivity(i,j)=conductivity(i,j)*dt
			slope(i,j)=slope(i,j)/100.0
			slope_tot=slope_tot+slope(i,j)
			slope_sub(shed(i,j))=slope_sub(shed(i,j))+slope(i,j)
			cell_sub(shed(i,j))=cell_sub(shed(i,j))+1			!subwatershed cell account
		end if
	end do
end do
write (*,'(26x,a)') Repeat(char(219), 28)
WRITE (*,*) 	
WRITE (*,*)
WRITE (*,*) Repeat(char(220), 78)
WRITE (*,*)
WRITE (*,*)
WRITE (*,*) " WetSpa Model 2 for calculating outflow at basin outlet on grid scale ..."
WRITE (*,*)
do k = 1,9
	WRITE (*,*) Repeat(char(219), k)
enddo
WRITE (*,'(1x,a,10x,a)') Repeat(char(219), 10), " WetSpa Model 2 simulation begins..."
do k = 10,1,-1
	WRITE (*,*) Repeat(char(219), k)
enddo
WRITE (*,*)
WRITE (*,*)
slope_tot=slope_tot/ncell

do k=1,nsubs
	slope_sub(k)=slope_sub(k)/cell_sub(k)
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

if (k_snow>=0.0) then
	open (170,FILE='..\..\arcview\ascii\thiessen_t.asc',STATUS='old')
	do i=1,6
		read (170,*) help
	end do

	do i=1,nrows
		read (170,*) (thiessen_t(i,j),j=1,ncols)
	end do
	close (170)
end if
do i=10,160,10
	close (i)
enddo

!	input IUH
if (lchoice==1) then
	open (3, FILE='..\..\model\output\uh_cell_h.txt',STATUS='old')
else
	open (3, FILE='..\..\model\output\uh_cell_s.txt',STATUS='old')
	if (nq_sub>0) then
		open (8,FILE='..\..\model\output\q_sub.txt')
		write(8,80) (no_sub(i),i=1,nq_sub)
	end if
80	format("    year   month      day     hour",10000i8)
end if
do i=1,ncell
	read (3,*) uh_min(i),uh_max(i),(uh(i,j),j=uh_min(i),uh_max(i))
	end do
close (3)
open (4, FILE='..\..\model\output\uh_river.txt',STATUS='old')
do i=1,nsubs
	read (4,*) uhr_min(i),uhr_max(i),(uh_river(i,j),j=uhr_min(i),uhr_max(i))
end do
close (4)
!	input rainfall and potential evapotranspiration data
open (1,FILE='..\..\model\input\p.txt',STATUS='old')
open (2,FILE='..\..\model\input\pet.txt',STATUS='old')
read (1,*) 
read (2,*)
if (k_snow >= 0.0) then
	open (3,FILE='..\..\model\input\t.txt',STATUS='old')
	read (3,*)
end if
do i=1,nr
	read (1,*) year(i),month(i),day(i),hour(i),(p(j,i),j=1,np)
	read (2,*) help,help,help,help,(pet(j,i),j=1,ne)
	if (k_snow>=0.0) then
		read (3,*) help,help,help,help,(t(j,i), j=1,ntt)
	end if

!		calculate the date of the year
	if (i>1 .and. year(i)==year(i-1)) then
		GOTO 110
	end if
	nxx=1900
	do ny=1900,year(i)
		if (ny==nxx+4) then
			nxx=ny
		end if
	end do
	if (year(i)==nxx) then								!test the date in February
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
!       initialization
do i=1,nrows
	do j=1,ncols
		do k=1,n1
			out_rs(k,i,j)=0.0
		end do
		do k=1,n2
			out_ri(k,i,j)=0.0
		end do
		do k=1,n3
			out_rg(k,i,j)=0.0
		end do
		do k=1,n4
			out_sm(k,i,j)=0.0
		end do
		do k=1,n5
			out_et(k,i,j)=0.0
		end do
		s_int(i,j)=0.0			!initial interception storage
		s_dep(i,j)=0.0			!initial depression storage
	end do
end do
if (k_ss<0.0) then
	open (16,FILE='..\..\arcview\ascii\moisture.asc',STATUS='old')
    do j=1,6
	read (16,*) help1(j), help2(j)
    end do
	do i=1,nrows
		read (16,*) (sm(i,j),j=1,ncols)
		do j=1,ncols
			if (porosity(i,j)>0.0) then
				sm(i,j)=sm(i,j)*porosity(i,j)		!initial soil moisture
			end if
		end do
	end do
	close (16)
else
	do i=1,nrows
		do j=1,ncols
			if (fieldcap(i,j)>0.0) then
				sm(i,j)=fieldcap(i,j)*k_ss		!initial soil moisture
			end if
		end do
	end do
end if
do i=1,nr
	rain_h(i)=0.0
	temp(i)=0.0
	interc_h(i)=0.0
	infil_h(i)=0.0
	et_h(i)=0.0 
	perco_h(i)=0.0
	rs_h(i)=0.0
	ri_h(i)=0.0
	rg_h(i)=0.0
	gt_h(i)=0.0
	qs(i)=0.0
	qi(i)=0.0
	qg(i)=0.0
	sm_h(i)=0.0

	do j=1,nsubs
		perco_s(i,j)=0.0
		pet_s(i,j)=0.0
		et_s(i,j)=0.0
		qs_s(i,j)=0.0
		qi_s(i,j)=0.0
	end do
end do
do i=1,nsubs
	kg_sub(i)=kg*slope_sub(i)/slope_tot			!baseflow flow recession coefficient
	!   kg_sub(i)=kg*(slope_sub(i)/slope_tot)**0.5		!non-linear
	v_eg(i)=0.0
	gt_s(0,i)=g0
end do
do i=1,n4
	nsm(i)=0
end do
do m=1,nrows
	do n=1,ncols
		if (month(1)==11) then
			snow(m,n)=15.0
		else if (month(1)==12) then
			snow(m,n)=25.0
		else if (month(1)==1) then
			snow(m,n)=35.0
		else if (month(1)==2) then
			snow(m,n)=45.0
		else
			snow(m,n)=0.0
		end if
	end do
end do
!       model simulation

open (3,FILE='..\..\model\output\balance.txt')
open (4,FILE='..\..\model\output\q_tot.txt')
if (k_snow>=0.0) then
	write (3,125)
	write (4,135)
else
	write (3,120)
	write (4,130)
end if
120     format ('    year   month      day     hour   rain      inte     s_mo       infi      evap      perc      RS        RI        RG        R        GT')
125     format ('    year   month      day     hour   rain      inte     s_mo       infi      evap      perc      RS        RI        RG        R        GT        temp')
130     format ('    year   month      day     hour   rain       Qs        Qi       Qg         Q')
135     format ('    year   month      day     hour   rain       Qs        Qi       Qg         Q        temp')


nunit=0		!cell unit
mmm=Max(timestep,30)
runtime=0
write (*,'(11x,a)') "% Accomplished!      NRows         Cell#            Elapsed-time"
write (*,'(10x,a)') Repeat(char(219), 45)
do m=1,nrows
	if (m>mmm) then
		! initialize the system clock
		Call System_Clock(current_time)
		Call System_Clock(count_rate=Cr)
		Call System_Clock(count_max=Cm)
		Rate = real (Cr)
		Total_RunT=(current_time-start_time)/Rate
		mmm=mmm+timestep
		runtime=runtime+1
		progress=(real(runtime)/real(chunks))*100.0
		If ((Total_RunT)<60.001) write(*,'(10x,a1,4x,i6,6x,a1,3x,i6,4x,a1,3x,i6,3x,a1,1x,a3,1x,1f9.2,a9)') Char(219),int(progress),Char(219),m,Char(219),nunit,Char(219),"-->",Total_RunT," seconds."
		If ((Total_RunT)>60.001 .and. (Total_RunT)<3600.01) write(*,'(10x,a1,4x,i6,6x,a1,3x,i6,4x,a1,3x,i6,3x,a1,1x,a3,1x,1f9.2,a9)') Char(219),int(progress),Char(219),m,Char(219),nunit,Char(219),"-->",Total_RunT/60.0," minutes."
		If ((Total_RunT)>3600.01) write(*,'(10x,a1,4x,i6,6x,a1,3x,i6,4x,a1,3x,i6,3x,a1,1x,a3,1x,1f9.2,a7)') Char(219),int(progress),Char(219),m,Char(219),nunit,Char(219),"-->",Total_RunT/3600.0," hours."
	endif
	do n=1,ncols
!		If (n==1) Print*, "TEST: Nr of rows= ", m
		if (shed(m,n)<0 .or. runoff_co(m,n)<0.0 .or. thiessen_p(m,n)<0.0 .or. &
		slope(m,n)<0.0 .or. porosity(m,n)<0.0 .or. rootdepth(m,n)<0.0) then
			goto 200
		end if
		nunit=nunit+1								!cell unit
		do j=1,nr
			qs_cell(j)=0.0
			qi_cell(j)=0.0
		end do
		do i=1,nr
			tt0=year(i)*1000000+month(i)*10000+day(i)*100+hour(i)
!		Precipitation and PET for each grid cell
			if (lapse==1) then
				v_rain=p(thiessen_p(m,n),i)
				v_pet=k_ep*(pet(thiessen_e(m,n),i))
			else
				v_rain=p(thiessen_p(m,n),i)
				v_pet=pet(thiessen_e(m,n),i)*k_ep
			end if
!		snowmelt
			if (k_snow<0.0) then
				v_sm=0.0
				goto 152
			else
				t_cell=t(thiessen_t(m,n),i)
			end if
			if (t_cell<=T0) then
				v_sm=0.0
				snow(m,n)=snow(m,n)+v_rain		
				v_ei=0.0
				v_interc=0.0
				s_int(m,n)=0.0		
				v_netp=0.0
				v_rs=0.0
				v_infil=0.0
				v_ed=0.0
				v_depre=0.0
				s_dep(m,n)=0.0	
				v_es=0.0
				v_ri=0.0
				v_perco=0.0
				goto 180

			else if (snow(m,n)<=0.0) then
				v_sm=0.0
				goto 152 
			else
				v_sm=min((k_snow*(t_cell-T0)*dt/24+k_rain*v_rain*(t_cell-T0)*dt/24),snow(m,n))
				snow(m,n)=snow(m,n)-v_sm
			end if
	!       interception
	152		if (v_rain>0.0 .or. s_int(m,n)>0.0) then
				c_max=interc_max(m,n)
				c_min=interc_min(m,n)
				nd0=nd(i)
				cap_i=capacity_i(nd0,c_max,c_min)		!calculate interception capacity
				if (v_pet<s_int(m,n)) then
					v_ei=v_pet				!evaporation from interception storage						
				else
					v_ei=s_int(m,n)
				end if
				if (v_rain<=(cap_i-s_int(m,n))) then
					v_interc=v_rain				!interception
				else
					v_interc=max(0.0,cap_i-s_int(m,n))
				end if
				s_int(m,n)=MAX(0.0,s_int(m,n)+v_interc-v_ei)	!interception storage
				v_netp=v_rain-v_interc				!net rainfall to the ground
			else
				v_ei=0.0
				v_interc=0.0
				s_int(m,n)=0.0
				v_netp=0.0
			end if
	!		rainfall excess and infiltration
			v_netp=v_netp+v_sm			!!!!!!!!!!!!!!!!!!!!!!!!!!!!

			if (v_netp>0.0) then
				if (v_netp>=p_max) then
					cp=1.0
				else
					cp=k_run-(k_run-1.0)*v_rain/p_max
				end if

				if (runoff_co(m,n)>0.99) then
					v_run=1.0
				else if (interc_max(m,n)<0.0001) then
					v_run=k_imp+(runoff_co(m,n)-k_imp)*(sm(m,n)/porosity(m,n))**cp    
				else 	
					v_run=runoff_co(m,n)*(sm(m,n)/porosity(m,n))**cp    
				end if   
				v_rs=v_netp*v_run				!rainfall excess
				v_infil=v_netp*(1-v_run)			!infiltration
				if (sm(m,n)>0.9*porosity(m,n)) then		!for saturation overland flow
					v_rs=v_netp
					v_infil=0.0
				end if
			else
				v_rs=0.0
				v_infil=0.0
			end if
	!   depression and overland flow
			if (v_rs>0.0 .and. depression(m,n)>0.0) then
				if ((v_pet-v_ei)<s_dep(m,n)) then
					v_ed=v_pet-v_ei			!evaporation from depression storage
				else
					v_ed=s_dep(m,n)
				end if
				s_dep1=s_dep(m,n)
				v_crain=v_rs-depression(m,n)*LOG(1.0-s_dep(m,n)/depression(m,n))
				v_depre=v_rs*EXP(0.0-v_crain/depression(m,n))	!depression
				s_dep(m,n)=MAX(0.0,s_dep(m,n)+v_depre-v_ed)	!depression storage
				if (s_dep(m,n)>=depression(m,n)) then
					v_depre=depression(m,n)-s_dep1
					s_dep(m,n)=depression(m,n)
				end if
				v_rs=v_rs-v_depre				!overland flow
			else if (s_dep(m,n)>0.0) then
				if ((v_pet-v_ei)<s_dep(m,n)) then
					v_ed=v_pet-v_ei
				else
					v_ed=s_dep(m,n)
				end if
				v_run=runoff_co(m,n)*sm(m,n)/porosity(m,n)		       
				v_infil=max(0.0,(s_dep(m,n)-v_ed)*(1-v_run))	!infiltration
				v_depre=0.0
				s_dep(m,n)=s_dep(m,n)-v_ed-v_infil
				v_rs=0.0
			else
				v_ed=0.0
				v_depre=0.0
				s_dep(m,n)=0.0
				v_rs=0.0
			end if
!			evapotranspiration from soil
			if (sm(m,n)>residual(m,n)) then
				if (sm(m,n)<fieldcap(m,n)) then
					v_es=(v_pet-v_ei-v_ed)*((sm(m,n)-wilting(m,n))/(fieldcap(m,n)-wilting(m,n)))
				else
					v_es=max(0.0,v_pet-v_ei-v_ed)
				end if
			else
				v_es=0.0
			endif
			if (interc_max(m,n)<0.01) then
				v_es=v_es*0.3	!for urban areas				
			end if
!			groundwater recharge and interflow
			temp1=porosity(m,n)-v_es-residual(m,n)
			if ((sm(m,n)-v_es)>fieldcap(m,n)) then	!percolation
				v_perco=conductivity(m,n)*((sm(m,n)-v_es-residual(m,n))/temp1)**poreindex(m,n) 
			else
				v_perco=0.0
			end if

			temp2=sm(m,n)-v_es-v_perco-residual(m,n)
			if ((sm(m,n)-v_es-v_perco)>fieldcap(m,n)) then	!interflow
				v_ri=ki*slope(m,n)*conductivity(m,n)*(temp2/temp1)**poreindex(m,n)  
			else
				v_ri=0.0
			end if

!			flow routing
			if (v_rs>0.0) then						
				do k=uh_min(nunit),uh_max(nunit)
					nt=k+i+1		!time step 
					if (nt>nr) then
						goto 160
					end if
					qs_cell(nt)=qs_cell(nt)+v_rs/1000.0*uh(nunit,k)*area/dt/3600.0
				end do
			end if
160			if (v_ri>0.0) then
				do k=uh_min(nunit),uh_max(nunit)
					nt=k+i+1		!time step 
					if (nt>nr) then
						goto 180
					end if
					qi_cell(nt)=qi_cell(nt)+v_ri/1000.0*uh(nunit,k)*area/dt/3600.0
				end do
			end if									
			if (lchoice==1) then	
				qs(i)=qs(i)+qs_cell(i)		!summation of qs_cell	
				qi(i)=qi(i)+qi_cell(i)		!summation of qi_cell
			else
				qs_s(i,shed(m,n))=qs_s(i,shed(m,n))+qs_cell(i)
				qi_s(i,shed(m,n))=qi_s(i,shed(m,n))+qi_cell(i)
			end if
!			water balance
180			sm(m,n)=sm(m,n)+v_infil-v_es-v_perco-v_ri
			rain_h(i)=rain_h(i)+v_rain/ncell
			if (k_snow>=0.0) then
				temp(i)=temp(i)+t_cell/ncell
			end if
			interc_h(i)=interc_h(i)+v_interc/ncell
			sm_h(i)=sm_h(i)+sm(m,n)/ncell
			infil_h(i)=infil_h(i)+v_infil/ncell
			et_h(i)=et_h(i)+(v_ei+v_ed+v_es)/ncell
			rs_h(i)=rs_h(i)+v_rs/ncell
			ri_h(i)=ri_h(i)+v_ri/ncell
			perco_s(i,shed(m,n))=perco_s(i,shed(m,n))+v_perco/cell_sub(shed(m,n))
			pet_s(i,shed(m,n))=pet_s(i,shed(m,n))+v_pet/cell_sub(shed(m,n))
			et_s(i,shed(m,n))=et_s(i,shed(m,n))+(v_ei+v_ed+v_es)/cell_sub(shed(m,n))
			et(m,n)=v_ei+v_ed+v_es
!			Spatial output calculation
			if (nsp(1)>0) then
				do k=1,nsp(1)
					if (tt0>=tt(1,k,1) .and. tt0<=tt(1,k,2)) then
						out_rs(k,m,n)=out_rs(k,m,n)+v_rs
					end if
				end do
			end if
			if (nsp(2)>0) then
				do k=1,nsp(2)
					if (tt0>=tt(2,k,1) .and. tt0<=tt(2,k,2)) then
						out_ri(k,m,n)=out_ri(k,m,n)+v_ri
					end if
				end do
			end if
			if (nsp(3)>0) then
				do k=1,nsp(3)
					if (tt0>=tt(3,k,1) .and. tt0<=tt(3,k,2)) then
						out_rg(k,m,n)=out_rg(k,m,n)+v_perco
					end if
				end do
			end if
			if (nsp(4)>0) then
				do k=1,nsp(4)
					if (tt0>=tt(4,k,1) .and. tt0<=tt(4,k,2)) then
						out_sm(k,m,n)=out_sm(k,m,n)+sm(m,n)
						if (nunit==1) then
							nsm(k)=nsm(k)+1
						end if
					end if
				end do
			end if
			if (nsp(5)>0) then
				do k=1,nsp(5)
					if (tt0>=tt(5,k,1) .and. tt0<=tt(5,k,2)) then
						out_et(k,m,n)=out_et(k,m,n)+et(m,n)
					end if
				end do
			end if
		end do
200		continue
	end do
!If (m>50) Goto 136
end do
write (*,'(10x,a)') Repeat(char(219), 45)
Print *
Print *, Repeat(CHAR(220), 78)
!136 Print *, 'Test ................ 1'
Print *
!	integration
do i=1,nr
!	groundwater reservoir
	nriver=0													!number of channels
	v_egmin=0.0
	do j=1,nsubs
		nriver=nriver+1
!		v_rg=kg_sub(j)*gt_s(i-1,j)**2.0							!non-linear
		v_rg=kg_sub(j)*gt_s(i-1,j)
		qg_s(i,j)=v_rg*cell_sub(j)*area/1000/dt/3600			
		v_eg(j)=(pet_s(i,j)-et_s(i,j))*gt_s(i-1,j)/g_max
		gt_s(i,j)=gt_s(i-1,j)+perco_s(i,j)-v_rg-v_eg(j)
		perco_h(i)=perco_h(i)+perco_s(i,j)*cell_sub(j)/ncell
		rg_h(i)=rg_h(i)+v_rg*cell_sub(j)/ncell
		gt_h(i)=gt_h(i)+gt_s(i,j)*cell_sub(j)/ncell
		if (v_eg(j)>0.0) then										!total evapotranspiration
			et_h(i)=et_h(i)+v_eg(j)*cell_sub(j)/ncell
			v_egmin=max(v_egmin,v_eg(j))
		end if
		do k=uhr_min(nriver),uhr_max(nriver)						!baseflow routing
			nt=k+i	
			if (nt>nr) then
				goto 210
			end if
			qg(nt)=qg(nt)+qg_s(i,j)*uh_river(nriver,k)
		end do
!		discharge at subwatershed outlet
210		if (lchoice==2) then						
			if (nq_sub>0) then												
				do m=1,nq_sub
					if (j==no_sub(m)) then
						qs_s(i,m)=qs_s(i,m)+qi_s(i,m)+qg_s(i,m)
					end if
				end do
			end if	
!		outflow at watershed outlet
			do k=uhr_min(nriver),uhr_max(nriver)			!river damping
				nt=k+i
				if (nt>nr) then
					goto 220
				end if
				qs(nt)=qs(nt)+qs_s(i,j)*uh_river(nriver,k)
				qi(nt)=qi(nt)+qi_s(i,j)*uh_river(nriver,k)
				end do
			end if
220			continue
		end do
		if (nsp(5)>0 .and.v_egmin>0.0) then	 
			do k=1,nsp(5)
				do m=1,nrows
					do n=1,ncols
						if (shed(m,n)>0 .and. tt0>=tt(5,k,1) .and. tt0<=tt(5,k,2)) then
							out_et(k,m,n)=out_et(k,m,n)+v_eg(shed(m,n))
						end if
					end do
				end do
			end do
		end if
!		discharge and water balane output
		if (k_snow>=0.0) then
			WRITE(4,300) year(i),month(i),day(i),hour(i),rain_h(i),qs(i), &
				qi(i),qg(i),qs(i)+qi(i)+qg(i),temp(i)
			WRITE(3,300) year(i),month(i),day(i),hour(i),rain_h(i),interc_h(i),sm_h(i),infil_h(i), &
			et_h(i),perco_h(i),rs_h(i),ri_h(i),rg_h(i),rs_h(i)+ri_h(i)+rg_h(i),gt_h(i),temp(i)
		else
			WRITE(4,300) year(i),month(i),day(i),hour(i),rain_h(i),qs(i), &
				qi(i),qg(i),qs(i)+qi(i)+qg(i)
			WRITE(3,300) year(i),month(i),day(i),hour(i),rain_h(i),interc_h(i),sm_h(i),infil_h(i), &
			et_h(i),perco_h(i),rs_h(i),ri_h(i),rg_h(i),rs_h(i)+ri_h(i)+rg_h(i),gt_h(i)
		end if
300			format (4i8,25f11.4)

		if (lchoice==2 .and. nq_sub>0) then
			WRITE(8,350) year(i),month(i),day(i),hour(i),(qs_s(i,j),j=1,nq_sub)
		end if
350			format(4i8,100f11.4)	
	end do
!       Spatial output 
	if (nsp(1)>0) then
		do k=1,nsp(1)
			if (k<10) then		 
				open (5,FILE='..\..\model\output\runoff'//name1(k)//'.asc')
			else
				open (5,FILE='..\..\model\output\runoff'//name2(k)//'.asc')
			end if
			do j=1,5
				write (5,*) help1(j),help2(j)
			enddo
			write (5,*) help1(6),"-1.0"
			do m=1,nrows
				do n=1,ncols
					if (shed(m,n)<0.0 .or. out_rs(k,m,n)<0.0) then
						out_rs(k,m,n)=-1.0
					end if
				end do
				write (5,230) (out_rs(k,m,n), n=1,ncols) 
			end do
			close(5)
		end do
	end if
230	format (1000f10.2)
	if (nsp(2)>0) then
		do k=1,nsp(2)
			if (k<10) then		 
				open (5,FILE='..\..\model\output\interflow'//name1(k)//'.asc')
			else
				open (5,FILE='..\..\model\output\interflow'//name2(k)//'.asc')
			end if
			do j=1,5
				write (5,*) help1(j),help2(j)
			enddo
			write (5,*) help1(6),"-1.0"
			do m=1,nrows
				do n=1,ncols
					if (shed(m,n)<0.0 .or. out_ri(k,m,n)<0.0) then
						out_ri(k,m,n)=-1.0
					end if
				end do
				write (5,230) (out_ri(k,m,n), n=1,ncols) 
			end do
			close(5)
		end do
	end if
	if (nsp(3)>0) then
		do k=1,nsp(3)
			if (k<10) then		 
				open (5,FILE='..\..\model\output\recharge'//name1(k)//'.asc')
			else
				open (5,FILE='..\..\model\output\recharge'//name2(k)//'.asc')
			end if
			do j=1,5
				write (5,*) help1(j),help2(j)
			enddo
			write (5,*) help1(6),"-1.0"
			do m=1,nrows
				do n=1,ncols
					if (shed(m,n)<0.0 .or. out_rg(k,m,n)<0.0) then
						out_rg(k,m,n)=-1.0
					end if
				end do
				write (5,230) (out_rg(k,m,n), n=1,ncols) 
			end do
			close(5)
		end do
	end if
	if (nsp(4)>0) then
		do k=1,nsp(4)
			if (k<10) then		 
				open (5,FILE='..\..\model\output\moisture'//name1(k)//'.asc')
			else
				open (5,FILE='..\..\model\output\moisture'//name2(k)//'.asc')
			end if
			do j=1,5
				write (5,*) help1(j),help2(j)
			enddo
			write (5,*) help1(6),"-1.0"
			do m=1,nrows
				do n=1,ncols
					if (shed(m,n)<0.0 .or. out_sm(k,m,n)<0.0) then
						out_sm(k,m,n)=-1.0
					else
						out_sm(k,m,n)=out_sm(k,m,n)/nsm(k)/porosity(m,n)		!relative saturation
					end if
				end do
				write (5,230) (out_sm(k,m,n), n=1,ncols) 
			end do
			close(5)
		end do
	end if
	if (nsp(5)>0) then
		do k=1,nsp(5)
			if (k<10) then		 
				open (5,FILE='..\..\model\output\evaporation'//name1(k)//'.asc')
			else
				open (5,FILE='..\..\model\output\evaporation'//name2(k)//'.asc')
			end if
			do j=1,5
				write (5,*) help1(j),help2(j)
			enddo
			write (5,*) help1(6),"-1.0"
			do m=1,nrows
				do n=1,ncols
					if (shed(m,n)<0.0 .or. out_et(k,m,n)<0.0) then
						out_et(k,m,n)=-1.0
					end if
				end do
				write (5,230) (out_et(k,m,n), n=1,ncols) 
			end do
			close(5)
		end do
	end if
	close (3)
	close (4)
	close (8)
500 continue    

RETURN
END SUBROUTINE fullmodel

!========================================================================!
function capacity_i(nd0,c_max,c_min)
parameter (pi=3.14159)
help0=(1.0+SIN(2.0*pi*(nd0-87.0)/365.0))**1.35
capacity_i=c_min+(c_max-c_min)*help0/2.55
end
!========================================================================!
Subroutine ModelCalls(ModelCalls_nr,WetSpa_WrkDir)
INTEGER			:: Call_Nr,ModelCalls_nr,Line_Number
character(8)  	:: date,Time_call
character(10) 	:: time,Date_call
character(5)  	:: zone
character(4)	:: Year
character(2)	:: Month,Day,Hour,Minute,Second
integer			:: values(8)
CHARACTER(len=35), ALLOCATABLE 	:: Line_Text(:) 	!WetSpa Global Parameter names 
INTEGER			:: Len_CWD,Len_WetSpa
CHARACTER(len=512) 	:: CWD,WetSpa_WrkDir

!-----------> Get date and time
call date_and_time(date,time,zone,values)
call date_and_time(DATE=date,ZONE=zone)
call date_and_time(TIME=time)
call date_and_time(VALUES=values)
call date_and_time(VALUES=values)

ModelCalls_nr=ModelCalls_nr+1
WRITE (Year, '(i4)') values(1)
WRITE (Month, '(i2.2)') values(2)
WRITE (Day,'(i2.2)') values(3)
Date_call=Day//'/'//Month//'/'//Year
WRITE (Hour,'(i2.2)') values(5)
WRITE (Minute,'(i2.2)') values(6)
WRITE (Second,'(i2.2)') values(7)
Time_call=Hour//':'//Minute//':'//Second

CALL system ('IF not EXIST '//Trim(WetSpa_WrkDir)//'\Model\PROGRAM\ModelCalls.txt type nul>'//Trim(WetSpa_WrkDir)//'\Model\PROGRAM\ModelCalls.txt')
OPEN(10, file=Trim(WetSpa_WrkDir)//'\Model\PROGRAM\ModelCalls.txt',STATUS='old',Action='Read')
CWD=''
READ (10,'(A)', END=5554) CWD
5554	CLOSE(10)
ModelCalls_nr=0
If (Len(Trim(CWD))==0) THEN
	CALL system ('ECHO Total model calls by PEST program: >>'//&
	Trim(WetSpa_WrkDir)//'\Model\PROGRAM\ModelCalls.txt')
	CALL system ("ECHO "//"Model_2   "//"  Call#   "//"   Date  "//"    Time  "//"  Runtime >>"//Trim(WetSpa_WrkDir)//'\Model\PROGRAM\ModelCalls.txt')
	OPEN(10, file=Trim(WetSpa_WrkDir)//'\Model\PROGRAM\ModelCalls.txt',&
	STATUS='old',position='append',Action='Write')
	Write (10,'(A10,1x,i6,2x,A10,2x,A8)') "Start---->",ModelCalls_nr+1,&
	Date_call,Time_call
	PRINT*
	Close (10)
ELSE
	OPEN(10, file=Trim(WetSpa_WrkDir)//'\Model\PROGRAM\ModelCalls.txt',&
	STATUS='old',Action='Read')
	READ (10,*)
	READ (10,*)
	Do
		READ (10,'(A10,i9)', END=5555) help,ModelCalls_nr
		READ (10,*, END=5555)
	ENDDO
5555 CLOSE(10)
	OPEN(10, file=Trim(WetSpa_WrkDir)//'\Model\PROGRAM\ModelCalls.txt',&
	STATUS='old',position='append',Action='Write')
	Write (10,'(A10,1x,i6,2x,A10,2x,A8)') "Start---->",ModelCalls_nr+1,&
	Date_call,Time_call
	PRINT*
	Close (10)
ENDIF

RETURN
END Subroutine ModelCalls

! ***************************************************
Subroutine ModelRunTime(T1,T2,WetSpa_WrkDir,ModelCalls_nr,&
Date_call,Time_call,start_time)
! ***************************************************
Real				:: T1,T2,T3, Rate,Total_RunT
INTEGER				:: ModelCalls_nr
INTEGER				:: start_time,end_time,current_time
INTEGER				:: Cr	! system_clock count rate
INTEGER				:: Cm	! system_clock count max


character(8)  		:: date,Time_call,Time_call_end
character(10) 		:: time,Date_call,Date_call_end
character(5)  		:: zone
character(4)		:: Year
character(2)		:: Month,Day,Hour,Minute,Second
integer				:: values(8)
CHARACTER(len=512) 	:: WetSpa_WrkDir
Logical				:: exist
! ---------------------------------------------------
CALL CPU_TIME(T3)

! initialize the system clock
Call System_Clock(end_time)
Call System_Clock(count_rate=Cr)
Call System_Clock(count_max=Cm)
Rate = real (Cr)
Write(*,*) "System runtime in seconds= ", (end_time-start_time)/Rate

!-----------> Get date and time
call date_and_time(date,time,zone,values)
call date_and_time(DATE=date,ZONE=zone)
call date_and_time(TIME=time)
call date_and_time(VALUES=values)
WRITE (Year, '(i4)') values(1)
WRITE (Month, '(i2.2)') values(2)
WRITE (Day,'(i2.2)') values(3)
Date_call_end=Day//'/'//Month//'/'//Year
WRITE (Hour,'(i2.2)') values(5)
WRITE (Minute,'(i2.2)') values(6)
WRITE (Second,'(i2.2)') values(7)
Time_call_end=Hour//':'//Minute//':'//Second

Inquire (file=Trim(WetSpa_WrkDir)//'\Model\PROGRAM\ModelCalls.txt',&
exist=exist)
If (exist) THEN
	OPEN(10, file=Trim(WetSpa_WrkDir)//'\Model\PROGRAM\ModelCalls.txt',&
	STATUS='old',position='append',Action='Write')
ELSE
	OPEN(10, file=Trim(WetSpa_WrkDir)//'\Model\PROGRAM\ModelCalls.txt',&
	STATUS='new',Action='Write')
	WRITE (10,'(5A10)') "Model_2   ","  Call#   ","   Date  ","    Time  ","  Runtime "
ENDIF
Total_RunT=(end_time-start_time)/Rate
If ((Total_RunT)<60.001) Write (10,'(A10,1x,A6,2x,A10,2x,A8,1x,F4.1,9a)') "Finish--->",&
"",Date_call_end,Time_call_end,(Total_RunT)," seconds."
If ((Total_RunT)>60.001 .and. (Total_RunT)<3600.01) Write (10,'(A10,1x,A6,2x,A10,2x,A8,1x,F5.2,9a)') &
"Finish--->","",Date_call_end,Time_call_end,(Total_RunT)/60.0," minutes."
If ((Total_RunT)>3600.001 .and. (Total_RunT)<86400.01) Write (10,'(A10,1x,A6,2x,A10,2x,A8,1x,F7.3,7a)') &
"Finish--->","",Date_call_end,Time_call_end,(Total_RunT)/3600.0," hours."
If ((Total_RunT)>86400.001) Write (10,'(A10,1x,A6,2x,A10,2x,A8,1x,F10.4,6a)') "Finish--->","",Date_call_end,&
Time_call_end,(Total_RunT)/86400.0," days."

Close (10)

RETURN
END Subroutine ModelRunTime