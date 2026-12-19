Program WetSpa_Distributed
!------------------------------------------------------------------------------------------
Implicit None
!------------------------------------------------------------------------------------------
integer, parameter	:: dp=kind(0.0d0)
integer				:: i,j,m,n
integer :: n1,n2,n3,n4,n5,n6,ne,nt,np,nq_sub,nr,nsize,nu,ntt,&
nsubs,ModelCalls_nr,n_Par
integer				:: Len_CWD,Len_WetSpa,nRPT,nCell,ncols,nrows
integer				:: start_time,end_time,current_time
integer				:: Exit_S=0
integer				:: CMD_S=0
integer				:: lchoice	! 	Lchoice=1 ==> for simulating Cells --> Basin outlet / 
!									Lchoice=2 ==> for simulating Cells --> Main river --> Basin outlet
integer*8			:: Ldate,Ldate1_Cal,Ldate2_Cal, Ldate1_Val,&
Ldate2_Val			! start and end of calibration and validation periods
integer				:: Len_Destination, Len_Target
real(8)		:: T1, T2, T3, Rate,T4,TimeLeft,Total_RunT
 character(8)  			:: Time_call,Time_call_end
 character(10) 			:: Date_call,Date_call_end
 character(len=512) 		:: CWD,WetSpa_WrkDir,WatershedName
 character(len=512) 		:: message="", Target, Destination,filename
 character(LEN=77) 		:: help_1, help_2			!help variables
 character(LEN=13) 		:: HELP1(6), HELP2(6), HELP	!HELP variables
 character(LEN=4) 		:: MCalls_txt
 character(8)		:: DATE,Date_Value
 character(6)		:: TIME
 character(5)		:: ZONE
 character(4)		:: CHARACTER_Year,Units
 character(2)		:: CHARACTER_Month,CHARACTER_Day,DD,HH,MM,SS
 CHARACTER (len=512)	:: Mean_Execuable,IUH_Execuable,Model1_Execuable,&
Model2_Execuable, Evalu_Execuable,Thiessen_Execuable
 CHARACTER(1000)	:: Line
 CHARACTER*1		:: Karakter(0:10000)

logical 			:: exist,IsThere,simperiod_exist,Evalu_exist, Q_exist,&
Mean_IsThere,ThiessenP_IsThere,ThiessenE_IsThere,IUHcell_IsThere,&
IUHsub_IsThere
!------------------------------------------------------------------------------------------
 call CPU_TIME (T1)
 Call System_Clock (start_time)
 call GETCWD(CWD)
Len_CWD=Len(trim(CWD))
Len_WetSpa=Len_CWD-13
WetSpa_WrkDir=CWD(1:Len_WetSpa)
nRPT=78

10 	Continue
write (*,*) 	
write (*,*) 	
write (*,*) 	
print*, Repeat(char(219), 78)
print*
print*, '              WetSpa Distributed Model simulation on grid scale'
print*, ' '
print*, '                           Cells ---> Basin Outlet'
print *
print *, Repeat(char(219), 78)
write (*,*) 	
write (*,*) 	

open (1, file =trim (WetSpa_WrkDir)//'\ArcView\ASCii\watershed.asc',status='old')
read (1,*) help, ncols			!number of columns
read (1,*) help, nrows			!number of rows
do i=1,2
	read (1,*) help
enddo
read (1,*) help, nsize		!cell size
close (1)

Inquire (file =trim(WetSpa_WrkDir)//'\Model\Input\SimInfo.txt',&
exist=simperiod_exist)

Inquire (file =trim(WetSpa_WrkDir)//'\Model\Output\Mean_SP.txt',&
exist=Mean_IsThere)

Inquire (file =trim(WetSpa_WrkDir)//'\Model\Output\Subbasin_P.txt',&
exist=ThiessenP_IsThere)

Inquire (file =trim(WetSpa_WrkDir)//'\Model\Output\Subbasin_E.txt',&
exist=ThiessenE_IsThere)

Inquire (file =trim(WetSpa_WrkDir)//'\Model\Output\UH_Cell_h.txt',&
exist=IUHcell_IsThere)

Inquire (file =trim(WetSpa_WrkDir)//'\Model\Output\UH_Sub_s.txt',&
exist=IUHsub_IsThere)

if (simperiod_exist) then
	open(10, file =trim(WetSpa_WrkDir)//'\Model\Input\SimInfo.txt',&
	status='old',action='read')
		read (10,*) help,WatershedName
		read (10,*)
		read (10,*)
		read (10,*) help,Ldate1_Cal,help,Ldate2_Cal
		read (10,*)
		read (10,*) help,Ldate1_Val,help,Ldate2_Val
		read (10,*)
		read (10,*)
		read (10,*) Lchoice
		read (10,*)
		read (10,*)
		read (10,*) Help,Mean_Execuable
		read (10,*) Help,IUH_Execuable
		read (10,*) Help,Thiessen_Execuable
		read (10,*) Help,Model1_Execuable
		read (10,*) Help,Model2_Execuable
		read (10,*) Help,Evalu_Execuable
	close (10)
	If(.not. Mean_IsThere) then 
		write (*,*)
		write(*,*) Char(16)//" The file Mean_SP.txt is not available in the model OUTPUT folder!"
		write(*,*) trim(Mean_Execuable)//" is being run..."
		Call Execute_Command_Line(trim(Mean_Execuable),Wait=.True.)
	endif
	If(.not. (ThiessenP_IsThere .or. ThiessenE_IsThere)) then 
		write (*,*)
		write(*,*) Char(16)//" Mean aerial data are not available in the model OUTPUT folder!"
		write(*,*) trim(Thiessen_Execuable)//" is being run..."
		Call Execute_Command_Line(trim(Thiessen_Execuable),Wait=.True.)
	endif
	If(.not. (IUHcell_IsThere .or. IUHsub_IsThere)) then 
		write (*,*)
		write(*,*) Char(16)//" IUH files are not available in the model OUTPUT folder!"
		write(*,*) trim(IUH_Execuable)//" is being run..."
		Call Execute_Command_Line(trim(IUH_Execuable),Wait=.True.)
	endif
else
	write (*,*) 	
	write (*,*)
	write (*,*) "For the very first model run you need to provide the information below, which"
	write (*,*) "are recorded in a file saved in ..\Model\Input\SimInfo.txt"
	write (*,*)
	write(*,'(a)') "What is the catchment name:"
	write(*,'(2a)',advance='no') " (use '_' instead of space between words)? "
	read(*,'(a)')  WatershedName
	open(10, file =trim(WetSpa_WrkDir)//'\Model\Input\SimInfo.txt',&
	status='new',action='write')
	write(10,'(2A)') "Catchment: ",WatershedName
	write (10,'(A)') "******************** WetSpa Simulation Periods *********************"
	write (10,'(A)') "1. Calibration period (Time Format: YYYYMMDDHH):"
	write (*,'(A)') "******************** WetSpa Simulation Periods *********************"
50	write (*,'(A)') "With this format YYYYMMDDHH, enter the start of the calibration period:"
	read(*,'(i10)')  Ldate1_Cal
	if(Ldate1_Cal<1900010100) Goto 50
51	write (*,'(A)') "With the same format, enter the end time of the calibration period:"
	read(*,'(i10)')  Ldate2_Cal
	if(Ldate2_Cal<1900010100) Goto 51
	write (10,'(A,i10,A,i10)') "From: ", Ldate1_Cal,"	To: ",Ldate2_Cal
52	write (*,'(A)') "For the validation period, enter the start time:"
	read(*,'(i10)')  Ldate1_Val
	if(Ldate1_Val<1900010100) Goto 52
53	write (*,'(A)') "and the end time of the validation period:"
	read(*,'(i10)')  Ldate2_Val
	if(Ldate2_Val<1900010100) Goto 53
	write (10,'(A)') "2. Validation period (Time Format: YYYYMMDDHH):"
	write (10,'(A,i10,A,i10)') "From: ", Ldate1_Val,"	To: ",Ldate2_Val
	write (10,'(A)') Repeat("*",94)
54	write (*,'(A)') "Choose the distributed modelling mode:"
	write (*,'(A)') " 1: Cells -> Basin Outlet "
	write (*,'(A/i1)',advance='no') " 2: Cells -> Main River ->  Basin Outlet "
	read(*,'(i1)')  Lchoice
	if(Lchoice>2 .or. Lchoice<1) Goto 54
	write (10,'(A)') "Distributed modelling choice (1: Cells ->  Basin Outlet,  2: Cells ->  Main River ->  Basin Outlet)"
	write (10,'(1x,i1)') Lchoice
	write (10,'(A)') Repeat("_",99)
	write (10,'(A)') "WetSpa Model executable files:"
	Print*
	write (*,'(A)') " WetSpa Model executable files:"
55	write (*,'(A/i1)',advance='no') "1. What is the filename of the ''mean'' program for obtaining Mean of Spatial" 
	write (*,'(A/i1)',advance='no') "Parameters (e.g., Mean.exe): "
	read(*,'(A)') Mean_Execuable
	filename=trim(WetSpa_WrkDir)//'\Model\Program\'//trim(Mean_Execuable)
	Inquire(file =trim(filename), EXIST=IsThere) 
	IF(IsThere) then
		write (10,'(2A)') "1. ", trim(Mean_Execuable)
	else
		Print*
		Print*, "'",trim(filename),"'"
		Print*, "Such file doesn''t exist. Enter a valid file name again!"
		Print*
		 Goto  55
	endif
56	write (*,'(A/i1)',advance='no') "2. What is the filename of the ''IUH'' program for obtaining IUH hydrographs" 
	write (*,'(A/i1)',advance='no') "(e.g., IUH.exe): "
	read(*,'(A)') IUH_Execuable
	filename=trim(WetSpa_WrkDir)//'\Model\Program\'//trim(IUH_Execuable)
	Print*
	Inquire(file =trim(filename), EXIST=IsThere) 
	IF(IsThere) then
		write (10,'(2A)') "2. ", trim(IUH_Execuable)
	else
		Print*
		Print*, "'",trim(filename),"'"
		Print*
		Print*
		Print*
		Print*, "Such file doesn''t exist. Enter a valid file name again!"
		Print*
		 Goto  56
	endif
57	write (*,'(A/i1)',advance='no') "3. What is the filename of the Thiessen program for obtaining mean aerial" 
	write (*,'(A/i1)') "precipitation, potential evapotranspiration & temperature (e.g., Thiessen.exe):"
	read(*,'(A)') Thiessen_Execuable
	filename=trim(WetSpa_WrkDir)//'\Model\Program\'//trim(Thiessen_Execuable)
	Print*
	Inquire(file =trim(filename), EXIST=IsThere) 
	IF(IsThere) then
		write (10,'(2A)') "3. ", trim(Thiessen_Execuable)
	else
		Print*
		Print*
		Print*
		Print*, "'",trim(filename),"'"
		Print*, "Such file doesn''t exist. Enter a valid file name again!"
		Print*
		 Goto  57
	endif
58	write (*,'(A/i1)',advance='no') "4. What is the filename of the semi distributed WetSpa Model" 
	write (*,'(A/i1)',advance='no') "(e.g., Model1.exe): "
	read(*,'(A)') Model1_Execuable
	filename=trim(WetSpa_WrkDir)//'\Model\Program\'//trim(Model1_Execuable)
	Print*
	Inquire(file =trim(filename), EXIST=IsThere) 
	IF(IsThere) then
		write (10,'(2A)') "4. ", trim(Model1_Execuable)
	else
		Print*
		Print*
		Print*
		Print*, "'",trim(filename),"'"
		Print*, "Such file doesn''t exist. Enter a valid file name again!"
		Print*
		 Goto  58
	endif
59	write (*,'(A/i1)',advance='no') "5. What is the file-name of the fully distributed WetSpa Model" 
	write (*,'(A/i1)',advance='no') "(e.g., Model2.exe): "
	read(*,'(A)') Model2_Execuable
	filename=trim(WetSpa_WrkDir)//'\Model\Program\'//trim(Model2_Execuable)
	Print*
	Inquire(file =trim(filename), EXIST=IsThere) 
	IF(IsThere) then
		write (10,'(2A)') "5. ", trim(Model2_Execuable)
	else
		Print*
		Print*
		Print*
		Print*, "'",trim(filename),"'"
		Print*, "Such file doesn't exist. Enter a valid file name again!"
		Print*
		 Goto  59
	endif
60	write (*,'(A/i1)',advance='no') "6. What is the file-name of the model evaluation program" 
	write (*,'(A/i1)',advance='no') "(e.g., Evaluation.exe): "
	read(*,'(A)') Evalu_Execuable
	filename=trim(WetSpa_WrkDir)//'\Model\Program\'//trim(Evalu_Execuable)
	Print*
	Inquire(file =trim(filename), EXIST=IsThere) 
	IF(IsThere) then
		write (10,'(2A)') "6. ", trim(Evalu_Execuable)
	else
		Print*, "Warning!"
		Print*, "Evaluation program doesn't exist in the model program folder in order to evaluate the model performance."
		Print*
		Print*
		Print*, "'",trim(filename),"'"
		Print*, "Such file doesn''t exist. Enter a valid file name again!"
		Print*
		 Goto  60
	endif
	write (10,'(A)') Repeat("_",99)
	close (10)
	Goto 10
endif
write (*,*) 	
write(*, '(" applying to the catchment: ",A)') trim(WatershedName)	! Progress bar  1
Print *
If (Lchoice==1) then
	Print*, "Distributed modelling choice: Cell ->  Basin Outlet"
elseif (Lchoice==2) then
	Print*, "Distributed modelling choice: Cell ->  Main River  ->  Basin Outlet"
else
	Print*, "Distributed modelling choice is assumed: Cell ->  Basin Outlet"
	Lchoice=1
endif
! ===> Start counting model calls
 call ModelCalls(ModelCalls_nr,WetSpa_WrkDir,WatershedName)
 !__________________________________________________________________________________|
 !______________________________ SUBROUTINEs _______________________________________|
 call header(nrows,ncols,nsubs,ncell,np,ne,ntt,nr,nu,nq_sub,n1,n2,n3,&	!			|
 n4,n5,WetSpa_WrkDir,WatershedName,n_Par)		!											|
	n6=max(n1,n2,n3,n4,n5)	!														|
 call fullmodel(nsubs,ncols,nrows,nsize,ncell,nr,nu,np,ne,ntt,nq_sub,&	!			|
 lchoice,n1,n2,n3,n4,n5,n6,start_time,ModelCalls_nr,WetSpa_WrkDir,&		!			|
 WatershedName,n_Par)!																|
 !__________________________________________________________________________________|
100	continue

Inquire (file =trim(WetSpa_WrkDir)//'\Model\Input\Q.txt',exist=Q_exist)
filename=trim(WetSpa_WrkDir)//'\Model\Program\'//trim(Evalu_Execuable)
Inquire(file =trim(filename), EXIST=Evalu_exist) 

If (Q_exist .and. Evalu_exist) then
	Call Execute_Command_Line(trim(Evalu_Execuable),Exitstat=Exit_S, wait=&
	.true.,CMDSTAT=CMD_S,CMDMSG=Message)
	If (CMD_S .NE. 0) then
		Print*,"Exitstat=",Exit_S
		Print*,"CMDSTAT=",CMD_S
		Print*,"CMDMSG=",trim(Message)
		
		If (CMD_S .EQ. -1) then
			Print*, "Command-line execution is not supported on this system"
			Stop 1 
		endif
		Print*, Message
		Stop 2 
	endif
	IF (Exit_S .NE. 0) then
		If (Exit_S .EQ. -1) then
			Print*, "Asynchronous execution is not supported"
		endif
		Stop 3 
	endif
	print *, Repeat(CHAR(219), 78)
	print*
	Print*, "Now copying files in the background..."
	print*
	print *, Repeat(CHAR(220), 78)
	write(MCalls_txt,'(I4.4)') ModelCalls_nr
	Destination='MD '//trim(WetSpa_WrkDir)//'\Model\Output\PESTruns'
	 Call Execute_Command_Line(trim(Destination))
	 Destination=trim(Destination)//'\'//trim(WatershedName)
	 Call Execute_Command_Line(trim(Destination))
	 
	 Len_Destination=Len(trim(Destination))
	 Destination=Destination(3:Len_Destination)
	 Target=trim(WetSpa_WrkDir)//'\Model\Output\'
	 Call Execute_Command_Line('Copy '//trim(Target)//'Evaluation_CAL_'//trim(WatershedName)//'.TXT '//trim(Destination)//'\Evaluation_CAL_'//MCalls_txt//'.txt',Wait=.True.)
	 Call Execute_Command_Line('Copy '//trim(Target)//'Evaluation_VAL_'//trim(WatershedName)//'.TXT '//trim(Destination)//'\Evaluation_VAL_'//MCalls_txt//'.txt',Wait=.True.)
	 Call Execute_Command_Line('Copy '//trim(Target)//'Q_tot.TXT '//trim(Destination)//'\Q_tot_'//MCalls_txt//'.txt',Wait=.True.)
	 Call Execute_Command_Line('Copy '//trim(Target)//'Balance.TXT '//trim(Destination)//'\Balance_'//MCalls_txt//'.txt',Wait=.True.)
	 Call Execute_Command_Line('Copy Distributed_ModelCalls.txt '//trim(Destination)//'\DistCalls_'//MCalls_txt//'.txt',Wait=.True.)
 endif
 print*
print *
print *
print *, 'WetSpa distributed model simulations terminated successfully!'
call CPU_TIME(T2)
if ((T2-T1)<60.001) then	
	write(*, 10001) (T2-T1)
elseIF ((T2-T1)>60.001 .and. (T2-T1)<3600.01) then
	write(*, 10002) (T2-T1)/60.0
else
	write(*, 10003) (T2-T1)/3600.0
endif
10001	FORMAT('    Run-time:', F4.1," seconds.")
10002	FORMAT('    Run-time:', F5.2," minutes.")
10003	FORMAT('    Run-time:', F10.2," hours.")
 print *
!|____________________ reporting Finish time __________________________________|
 Call ModelRunTime(T1,T2,WetSpa_WrkDir,ModelCalls_nr,Date_call,Time_call,start_time)

 print*, CHAR(7)
 print *
end program
!________________________________________________________________________________________________________
!------------------------- S U B R O U T I N E   H E A D E R ------------------------------
!________________________________________________________________________________________________________
subroutine header(nrows,ncols,nsubs,ncell,np,ne,ntt,nr,nu,nq_sub,n1,n2&
,n3,n4,n5,WetSpa_WrkDir,WatershedName,n_Par)
!------------------------------------------------------------------------------------------
Implicit None
!------------------------------------------------------------------------------------------
 integer, parameter	:: dp=kind(0.0d0)
 integer				:: i,j,m,n,n_Par,Length
 integer :: n1,n2,n3,n4,n5,n6,ne,nt,np,nq_sub,nr,nsize,nu,ntt,&
nsubs,ModelCalls_nr,max_uh
 integer				:: Len_CWD,Len_WetSpa,nRPT,nCell,ncols,nrows
!		read characteristic values
 integer 			:: Subbasin_Code(nrows,ncols),ThiessenP_code(nrows,ncols),&
ThiessenE_code(nrows,ncols),Spatial_outputs(5),ThiessenT_code(nrows,ncols)
 real(8)				:: 	k_snow
 real(8)				:: T1, T2, T3, Rate,T4,TimeLeft,Total_RunT
 character(len=512) 	:: CWD,WetSpa_WrkDir,WatershedName
 character(LEN=15) 	:: help
 CHARACTER(1000)	:: Line
 CHARACTER*1		:: Karakter(0:10000)
!------------------------------------------------------------------------------------------
open (1,file =trim(WetSpa_WrkDir)//'\ArcView\ASCii\watershed.asc',status='old')
open (2,file =trim(WetSpa_WrkDir)//'\ArcView\ASCii\thiessen_p.asc',status='old')
open (3,file =trim(WetSpa_WrkDir)//'\ArcView\ASCii\thiessen_e.asc',status='old')
do i=1,6
		do j=1,3
			read (j,*)
		enddo
enddo
nsubs=0												!number of subcatchment
np=0												!number of rainfall stations
ne=0												!number of evaporation stations
do i=1,nrows
	read (1,*) (Subbasin_Code(i,j),j=1,ncols)
	read (2,*) (ThiessenP_code(i,j),j=1,ncols)
	read (3,*) (ThiessenE_code(i,j),j=1,ncols)
    do j=1,ncols
		nsubs=MAX(nsubs,Subbasin_Code(i,j))
		np=MAX(np,ThiessenP_code(i,j))
		ne=MAX(ne,ThiessenE_code(i,j))
    enddo
enddo
close (1)
close (2)
close (3)

open (1,file =trim(WetSpa_WrkDir)//'\Model\input\p.txt',status='old')
nr=0												!length of rainfall series	
do
	read (1,*,end=50) 
	nr=nr+1
enddo
50	nr=nr-1
close (1)

open (1, file =trim(WetSpa_WrkDir)//'\Model\output\uh_cell_h.txt',status='old')
nu=0												!maximum length of IUH
ncell=0												!number of cells
do
	read (1,*,end=70) help,max_uh
	nu=max(nu,max_uh)
	ncell=ncell+1
enddo
70	close (1)
!__________________________________________________________________________________|
!           obtaining number of parameters from the file input.txt 
!__________________________________________________________________________________|
open (1,file =trim(WetSpa_WrkDir)//'\Model\input\input.txt',&
status='old')
DO i=1,3
	read (1,'(a)') Line
enddo
Length=Len_trim(Line)
Karakter(0)=' '
Do i=1,Length
	Karakter(i)=Line(i:i)
	If (Karakter(i)==Char(9)) Karakter(i)=' '
enddo
n_Par=1 
Do i=0,Length
	If (Karakter(i) .NE. ' ') then 
		If(Karakter(i+1) .EQ. ' ') then
			n_Par=n_Par+1
		endif 
	endif
enddo 
Rewind(1)
DO i=1,3
	read (1,*) 
enddo

read (1,*) help,help,help,help,help,help,help,k_snow
read (1,*) help, nq_sub						
do i=1,5
	read (1,*)
	read (1,*)
	read (1,*) Spatial_outputs(i)
	if (Spatial_outputs(i)>0) then
		do j=1,Spatial_outputs(i)
			read (1,*)
		enddo
	endif
enddo	
if (k_snow>=0.0) then
	open (4,file =trim(WetSpa_WrkDir)//'\ArcView\ASCii\thiessen_t.asc',&
	status='old')
	do i=1,6
		read (4,*)
	enddo
	ntt=0
	do i=1,nrows
		read (4,*) (ThiessenT_code(i,j),j=1,ncols)
		do j=1,ncols
			ntt=MAX(ntt,ThiessenT_code(i,j))
		enddo
	enddo
	close (4)
else
	ntt=0
endif

n1=Spatial_outputs(1)+1		! Spatial output for Surface runoff
n2=Spatial_outputs(2)+1		! Spatial output for Interflow
n3=Spatial_outputs(3)+1		! Spatial output for Groundwater-recharge
n4=Spatial_outputs(4)+1		! Spatial output for Soil moisture
n5=Spatial_outputs(5)+1		! Spatial output for Evapotranspiration

close (1)

return
end
!------------------------------------------------------------------------------------
!------------------------- S U B R O U T I N E   F U L L  M O D E L -----------------
!------------------------------------------------------------------------------------
SUBROUTINE fullmodel(nsubs,ncols,nrows,nsize,ncell,nr,nu,np,ne,ntt,&
nq_sub,lchoice,n1,n2,n3,n4,n5,n6,start_time,ModelCalls_nr,&
WetSpa_WrkDir,WatershedName,n_Par)
Implicit None
real(8)		:: T1, T2, T3, Rate,T4,TimeLeft,Total_RunT
Integer:: nsubs,ncols,nrows,nsize,ncell,nr,nu,np,ne,ntt,nq_sub
Integer:: lchoice,n1,n2,n3,n4,n5,n6,nd0,nriver,nt,nunit,nxx,ny
!       fully distributed model on grid scale
real(8):: ki,kg			!interflow scaling facter and baseflow recession coefficient
real(8):: k_ss,k_ep		!intial soil moisture vs field capacity and plant coefficient
real(8):: g0,g_max		!initial and maximum groundwater storage
real(8):: k_imp,kc,cg				!impervious percentage for urban areas
real(8):: k_imp_cell(nrows,ncols)	!impervious percentage for an urban cell
real(8):: k_snow,k_rain						!temperature and rainfall coefficient for snow melt
real(8):: k_run								!rainfall intensity adjusting coefficient for runoff coefficient	 
real(8):: p_max								!maximum rainfall intensity used for calculating runoff coefficient
real(8):: T0									!temperature shreshold for calculating snowmelt
real(8):: p(np,0:nr),pet(ne,0:nr),t(ntt,0:nr)								!rainfall and potential evapotranspiration
real(8):: elevation(nrows,ncols),eleva_t(ntt)				!cell elevation and elevation of temperature stations
real(8):: eleva_p(np),eleva_e(ne)			  			!elevation of precipitation and PET stations
real(8):: runoff_co(nrows,ncols),slope(nrows,ncols)		!potential runoff coefficient and slope
real(8):: conductivity(nrows,ncols),porosity(nrows,ncols)	!conductivity and porasity
real(8):: fieldcap(nrows,ncols),poreindex(nrows,ncols)	!field capacity and pore distribution index
real(8):: wilting(nrows,ncols),residual(nrows,ncols)		!wilting point and residual moisture
real(8):: interc_max(nrows,ncols),interc_min(nrows,ncols)	!maximum and minimum interception capacity
real(8):: depression(nrows,ncols),rootdepth(nrows,ncols)	!depression capacity and root depth
real(8):: s_int(nrows,ncols),s_dep(nrows,ncols)			!interception and depression storage
real(8):: uh(ncell,0:nu),uh_river(nsubs,0:nu)				!IUH of grid cell and river
real(8):: qs_cell(0:nr),qi_cell(0:nr)				!cell overland flow, interflow 
real(8):: qs(0:nr),qi(0:nr),qg(0:nr)				!overland flow, interflow and groundwater flow
real(8):: sm(nrows,ncols),v_eg(nsubs)			!soil moisture and GW evapotranspiration
real(8):: et(nrows,ncols),kg_sub(nsubs),slope_sub(nsubs)		!evapotranspiration	and subwatershed kg, slope
real(8):: rain_h(0:nr),interc_h(0:nr),temp(0:nr)	!watershed average rainfall, interception and temperature
real(8):: sm_h(0:nr),infil_h(0:nr)				!watershed soil moisture and infiltration
real(8):: et_h(0:nr),perco_h(0:nr)				!watershed evapotranspiration and percolation
real(8):: rs_h(0:nr),ri_h(0:nr)					!watershed surface runoff and interflow
real(8):: rg_h(0:nr),gt_h(0:nr),qg_s(0:nr,nsubs)	!watershed groundwater flow and storage
real(8):: snow(nrows,ncols)					!snow storage
real(8) :: perco_s(0:nr,nsubs),gt_s(0:nr,nsubs)	!subwatershed percolation and storage
real(8):: qs_s(0:nr,nsubs),qi_s(0:nr,nsubs)		!subwatershed qs and qi
real(8):: pet_s(0:nr,nsubs),et_s(0:nr,nsubs)		!potential and actual subwatershed evapotranspiration
real(8):: out_rs(n1,nrows,ncols),out_ri(n2,nrows,ncols),&
out_rg(n3,nrows,ncols)
real(8):: out_sm(n4,nrows,ncols),out_et(n5,nrows,ncols)
real(8):: lapse_rate(3,12),progress,GWS_Exp
real(8):: help0,area
real(8):: c_max, c_min,cap_i,cp,dt,s_dep1,slope_tot,t_cell,temp1,temp2
real(8):: v_crain,v_depre,v_ed,v_egmin,v_ei,v_es,v_infil,v_interc,&
v_netp,v_perco,WGP_13,WGP_14,WGP_15
real(8):: v_pet,v_rain,v_rg,v_ri,v_rs,v_run,v_sm
integer :: i,j,k,m,n
integer :: shed(nrows,ncols)				!subwatersheds 
integer :: cell_sub(nsubs)					!subwatershed cell account
integer :: no_sub(nsubs)					!number of subwatersheds for discharge output
integer :: uh_max(ncell),uh_min(ncell)		!start and end time of IUH
integer :: uhr_max(ncell),uhr_min(ncell)	!start and end time of IUH river
integer :: thiessen_p(nrows,ncols),thiessen_e(nrows,ncols),thiessen_t(nrows,ncols)
integer :: year(0:nr),month(0:nr),day(0:nr),hour(0:nr),mon(12),nd(0:nr)
integer :: output(5,n6,8),tt(5,n6,2),tt0,Spatial_outputs(5),nsm(n4)		!numbers and time for spatial output	
integer :: mmm,TimeJump,runtime,chunks
integer	:: start_time,end_time,current_time
integer	:: Cr	! system_clock count rate
integer	:: Cm	! system_clock count max
real(8):: Partial_Days,Partial_Hours,Partial_Minutes,&
Partial_Seconds,Q_Obs,Q_tot,hour_quarter(0:nr)
double precision,parameter :: pi=3.14159265359
Real(8):: WetSpaGParVal(n_Par) !WetSpa Global Parameter Values 
integer	:: Current_Days,Current_Hours,Current_Minutes,Current_Seconds
integer :: ModelCalls_nr,TimePassed
integer	:: Len_CWD,Len_WetSpa,nRPT,n_Par,Length
character(len=512) 	:: CWD,WetSpa_WrkDir
character(len=512)	:: Q_File
character(LEN=13)	:: HELP1(6),HELP2(6),HELP	!HELP variables
character (LEN=10)	:: HELP3,nCopy,Paramete_name(20)
character(len=10)	:: WGParName(n_Par) 	!WetSpa Global Parameter names 
character (len=200)	:: WatershedName
character(8)		:: DATE,Date_Value
character(8)  		:: Time_call
character(10) 		:: Date_call
character(6)		:: TIME
character(5)		:: ZONE,SubUnit
character(4)		:: CHARACTER_Year,Units,YyyY,HrQr
character(2)		:: CHARACTER_Month,CHARACTER_Day,DD,HH,MM,SS
character(11)		:: Elapsed_time
character(15)		:: TimeStep_YYYYMMDDHH
character(24)		:: SpatialMap
character name1(9)*1,name2(31)*2			!file names for spatial output
real(8):: AA1,AA2,AA3,AA4,AA5,AA6,AA7,AA8,AA9,AA10
 character(len=*), PARAMETER :: fmt_huge='999999'
 CHARACTER(1000)	:: Line
 CHARACTER*1		:: Karakter(0:10000)
data (name1(i),i=1,9) /"1","2","3","4","5","6","7","8","9"/
data (name2(i),i=10,31) /"10","11","12","13","14","15",&
"16","17","18","19","20","21","22","23","24","25","26",&
"27","28","29","30","31"/
data (mon(i),i=1,12) /31,28,31,30,31,30,31,31,30,31,30,31/
data (Paramete_name(i),i=1,20) /'Ki','Kg','K_ss','K_ep','g0','g_max',&
'T0','K_Snow','K_rain','K_run','P_max','GWS_Exp','WGP_13','WGP_14',&
'WGP_15','WGP_16','WGP_17','WGP_18','WGP_19','WGP_20'/
logical :: exist,IsThere,Q_exist

! \\ =========== Fully Distributed Model on Grid Scale =========== //
!========================================================================!
!------------------------------------------------------------------------------------

call GETCWD(CWD)
Len_CWD=Len(trim(CWD))
Len_WetSpa=Len_CWD-13
WetSpa_WrkDir=CWD(1:Len_WetSpa)
nRPT=78
!nrows=60	! for testing 
!ncols=225	! for testing
open (9099, file =trim(WetSpa_WrkDir)//'\Model\Program\Temp_Dist4PEST.txt')
!----------------------------------- Initialization ----------------------------------
slope_tot=0.0
k_imp=0.0
cap_i=0.0
v_run=0.0

! ===> area of a grid cell 
area=REAL(nsize*nsize)
Do i=1, nsubs
	cell_sub(i)=0
	slope_sub(i)=0.0
enddo

! write(string, fmt) number
write(nCopy,'(i10)') nq_sub	! Converting number of specific sub-catchments to a character string, nCopy!

! Call Execute_Command_Line ("CLS")
open (10, file =trim(WetSpa_WrkDir)//'\Model\Input\SimInfo.txt',&
status='old')
	read (10,*) HELP,WatershedName
close (10)

! input global parameters 
open (1, file =trim(WetSpa_WrkDir)//'\Model\Input\input.txt',&
status='old')
read (1,*)
read (1,*)  Dt						! Modelling time step
read (1,*) (WGParName(i),i=1,n_Par)
read (1,*) (WetSpaGParVal(j),j=1,n_Par)

read (1,*) help,nq_sub	
if (nq_sub>0) then
	read (1,*) (no_sub(i),i=1,nq_sub)
else
	read (1,*)
endif
! ===>	input the date and hours for spatial output
do i=1,5
	read (1,*) 
	read (1,*) Spatial_outputs(i)
	if (Spatial_outputs(i)>0) then
		do j=1,Spatial_outputs(i)
			read (1,*) (output(i,j,k), k=1,8)
			tt(i,j,1)=output(i,j,1)*1000000+output(i,j,2)*10000+output(i,j,3)*100+output(i,j,4)
			tt(i,j,2)=output(i,j,5)*1000000+output(i,j,6)*10000+output(i,j,7)*100+output(i,j,8)
		enddo
	endif
	read (1,*) 
enddo
close (1)

select case (n_Par)
	case (1)
		Ki=WetSpaGParVal(1)
	case (2)
		Ki=WetSpaGParVal(1)
		Kg=WetSpaGParVal(2)
	case (3)
		Ki=WetSpaGParVal(1)
		Kg=WetSpaGParVal(2)
		K_ss=WetSpaGParVal(3)
	case (4)
		Ki=WetSpaGParVal(1)
		Kg=WetSpaGParVal(2)
		K_ss=WetSpaGParVal(3)
		K_ep=WetSpaGParVal(4)
	case (5)
		Ki=WetSpaGParVal(1)
		Kg=WetSpaGParVal(2)
		K_ss=WetSpaGParVal(3)
		K_ep=WetSpaGParVal(4)
		g0=WetSpaGParVal(5)
	case (6)
		Ki=WetSpaGParVal(1)
		Kg=WetSpaGParVal(2)
		K_ss=WetSpaGParVal(3)
		K_ep=WetSpaGParVal(4)
		g0=WetSpaGParVal(5)
		g_max=WetSpaGParVal(6)
	case (7)
		Ki=WetSpaGParVal(1)
		Kg=WetSpaGParVal(2)
		K_ss=WetSpaGParVal(3)
		K_ep=WetSpaGParVal(4)
		g0=WetSpaGParVal(5)
		g_max=WetSpaGParVal(6)
		T0=WetSpaGParVal(7)
	case (8)
		Ki=WetSpaGParVal(1)
		Kg=WetSpaGParVal(2)
		K_ss=WetSpaGParVal(3)
		K_ep=WetSpaGParVal(4)
		g0=WetSpaGParVal(5)
		g_max=WetSpaGParVal(6)
		T0=WetSpaGParVal(7)
		K_Snow=WetSpaGParVal(8)
	case (9)
		Ki=WetSpaGParVal(1)
		Kg=WetSpaGParVal(2)
		K_ss=WetSpaGParVal(3)
		K_ep=WetSpaGParVal(4)
		g0=WetSpaGParVal(5)
		g_max=WetSpaGParVal(6)
		T0=WetSpaGParVal(7)
		K_Snow=WetSpaGParVal(8)
		K_rain=WetSpaGParVal(9)
	case (10)
		Ki=WetSpaGParVal(1)
		Kg=WetSpaGParVal(2)
		K_ss=WetSpaGParVal(3)
		K_ep=WetSpaGParVal(4)
		g0=WetSpaGParVal(5)
		g_max=WetSpaGParVal(6)
		T0=WetSpaGParVal(7)
		K_Snow=WetSpaGParVal(8)
		K_rain=WetSpaGParVal(9)
		K_run=WetSpaGParVal(10)
	case (11)
		Ki=WetSpaGParVal(1)
		Kg=WetSpaGParVal(2)
		K_ss=WetSpaGParVal(3)
		K_ep=WetSpaGParVal(4)
		g0=WetSpaGParVal(5)
		g_max=WetSpaGParVal(6)
		T0=WetSpaGParVal(7)
		K_Snow=WetSpaGParVal(8)
		K_rain=WetSpaGParVal(9)
		K_run=WetSpaGParVal(10)
		P_max=WetSpaGParVal(11)
	case (12)
		Ki=WetSpaGParVal(1)
		Kg=WetSpaGParVal(2)
		K_SS=WetSpaGParVal(3)
		K_EP=WetSpaGParVal(4)
		g0=WetSpaGParVal(5)
		G_Max=WetSpaGParVal(6)
		T0=WetSpaGParVal(7)
		K_SNOW=WetSpaGParVal(8)
		K_RAIN=WetSpaGParVal(9)
		K_RUN=WetSpaGParVal(10)
		P_MAX=WetSpaGParVal(11)
		GWS_Exp=WetSpaGParVal(12)
	case default
		Ki=WetSpaGParVal(1)
		Kg=WetSpaGParVal(2)
		K_SS=WetSpaGParVal(3)
		K_EP=WetSpaGParVal(4)
		g0=WetSpaGParVal(5)
		G_Max=WetSpaGParVal(6)
		T0=WetSpaGParVal(7)
		K_SNOW=WetSpaGParVal(8)
		K_RAIN=WetSpaGParVal(9)
		K_RUN=WetSpaGParVal(10)
		P_MAX=WetSpaGParVal(11)
		GWS_Exp=WetSpaGParVal(12)
		WGP_13=WetSpaGParVal(13)
		WGP_14=WetSpaGParVal(14)
		WGP_15=WetSpaGParVal(15)
end select
! ===> input spatial parameters
open (10,FILE=	trim(WetSpa_WrkDir)//'\ArcView\ASCii\runoff_co.asc',	status="old",action="read")
open (20,FILE=	trim(WetSpa_WrkDir)//'\ArcView\ASCii\fieldcap.asc',		status="old",action="read")
open (30,FILE=	trim(WetSpa_WrkDir)//'\ArcView\ASCii\porosity.asc',		status="old",action="read")
open (40,FILE=	trim(WetSpa_WrkDir)//'\ArcView\ASCii\conductivity.asc',	status="old",action="read")
open (50,FILE=	trim(WetSpa_WrkDir)//'\ArcView\ASCii\poreindex.asc',	status="old",action="read")
open (60,FILE=	trim(WetSpa_WrkDir)//'\ArcView\ASCii\depression.asc',	status="old",action="read")
open (70,FILE=	trim(WetSpa_WrkDir)//'\ArcView\ASCii\interc_max.asc',	status="old",action="read")
open (80,FILE=	trim(WetSpa_WrkDir)//'\ArcView\ASCii\interc_min.asc',	status="old",action="read")
open (90,FILE=	trim(WetSpa_WrkDir)//'\ArcView\ASCii\residual.asc',		status="old",action="read")
open (100,FILE=	trim(WetSpa_WrkDir)//'\ArcView\ASCii\rootdepth.asc',	status="old",action="read")
open (110,FILE=	trim(WetSpa_WrkDir)//'\ArcView\ASCii\slope.asc',		status="old",action="read")
open (120,FILE=	trim(WetSpa_WrkDir)//'\ArcView\ASCii\wiltingpoint.asc',	status="old",action="read")
open (130,FILE=	trim(WetSpa_WrkDir)//'\ArcView\ASCii\thiessen_p.asc',	status="old",action="read")
open (140,FILE=	trim(WetSpa_WrkDir)//'\ArcView\ASCii\thiessen_e.asc',	status="old",action="read")
open (150,FILE=	trim(WetSpa_WrkDir)//'\ArcView\ASCii\watershed.asc',	status="old",action="read")
open (160,FILE=	trim(WetSpa_WrkDir)//'\ArcView\ASCii\elevation.asc',	status="old",action="read")

do i=10,160,10
    do j=1,6
    	read (i,*) help1(j), help2(j)
    enddo
enddo
write (*,*) 	
write (*,*)
write (*,*)
do k = 1,9
	write (*,*) Repeat(char(219), k)
enddo
write (*,'(1x,a,10x,a)') Repeat(char(219), 10), " WetSpa Model 2 simulation begins..."
do k = 10,1,-1
	write (*,*) Repeat(char(219), k)
enddo
write (*,*) 	
write (*,*) 	
write (*,'(1x,2a)') Char(219), " Step 1. Loading spatial parameters (ASCII files)"
write (*,'(10x,a,i6)') "ASCII file's number of columns:", ncols
write (*,'(10x,a,i6)') "ASCII file's number of rows:", nrows
write (*,'(10x,a,i6)') "Total number of grid cells within the catchment:", ncell
write (*,*) 	
write (*,*)
write (*,*)
TimeJump = int(real(nrows)/17.0)
mmm=TimeJump +0  	! start row to announce model run time on screen
chunks=0
do m=1,nrows
	if (m>mmm) then
		mmm=mmm+TimeJump
		chunks=chunks+1
	endif
enddo
mmm=TimeJump +0  	! start row to announce model run time on screen
write (*,'(10x,a)') "% Progress      Nr of Rows        Loaded map"
write (*,'(10x,a)') Repeat(char(219), 55)
runtime=0
do i=1,nrows
	if (i>mmm) then
		mmm=mmm+TimeJump
		runtime=runtime+1
		If (runtime==1) SpatialMap='Runoff Coefficient'
		If (runtime==2) SpatialMap='Field Capacity'
		If (runtime==3) SpatialMap='Soil Porosity'
		If (runtime==4) SpatialMap='Soil conductivity'
		If (runtime==5) SpatialMap='Soil pore-index'
		If (runtime==6) SpatialMap='Depression storage'
		If (runtime==7) SpatialMap='Maximum interception'
		If (runtime==8) SpatialMap='Minimum interception'
		If (runtime==9) SpatialMap='Residual water content'
		If (runtime==10) SpatialMap='Root depth'
		If (runtime==11) SpatialMap='Terrain slope map'
		If (runtime==12) SpatialMap='Permanent wilting point'
		If (runtime==13) SpatialMap='Sub watershed map'
		If (runtime==14) SpatialMap='Thiessen polygon: Rain'
		If (runtime==15) SpatialMap='Thiessen polygon: pET'
		If (runtime==16) SpatialMap='Sink free DEM'
		If (runtime==17) SpatialMap='All loaded successfully!'
		If (runtime==17 .and. K_Snow>=0.0) SpatialMap='Thiessen polygon: Temperature'
		progress=(real(runtime)/real(chunks))*100.0
		write(*,'(10x,a1,2x,i6,4x,a1,3x,i6,4x,a1,1x,a24,1x,a1)') Char(219),int(progress),Char(219),i,Char(219),SpatialMap,Char(219)
		If (mmm>nrows) mmm=nrows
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
			k_imp=max(k_imp, runoff_co(i,j))
			kc=conductivity(i,j)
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
			endif		
			k_imp_cell(i,j)=int((k_imp-cg)/(1.0-cg)*100)/100.0
			If (k_imp_cell(i,j)<0.0) k_imp_cell(i,j)=0.0
		endif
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
		endif
	enddo
enddo

do i=10,160,10
	close (i)
enddo
if (k_snow>=0.0) then
	open (170,file =trim(WetSpa_WrkDir)//'\ArcView\ASCii\thiessen_t.asc',status='old')
	do i=1,6
		read (170,*) help
	enddo

	do i=1,nrows
		read (170,*) (thiessen_t(i,j),j=1,ncols)
	enddo
	close (170)
endif
write (*,'(10x,a)') Repeat(char(219), 55)
write (*,*)
write (*,*)
write (*,'(1x,2a)') Char(219), " Step 2. calculating outflow at basin outlet on grid scale..."
write (*,*)
write (*,*)
write (*,*)
slope_tot=slope_tot/ncell

!	input IUH
if (lchoice==1) then
	open (3, file =trim(WetSpa_WrkDir)//'\Model\output\UH_cell_h.txt',status='old')
else
	open (3, file =trim(WetSpa_WrkDir)//'\Model\output\UH_cell_s.txt',status='old')
endif
do i=1,ncell
	read (3,*) uh_min(i),uh_max(i),(uh(i,j),j=uh_min(i),uh_max(i))
enddo
 close (3)
open (4, file =trim(WetSpa_WrkDir)//'\Model\output\uh_river.txt',status='old')
do i=1,nsubs
	read (4,*) uhr_min(i),uhr_max(i),(uh_river(i,j),j=uhr_min(i),uhr_max(i))		! =====> Corrected by Ali July 2018		(Do j=1,nsubs to Do i=1,nsubs)
enddo
 close (4)
!	input rainfall and potential evapotranspiration data
open (1,file =trim(WetSpa_WrkDir)//'\Model\input\p.txt',status='old')
open (2,file =trim(WetSpa_WrkDir)//'\Model\input\pet.txt',status='old')
read (1,*) 
read (2,*)
if (k_snow >= 0.0) then
	open (3,file =trim(WetSpa_WrkDir)//'\Model\input\t.txt',status='old')
	read (3,*)
endif
year(0)=1900
month(0)=1
day(0)=1
hour(0)=0
nd(0)=0
Do j=1,np
	p(j,0)=0.0
enddo
Do j=1,ne
	pet(j,0)=0.0
enddo
if (k_snow>=0.0) then
	Do j=1,ntt
		t(j,0)=0.0
	enddo
endif
do i=1,nr
	read (1,*) year(i),month(i),day(i),hour(i),(p(j,i),j=1,np)
	read (2,*) help,help,help,help,(pet(j,i),j=1,ne)
	if (k_snow>=0.0) then
		read (3,*) help,help,help,help,(t(j,i), j=1,ntt)
	endif

!		calculate the date of the year
	if (i>1 .and. year(i)==year(i-1)) then
		GOTO 110
	endif
	nxx=1900
	do ny=1900,year(i)
		if (ny==nxx+4) then
			nxx=ny
		endif
	enddo
	if (year(i)==nxx) then								!test the date in February
		mon(2)=29
	endif
110			nd(i)=0
	if (month(i)==1) then
		nd(i)=day(i)
	else
		do j=1,month(i)-1
			nd(i)=nd(i)+mon(j)
		enddo
		nd(i)=nd(i)+day(i)
	endif
enddo
close (1)
close (2)
close (3)

	!       model simulation
do i=1,nrows
	do j=1,ncols
		s_int(i,j)=0.0			!initial interception storage
		s_dep(i,j)=0.0			!initial depression storage
		if (n1>0) then
			do k=1,n1
				out_rs(k,i,j)=0.0
			enddo
		endif
		if (n2>0) then
			do k=1,n2
				out_ri(k,i,j)=0.0
			enddo
		endif
		if (n3>0) then
			do k=1,n3
				out_rg(k,i,j)=0.0
			enddo
		endif
		if (n4>0) then
			do k=1,n4
				out_sm(k,i,j)=0.0
			enddo
		endif
		if (n5>0) then
			do k=1,n5
				out_et(k,i,j)=0.0
			enddo
		endif
	enddo
enddo

if (k_ss<0.0) then
	open (16,file =trim(WetSpa_WrkDir)//'\ArcView\ASCii\moisture.asc',status='old')
    do j=1,6
	read (16,*) help1(j), help2(j)
    enddo
	do i=1,nrows
		read (16,*) (sm(i,j),j=1,ncols)
		do j=1,ncols
			if (porosity(i,j)>0.0 .and. sm(i,j)>0.0) then
				sm(i,j)=sm(i,j)*porosity(i,j)		!initial soil moisture
			else
				sm(i,j)=-999.0
			endif
		enddo
	enddo
	close (16)
else
	do i=1,nrows
		do j=1,ncols
			if (fieldcap(i,j)>0.0) then
				sm(i,j)=max(0.0,fieldcap(i,j)*k_ss)		!initial soil moisture
			else
				sm(i,j)=-999.0
		endif
		enddo
	enddo
endif

do i=0,nr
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
		qg_s(i,j)=0.0
	enddo
enddo
do k=1,nsubs
	slope_sub(k)=slope_sub(k)/cell_sub(k)
	kg_sub(k)=kg*slope_sub(k)/slope_tot	! base-flow recession coefficient
	v_eg(k)=0.0
	gt_s(0,k)=g0
enddo

do i=1,n4
	nsm(i)=0
enddo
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
		endif
	enddo
enddo

Partial_Days=0.0 
Partial_Hours=0.0 
Partial_Minutes=0.0
Partial_Seconds=0.0
Current_Days=0 
Current_Hours=0 
Current_Minutes=0 
Current_Seconds=0
Total_RunT=0.0
nunit=0		!cell unit
mmm=TimeJump +0  	! start row to announce model run time on screen
runtime=0
DD='99'
HH='99'
MM='99'
SS='99'
write (*,'(11x,a)')     "% Accomplished!      NRows         Cell#            Elapsed-time"
write (*,'(10x,a,6x,a)') Repeat(char(219), 45),"( Dd:Hh:Mm:Ss )"
do m=1,nrows
	if (m>mmm) then
		! initialize the system clock
		Call System_Clock(current_time)
		Call System_Clock(count_rate=Cr)
		Call System_Clock(count_max=Cm)
		Rate = real (Cr)
		Total_RunT=(current_time-start_time)/Rate
		mmm=mmm+TimeJump
		runtime=runtime+1
		progress=(real(runtime)/real(chunks))*100.0
		if 		(Total_RunT<60.0) then
			Current_Seconds=int(Total_RunT)
			Current_Minutes=0
			Current_Hours=0
			Current_Days=0
		elseIF	(Total_RunT>=60.0 .and. Total_RunT<3600.0) then
			Current_Minutes=int(Total_RunT/60.0)
			Partial_Minutes=(Total_RunT/60.0)-Current_Minutes
			Current_Seconds=int(Partial_Minutes*60.0)
			Current_Hours=0
			Current_Days=0
		elseIF	(Total_RunT>=3600.0 .and. Total_RunT<86400.0) then
			Current_Hours=int(Total_RunT/3600.0)		! hours in second
			Partial_Hours=(Total_RunT/3600.0)-Current_Hours
			Current_Minutes=int(Partial_Hours*60.0)
			Partial_Minutes=(Partial_Hours*60.0)-Current_Minutes
			Current_Seconds=int(Partial_Minutes*60.0)
			Current_Days=0
		else
			Current_Days=int(Total_RunT/86400.0)
			Partial_Days=(Total_RunT/86400.0)-Current_Days
			Current_Hours=int(Partial_Days*24.0)		
			Partial_Hours=(Partial_Days*24.0)-Current_Hours
			Current_Minutes=int(Partial_Hours*60.0)
			Partial_Minutes=(Partial_Hours*60.0)-Current_Minutes
			Current_Seconds=Partial_Minutes*60.0		! minutes in second
		endif
		! 	--------> Converting integer to STRING:		write(MyString, '(i2.2)') integer_number 	
		write(DD,'(i2.2)') Current_Days
		write(HH,'(i2.2)') Current_Hours
		write(MM,'(i2.2)') Current_Minutes
		write(SS,'(i2.2)') Current_Seconds
		Elapsed_time=DD//":"//HH//":"//MM//":"//SS
		write(*,'(10x,a1,4x,i6,6x,a1,3x,i6,4x,a1,3x,i6,3x,a1,1x,a3,4x,a11)') Char(219),&
		int(progress),Char(219),m,Char(219),nunit,Char(219),"-->",Elapsed_time
	endif
	DO n=1,ncols
		if (shed(m,n)<0 .or. runoff_co(m,n)<0.0 .or. thiessen_p(m,n)<0.0 &
		.or. slope(m,n)<0.0 .or. porosity(m,n)<0.0 .or. rootdepth(m,n)<0.0) then
			 GOTO 200
		endif
		nunit=nunit+1								!cell unit
		do j=0,nr
			qs_cell(j)=0.0
			qi_cell(j)=0.0
		enddo
		do i=0,nr
			tt0=year(i)*1000000+month(i)*10000+day(i)*100+hour(i)
!			Precipitation and PET for each grid cell
			v_rain=p(thiessen_p(m,n),i)
			If( v_rain<0.0) then
				Print*,"Error: There is negative value(s) in rainfall time series! Line:",i+1
				Print*," This is a continuous modelling, hence there hqve to be no missing values or gaps in the rain series."
				Print*," First, construct the missing values, then run the model again!"
				Stop
			endif
			v_pet=pet(thiessen_e(m,n),i)*k_ep
!			snowmelt
			if (k_snow>=0.0) then
				t_cell=t(thiessen_t(m,n),i)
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
				else if (snow(m,n)>0.0) then
					v_sm=k_snow*(t_cell-T0)*dt/24.0+k_rain*v_rain*(t_cell-T0)*dt/24.0
					v_sm=min(v_sm,snow(m,n))
					snow(m,n)=snow(m,n)-v_sm
					snow(m,n)=max(0.0,snow(m,n))
				endif
			else
				v_sm=0.0
			endif
	!       interception
			if (v_rain>0.0 .or. s_int(m,n)>0.0) then
				help0=(1.0+sin(2.0*pi*(nd(i)-87.0)/365.0))**1.35
				cap_i=interc_min(m,n)+(interc_max(m,n)-interc_min(m,n))*help0/2.55
				if (v_pet<s_int(m,n)) then
					v_ei=v_pet				!evaporation from interception storage						
				else
					v_ei=s_int(m,n)
				endif
				if (v_rain<=(cap_i-s_int(m,n))) then
					v_interc=v_rain				!interception
				else
					v_interc=cap_i-s_int(m,n)
				endif
				s_int(m,n)=s_int(m,n)+v_interc-v_ei	!interception storage
				v_netp=v_rain-v_interc				!net rainfall to the ground
			else
				v_ei=0.0
				v_interc=0.0
				s_int(m,n)=0.0
				v_netp=0.0
			endif
	!		rainfall excess and infiltration
			v_netp=v_netp+v_sm			!!!!!!!!!!!!!!!!!!!!!!!!!!!!
			if (v_netp>0.0) then
				if (v_netp>=p_max) then
					cp=1.0
				else
					cp=k_run-(k_run-1.0)*v_rain/p_max
				endif
				if (runoff_co(m,n)>0.99) then
					v_run=1.0
				else if (interc_max(m,n)<0.01) then		! for urban and built-up area or snow and icy cover or water bodies
					v_run=k_imp_cell(m,n)+(runoff_co(m,n)-k_imp_cell(m,n))*&
					(sm(m,n)/porosity(m,n))**cp    
					v_run=max(0.0,v_run)
				else 	
					v_run=runoff_co(m,n)*(sm(m,n)/porosity(m,n))**cp
					v_run=max(0.0,v_run)
				endif   
				v_rs=v_netp*v_run				!rainfall excess
				v_infil=v_netp*(1.0-v_run)			!infiltration
				if (sm(m,n)>0.9*porosity(m,n)) then		!for saturation overland flow
					v_rs=v_netp
					v_infil=0.0
				endif
			else
				v_rs=0.0
				v_infil=0.0
			endif
	!   depression and overland flow
			if (v_rs>0.0 .and. depression(m,n)>0.0) then
				if ((v_pet-v_ei)<s_dep(m,n)) then
					v_ed=v_pet-v_ei			!evaporation from depression storage
				else
					v_ed=s_dep(m,n)
				endif
				s_dep1=s_dep(m,n)
				v_crain=v_rs-depression(m,n)*LOG(1.0-s_dep(m,n)/depression(m,n))
				v_depre=v_rs*EXP(0.0-v_crain/depression(m,n))	!depression
				s_dep(m,n)=max(0.0,s_dep(m,n)+v_depre-v_ed)	!depression storage
				if (s_dep(m,n)>=depression(m,n)) then
					v_depre=depression(m,n)-s_dep1
					s_dep(m,n)=depression(m,n)
				endif
				v_rs=max(0.0,v_rs-v_depre)				!overland flow
			else if (s_dep(m,n)>0.0) then
				if ((v_pet-v_ei)<s_dep(m,n)) then
					v_ed=v_pet-v_ei
				else
					v_ed=s_dep(m,n)
				endif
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
			endif
!			evapo+transpiration from soil
			if (sm(m,n)>residual(m,n)) then
				if (sm(m,n)<fieldcap(m,n)) then
					v_es=(v_pet-v_ei-v_ed)*((sm(m,n)-wilting(m,n))/(fieldcap(m,n)-wilting(m,n)))
				else
					v_es=max(0.0,v_pet-v_ei-v_ed)
				endif
			else
				v_es=0.0
			endif
			if (interc_max(m,n)<0.01) then
				v_es=v_es*0.3	!for urban areas				
			endif
			!			groundwater recharge and interflow
			temp1=porosity(m,n)-v_es-residual(m,n)
			if ((sm(m,n)-v_es)>fieldcap(m,n)) then	!percolation
				v_perco=conductivity(m,n)*((sm(m,n)-v_es-residual(m,n))/temp1)**poreindex(m,n)	! Percolation out of root zone over the time interval (mm)
			else
				v_perco=0.0
			endif
			temp2=sm(m,n)-v_es-v_perco-residual(m,n)
			if ((sm(m,n)-v_es-v_perco)>fieldcap(m,n)) then	!inter-flow	is assumed to occur after percolation and cease when soil moisture is lower than the field capacity.
				v_ri=ki*slope(m,n)*conductivity(m,n)*(temp2/temp1)**poreindex(m,n)	! v_ri: Amount of inter-flow out of the cell (mm)
			else
				v_ri=0.0
			endif
!			flow routing
			if (v_rs>0.0) then						
				do k=uh_min(nunit),uh_max(nunit)
					nt=k+i+1		!time step 
					if (nt <= nr) qs_cell(nt)=qs_cell(nt)+v_rs/1000.0*uh(nunit,k)*area/dt/3600.0
				enddo
			endif
			if (v_ri>0.0) then
				do k=uh_min(nunit),uh_max(nunit)
					nt=k+i+1		!time step 
					if (nt <= nr) qi_cell(nt)=qi_cell(nt)+v_ri/1000.0*uh(nunit,k)*area/dt/3600.0
				enddo
			endif									
			if (lchoice==1) then	
				qs(i)=qs(i)+qs_cell(i)		!summation of qs_cell	
				qi(i)=qi(i)+qi_cell(i)		!summation of qi_cell
			else
				qs_s(i,shed(m,n))=qs_s(i,shed(m,n))+qs_cell(i)
				qi_s(i,shed(m,n))=qi_s(i,shed(m,n))+qi_cell(i)
			endif
!			water balance
180			sm(m,n)=sm(m,n)+v_infil-v_es-v_perco-v_ri
			rain_h(i)=rain_h(i)+v_rain/ncell
			if (k_snow>=0.0) then
				temp(i)=temp(i)+t_cell/ncell
			endif
			interc_h(i)=interc_h(i)+v_interc/ncell
			sm_h(i)=sm_h(i)+sm(m,n)/ncell
			infil_h(i)=infil_h(i)+v_infil/ncell
			et(m,n)=(v_ei+v_ed+v_es)
			et_h(i)=et_h(i)+et(m,n)/ncell
			rs_h(i)=rs_h(i)+v_rs/ncell
			ri_h(i)=ri_h(i)+v_ri/ncell
			perco_s(i,shed(m,n))=perco_s(i,shed(m,n))+v_perco/cell_sub(shed(m,n))
			pet_s(i,shed(m,n))=pet_s(i,shed(m,n))+v_pet/cell_sub(shed(m,n))
			et_s(i,shed(m,n))=et_s(i,shed(m,n))+et(m,n)/cell_sub(shed(m,n))
!			Spatial output calculation
			if (Spatial_outputs(1)>0) then
				do k=1,Spatial_outputs(1)
					if (tt0>=tt(1,k,1) .and. tt0<=tt(1,k,2)) then
						out_rs(k,m,n)=out_rs(k,m,n)+v_rs
					endif
				enddo
			endif
			if (Spatial_outputs(2)>0) then
				do k=1,Spatial_outputs(2)
					if (tt0>=tt(2,k,1) .and. tt0<=tt(2,k,2)) then
						out_ri(k,m,n)=out_ri(k,m,n)+v_ri
					endif
				enddo
			endif
			if (Spatial_outputs(3)>0) then
				do k=1,Spatial_outputs(3)
					if (tt0>=tt(3,k,1) .and. tt0<=tt(3,k,2)) then
						out_rg(k,m,n)=out_rg(k,m,n)+v_perco
					endif
				enddo
			endif
			if (Spatial_outputs(4)>0) then
				do k=1,Spatial_outputs(4)
					if (tt0>=tt(4,k,1) .and. tt0<=tt(4,k,2)) then
						out_sm(k,m,n)=out_sm(k,m,n)+sm(m,n)
						if (nunit==1) then
							nsm(k)=nsm(k)+1
						endif
					endif
				enddo
			endif
			if (Spatial_outputs(5)>0) then
				do k=1,Spatial_outputs(5)
					if (tt0>=tt(5,k,1) .and. tt0<=tt(5,k,2)) then
						out_et(k,m,n)=out_et(k,m,n)+et(m,n)
					endif
				enddo
			endif
		enddo
200		continue
	enddo
enddo
write (*,'(10x,a)') Repeat(char(219), 45)
print *
print *, Repeat(CHAR(220), 78)
print *
!	integration
	write(Units, '(i4.4)') ModelCalls_nr
!	groundwater reservoir
Inquire (file =trim(WetSpa_WrkDir)//'\Model\Input\Q.txt',exist=Q_exist)
if (Q_exist) then
	open(10, file =trim(WetSpa_WrkDir)//'\Model\Input\Q.txt',status='old',&
	action='read')
	read(10,*)
else
	write (*,'(A)') "Warning: File Q.txt doesn't exist in the Model input folder for evaluating the model performance."
endif
open (3,file =trim(WetSpa_WrkDir)//'\Model\output\Balance.txt')
open (4,file =trim(WetSpa_WrkDir)//'\Model\output\Q_tot.txt')
if (lchoice==1 .and. nq_sub>0) then
	open (8,file =trim(WetSpa_WrkDir)//'\Model\output\Q_sub.txt')
endif
if (nq_sub<10) write(nCopy,'(i1)') nq_sub
if (nq_sub>=10 .and. nq_sub<100) write(nCopy,'(i2)') nq_sub
if (nq_sub>=100 .and. nq_sub<1000) write(nCopy,'(i3)') nq_sub
if (nq_sub>=1000 .and. nq_sub<10000) write(nCopy,'(i4)') nq_sub
if (nq_sub>=10000 .and. nq_sub<100000) write(nCopy,'(i5)') nq_sub
if (nq_sub>=100000) write(nCopy,'(i6)') nq_sub

if (Q_exist) then
	if (k_snow<0.0) then
		write (3,120)
		write (4,1400)
	else
		write (3,125)
		write (4,1450)
	endif
else
	if (k_snow<0.0) then
		write (3,120)
		write (4,130)
	else
		write (3,125)
		write (4,135)
	endif
endif
120     format ('YyyY Mm Dd Hh    Rainfall    Intercep    SoilMois    Infiltra    Evaporat    Percolat    S_runoff    IntrFlow    GWaterFl    Runoff_T    Delta_GW')
1400     format ('YyyY Mm Dd Hh    Rainfall    S.Runoff    Intrflow    G_WaterF    Tot_Flow    Residual')

125     format ('YyyY Mm Dd Hh    Rainfall    Intercep    SoilMois    Infiltra    Evaporat    Percolat    S_runoff    IntrFlow    GWaterFl    Runoff_T    Delta_GW        T(°C)')
1450     format ('YyyY Mm Dd Hh    Rainfall    S.Runoff    Intrflow    G_WaterF    Tot_Flow    Residual    T(°c)')

130     format ('YyyY Mm Dd Hh    Rainfall    S.Runoff    Intrflow    G_WaterF    Tot_Flow')

135     format ('YyyY Mm Dd Hh    Rainfall    S.Runoff    Intrflow    G_WaterF    Tot_Flow        T(°c)')

if (lchoice==1 .and. nq_sub>0) then
	write(8,80) (no_sub(i),i=1,nq_sub)
80	format("    year   month      day     hour",'//nCopy//'i9)
endif
 write (*,*)
 write(nCopy,'(i10)') nq_sub	

write(9099, '("YyyY.Mm.Dd.HhQq Q_observed(m³/s) Q_calculated(m³/) Residuals(m³/)")')
do i=1,nr
	nriver=0													!number of channels
	v_egmin=0.0
	do j=1,nsubs
		if(i==j) write (*,'(a)',advance='no') Char(219)
		nriver=nriver+1
		v_rg=kg_sub(j)*gt_s(i-1,j)**GWS_Exp		!non-linear reservoir groundwater storage
!		v_rg=kg_sub(j)*gt_s(i-1,j)**1.0		!linear reservoir
		qg_s(i,j)=v_rg*cell_sub(j)*area/1000.0/dt/3600.0	
		v_eg(j)=(pet_s(i,j)-et_s(i,j))*gt_s(i-1,j)/g_max		! Average evapotranspiration from groundwater storage (mm)
		gt_s(i,j)=gt_s(i-1,j)+perco_s(i,j)-v_rg-v_eg(j)			! Average groundwater storage of the subbasin j at time i (mm)
		perco_h(i)=perco_h(i)+perco_s(i,j)*cell_sub(j)/ncell
		rg_h(i)=rg_h(i)+v_rg*cell_sub(j)/ncell
		gt_h(i)=gt_h(i)+gt_s(i,j)*cell_sub(j)/ncell
		if (v_eg(j)>0.0) then										!total evapotranspiration
			et_h(i)=et_h(i)+v_eg(j)*cell_sub(j)/ncell
			v_egmin=max(v_egmin,v_eg(j))
		endif
		!base-flow routing
		do k=uhr_min(nriver),uhr_max(nriver)
			nt=k+i
			if (nt <= nr) qg(nt)= qg(nt) + qg_s(i,j) * uh_river(nriver,k)
		enddo
!		discharge at sub-watershed outlet
		if (Lchoice .NE. 1) then
			if (nq_sub>0) then						
				do m=1,nq_sub
					if (j==no_sub(m)) then
						qs_s(i,m)=qs_s(i,m)+qi_s(i,m)+qg_s(i,m)
					endif
				enddo
			endif
!			outflow at watershed outlet
			do k=uhr_min(nriver),uhr_max(nriver)			!river damping
				nt=k+i
				if (nt <= nr) qs(nt)=qs(nt)+qs_s(i,j)*uh_river(nriver,k)
				if (nt <= nr) qi(nt)=qi(nt)+qi_s(i,j)*uh_river(nriver,k)
			enddo
		endif
	enddo
	if (Spatial_outputs(5)>0 .and. v_egmin>0.0) then	 
		do k=1,Spatial_outputs(5)
			do m=1,nrows
				do n=1,ncols
					if (shed(m,n)>0 .and. tt0>=tt(5,k,1) .and. tt0<=tt(5,k,2)) then
						out_et(k,m,n)=out_et(k,m,n)+v_eg(shed(m,n))
					endif
				enddo
			enddo
		enddo
	endif
	!	discharge and water balane output
	Q_tot=qs(i)+qi(i)+qg(i)

	if (Q_exist) then
		read(10,*) help,help,help,hour_quarter(i),Q_Obs
		write(YyyY,'(i4.4)') year(i)
		write(MM,'(i2.2)') month(i)
		write(DD,'(i2.2)') day(i)
		write(HrQr,'(i4.4)') int(hour_quarter(i)*100.0)
		TimeStep_YYYYMMDDHH=YyyY//'.'//MM//'.'//DD//'.'//HrQr
		write(9099,'(A15,3(F12.4,4x))') TimeStep_YYYYMMDDHH,Q_Obs,Q_tot,Q_Obs-Q_tot
		if (k_snow>=0.0) then
			write(4,'(i4,1x,i2.2,1x,i2.2,1x,i2.2,1x,100(f11.4,1x))') year(i),month(i),day(i),hour(i),&
			rain_h(i),qs(i),qi(i),qg(i),Q_tot,Q_Obs-Q_tot,temp(i)
			write(3,'(i4,1x,i2.2,1x,i2.2,1x,i2.2,1x,100(f11.4,1x))') year(i),month(i),day(i),hour(i),&
			rain_h(i),interc_h(i),sm_h(i),infil_h(i),et_h(i),perco_h(i),rs_h(i),ri_h(i),rg_h(i),&
			rs_h(i)+ri_h(i)+rg_h(i),gt_h(i),temp(i)
		else
			write(4,'(i4,1x,i2.2,1x,i2.2,1x,i2.2,1x,100(f11.4,1x))') year(i),month(i),day(i),hour(i),&
			rain_h(i),qs(i),qi(i),qg(i),Q_tot,Q_Obs-Q_tot
			write(3,'(i4,1x,i2.2,1x,i2.2,1x,i2.2,1x,100(f11.4,1x))') year(i),month(i),day(i),hour(i),&
			rain_h(i),interc_h(i),sm_h(i),infil_h(i),et_h(i),perco_h(i),rs_h(i),ri_h(i),rg_h(i),&
			rs_h(i)+ri_h(i)+rg_h(i),gt_h(i)
		endif
	else
		if (k_snow>=0.0) then
			write(4,'(i4,1x,i2.2,1x,i2.2,1x,i2.2,1x,100(f11.4,1x))') year(i),month(i),day(i),hour(i),&
			rain_h(i),qs(i),qi(i),qg(i),Q_tot,temp(i)
			write(3,'(i4,1x,i2.2,1x,i2.2,1x,i2.2,1x,100(f11.4,1x))') year(i),month(i),day(i),hour(i),&
			rain_h(i),interc_h(i),sm_h(i),infil_h(i),et_h(i),perco_h(i),rs_h(i),ri_h(i),rg_h(i),&
			rs_h(i)+ri_h(i)+rg_h(i),gt_h(i),temp(i)
		else
			write(4,'(i4,1x,i2.2,1x,i2.2,1x,i2.2,1x,100(f11.4,1x))') year(i),month(i),day(i),hour(i),&
			rain_h(i),qs(i),qi(i),qg(i),Q_tot
			write(3,'(i4,1x,i2.2,1x,i2.2,1x,i2.2,1x,100(f11.4,1x))') year(i),month(i),day(i),hour(i),&
			rain_h(i),interc_h(i),sm_h(i),infil_h(i),et_h(i),perco_h(i),rs_h(i),ri_h(i),rg_h(i),&
			rs_h(i)+ri_h(i)+rg_h(i),gt_h(i)
		endif
	endif
	! Converting number of columns to a character string, nCopy!
	if (nq_sub>0) then
		write(8,'(i4,1x,i2,1x,i2,1x,i2,1x,'//nCopy//'(f11.4,1x))') year(i),month(i),day(i),hour(i),&
		(qs_s(i,j),j=1,nq_sub)
	endif
enddo
close (3)
close (4)
close (8)
close (9099)
 write (*,*)
!________________________________________________________________________________________________________
!                                      Spatial output 
!________________________________________________________________________________________________________
! write(string, fmt) number
write(nCopy,'(i10)') ncols	! Converting number of columns to a character string, nCopy!
	if (Spatial_outputs(1)>0) then
		do k=1,Spatial_outputs(1)
			if (k<10) then		 
				open (5,file =trim(WetSpa_WrkDir)//'\Model\output\runoff'//name1(k)//'.asc')
			else
				open (5,file =trim(WetSpa_WrkDir)//'\Model\output\runoff'//name2(k)//'.asc')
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
230	format ('//nCopy//'f10.3)
	if (Spatial_outputs(2)>0) then
		do k=1,Spatial_outputs(2)
			if (k<10) then		 
				open (5,file =trim(WetSpa_WrkDir)//'\Model\output\interflow'//name1(k)//'.asc')
			else
				open (5,file =trim(WetSpa_WrkDir)//'\Model\output\interflow'//name2(k)//'.asc')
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
	if (Spatial_outputs(3)>0) then
		do k=1,Spatial_outputs(3)
			if (k<10) then		 
				open (5,file =trim(WetSpa_WrkDir)//'\Model\output\recharge'//name1(k)//'.asc')
			else
				open (5,file =trim(WetSpa_WrkDir)//'\Model\output\recharge'//name2(k)//'.asc')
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
	if (Spatial_outputs(4)>0) then
		do k=1,Spatial_outputs(4)
			if (k<10) then		 
				open (5,file =trim(WetSpa_WrkDir)//'\Model\output\moisture'//name1(k)//'.asc')
			else
				open (5,file =trim(WetSpa_WrkDir)//'\Model\output\moisture'//name2(k)//'.asc')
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
	if (Spatial_outputs(5)>0) then
		do k=1,Spatial_outputs(5)
			if (k<10) then		 
				open (5,file =trim(WetSpa_WrkDir)//'\Model\output\evaporation'//name1(k)//'.asc')
			else
				open (5,file =trim(WetSpa_WrkDir)//'\Model\output\evaporation'//name2(k)//'.asc')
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
return
end SUBROUTINE fullmodel

!========================================================================!
!========================================================================!
!========================================================================!
Subroutine ModelCalls(ModelCalls_nr,WetSpa_WrkDir,WatershedName)
 implicit none
real(8)		:: T1, T2, T3, Rate,Total_RunT
integer		:: Call_Nr,ModelCalls_nr,Line_Number
 character(8)  	:: date,Time_call
 character(10) 	:: time,Date_call
 character(5)  	:: zone
 character(4)	:: Year
 character(2)	:: Month,Day,Hour,Minute,Second
 integer		:: values(8),i,j,k,Length
 character*112	:: Line_Text,ModelCalls_txt
 integer		:: Len_CWD,Len_WetSpa
 character(len=512) 	:: FirstLine,WetSpa_WrkDir,filename,&
 Title,subTitle,WatershedName,ForTheCase
Logical	:: IsThere
!-----------> Get date and time
 call date_and_time(date,time,zone,values)
 call date_and_time(DATE=date,ZONE=zone)
 call date_and_time(TIME=time)
 call date_and_time(VALUES=values)
 call date_and_time(VALUES=values)

ModelCalls_nr=ModelCalls_nr+1
write (Year, '(i4)') values(1)
write (Month, '(i2.2)') values(2)
write (Day,'(i2.2)') values(3)
Date_call=Day//'/'//Month//'/'//Year
write (Hour,'(i2.2)') values(5)
write (Minute,'(i2.2)') values(6)
write (Second,'(i2.2)') values(7)
Time_call=Hour//':'//Minute//':'//Second

filename=trim(WetSpa_WrkDir)//'\Model\PROGRAM\Distributed_ModelCalls.txt'
Inquire(file =trim(filename),exist=IsThere)
Title="=== Total WetSpa distributed model runs called by PEST program ==="
subTitle="Model run   Call#      Date       Time    Runtime"
ForTheCase='for the case: '// trim(WatershedName)
Length=66-Len(trim(ForTheCase))
If (Length>3) Length=int(length/2) - 2
If (Length<=0) Length=0

FirstLine=' '
j=0
If (IsThere) then
	open(10, file=trim(filename),status='old',action='read')
	do
		read (10,'(A)', end=11) FirstLine
		if (FirstLine==Title) j=1
	enddo
11	close(10)
else
	open(10, file =trim(filename),status='new',action='write')
endif

ModelCalls_nr=0
if (Len(trim(FirstLine))==0) then
	call system ('echo '//Title//' >>'//trim(filename))
	call system ('echo '//Repeat('=',66)//' >>'//trim(filename))
	call system ("echo "//subTitle//" >>"//trim(filename))
	open(10, file =trim(filename),status='old',position='append',action='write')
	write (10,'(A10,1x,i6,2x,A10,2x,A8)') "Start---->",ModelCalls_nr+1,&
	Date_call,Time_call
	close (10)
else
	open(10, file =trim(filename),status='old',action='read')
	do
		read (10,'(a)', end=555) Line_Text
		k=Scan (Line_Text(11:18), "0123456789")
		if(k>0) then
			ModelCalls_txt=Line_Text(11:18)
			read(ModelCalls_txt,'(i7)') i
			ModelCalls_nr=max(ModelCalls_nr,i)
		endif
	enddo
555 close(10)
	open(10, file =trim(filename),status='old',position='append',action='write')
	ModelCalls_nr=ModelCalls_nr+1
	if (j==0) Write(10,*) 
	if (j==0) Write(10,'(a)') Title
	if (j==0 .and. Length>0) Write(10,'(1x,3(a,1x))') Repeat('_',length),&
	trim(ForTheCase), Repeat('_',length)
	if (j==0 .and. Length==0) Write(10,'(a)') trim(ForTheCase)	
	if (j==0) Write(10,'(a)') Repeat('=',66)
	if (j==0) Write(10,'(a)') subTitle
	write (10,'(A10,1x,i6,2x,A10,2x,A8)') "Start---->",ModelCalls_nr,&
	Date_call,Time_call
	print*
	close (10)
endif
Print*
500 continue
return
end Subroutine ModelCalls

!========================================================================!
!========================================================================!
!========================================================================!
Subroutine ModelRunTime(T1,T2,WetSpa_WrkDir,ModelCalls_nr,&
Date_call,Time_call,start_time)
implicit none
! ***************************************************
real(8)		:: T1, T2, T3, Rate,Total_RunT
integer				:: ModelCalls_nr
integer				:: start_time,end_time,current_time
integer				:: Cr	! system_clock count rate
integer				:: Cm	! system_clock count max
integer	i,j,k,l,m,n

 character(8)  		:: date,Time_call,Time_call_end
 character(10) 		:: time,Date_call,Date_call_end
 character(5)  		:: zone
 character(4)		:: Year
 character(2)		:: Month,Day,Hour,Minute,Second
 integer			:: values(8)
 character(len=512) 	:: WetSpa_WrkDir
 Logical			:: exist
! ---------------------------------------------------
 call CPU_TIME(T3)

! initialize the system clock
 Call System_Clock(end_time)
 Call System_Clock(count_rate=Cr)
 Call System_Clock(count_max=Cm)
 Rate = real (Cr)

!-----------> Get date and time
 call date_and_time(date,time,zone,values)
 call date_and_time(DATE=date,ZONE=zone)
 call date_and_time(TIME=time)
 call date_and_time(VALUES=values)
write (Year, '(i4)') values(1)
write (Month, '(i2.2)') values(2)
write (Day,'(i2.2)') values(3)
Date_call_end=Day//'/'//Month//'/'//Year
write (Hour,'(i2.2)') values(5)
write (Minute,'(i2.2)') values(6)
write (Second,'(i2.2)') values(7)
Time_call_end=Hour//':'//Minute//':'//Second

Inquire (file =trim(WetSpa_WrkDir)//'\Model\PROGRAM\Distributed_ModelCalls.txt',&
exist=exist)
if (exist) then
	open(10, file =trim(WetSpa_WrkDir)//'\Model\PROGRAM\Distributed_ModelCalls.txt',&
	status='old',position='append',action='write')
else
	open(10, file =trim(WetSpa_WrkDir)//'\Model\PROGRAM\Distributed_ModelCalls.txt',&
	status='new',action='write')
	write (10,'(5A10)') "Model run ","  Call#   ","   Date  ","    Time  ", "  Runtime "
endif
Total_RunT=(end_time-start_time)/Rate

if ((Total_RunT)<60.001) write (10,'(A10,1x,A6,2x,A10,2x,A8,1x,F4.1,9a)') "Finish--->",&
"",Date_call_end,Time_call_end,(Total_RunT)," seconds."

if ((Total_RunT)>60.001 .and. (Total_RunT)<3600.01) write (10,'(A10,1x,A6,2x,A10,2x,A8,1x,F5.2,9a)') &
"Finish--->","",Date_call_end,Time_call_end,(Total_RunT)/60.0," minutes."

if ((Total_RunT)>3600.001 .and. (Total_RunT)<86400.01) write (10,'(A10,1x,A6,2x,A10,2x,A8,1x,F7.3,7a)') &
"Finish--->","",Date_call_end,Time_call_end,(Total_RunT)/3600.0," hours."

if ((Total_RunT)>86400.001) write (10,'(A10,1x,A6,2x,A10,2x,A8,1x,F10.4,6a)') "Finish--->","",Date_call_end,&
Time_call_end,(Total_RunT)/86400.0," days."

print*
print*
print*

write (*,'(5A10)') "Model run ","  Call#   ","   Date  ","    Time  ","  Runtime "

if ((Total_RunT)<60.001) write (*,'(A10,1x,A6,2x,A10,2x,A8,1x,F4.1,9a)') "Finish--->",&
"",Date_call_end,Time_call_end,(Total_RunT)," seconds."

if ((Total_RunT)>60.001 .and. (Total_RunT)<3600.01) write (*,'(A10,1x,A6,2x,A10,2x,A8,1x,F5.2,9a)') &
"Finish--->","",Date_call_end,Time_call_end,(Total_RunT)/60.0," minutes."

if ((Total_RunT)>3600.001 .and. (Total_RunT)<86400.01) write (*,'(A10,1x,A6,2x,A10,2x,A8,1x,F7.3,7a)') &
"Finish--->","",Date_call_end,Time_call_end,(Total_RunT)/3600.0," hours."

if ((Total_RunT)>86400.001) write (*,'(A10,1x,A6,2x,A10,2x,A8,1x,F10.4,6a)') "Finish--->","",Date_call_end,&
Time_call_end,(Total_RunT)/86400.0," days."

print*
close (10)

return
end Subroutine