!_______________________________________________________________________________________________________|
	                           Program WetSpa_Distributed
!_______________________________________________________________________________________________________|
     Implicit None
!_______________________________________________________________________________________________________|
integer				:: i,j,m,n,k,l,p,q,r,s,t,ipos,ipos_T,ipos_F,&
n_Spatial_Maps,Spatial_periods
integer :: n1,n2,n3,n4,n5,n6,ne,nt,np,nQ_sub,nr,nsize,nu,ntt,&
nsubs,ModelCalls_nr,n_Par
integer				:: Len_CWD,Len_WetSpa,nRPT,nCell,ncols,nrows
integer				:: start_time,end_time,current_time
integer				:: Exit_S=0,my_IO_stat,err,Check_Input
integer				:: CMD_S=0
integer				:: lchoice	! 	Lchoice=1 ==> for simulating Cells --> Basin outlet / 
!									Lchoice=2 ==> for simulating Cells --> Main river --> Basin outlet
integer, parameter	:: SimInfo=10
integer 			:: year,year1,year2
integer 			:: month, day, hour,month1, day1, hour1, month2, day2, hour2
integer*8			:: Ldate,Ldate1_Cal,Ldate2_Cal, Ldate1_Val,&
Ldate2_Val			! start and end of calibration and validation periods
integer				:: Len_Destination, Len_Target
real(8)		:: T1, T2, T3, Rate,T4,TimeLeft,Total_RunT
real(8)		:: ki,kg,GWS_Exp			!interflow scaling factor and baseflow recession coefficient
real(8)		:: k_ss,k_ep				!intial soil moisture vs field capacity and plant coefficient
real(8)		:: g0,g_max					!initial and maximum groundwater storage
real(8)		:: k_imp,kc,cg				!impervious percentage for urban areas
real(8)		:: K_Snow,k_rain			!temperature and rainfall coefficient for snow melt
real(8)		:: k_run					!rainfall intensity adjusting coefficient for runoff coefficient	 
real(8)		:: p_max					!maximum rainfall intensity used for calculating runoff coefficient
real(8)		:: T0,Dt					!temperature threshold for calculating snow-melt
real(8),dimension(12)	:: WGP
 character(8)  			:: Time_call,Time_call_end
 character(10) 			:: Date_call,Date_call_end
 character(len=512) 		:: CWD,WetSpa_WrkDir,WatershedName
 character(len=512) 		:: message="", Target, Destination,filename
 character(LEN=77) 		:: Help_1, Help_2			!Help variables
 character(LEN=13) 		:: Help1(6), Help2(6), Help, AuxilaryVariable	!Help variables
 character(LEN=4) 		:: MCalls_txt
 character(8)		:: DATE,Date_Value
 character(6)		:: TIME
 character(5)		:: ZONE
 character(4)		:: CHARACTER_Year,Units
 character(2)		:: CHARACTER_Month,CHARACTER_Day,DD,HH,MM,SS
 CHARACTER (len=512)	:: Mean_Execuable,IUH_Execuable,Model1_Execuable,&
Model2_Execuable, Evalu_Execuable,Thiessen_Execuable,Item(99),InfoFile,&
Mean_SP,Subbasin_P,Subbasin_E,Subbasin_T,UH_Cell_h,UH_Sub_s,&
LineText,Notification,Watershed_ASCii,ASCii_Folder,ASCii_Source,&
Input_Folder,Output_Folder,Input_txt
 CHARACTER(1000)	:: Line,my_IO_msg,my_err_msg
 CHARACTER*1		:: Karakter(0:10000)
 Character,parameter:: Tab=Char(9)	

 logical 			:: exist,IsThere,SimInfo_exist,Evalu_exist, Q_exist,&
Mean_IsThere,ThiessenP_IsThere,ThiessenE_IsThere,IUHcell_IsThere,&
IUHsub_IsThere,NotifyMe,ASCii_Exist,ASCiiFolder_Exist,Input_Exist,&
Output_Exist,InputTXT_IsThere
!_______________________________________________________________________________________________________|
 NotifyMe=.true.	!  by default notification option is ON!
 
 call CPU_TIME (T1)
 Call System_Clock (start_time)
 
 call GETCWD(CWD)
 Len_CWD=Len(trim(CWD))
 If(CWD(Len_CWD:Len_CWD)=="m" .or. CWD(Len_CWD:Len_CWD)=="M") then
	Len_WetSpa=Len_CWD-14
 else
	Len_WetSpa=Len_CWD-15
 endif	

WetSpa_WrkDir=CWD(1:Len_WetSpa)	! finding location of WetSpa folder	..\..\WetSpa
nRPT=78

10 	Continue
! file and folders:
Input_Folder=trim(WetSpa_WrkDir)//'\Model\Input\'
Output_Folder=trim(WetSpa_WrkDir)//'\Model\Output\'
ASCii_Folder=trim(WetSpa_WrkDir)//'\ArcView\ASCii\'

InfoFile=trim(Input_Folder)//'SimInfo.txt'
Input_txt=trim(Input_Folder)//'Input.txt'
UH_Cell_h=trim(WetSpa_WrkDir)//'\Model\Output\UH_Cell_h.txt'
UH_Sub_s=trim(WetSpa_WrkDir)//'\Model\Output\UH_Sub_s.txt'
Watershed_ASCii=trim(ASCii_Folder)//'watershed.asc'

Inquire (file =trim(Infofile),exist=SimInfo_exist)
Inquire (file =trim(UH_Cell_h),exist=IUHcell_IsThere)
Inquire (file =trim(UH_Sub_s),exist=IUHsub_IsThere)
Inquire (file =trim(Watershed_ASCii),exist=ASCii_Exist)
inquire (file=ASCii_Folder, exist=ASCiiFolder_Exist)
inquire (file=Input_Folder, exist=Input_Exist)
inquire (file=Output_Folder, exist=Output_Exist)
inquire (file=Input_txt, exist=InputTXT_IsThere)

write (*,*) 	
write (*,*) 	
write (*,*) 	
print*, Repeat(char(219), 78)
print *
print*
print*, '                          WetSpa Distributed Model'
print *
print*, '                          simulation on grid scale'
print*, ' '
print *
print *, Repeat(char(219), 78)
write (*,*) 	
write (*,*)
!	--------------------► Checking Input.txt file format and structure
if (InputTXT_IsThere) then
	open(10, file =trim(Input_txt),status='old',action='read')
	read(10,*) Help
	read(10,*,IOSTAT=Check_Input) Dt	! the modelling time step in hour
	If (Check_Input/=0) then
		close (10)
		Notification= "Input.txt, illegal data with supplying the value of 'Dt'"
		Call Runtime_Error(Notification)
		Call Wait_aMoment()
		Call Create_InputTXT(Input_txt,InputTXT_IsThere,NotifyMe,WetSpa_WrkDir)	! Check Input.txt, in case needed create Input.txt
		Goto 10
	endif
	read (10,*) 
	read (10,*,IOSTAT=Check_Input) (WGP(i), i=1,12)
	If (Check_Input/=0) then
		close (10)
		Notification= "Input.txt, illegal data with supplying WetSpa global parameters!"
		Call Runtime_Error(Notification)
		Call Wait_aMoment()
		Call Create_InputTXT(Input_txt,InputTXT_IsThere,NotifyMe,WetSpa_WrkDir)	! Check Input.txt, in case needed create Input.txt
		Goto 10
	endif
	read (10,*, IOSTAT=Check_Input) Help, nQ_sub						
	If (Check_Input/=0) then
		close (10)
		Notification= "Input.txt, illegal data with supplying the value of 'nQ_sub'"
		Call Runtime_Error(Notification)
		Call Wait_aMoment()
		Call Create_InputTXT(Input_txt,InputTXT_IsThere,NotifyMe,WetSpa_WrkDir)	! Check Input.txt, in case needed create Input.txt
		Goto 10
	endif
	read (10,*) Help
	Do i=1,5
		if (i==1) Help_1= "surface runoff spatial maps"
		if (i==2) Help_1= "interflow spatial maps"
		if (i==3) Help_1= "groundwater-recharge spatial maps"
		if (i==4) Help_1= "soil moisture spatial maps"
		if (i==5) Help_1= "actual evapotranspiration spatial maps"
		read (10,*) Help
		read (10,*,IOSTAT=Check_Input) n_Spatial_Maps
		If (Check_Input/=0) then
			close (10)
			Notification= "Error in Input.txt:---"//char(16)//" check number of "//trim(Help_1)
			Call Runtime_Error(Notification)
			Call Wait_aMoment()
			Call Create_InputTXT(Input_txt,InputTXT_IsThere,NotifyMe,WetSpa_WrkDir)	! Check Input.txt, in case needed create Input.txt
			Goto 10
		endif
		if(n_Spatial_Maps>0) then
			do k=1,n_Spatial_Maps
				read (10,*,IOSTAT=Check_Input)	year1,month1, day1, hour1,&
				year2,month2, day2, hour2
				If (Check_Input/=0) then
					write(Help_2,'(i3.3)') k
					close (10)
					Notification= "Error in Input.txt:---"//char(16)//' '//trim(Help_1)//", Period # "//Help_2
					Call Runtime_Error(Notification)
					Call Wait_aMoment()
					Call Create_InputTXT(Input_txt,InputTXT_IsThere,NotifyMe,WetSpa_WrkDir)	! Check Input.txt, in case needed create Input.txt
					Goto 10
				endif
			enddo
		endif
	enddo
else
	Notification= "Input.txt doesn't exist in the model input folder.!"
	Call Runtime_Error(Notification)
	Call Create_InputTXT(Input_txt,InputTXT_IsThere,NotifyMe,WetSpa_WrkDir)	! Check Input.txt, in case needed create Input.txt
	Goto 10
endif

 Notification= "I/O status for Input.txt is 0 --"//char(16)//" the file format and structure is OK!"
 Call Notify(Notification,NotifyMe)

if (SimInfo_exist) then
	Notification= "SimInfo.txt exist in the model input folder!"
	Call Notify(Notification,NotifyMe)
	open(10, file =trim(Infofile),status='old',action='read')
	j=0
	do 
		read (SimInfo,'(A)',end=30) LineText
		ipos=scan(LineText,'#')
		ipos_T=scan(LineText,'#',.true.)
		ipos_F=scan(LineText,'#',.false.)
		if (ipos>0) then
			j=j+1 
			Item(j)=LineText(ipos_F+1:ipos_T-1)
		endif 
	enddo 
30	continue	
	WatershedName=Item(2)
	read (Item(3),'(i10)') Ldate1_Cal
	read (Item(4),'(i10)') Ldate2_Cal
	read (Item(5),'(i10)') Ldate1_Val
	read (Item(6),'(i10)') Ldate2_Val
	read (Item(7), '(i1)') Lchoice
	Evalu_Execuable=Item(8)
	read (Item(9), '(i1)') k
	if (k==1) then 
		NotifyMe=.true.
	else
		NotifyMe=.false.
	endif
	close (SimInfo)
	write (*,*)
	Notification= "Checking the availability of IUH files..."
	Call Notify(Notification,NotifyMe)
	write (*,*)
	If(.not. (IUHcell_IsThere .and. IUHsub_IsThere)) then 
		write (*,*)
		write (*,*)
		write (*,*)
		write (*,*) Char(16)//" IUH files are not available in the model OUTPUT folder!"
		write (*,*) "The model first need to calculate the instantaneous"//&
		 " unit hydrographs..."
		Call IUH(nsubs,ncols,nrows,nsize,NotifyMe,WetSpa_WrkDir,Dt,&
		ASCii_Folder) 	! ====>Create IUH files
		write (*,*)
		write (*,*)
		write (*,*)
	endif
else
	Call Simulation_Info(NotifyMe,WetSpa_WrkDir)	! to create SimInfo.txt
	Goto 10
endif
If (NotifyMe) then
	write (*,*) 	
	write(*, '(" applying to the catchment: ",A)') trim(WatershedName)	! Progress bar  1
	write (*,*) 	
	If (Lchoice==1) then
		write (*,*) 	
		Notification= "Distributed modelling choice: Cell ->  Basin Outlet"
		Call Notify(Notification,NotifyMe)
	elseif (Lchoice==2) then
		write (*,*) 	
		Notification= "Distributed modelling choice: Cell ->  Main River  ->  Basin Outlet"
		Call Notify(Notification,NotifyMe)
		write (*,*) 	
	else
		write (*,*) 	
		Notification= "Distributed modelling choice: Cell ->  Main River  ->  Basin Outlet"
		Call Notify(Notification,NotifyMe)
		write (*,*) 	
		Lchoice=1
	endif
endif 

If (.not. Output_Exist) then
	write (*,*)
	Notification= "Creating the model output folder ..\Model\Output\"
	Call Notify(Notification,NotifyMe)
	write (*,*)
	Call Execute_Command_Line('MD '//trim(Output_Folder))
Endif
If (.not. Input_Exist) then
	write (*,*)
	Notification= "Creating the model input folder ..\Model\Input\"
	Call Notify(Notification,NotifyMe)
	write (*,*)
	Call Execute_Command_Line('MD '//trim(Input_Folder))
Endif

If (ASCii_Exist) then
	open (1, file =trim (Watershed_ASCii),status='old')
else
	Notification= "Either ASCII files don''t exist or the folder path is not correct!"
	Call Runtime_Error(Notification)
	Write(*,*)
	Write(*,*) "Copy the full path to the ASCII files and paste it here:"
	read(*,'(A)') ASCii_Source
	if(ASCiiFolder_Exist) then
		Notification= "Copying spatial maps to the model ASCII folder."
		Call Notify(Notification,NotifyMe)
		Call Execute_Command_Line('Copy '//trim(ASCii_Source)//'\*.asc '//trim(ASCii_Folder),Wait=.True.)
		open (1, file =trim (Watershed_ASCii),status='old')
	else
		Notification= "Creating ASCII folder & copying spatial maps to it."
		Call Notify(Notification,NotifyMe)
		Call Execute_Command_Line('MD '//trim(WetSpa_WrkDir)//'\ArcView')
		Call Execute_Command_Line('MD '//trim(WetSpa_WrkDir)//'\ArcView\ASCii')
		Call Execute_Command_Line('Copy '//trim(ASCii_Source)//'\*.asc '//trim(ASCii_Folder),Wait=.True.)
		open (1, file =trim (Watershed_ASCii),status='old')
	endif
endif
 read (1,*) Help, ncols			!number of columns
read (1,*) Help, nrows			!number of rows
do i=1,2
	read (1,*) Help
enddo
read (1,*) Help, nsize		!cell size
close (1)

do k=1,99
	Item(k)='0123456789'
enddo

! ===> Start counting model calls
  call ModelCalls(ModelCalls_nr,WetSpa_WrkDir,WatershedName,NotifyMe)

 !__________________________________________________________________________________|
 !______________________________ SUBROUTINEs _______________________________________|
 call header(nrows,ncols,nsubs,ncell,np,ne,ntt,nr,nu,nQ_sub,n1,n2,n3,&	!			|
 n4,n5,WetSpa_WrkDir,WatershedName,n_Par,NotifyMe,Dt)		!											|
	n6=max(n1,n2,n3,n4,n5)	!														|

 call fullmodel(nsubs,ncols,nrows,nsize,ncell,nr,nu,np,ne,ntt,nQ_sub,&	!			|
 lchoice,n1,n2,n3,n4,n5,n6,start_time,ModelCalls_nr,WetSpa_WrkDir,&		!			|
 WatershedName,n_Par,NotifyMe)!																|
 !__________________________________________________________________________________|
100	continue

Inquire (file =trim(Input_Folder)//'Q.txt',exist=Q_exist)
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
			write (*,*)
			Notification= "Command-line execution is not supported on this system"
			Call Notify(Notification,NotifyMe)
			write (*,*)
			Stop 1 
		endif
		write (*,*)
		Notification= Message
		Call Notify(Notification,NotifyMe)
		write (*,*)
		Print*, Message
		Stop 2 
	endif
	IF (Exit_S .NE. 0) then
		If (Exit_S .EQ. -1) then
			write (*,*)
			Notification= "Asynchronous execution is not supported"
			Call Notify(Notification,NotifyMe)
			write (*,*)
		endif
		Stop 3 
	endif
	print *, Repeat(CHAR(219), 78)
		write (*,*)
		Notification= "Now copying files in the background..."
		Call Notify(Notification,NotifyMe)
		write (*,*)
	print *, Repeat(CHAR(220), 78)
	write(MCalls_txt,'(I4.4)') ModelCalls_nr
	Destination='MD '//trim(Output_Folder)//'PESTruns'
	Call Execute_Command_Line(trim(Destination))
	Destination=trim(Destination)//'\'//trim(WatershedName)
	Call Execute_Command_Line(trim(Destination))
	write (*,*)
	Notification= "Model call''s number "//MCalls_txt//" terminated successfully!"
	Call Notify(Notification,NotifyMe)
	write (*,*)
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
 Call ModelRunTime(T1,T2,WetSpa_WrkDir,ModelCalls_nr,Date_call,&
 Time_call,start_time,NotifyMe)

 print*, CHAR(7)
 print *
end program
!========================================================================!!========================================================================!
!========================================================================!!========================================================================!
!========================================================================!!========================================================================!
!________________________________________________________________________________________________________
!------------------------- S U B R O U T I N E   H E A D E R ------------------------------
!________________________________________________________________________________________________________
subroutine header(nrows,ncols,nsubs,ncell,np,ne,ntt,nr,nu,nQ_sub,n1,n2&
,n3,n4,n5,WetSpa_WrkDir,WatershedName,n_Par,NotifyMe,Dt)
Implicit None

 integer				:: i,j,m,n,n_Par,Length,err,Check_Input
 integer :: n1,n2,n3,n4,n5,n6,ne,nt,np,nQ_sub,nr,nsize,nu,ntt,&
nsubs,ModelCalls_nr,max_uh
 integer				:: Len_CWD,Len_WetSpa,nRPT,nCell,ncols,nrows
!		read characteristic values
 integer 			:: Subbasin_Code(nrows,ncols),ThiessenP_code(nrows,ncols),&
ThiessenE_code(nrows,ncols),Spatial_outputs(5),ThiessenT_code(nrows,ncols)
 real(8)				:: 	K_Snow,Dt
 real(8)				:: T1, T2, T3, Rate,T4,TimeLeft,Total_RunT
 character(len=512) 	:: CWD,WetSpa_WrkDir,WatershedName,Notification
 character(LEN=15) 	:: Help
 CHARACTER*1		:: Karakter(0:10000)
 logical 			:: exist,IsThere,SimInfo_exist,Evalu_exist, Q_exist,&
Mean_IsThere,ThiessenP_IsThere,ThiessenE_IsThere,IUHcell_IsThere,&
IUHsub_IsThere,NotifyMe,ASCii_Exist,ASCiiFolder_Exist,Input_Exist,&
Output_Exist,InputTXT_IsThere

 CHARACTER (len=512)	:: Mean_Execuable,IUH_Execuable,Model1_Execuable,&
Model2_Execuable, Evalu_Execuable,Thiessen_Execuable,Item(99),InfoFile,&
Mean_SP,Subbasin_P,Subbasin_E,Subbasin_T,UH_Cell_h,UH_Sub_s,&
LineText,Watershed_ASCii,ASCii_Folder,ASCii_Source,&
Input_Folder,Output_Folder,Input_txt
 CHARACTER(1000)	:: Line,my_IO_msg,my_err_msg
!------------------------------------------------------------------------------------------
! file and folders:
Input_Folder=trim(WetSpa_WrkDir)//'\Model\Input\'
Output_Folder=trim(WetSpa_WrkDir)//'\Model\Output\'
ASCii_Folder=trim(WetSpa_WrkDir)//'\ArcView\ASCii\'

InfoFile=trim(Input_Folder)//'SimInfo.txt'
Input_txt=trim(Input_Folder)//'Input.txt'
UH_Cell_h=trim(WetSpa_WrkDir)//'\Model\Output\UH_Cell_h.txt'
UH_Sub_s=trim(WetSpa_WrkDir)//'\Model\Output\UH_Sub_s.txt'
Watershed_ASCii=trim(ASCii_Folder)//'watershed.asc'

open (1,file =trim(ASCii_Folder)//'watershed.asc',status='old')
open (2,file =trim(ASCii_Folder)//'thiessen_p.asc',status='old')
open (3,file =trim(ASCii_Folder)//'thiessen_e.asc',status='old')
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

open (1,file =trim(Input_Folder)//'p.txt',status='old')
nr=0												!length of rainfall series	
do
	read (1,*,end=50) 
	nr=nr+1
enddo
50	nr=nr-1
close (1)

open (1, file =trim(UH_Cell_h),status='old')
nu=0												!maximum length of IUH
ncell=0												!number of cells
do
	read (1,*,end=70) Help,max_uh
	nu=max(nu,max_uh)
	ncell=ncell+1
enddo
70	close (1)
!__________________________________________________________________________________|
!           obtaining number of parameters from the file input.txt 
!__________________________________________________________________________________|
open(10, file =trim(Input_txt),status='old',action='read')
read(10,*) 
read(10,*) Dt	! the modelling time step in hour
read (10,'(a)') Line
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
Rewind(10)
DO i=1,3
	read (10,*) 
enddo
read (10,*) Help,Help,Help,Help,Help,Help,Help,K_Snow
read (10,*) Help, nQ_sub						
close (10)

open (10,file =trim(Input_txt),status='old')
DO i=1,5
	read (10,*)
enddo
do i=1,5
	read (10,*)
	read (10,*)
	read (10,*) Spatial_outputs(i)
	if (Spatial_outputs(i)>0) then
		do j=1,Spatial_outputs(i)
			read (10,*)
		enddo
	endif
enddo
close (10)	
if (K_Snow>=0.0) then
	open (4,file =trim(ASCii_Folder)//'thiessen_t.asc',status='old')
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

 RETURN
 END Subroutine
!========================================================================!!========================================================================!
!========================================================================!!========================================================================!
!========================================================================!!========================================================================!
!------------------------------------------------------------------------------------
!------------------------- S U B R O U T I N E   F U L L  M O D E L -----------------
!------------------------------------------------------------------------------------
SUBROUTINE fullmodel(nsubs,ncols,nrows,nsize,ncell,nr,nu,np,ne,ntt,&
nQ_sub,lchoice,n1,n2,n3,n4,n5,n6,start_time,ModelCalls_nr,&
WetSpa_WrkDir,WatershedName,n_Par,NotifyMe)
Implicit None
real(8)		:: T1, T2, T3, Rate,T4,TimeLeft,Total_RunT
Integer:: nsubs,ncols,nrows,nsize,ncell,nr,nu,np,ne,ntt,nQ_sub
Integer:: lchoice,n1,n2,n3,n4,n5,n6,nd0,nriver,nt,nunit,nxx,ny
!       fully distributed model on grid scale
real(8):: ki,kg,GWS_Exp			!interflow scaling facter and baseflow recession coefficient
real(8):: k_ss,k_ep		!intial soil moisture vs field capacity and plant coefficient
real(8):: g0,g_max		!initial and maximum groundwater storage
real(8):: k_imp,kc,cg				!impervious percentage for urban areas
real(8):: k_imp_cell(nrows,ncols)	!impervious percentage for an urban cell
real(8):: K_Snow,k_rain						!temperature and rainfall coefficient for snow melt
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
real(8):: lapse_rate(3,12),progress
real(8):: Help0,area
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
character(LEN=13)	:: Help1(6),Help2(6),Help	!Help variables
character (LEN=10)	:: Help3,nCopy,Paramete_name(20)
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
  CHARACTER (len=512)	:: Mean_Execuable,IUH_Execuable,Model1_Execuable,&
Model2_Execuable, Evalu_Execuable,Thiessen_Execuable,Item(99),InfoFile,&
Mean_SP,Subbasin_P,Subbasin_E,Subbasin_T,UH_Cell_h,UH_Sub_s,&
LineText,Notification,Watershed_ASCii,ASCii_Folder,ASCii_Source,&
Input_Folder,Output_Folder,Input_txt

 data (name1(i),i=1,9) /"1","2","3","4","5","6","7","8","9"/
data (name2(i),i=10,31) /"10","11","12","13","14","15",&
"16","17","18","19","20","21","22","23","24","25","26",&
"27","28","29","30","31"/

data (mon(i),i=1,12) /31,28,31,30,31,30,31,31,30,31,30,31/

data (Paramete_name(i),i=1,20) /'Ki','Kg','K_ss','K_ep','g0','g_max',&
'T0','K_Snow','K_rain','K_run','P_max','GWS_Exp','WGP_13','WGP_14',&
'WGP_15','WGP_16','WGP_17','WGP_18','WGP_19','WGP_20'/
 
 logical :: exist,IsThere,Q_exist,NotifyMe

! \\ =========== Fully Distributed Model on Grid Scale =========== //
!========================================================================!
! file and folders:
Input_Folder=trim(WetSpa_WrkDir)//'\Model\Input\'
Output_Folder=trim(WetSpa_WrkDir)//'\Model\Output\'
ASCii_Folder=trim(WetSpa_WrkDir)//'\ArcView\ASCii\'

InfoFile=trim(Input_Folder)//'SimInfo.txt'
Input_txt=trim(Input_Folder)//'Input.txt'
UH_Cell_h=trim(WetSpa_WrkDir)//'\Model\Output\UH_Cell_h.txt'
UH_Sub_s=trim(WetSpa_WrkDir)//'\Model\Output\UH_Sub_s.txt'
Watershed_ASCii=trim(ASCii_Folder)//'watershed.asc'

open (9099, file =trim(Output_Folder)//'InterResult.txt')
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
write(nCopy,'(i10)') nQ_sub	! Converting number of specific sub-catchments to a character string, nCopy!

! input global parameters 
open (1, file = trim(Input_txt), status='old')
read (1,*)
read (1,*)  Dt						! Modelling time step
read (1,*) (WGParName(i),i=1,n_Par)
read (1,*) (WetSpaGParVal(j),j=1,n_Par)
read (1,*) Help,nQ_sub	
if (nQ_sub>0) then
	read (1,*) (no_sub(i),i=1,nQ_sub)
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
		K_Snow=WetSpaGParVal(8)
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
		K_Snow=WetSpaGParVal(8)
		K_RAIN=WetSpaGParVal(9)
		K_RUN=WetSpaGParVal(10)
		P_MAX=WetSpaGParVal(11)
		GWS_Exp=WetSpaGParVal(12)
		WGP_13=WetSpaGParVal(13)
		WGP_14=WetSpaGParVal(14)
		WGP_15=WetSpaGParVal(15)
end select
! ===> input spatial parameters
open (10,FILE=	trim(ASCii_Folder)//'runoff_co.asc',	status="old",action="read")
open (20,FILE=	trim(ASCii_Folder)//'fieldcap.asc',		status="old",action="read")
open (30,FILE=	trim(ASCii_Folder)//'porosity.asc',		status="old",action="read")
open (40,FILE=	trim(ASCii_Folder)//'conductivity.asc',	status="old",action="read")
open (50,FILE=	trim(ASCii_Folder)//'poreindex.asc',	status="old",action="read")
open (60,FILE=	trim(ASCii_Folder)//'depression.asc',	status="old",action="read")
open (70,FILE=	trim(ASCii_Folder)//'interc_max.asc',	status="old",action="read")
open (80,FILE=	trim(ASCii_Folder)//'interc_min.asc',	status="old",action="read")
open (90,FILE=	trim(ASCii_Folder)//'residual.asc',		status="old",action="read")
open (100,FILE=	trim(ASCii_Folder)//'rootdepth.asc',	status="old",action="read")
open (110,FILE=	trim(ASCii_Folder)//'slope.asc',		status="old",action="read")
open (120,FILE=	trim(ASCii_Folder)//'wiltingpoint.asc',	status="old",action="read")
open (130,FILE=	trim(ASCii_Folder)//'thiessen_p.asc',	status="old",action="read")
open (140,FILE=	trim(ASCii_Folder)//'thiessen_e.asc',	status="old",action="read")
open (150,FILE=	trim(ASCii_Folder)//'watershed.asc',	status="old",action="read")
open (160,FILE=	trim(ASCii_Folder)//'elevation.asc',	status="old",action="read")

do i=10,160,10
    do j=1,6
    	read (i,*) Help1(j), Help2(j)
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
Notification= "ASCII files info"
Call Notify(Notification,NotifyMe)
write (*,'(10x,a,i6)') "Number of columns:", ncols
write (*,'(10x,a,i6)') "Number of rows:", nrows
write (*,'(10x,a,i6)') "Grid cells number within the catchment:", ncell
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
Notification= "Loading spatial parameters (ASCII files)"
Call Notify(Notification,NotifyMe)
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
if (K_Snow>=0.0) then
	open (170,file =trim(ASCii_Folder)//'thiessen_t.asc',status='old')
	do i=1,6
		read (170,*) Help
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
	open (3, file =trim(Output_Folder)//'UH_cell_h.txt',status='old')
else
	open (3, file =trim(Output_Folder)//'UH_cell_s.txt',status='old')
endif
do i=1,ncell
	read (3,*) uh_min(i),uh_max(i),(uh(i,j),j=uh_min(i),uh_max(i))
enddo
 close (3)
open (4, file =trim(Output_Folder)//'UH_River.txt',status='old')
do i=1,nsubs
	read (4,*) uhr_min(i),uhr_max(i),(uh_river(i,j),j=uhr_min(i),uhr_max(i))		! =====> Corrected by Ali July 2018		(Do j=1,nsubs to Do i=1,nsubs)
enddo
 close (4)
!	input rainfall and potential evapotranspiration data
open (1,file =trim(Input_Folder)//'P.txt',status='old')
open (2,file =trim(Input_Folder)//'pET.txt',status='old')
read (1,*) 
read (2,*)
if (K_Snow >= 0.0) then
	open (3,file =trim(Input_Folder)//'T.txt',status='old')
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
if (K_Snow>=0.0) then
	Do j=1,ntt
		t(j,0)=0.0
	enddo
endif
do i=1,nr
	read (1,*) year(i),month(i),day(i),hour(i),(p(j,i),j=1,np)
	read (2,*) Help,Help,Help,Help,(pet(j,i),j=1,ne)
	if (K_Snow>=0.0) then
		read (3,*) Help,Help,Help,Help,(t(j,i), j=1,ntt)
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
	open (16,file =trim(ASCii_Folder)//'moisture.asc',status='old')
    do j=1,6
	read (16,*) Help1(j), Help2(j)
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
			if (K_Snow>=0.0) then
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
					v_sm=K_Snow*(t_cell-T0)*dt/24.0+k_rain*v_rain*(t_cell-T0)*dt/24.0
					v_sm=min(v_sm,snow(m,n))
					snow(m,n)=snow(m,n)-v_sm
					snow(m,n)=max(0.0,snow(m,n))
				endif
			else
				v_sm=0.0
			endif
	!       interception
			if (v_rain>0.0 .or. s_int(m,n)>0.0) then
				Help0=(1.0+sin(2.0*pi*(nd(i)-87.0)/365.0))**1.35
				cap_i=interc_min(m,n)+(interc_max(m,n)-interc_min(m,n))*Help0/2.55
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
			if (K_Snow>=0.0) then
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
if (lchoice==1 .and. nQ_sub>0) then
	open (8,file =trim(WetSpa_WrkDir)//'\Model\output\Q_sub.txt')
endif
if (nQ_sub<10) write(nCopy,'(i1)') nQ_sub
if (nQ_sub>=10 .and. nQ_sub<100) write(nCopy,'(i2)') nQ_sub
if (nQ_sub>=100 .and. nQ_sub<1000) write(nCopy,'(i3)') nQ_sub
if (nQ_sub>=1000 .and. nQ_sub<10000) write(nCopy,'(i4)') nQ_sub
if (nQ_sub>=10000 .and. nQ_sub<100000) write(nCopy,'(i5)') nQ_sub
if (nQ_sub>=100000) write(nCopy,'(i6)') nQ_sub

if (Q_exist) then
	if (K_Snow<0.0) then
		write (3,120)
		write (4,1400)
	else
		write (3,125)
		write (4,1450)
	endif
else
	if (K_Snow<0.0) then
		write (3,120)
		write (4,130)
	else
		write (3,125)
		write (4,135)
	endif
endif
120     format ('YyyY Mm Dd Hh    Rainfall    Intercep    SoilMois    Infiltra    Evaporat    Percolat    S_runoff    IntrFlow    GWaterFl    Runoff_T    Delta_GW')
1400     format ('YyyY Mm Dd Hh    Rainfall    S.Runoff    Intrflow    G_WaterF    Tot_Flow    Residual')

125     format ('YyyY Mm Dd Hh    Rainfall    Intercep    SoilMois    Infiltra    Evaporat    Percolat    S_runoff    IntrFlow    GWaterFl    Runoff_T    Delta_GW        T(�C)')
1450     format ('YyyY Mm Dd Hh    Rainfall    S.Runoff    Intrflow    G_WaterF    Tot_Flow    Residual    T(�c)')

130     format ('YyyY Mm Dd Hh    Rainfall    S.Runoff    Intrflow    G_WaterF    Tot_Flow')

135     format ('YyyY Mm Dd Hh    Rainfall    S.Runoff    Intrflow    G_WaterF    Tot_Flow        T(�c)')

if (lchoice==1 .and. nQ_sub>0) then
	write(8,80) (no_sub(i),i=1,nQ_sub)
80	format("    year   month      day     hour",'//nCopy//'i9)
endif
 write (*,*)
 write(nCopy,'(i10)') nQ_sub	

write(9099, '("YyyY.Mm.Dd.HhQq Q_observed(m3/s) Q_calculated(m3/s) Residuals(m3/s)")')
do i=1,nr
	nriver=0													!number of channels
	v_egmin=0.0
	do j=1,nsubs
		if(i==j) write (*,'(a)',advance='no') Char(219)//Char(16)
		nriver=nriver+1
		v_rg=kg_sub(j)*gt_s(i-1,j)**GWS_Exp		!non-linear reservoir groundwater storage 
!		v_rg=kg_sub(j)*gt_s(i-1,j)**1.0		!linear reservoir
		qg_s(i,j)=v_rg*cell_sub(j)*area/1000.0/dt/3600.0	
		v_eg(j)=(pet_s(i,j)-et_s(i,j))*gt_s(i-1,j)/g_max		! Average evapotranspiration from groundwater storage (mm)
		gt_s(i,j)=gt_s(i-1,j)+perco_s(i,j)-v_rg-v_eg(j)			! Average groundwater storage of the subbasin j at time i (mm)
		perco_h(i)=perco_h(i)+perco_s(i,j)*cell_sub(j)/ncell
		rg_h(i)=rg_h(i)+v_rg*cell_sub(j)/ncell
		gt_h(i)=gt_h(i)+gt_s(i,j)*cell_sub(j)/ncell
		if (v_eg(j)>0.0) then									!total evapotranspiration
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
			if (nQ_sub>0) then						
				do m=1,nQ_sub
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
		read(10,*) Help,Help,Help,hour_quarter(i),Q_Obs
		write(YyyY,'(i4.4)') year(i)
		write(MM,'(i2.2)') month(i)
		write(DD,'(i2.2)') day(i)
		write(HrQr,'(i4.4)') int(hour_quarter(i)*100.0)
		TimeStep_YYYYMMDDHH=YyyY//'.'//MM//'.'//DD//'.'//HrQr
		write(9099,'(A15,3(F12.4,4x))') TimeStep_YYYYMMDDHH,Q_Obs,Q_tot,Q_Obs-Q_tot
		if (K_Snow>=0.0) then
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
		if (K_Snow>=0.0) then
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
	if (nQ_sub>0) then
		write(8,'(i4,1x,i2,1x,i2,1x,i2,1x,'//nCopy//'(f11.4,1x))') year(i),month(i),day(i),hour(i),&
		(qs_s(i,j),j=1,nQ_sub)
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
				write (5,*) Help1(j),Help2(j)
			enddo
			write (5,*) Help1(6),"-1.0"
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
				write (5,*) Help1(j),Help2(j)
			enddo
			write (5,*) Help1(6),"-1.0"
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
				write (5,*) Help1(j),Help2(j)
			enddo
			write (5,*) Help1(6),"-1.0"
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
				write (5,*) Help1(j),Help2(j)
			enddo
			write (5,*) Help1(6),"-1.0"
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
				write (5,*) Help1(j),Help2(j)
			enddo
			write (5,*) Help1(6),"-1.0"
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
Subroutine ModelCalls(ModelCalls_nr,WetSpa_WrkDir,WatershedName,NotifyMe)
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
 CHARACTER (len=512)	:: Mean_Execuable,IUH_Execuable,Model1_Execuable,&
Model2_Execuable, Evalu_Execuable,Thiessen_Execuable,Item(99),InfoFile,&
Mean_SP,Subbasin_P,Subbasin_E,Subbasin_T,UH_Cell_h,UH_Sub_s,&
LineText,Notification,Watershed_ASCii,ASCii_Folder,ASCii_Source,&
Input_Folder,Output_Folder,Input_txt
Logical	:: IsThere,NotifyMe
!-----------> Get date and time
! file and folders:
Input_Folder=trim(WetSpa_WrkDir)//'\Model\Input\'
Output_Folder=trim(WetSpa_WrkDir)//'\Model\Output\'
ASCii_Folder=trim(WetSpa_WrkDir)//'\ArcView\ASCii\'

InfoFile=trim(Input_Folder)//'SimInfo.txt'
Input_txt=trim(Input_Folder)//'Input.txt'
UH_Cell_h=trim(WetSpa_WrkDir)//'\Model\Output\UH_Cell_h.txt'
UH_Sub_s=trim(WetSpa_WrkDir)//'\Model\Output\UH_Sub_s.txt'
Watershed_ASCii=trim(ASCii_Folder)//'watershed.asc'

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
write (ModelCalls_txt, '(i4.4)') ModelCalls_nr

filename=trim(WetSpa_WrkDir)//'\Model\PROGRAM\Distributed_ModelCalls.txt'

Inquire( file = trim (filename), exist=IsThere)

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
	open(10, file =trim(filename),status='unknown',action='write')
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
 Notification= "Model calls number: "//ModelCalls_txt
 Call Notify(Notification,NotifyMe)

return
end Subroutine ModelCalls
!========================================================================!!========================================================================!
!========================================================================!!========================================================================!
!========================================================================!!========================================================================!
Subroutine ModelRunTime(T1,T2,WetSpa_WrkDir,ModelCalls_nr,&
Date_call,Time_call,start_time,NotifyMe)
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

 CHARACTER (len=512)	:: WetSpa_WrkDir,Mean_Execuable,IUH_Execuable,Model1_Execuable,&
 Model2_Execuable, Evalu_Execuable,Thiessen_Execuable,Item(99),InfoFile,&
 Mean_SP,Subbasin_P,Subbasin_E,Subbasin_T,UH_Cell_h,UH_Sub_s,&
 LineText,Notification,Watershed_ASCii,ASCii_Folder,ASCii_Source,&
 Input_Folder,Output_Folder,Input_txt
Logical			:: exist,NotifyMe
! ---------------------------------------------------
 ! file and folders:
Input_Folder=trim(WetSpa_WrkDir)//'\Model\Input\'
Output_Folder=trim(WetSpa_WrkDir)//'\Model\Output\'
ASCii_Folder=trim(WetSpa_WrkDir)//'\ArcView\ASCii\'

InfoFile=trim(Input_Folder)//'SimInfo.txt'
Input_txt=trim(Input_Folder)//'Input.txt'
UH_Cell_h=trim(WetSpa_WrkDir)//'\Model\Output\UH_Cell_h.txt'
UH_Sub_s=trim(WetSpa_WrkDir)//'\Model\Output\UH_Sub_s.txt'
Watershed_ASCii=trim(ASCii_Folder)//'watershed.asc'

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
Total_RunT=(end_time-start_time)/Rate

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

if ((Total_RunT)<60.001) write (10,'(A10,1x,A6,2x,A10,2x,A8,1x,F4.1,9a)') "Finish--->",&
"",Date_call_end,Time_call_end,(Total_RunT)," seconds."

if ((Total_RunT)>60.001 .and. (Total_RunT)<3600.01) write (10,'(A10,1x,A6,2x,A10,2x,A8,1x,F5.2,9a)') &
"Finish--->","",Date_call_end,Time_call_end,(Total_RunT)/60.0," minutes."

if ((Total_RunT)>3600.001 .and. (Total_RunT)<86400.01) write (10,'(A10,1x,A6,2x,A10,2x,A8,1x,F7.3,7a)') &
"Finish--->","",Date_call_end,Time_call_end,(Total_RunT)/3600.0," hours."

if ((Total_RunT)>86400.001) write (10,'(A10,1x,A6,2x,A10,2x,A8,1x,F10.4,6a)') "Finish--->","",Date_call_end,&
Time_call_end,(Total_RunT)/86400.0," days."

print*
 Notification= "Calculating the run-time"
 Call Notify(Notification,NotifyMe)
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
!========================================================================!!========================================================================!
!========================================================================!!========================================================================!
!========================================================================!!========================================================================!
Subroutine IUH(nsubs,ncols,nrows,nsize,NotifyMe,WetSpa_WrkDir,Dt,&
ASCii_Folder)!								|
!_______________________________________________________________________________________________________|
! Program RelDir_VMM_IUH_2018 ! Version vmm

! ' MODIFIED BY:	  DATE:            DESCRIPTION:'
! '1.ALI SAFARI	02/01/2007   CORRECTION OF MEMORY ALLOCATIONS'
! '3.ALI SAFARI 13/04/2018 optimizing memory allocation for high spatial resolution maps'
!       calculate IUH for each cell, subwatershed, and river channel
!input files from the subdirectory ..\..\arcview\ascii\
!	1. Watershed.asc, definition of Watershed and subWatersheds
!	2. Link.asc, definition of streamLinks
!	3. Runoff_Co.asc, potential runoff coefficient
!	4. T0_h.asc, flow time to the Watershed outlet from each grid cell
!	5. Delta_h.asc, standard deviation of T0_h
!	6. T0_s.asc, flow time to the main river from each grid cell
!	7. Delta_s.asc, standard deviation of T0_s
!		input files from the subdirectory ..\..\model\input\
!	8. input.txt, input parameters 
!		output files (stored in the subdirectory ..\..\model\output\)
!	1. UH_Cell_h.txt, IUH to the Watershed outlet from each grid cell
!	2. UH_SUB_h.txt, IUH to the Watershed outlet from each subWatershed
!	3. UH_WATERSHED.txt, IUH of the Watershed
!	4. UH_Cell_s.txt, IUH to the main river from each grid cell
!	5. UH_SUB_s.txt, IUH of each subWatershed
!	6. UH_RIVER.txt, IUH of main river channels 
! *****************************************************************************************
INTEGER, Allocatable 	:: Link(:),Watershed(:),L_Cell(:)
REAL, Allocatable 	:: Runoff_Co(:),Runoff_Sub(:),UH_Cell(:),UH11(:),UH_SUB(:,:)
REAL, Allocatable 	:: UH2(:,:),UH_WATERSHED(:),UH3(:)
REAL, Allocatable 	:: T0(:),Delta(:),UH_RIVER(:,:),UH(:,:)
REAL (8)			:: T1, T2,Dt
INTEGER			:: NRows,NCols,NSubs,NCell,RowCols,LChoice,NLink
INTEGER			:: maxt,maxt_sub
INTEGER			:: Len_CWD,Len_WetSpa
 CHARACTER(len=512) 	:: IUH_Cell_H,IUH_Sub_H,IUH_Watershed_H,IUH_Cell_s,&
 IUH_SUB_s,IUH_River_H
 CHARACTER(len=512) 	:: CWD,WetSpa_WrkDir,IUH_Subbasin_h,filename
CHARACTER (LEN=13) 	:: Help
CHARACTER(len=*), PARAMETER :: fmt_huge='99999999'
CHARACTER (len=120) :: WatershedName
character (LEN=10) :: nCopy
 CHARACTER (len=512)	:: Mean_Execuable,IUH_Execuable,Model1_Execuable,&
Model2_Execuable, Evalu_Execuable,Thiessen_Execuable,Item(99),InfoFile,&
Mean_SP,Subbasin_P,Subbasin_E,Subbasin_T,UH_Cell_h,UH_Sub_s,&
LineText,Notification,Watershed_ASCii,ASCii_Folder,ASCii_Source,&
Input_Folder,Output_Folder,Input_txt
Logical 			:: exist,IsThere,SimInfo_exist,NotifyMe
!------------------------------------------------------------------
! file and folders:
Input_Folder=trim(WetSpa_WrkDir)//'\Model\Input\'
Output_Folder=trim(WetSpa_WrkDir)//'\Model\Output\'
ASCii_Folder=trim(WetSpa_WrkDir)//'\ArcView\ASCii\'

InfoFile=trim(Input_Folder)//'SimInfo.txt'
Input_txt=trim(Input_Folder)//'Input.txt'
UH_Cell_h=trim(WetSpa_WrkDir)//'\Model\Output\UH_Cell_h.txt'
UH_Sub_s=trim(WetSpa_WrkDir)//'\Model\Output\UH_Sub_s.txt'
Watershed_ASCii=trim(ASCii_Folder)//'watershed.asc'

WRITE (*,*) 	
WRITE (*,*) Repeat(char(219), 78)
WRITE (*,*) 
WRITE (*,'(18x,A)') "Calculating Instantaneous Unit Hydrographs"
WRITE (*,*) 
WRITE (*,*) 
WRITE (*,*) ' Last up-date: Jun. 2018'
WRITE (*,*) ' Compiled by MinGW/GFortran version: 4.8.1'
WRITE (*,*) 
WRITE (*,*) Repeat(char(219), 78)
WRITE (*,*) 	
WRITE (*,*) 
Inquire(FILE=Trim(WetSpa_WrkDir)//'\model\input\Input.txt', EXIST=IsThere) 
If (IsThere) then
	Open (10,FILE=TRIM(WetSpa_WrkDir)//'\model\input\input.txt',STATUS='old')
		Read (10,*)
		Read (10,*) Dt		!time interval in hours
	CLOSE (10)
Else 
	Write(*,*) "Input.txt does NOT exist in the model input folder!"
	Write(*,'(a)', advance='no') "What is the modelling time step in hour? "
	read(*,*) Dt
Endif 

RowCols=NCols*NRows					!maximum length of IUH

!=============================================================================
Allocate (Watershed(NCols),T0(NCols),Delta(NCols),Runoff_Co(NCols),&
Link(NCols))
!=============================================================================

Open (10,FILE=trim(ASCii_Folder)//'Watershed.asc',STATUS='old')
Open (20,FILE=trim(ASCii_Folder)//'Link.asc',STATUS='old')

DO i=1,6
	Read (10,*)
	Read (20,*)
ENDDO
NSubs=0		!number of subWatersheds
NCell=0		!number of cells
NLink=0												
DO i=1,NRows
	Read (10,*) (Watershed(k),k=1,NCols)
	Read (20,*) (Link(k),k=1,NCols)
	DO j=1,NCols
		IF (Watershed(j)>0) THEN
			NSubs=MAX(NSubs,Watershed(j))
			NCell=NCell+1
		ENDIF
		IF (Link(j)>0) THEN
			NLink=NLink+1
		ENDIF
	ENDDO
ENDDO
CLOSE (10)
CLOSE (20)
!call header(NRows,NCols,NSubs,NCell,NLink)	!load characteristic values
LChoice=1
Print*,"A. Calculating IUH from cell to Watershed outlet"
Print*," output files are:"
Print*
Print*,"                 1. UH_Cell_h.txt"
Print*,"                 2. UH_Sub_h.txt"
Print*,"                 3. UH_Watershed.txt"

!=============================================================================
Allocate(Runoff_Sub(NSubs),L_Cell(NSubs))
Allocate(UH_Cell(0:RowCols),UH11(0:RowCols),UH_SUB(NSubs,0:RowCols),UH2(NSubs,0:RowCols))
Allocate(UH_RIVER(NSubs,0:RowCols),UH(NSubs,0:RowCols))
Allocate(UH_WATERSHED(0:RowCols),UH3(0:RowCols))
!=============================================================================
		
!IUH of Watershed
DO i=1,2
	Print*, ' '
ENDDO 

! Input Data Of Watershed, T0, Delta And Runoff_Co 
1000	CONTINUE
Open (10,FILE=trim(ASCii_Folder)//'Watershed.asc',STATUS='old')
Open (20,FILE=trim(ASCii_Folder)//'Runoff_Co.asc',STATUS='old')

IUH_Cell_H=TRIM(WetSpa_WrkDir)//'Model\Output\UH_Cell_h.txt'
IUH_Sub_H=TRIM(WetSpa_WrkDir)//'Model\Output\UH_Sub_h.txt'
IUH_Watershed_H=TRIM(WetSpa_WrkDir)//'Model\Output\UH_Watershed.txt'
IUH_Cell_s=TRIM(WetSpa_WrkDir)//'Model\Output\UH_Cell_s.txt'
IUH_SUB_s=TRIM(WetSpa_WrkDir)//'Model\Output\UH_Sub_s.txt'

IF (LChoice==1) THEN
	Open (30,FILE=trim(ASCii_Folder)//'T0_h.asc',STATUS='old')
	Open (40,FILE=trim(ASCii_Folder)//'Delta_h.asc',STATUS='old')
	Open (50,FILE=TRIM(IUH_Cell_H), Action='Write',STATUS='unknown')
	Open (60,FILE=TRIM(IUH_Sub_H), Action='Write',STATUS='unknown')
	Open (70,FILE=TRIM(IUH_Watershed_H), Action='Write',STATUS='unknown')
ELSE
	Open (30,FILE=trim(ASCii_Folder)//'T0_s.asc',STATUS='old')
	Open (40,FILE=trim(ASCii_Folder)//'Delta_s.asc',STATUS='old')
	Open (50,FILE=TRIM(IUH_Cell_s), Action='Write',STATUS='unknown')
	Open (60,FILE=TRIM(IUH_SUB_s), Action='Write',STATUS='unknown')
ENDIF
! input data
DO i=1,6
	Read (10,*)
	Read (20,*)
	Read (30,*)
	Read (40,*)
ENDDO
! '1.ALI SAFARI	02/01/2007   CORRECTION OF MEMORY ALLOCATIONS:'
!	initialization
DO j=0,RowCols
	UH11(j)=0.0
	UH_Cell(j)=0.0
ENDDO
DO i=1,NSubs
	Runoff_Sub(i)=0.0
	DO j=0,RowCols
		UH_SUB(i,j)=0.0
		UH2(i,j)=0.0
	ENDDO
ENDDO
DO i=0,RowCols
	UH_WATERSHED(i)=0.0
	UH3(i)=0.0
ENDDO
! Calculate IUH for each cell
nc=0		!number of cell										
maxt_sub=0.0	!maximum length of UH_SUB
mint=0
maxt=0
maxT0=0
DO i=1,NRows
	Read (10,*) (Watershed(k),k=1,NCols)
	Read (20,*) (Runoff_Co(k),k=1,NCols)
	Read (30,*) (T0(k),k=1,NCols)
	Read (40,*) (Delta(k),k=1,NCols)
	DO j=1,NCols
		IF (Watershed(j)<0 .or. Runoff_Co(j)<0.0 .or. T0(j)<0) THEN
			GOTO 200
		ENDIF
		nc=nc+1											!cell number
		mint=int(max(0.0,T0(j)-3*Delta(j))+0.5)		!start time of IUH
		maxt=min(int(T0(j)+5*Delta(j)+0.5),NLink)		!end time of IUH
		maxt=max(maxt,1)
		sum_uh=0.0
		DO m=mint,maxt
			ti=MAX(0.01,real(m))						!time step
			Delta0=MAX(0.01,Delta(j))
			T00=MAX(0.01,T0(j))
			UH_Cell(m)=Ti_IUH(Delta0,T00,ti)			!call function IUH_ti
			sum_uh=sum_uh+UH_Cell(m)					!sum of UH_Cell
		ENDDO
		IF (sum_uh==0.0) THEN
			UH_Cell(0)=1.0
			mint=0
			maxt=1
                ELSE
			DO m=mint,maxt
!				make sum of UH_Cell to 1
				UH_Cell(m)=UH_Cell(m)/sum_uh	
				IF (UH_Cell(m)<0.001 .or. UH_Cell(m)>1) THEN
					UH_Cell(m)=0.0
				ENDIF
			ENDDO
                ENDIF
!		Define start and end time of UH_Cell
		DO m=mint,maxt
			IF (UH_Cell(m)>0.0005) THEN
				minT0=m
				GOTO 110
			ENDIF
		ENDDO
110 		CONTINUE
		mint=minT0										!actual start time
		DO m=mint,maxt
			IF (UH_Cell(m)<0.0005) THEN                 
				maxT0=m-1
				GOTO 120
			ENDIF
		ENDDO
120 		CONTINUE
		maxt=max(mint,maxT0)							!actual end time

		maxt_sub=max(maxt_sub,maxt)
!		Cell IUH integration
		IF (INT(Dt) > 1) THEN
			uh_sum=0.0
			DO k=0,int(maxt/INT(Dt))
				DO l=1,INT(Dt)
					UH11(k)=UH11(k)+UH_Cell(k*INT(Dt)+l-1)	
				ENDDO
				uh_sum=uh_sum+UH11(k)
			ENDDO
			minT0=0
			maxT0=int(maxt/INT(Dt))
			DO k=minT0,maxT0
				UH11(k)=UH11(k)/uh_sum
			ENDDO
		ELSE
			DO l=mint,maxt
				UH11(l)=UH_Cell(l)

			ENDDO
			minT0=mint
			maxT0=maxt
		ENDIF
		write(nCopy,'(i10)') (maxt+1)	! Converting number of columns to a character string, nCopy!
		WRITE(50,'(i3,1x,i6,2x,'//nCopy//'(F6.4,1x))') minT0,maxT0,(UH11(m),m=minT0,maxT0)	
!		SUMMATION OF UH_Cell FOR EACH SUBWATERSHED
		DO m=mint,maxt
			ns=Watershed(j)
			UH_SUB(ns,m)=UH_SUB(ns,m)+UH_Cell(m)*Runoff_Co(j)
		ENDDO
		Runoff_Sub(ns)=Runoff_Sub(ns)+Runoff_Co(j)
200	CONTINUE
	ENDDO
ENDDO
CLOSE (10) 
CLOSE (20)
CLOSE (30)
CLOSE (40)

!	CALCULATE IUH FOR EACH SUBWATERSHED				                
sum_run_co=0.0												
DO i=1,NSubs
	uh_sum=0.0
	DO j=0,maxt_sub
		UH_SUB(i,j)=UH_SUB(i,j)/Runoff_Sub(i)
		IF (UH_SUB(i,j)>=0.001) THEN
			uh_sum=uh_sum+UH_SUB(i,j)
		ENDIF
		UH_WATERSHED(j)=UH_WATERSHED(j)+UH_SUB(i,j)*Runoff_Sub(i)
	ENDDO
	DO j=0,maxt_sub
		IF (UH_SUB(i,j)>0.001) THEN
			mint=j
			GOTO 210
		ENDIF
	ENDDO
210	Continue	
	DO j=mint,maxt_sub
		UH_SUB(i,j)=UH_SUB(i,j)/uh_sum
		IF (UH_SUB(i,j)<0.001) THEN
			maxt=max(mint+1,j-1)
			GOTO 220
		ENDIF
	ENDDO
!	Subcatchment IUH integration
220	Continue	
	IF (INT(Dt) > 1) THEN
		uh_sum=0.0
		DO k=0,int(maxt/INT(Dt))
			DO l=1,INT(Dt)
				UH2(i,k)=UH2(i,k)+UH_SUB(i,k*INT(Dt)+l-1)	
			ENDDO
			uh_sum=uh_sum+UH2(i,k)
		ENDDO
		mint=0
		maxt=int(maxt/INT(Dt))
		DO k=mint,maxt
			UH2(i,k)=UH2(i,k)/uh_sum
		ENDDO
	ELSE
		DO j=mint,maxt
			UH2(i,j)=UH_SUB(i,j)
		ENDDO
	ENDIF
!	write UH of each subWatershed
	write(nCopy,'(i10)') (maxt+1)	! Converting number of columns to a character string, nCopy!
	write(60,'(i3,1x,i6,2x,'//nCopy//'(F6.4,1x))') mint,maxt,(UH2(i,j),j=mint,maxt)	
		sum_run_co=sum_run_co+Runoff_Sub(i)	!sum of runoff coefficient
ENDDO

LChoice = LChoice +1
IF (LChoice==2) THEN
	Print*,"B. Calculating IUH from cell to subWatershed outlet"
	Print*," output files are:"
	Print*
	Print*,"                 1. UH_Cell_s.txt"
	Print*,"                 2. UH_Sub_s.txt"
	GOTO 1000
ENDIF

! Calculate Watershed IUH	
uh_sum=0.0
DO i=0,maxt_sub
	UH_WATERSHED(i)=UH_WATERSHED(i)/sum_run_co
	IF (UH_WATERSHED(i)>=0.001) THEN
		uh_sum=uh_sum+UH_WATERSHED(i)
	ENDIF
ENDDO
DO i=0,maxt_sub
	IF (UH_WATERSHED(i)>0.001) THEN
		mint=i
		GOTO 230
	ENDIF
ENDDO
230	Continue	
DO i=mint,maxt_sub
	UH_WATERSHED(i)=UH_WATERSHED(i)/uh_sum
	IF (UH_WATERSHED(i)<0.001) THEN
		maxt=max(mint,i-1)
		GOTO 240
	ENDIF
ENDDO

!	Watershed IUH integration
240	Continue	
IF (INT(Dt) > 1) THEN
	uh_sum=0.0
	DO k=0,int(maxt/INT(Dt))
		DO l=1,INT(Dt)
			UH3(k)=UH3(k)+UH_WATERSHED(k*INT(Dt)+l-1)	
			ENDDO
			uh_sum=uh_sum+UH3(k)
		ENDDO
		mint=0
		maxt=int(maxt/INT(Dt))
		DO k=mint,maxt
			UH3(k)=UH3(k)/uh_sum
		ENDDO
	else
		DO j=mint,maxt
			UH3(j)=UH_WATERSHED(j)
		ENDDO
	ENDIF

WRITE(70,'(i3,1x,i6,2x,'//nCopy//'(F6.4,1x))') mint,maxt,(UH3(i),i=mint,maxt)	!write Watershed UH	

CLOSE (50)
CLOSE (60)
CLOSE (70)

!call IUH_RIVER(NRows,NCols,NSubs,NLink,RowCols)
!========================================================================!
!		calculate uh for main river
DO i=1,2
	Print*, ' '
ENDDO 
	Print*,"C. Calculating IUH for routing water from  subcatchment outlet to the basin outlet"
	Print*," output files are:"
	Print*
	Print*,"                 1. UH_River.txt"

! Input data of streamLink,T0 and Delta
Open (10,FILE=trim(ASCii_Folder)//'Link.asc',STATUS='old')
Open (20,FILE=trim(ASCii_Folder)//'T0_h.asc',STATUS='old')
Open (30,FILE=trim(ASCii_Folder)//'Delta_h.asc',STATUS='old')
DO i=1,6
	Read (10,*)
	Read (20,*)
	Read (30,*)
ENDDO

IUH_River_H=TRIM(WetSpa_WrkDir)//'Model\Output\UH_River.txt'

Open (50,FILE=TRIM(IUH_River_H), Action='Write',STATUS='unknown')	! uh for main river
DO i=1,4
	Print*
ENDDO 

! initialization
DO j=0,RowCols
	UH_Cell(j)=0.0	
ENDDO

DO i=1,NSubs
	L_Cell(i)=0.0
	DO j=0,RowCols
		UH_RIVER(i,j)=0.0
		uh(i,j)=0.0
	ENDDO
ENDDO

! Calculate IUH for each river cell
nc=0													!number of cell										
maxt_river=0.0	!maximum length of IUH
mint=0
maxt=0
minT0=0
maxT0=0
DO i=1,NRows
	Read (10,*) (Link(j),j=1,NCols)
	Read (20,*) (T0(j),j=1,NCols)
	Read (30,*) (Delta(j),j=1,NCols)
	DO j=1,NCols
		IF (Link(j)<0) THEN
			GOTO 400
		ENDIF
		nc=nc+1											!cell number
		mint=int(max(0.0,T0(j)-3*Delta(j))+0.5)		!start time of IUH
		maxt=min(int(T0(j)+5*Delta(j)+0.5),RowCols)	!end time of IUH
		maxt=max(maxt,1)
		sum_uh=0.0
		DO m=mint,maxt
		    ti=MAX(0.01,real(m))	!time step
		    Delta0=MAX(0.01,Delta(j))
		    T00=MAX(0.01,T0(j))
		    UH_Cell(m)=Ti_IUH(Delta0,T00,ti)	!call function IUH_ti
		    sum_uh=sum_uh+UH_Cell(m)		!sum of UH_Cell
		ENDDO
		IF (sum_uh==0.0) THEN
			UH_Cell(0)=1.0
			mint=0
			maxt=1
		ELSE
		    DO m=mint,maxt
			UH_Cell(m)=UH_Cell(m)/sum_uh	!make sum of UH_Cell to 1
			IF (UH_Cell(m)<0.001 .or. UH_Cell(m)>1) THEN
				UH_Cell(m)=0.0
			ENDIF
		    ENDDO
		ENDIF
! 		Define start and end time of UH_Cell
		DO m=mint,maxt
			IF (UH_Cell(m)>0.0005) THEN
				minT0=m
				GOTO 310
			ENDIF
		ENDDO
310		mint=minT0										!actual start time
		DO m=mint,maxt
			IF (UH_Cell(m)<0.0005) THEN
				maxT0=m-1
				GOTO 320
			ENDIF
		ENDDO
320		maxt=max(mint,maxT0)							!actual end time
		maxt_river=max(maxt_river,maxt)

! 		Summation of UH_Cell for each streamLink	
		DO m=mint,maxt
			ns=Link(j)
			UH_RIVER(ns,m)=UH_RIVER(ns,m)+UH_Cell(m)
		ENDDO
		L_Cell(ns)=L_Cell(ns)+1
400		CONTINUE
	ENDDO
ENDDO
CLOSE (10)
CLOSE (20)
CLOSE (30)

! Calculate IUH for each streamLink				                
DO i=1,NSubs
	uh_sum=0.0
	DO j=0,maxt_river
		UH_RIVER(i,j)=UH_RIVER(i,j)/L_Cell(i)
		IF (UH_RIVER(i,j)>=0.001) THEN
			uh_sum=uh_sum+UH_RIVER(i,j)
		ENDIF
	ENDDO
	DO j=0,maxt_river
		IF (UH_RIVER(i,j)>0.001) THEN
			mint=j
			GOTO 410
		ENDIF
	ENDDO
410 	CONTINUE
	DO j=mint,maxt_river
		UH_RIVER(i,j)=UH_RIVER(i,j)/uh_sum
		IF (UH_RIVER(i,j)<0.001) THEN
			maxt=max(mint+1,j-1)
			GOTO 420
		ENDIF
	ENDDO
420 	CONTINUE
! 	River IUH integration
	IF (INT(Dt) > 1) THEN
		uh_sum=0.0
		DO k=0,int(maxt/INT(Dt))
			DO l=1,INT(Dt)
				uh(i,k)=uh(i,k)+UH_RIVER(i,k*INT(Dt)+l-1)	
			ENDDO
			uh_sum=uh_sum+uh(i,k)
		ENDDO
		mint=0
		maxt=int(maxt/INT(Dt))
		DO k=mint,maxt
			uh(i,k)=uh(i,k)/uh_sum
		ENDDO
	ELSE
		DO j=mint,maxt
			uh(i,j)=UH_RIVER(i,j)
		ENDDO
	ENDIF

	WRITE(50,'(i3,1x,i6,2x,'//nCopy//'(F6.4,1x))') mint,maxt,(uh(i,j),j=mint,maxt)	!write IUH of each streamLink
ENDDO		
CLOSE (50)

CALL CPU_TIME(T2)

Print *, '( The program run-time: ',int(T2-T1), ' seconds.)'
Print *
Print *
return
end subroutine
!========================================================================!!========================================================================!
!========================================================================!!========================================================================!
!========================================================================!!========================================================================!
Subroutine Notify(Notification,NotifyMe)
implicit none
 integer	:: Note_Length, i,j,k, Blank_Length
 integer, parameter	:: LineWidth=78
 Character*512	:: Notification
 Character*1,parameter 	:: AsciiSymbol=Char(178) 
 Character*1,parameter 	:: Blankee=Char(255) 
 Logical	:: NotifyMe
 If (NotifyMe) then
	 Do k=3,1,-1
		if (k==3) write(*,*) repeat(AsciiSymbol,k), " runtime message:"
		if (k/=3) write(*,*) repeat(AsciiSymbol,k)
	 enddo
	 write(*,'(A,2x,A)') repeat (AsciiSymbol,3),trim(Notification)
	 Do k=1,3
		write(*,*) repeat(AsciiSymbol,k)
	 enddo
	 write(*,*)
	 write(*,*)
 Endif
return
end subroutine
!========================================================================!!========================================================================!
!========================================================================!!========================================================================!
!========================================================================!!========================================================================!
Subroutine Runtime_Error(Notification)
implicit none
 integer	:: Note_Length, i,j,k, Blank_Length
 integer, parameter	:: LineWidth=78
 Character*512	:: Notification
 Character*1,parameter 	:: AsciiSymbol=Char(177) 
 Character*1,parameter 	:: Blankee=Char(255) 
 Logical	:: NotifyMe
 If (NotifyMe) then
	 Do k=3,1,-1
		if (k==3) write(*,*) repeat(AsciiSymbol,k), " runtime error:"
		if (k/=3) write(*,*) repeat(AsciiSymbol,k)
	 enddo
	 write(*,'(A,1x,A)') repeat (AsciiSymbol,3),trim(Notification)
	 Do k=1,3
		write(*,*) repeat(AsciiSymbol,k)
	 enddo
	 write(*,*)
	 write(*,*)
 Endif
return
end subroutine Runtime_Error
!========================================================================!!========================================================================!
!========================================================================!!========================================================================!
!========================================================================!!========================================================================!
! calculate IUH for time step ti
FUNCTION Ti_IUH(Delta0,T00,ti)
	Help1=1/(Delta0*SQRT(2*3.1416*ti**3/T00**3))
	Help2=(ti-T00)**2/(2.0*Delta0**2*ti/T00)
	Ti_IUH=Help1*EXP(0.0-Help2)
END
!========================================================================!!========================================================================!
!========================================================================!!========================================================================!
!========================================================================!!========================================================================!
Subroutine Simulation_Info(NotifyMe,WetSpa_WrkDir)
 integer				:: i,j,m,n,k,ipos,ipos_T,ipos_F
integer :: n1,n2,n3,n4,n5,n6,ne,nt,np,nQ_sub,nr,nsize,nu,ntt,&
nsubs,ModelCalls_nr,n_Par
integer				:: Len_CWD,Len_WetSpa,nRPT,nCell,ncols,nrows
integer				:: start_time,end_time,current_time
integer				:: Exit_S=0,my_IO_stat,err
integer				:: CMD_S=0
integer				:: lchoice	! 	Lchoice=1 ==> for simulating Cells --> Basin outlet / 
!									Lchoice=2 ==> for simulating Cells --> Main river --> Basin outlet
integer, parameter	:: SimInfo=10
integer*8			:: Ldate,Ldate1_Cal,Ldate2_Cal, Ldate1_Val,&
Ldate2_Val			! start and end of calibration and validation periods
integer				:: Len_Destination, Len_Target
real(8)		:: T1, T2, T3, Rate,T4,TimeLeft,Total_RunT
real(8)		:: ki,kg,GWS_Exp			!interflow scaling factor and baseflow recession coefficient
real(8)		:: k_ss,k_ep				!intial soil moisture vs field capacity and plant coefficient
real(8)		:: g0,g_max					!initial and maximum groundwater storage
real(8)		:: k_imp,kc,cg				!impervious percentage for urban areas
real(8)		:: K_Snow,k_rain			!temperature and rainfall coefficient for snow melt
real(8)		:: k_run					!rainfall intensity adjusting coefficient for runoff coefficient	 
real(8)		:: p_max					!maximum rainfall intensity used for calculating runoff coefficient
real(8)		:: T0,Dt					!temperature threshold for calculating snow-melt
 character(8)  			:: Time_call,Time_call_end
 character(10) 			:: Date_call,Date_call_end
 character(len=512) 		:: CWD,WetSpa_WrkDir,WatershedName, Target, Destination,filename
 character(len=512) 		:: message=""
 character(LEN=77) 		:: Help_1, Help_2			!Help variables
 character(LEN=13) 		:: Help1(6), Help2(6), Help	!Help variables
 character(LEN=4) 		:: MCalls_txt
 character(8)		:: DATE,Date_Value
 character(6)		:: TIME
 character(5)		:: ZONE
 character(4)		:: CHARACTER_Year,Units
 character(2)		:: CHARACTER_Month,CHARACTER_Day,DD,HH,MM,SS
 CHARACTER (len=512)	:: Mean_Execuable,IUH_Execuable,Model1_Execuable,&
Model2_Execuable, Evalu_Execuable,Thiessen_Execuable,Item(99),InfoFile,&
Mean_SP,Subbasin_P,Subbasin_E,Subbasin_T,UH_Cell_h,UH_Sub_s,&
LineText,Notification,Watershed_ASCii,ASCii_Folder,ASCii_Source,&
Input_Folder,Output_Folder,Input_txt,Program_Folder
 CHARACTER(1000)	:: Line,my_IO_msg,my_err_msg
 CHARACTER*1		:: Karakter(0:10000)

 logical 			:: exist,IsThere,SimInfo_exist,Evalu_exist, Q_exist,&
Mean_IsThere,ThiessenP_IsThere,ThiessenE_IsThere,IUHcell_IsThere,&
IUHsub_IsThere,NotifyMe,ASCii_Exist,ASCiiFolder_Exist,Input_Exist,&
Output_Exist,InputTXT_IsThere
!----------------► Creating SimInfo.txt
! file and folders:
Input_Folder=trim(WetSpa_WrkDir)//'\Model\Input\'
Output_Folder=trim(WetSpa_WrkDir)//'\Model\Output\'
ASCii_Folder=trim(WetSpa_WrkDir)//'\ArcView\ASCii\'
Program_Folder=trim(WetSpa_WrkDir)//'\Model\Program\'
InfoFile=trim(Input_Folder)//'SimInfo.txt'
Input_txt=trim(Input_Folder)//'Input.txt'
UH_Cell_h=trim(WetSpa_WrkDir)//'\Model\Output\UH_Cell_h.txt'
UH_Sub_s=trim(WetSpa_WrkDir)//'\Model\Output\UH_Sub_s.txt'
Watershed_ASCii=trim(ASCii_Folder)//'watershed.asc'

	write (*,*) 	
	write (*,*)
	Notification= "Warning! SimInfo.txt doesn''t exist in ..\Model\Input\ !"
	Call Notify(Notification,NotifyMe)
	write (*,*)
	write (*,*)
	write (*,*) "For the very first model run, you need to provide the information below, which"
	write (*,*) "are recorded in a file and saved in ..\Model\Input\SimInfo.txt"
	write (*,*)
	write(*,'(a)') "1 of 5. What is the catchment name:"
	write(*,'(2a)',advance='no') " (use '_' to connect words)? "
	read(*,'(a)')  WatershedName
	Print*
	write (*,'(A)') "2 of 5. WetSpa Simulation Periods"
50	write (*,'(A)') "Use this format YYYYMMDDHH and enter the start of the calibration period: "
	read(*,'(i10)')  Ldate1_Cal
	if(Ldate1_Cal<1900010100) Goto 50
51	write (*,'(A)') "Now enter the end time of the calibration period:"
	read(*,'(i10)')  Ldate2_Cal
	if(Ldate2_Cal<Ldate1_Cal) Goto 51
52	write (*,'(A)') "For the validation period, enter the start time:"
	read(*,'(i10)')  Ldate1_Val
	if(Ldate1_Val<1900010100) Goto 52
53	write (*,'(A)') "and the end time of the validation period:"
	read(*,'(i10)')  Ldate2_Val
	if(Ldate2_Val<Ldate1_Val) Goto 53
	Print*
54	write(*,'(A)') "3 of 5. Calculations at interior points:"
	write(*,'(A)') "(Enter 1 to get outflow at basin outlet or 2 to get outflow hydrographs at basin outlet "//&
"as well as  sub basins outlets. These sub-basins should have been specified in the file:  ..\Model\input\Input.txt)"
	write(*,'(A)',advance='no') " ? "
	read(*,'(i1)')  Lchoice
	if(Lchoice>2 .or. Lchoice<1) Goto 54
	Print*
55	write(*,'(A)') "4 of 5. what is the file name of the WetSpa Model evaluation program? "
	write (*,'(A/i1)',advance='no') "(e.g., Evaluation.exe): "
	read(*,'(A)') Evalu_Execuable
	filename=trim(WetSpa_WrkDir)//'\Model\Program\'//trim(Evalu_Execuable)
	Inquire(file =trim(filename), EXIST=IsThere) 
	Print*
	If (.not. IsThere) write(*,'(A/A)') trim(filename)," does NOT exist in the model program folder. Enter a valid file name!"
	Print*
	If (.not. IsThere) goto 55
56	write(*,'(A)') "5 of 5. Should WetSpa shows notifications and give intermediate results?"
	write(*,'(A)') "(Enter 1  for Yes and 2 for No; if yes, see ..\Model\Output\InterResult.txt for more details)"
	read(*,'(i1)')  k
	if(k>2 .or. k<1) Goto 56
	if (k==1) then 
		NotifyMe=.true.
	else
		NotifyMe=.false.
	endif
	Print*
	write (*,*)
	Notification= "Creating ..\Model\Input\SimInfo.txt"
	Call Notify(Notification,NotifyMe)
	write (*,*)
	open(SimInfo, file =trim(Infofile),status='new',action='write')
	write (SimInfo,'(A)') repeat ('_', 99)
	write (SimInfo,'(A)') '_____________________ W_e_t_S_p_a___S_i_m_u_l_a_t_i_o_n___I_n_f_o___P_a_g_e _______________________'
	write (SimInfo,'(15x,A)') "If YOU mess up with the format of this page, you deserve what you get!"	
	write (SimInfo,'(A)') repeat ("*", 99)
	write(SimInfo,'(a)') "Help:"
	write(SimInfo,'(a)') "  I. write all information between two hash symbols like #catchment_01#"
	write(SimInfo,'(a)') " II. use underscore '_' to connect words"
	write(SimInfo,'(a)') "III. use this format yyyymmddhh to define start/end points of simulation periods, in which hh is -"
	write(SimInfo,'(a)') "hour in 24 hour time format, e.g., 2005/12/31 at 4pm must be written as 2005123116"
	write(SimInfo,'(a)') " IV. do NOT change the order of items. The model finds these information in order of:"
	write(SimInfo,'(a)') "catchment name, simulation periods, calculations at nested subbasins, WetSpa executable files, and"
	write(SimInfo,'(a)') "whether or not the model shows notifications and intermediate results."
	write(SimInfo,'(A)') repeat ("*", 99)
	write(SimInfo,'(A)') "1. Catchment name:"
	write(SimInfo,'(A)') " #"//trim(WatershedName)//"#"
	write(SimInfo,'(A)') " "
	write(SimInfo,'(A)') "2. WetSpa Simulation Periods (Format: YYYYMMDDHH):"
	write(SimInfo,'(A)') " A) Calibration period:"
  	write(SimInfo,'(A,I10,A1)') "    from: #",Ldate1_Cal,"#"
 	write(SimInfo,'(A,I10,A1)') "      to: #",Ldate2_Cal,"#"
	write(SimInfo,'(A)') " B) Validation period:"
  	write(SimInfo,'(A,I10,A1)') "    from: #",Ldate1_Val,"#"
 	write(SimInfo,'(A,I10,A1)') "      to: #",Ldate2_Val,"#"
	write(SimInfo,'(A)') " "
	write(SimInfo,'(A)') "3. Calculations at interior points:"
	write(SimInfo,'(A)') "(Enter 1 to get outflow at basin outlet or 2 to get outflow hydrographs at basin as well as  sub-"
	write(SimInfo,'(A)') "basins outlets. These sub-basins should have be specified in the file ..\Model\input\Input.txt)."
 	write(SimInfo,'(A,I1,A1)') " #",Lchoice,"#"
	write(SimInfo,'(A)') " "
	write(SimInfo,'(A)') "4. WetSpa Model evaluation program:"
	write(SimInfo,'(A)') " #"//trim(Evalu_Execuable)//"#   --> to evaluate WetSpa model performance, statistically."
	write(SimInfo,'(A)') " "
	write(SimInfo,'(A)') "5. Should WetSpa shows notifications and give intermediate results?"
	write(SimInfo,'(A)') "(Enter 1  for Yes and 2 for No; if yes, see ..\Model\Output\InterResult.txt for more details)"
 	write(SimInfo,'(A,I1,A1)') " #",k,"#"
	if (k==1) then 
		NotifyMe=.true.
	else
		NotifyMe=.false.
	endif
	write (SimInfo,'(A)') Repeat("*",99)
	close (SimInfo)
	
	return
end subroutine
!========================================================================!!========================================================================!
!========================================================================!!========================================================================!
!========================================================================!!========================================================================!
Subroutine Create_InputTXT(Input_txt,InputTXT_IsThere,NotifyMe,WetSpa_WrkDir)
integer		:: i,j,k,l,m,n,nQ_sub,n_Spatial_Maps,n_surf_runoff,n_interflow,&
n_grndwtr_recharge,n_soil_moist,n_actual_evapo

real(8)		:: ki,kg,GWS_Exp			!interflow scaling factor and baseflow recession coefficient, and groundwater storage exponent
real(8)		:: k_ss,k_ep,cg				!intial soil moisture and pET coefficients
real(8)		:: g0,g_max					!initial and maximum groundwater storage
real(8)		:: K_Snow,k_rain			!temperature and rainfall coefficient for snow melt
real(8)		:: k_run					!rainfall intensity adjusting coefficient for runoff coefficient	 
real(8)		:: p_max					!maximum rainfall intensity used for calculating runoff coefficient
real(8)		:: T0,Dt					!a temperature threshold to cause the snow-melt process to function
real(8)		:: par_val(999)				! WetSpa global parameters values 
Logical		:: InputTXT_IsThere,NotifyMe,It_is_Open
 Character*12 		:: par_items(999)	! WetSpa global parameters names 
 Character*4 		:: year,year1,year2
 Character*2 		:: month, day, hour,month1, day1, hour1, month2, day2, hour2
 Character,parameter:: Tab=Char(9)	
 CHARACTER (len=512)	:: Mean_Execuable,IUH_Execuable,Model1_Execuable,&
Model2_Execuable, Evalu_Execuable,Thiessen_Execuable,Item(99),InfoFile,&
Mean_SP,Subbasin_P,Subbasin_E,Subbasin_T,UH_Cell_h,UH_Sub_s,&
LineText,Notification,Watershed_ASCii,ASCii_Folder,ASCii_Source,&
Input_Folder,Output_Folder,Input_txt,WetSpa_WrkDir
!------------------------------------------------------------------------------► Creating Input.txt
! file and folders:
Input_Folder=trim(WetSpa_WrkDir)//'\Model\Input\'
Output_Folder=trim(WetSpa_WrkDir)//'\Model\Output\'
ASCii_Folder=trim(WetSpa_WrkDir)//'\ArcView\ASCii\'

InfoFile=trim(Input_Folder)//'SimInfo.txt'
Input_txt=trim(Input_Folder)//'Input.txt'
UH_Cell_h=trim(WetSpa_WrkDir)//'\Model\Output\UH_Cell_h.txt'
UH_Sub_s=trim(WetSpa_WrkDir)//'\Model\Output\UH_Sub_s.txt'
Watershed_ASCii=trim(ASCii_Folder)//'watershed.asc'

do i=1,999
	par_val(i)=1.0 
	par_items(i) = 'K_WGP'
enddo
open(10, file =trim(Input_txt),action='write')

Write(*,*) "Before running WetSpa Model, several global model parameters must be prepared, which are applied to each grid cell or each sub catchment."
Write(*,*)
Write(*,*) "Answer to the questions below in order to make a new Input.txt;"
Write(*,*)	
Write(*,*)	
Write(*,'(2x,3a)') "---"//char(16)," To choose DEFAULT values for the WetSpa global parameters enter 0 ", char(17)//"---"
Write(*,*)	
Write(*,*)	
Write(*,'(1x,2A)') repeat(':', 2), " What are the initial values for the following parameters? "
Write(*,*)	 ! ---------------------------► Dt
Write(*,'(1x,2A,2x,A)', advance='no') repeat(char(219), 2),char(16),"Modelling time step, Dt, in hour? "
read(*,*) Dt
Write(*,*)	 ! ---------------------------► Ki	
Write(*,'(1x,2A,2x,A)', advance='no') repeat(char(219), 2),char(16),"Interflow scaling factor, Ki (default=1.0)? "
read(*,*) Ki
If (Ki==0.0) Ki=1.0
par_val(1)=ki
par_items(1)='Ki'
Write(*,*)	 ! ---------------------------► Kg
If (Dt==1.0) then
	Write(*,'(1x,2A,2x,A)', advance='no') repeat(char(219), 2),char(16),"Baseflow recession coefficient, Kg (default=0.001 hr^-1)? "
	read(*,*) Kg
	If (Kg==0.0) Kg=0.001
else
	Write(*,'(1x,2A,2x,A)', advance='no') repeat(char(219), 2),char(16),"Baseflow recession coefficient, Kg (default=0.01 Dt^-1)? "
	read(*,*) Kg
	If (Kg==0.0) Kg=0.01
endif 
par_val(2)=kg
par_items(2)='Kg'
Write(*,*)	 ! ---------------------------► K_ss	
Write(*,'(1x,2A,2x,A)', advance='no') repeat(char(219), 2),char(16),"Initial soil moisture vs field capacity, K_ss (default=1.0)? "
read(*,*) K_ss
If (K_ss==0.0) K_ss=1.0
par_val(3)=K_ss
par_items(3)='K_ss'
Write(*,*)	 ! ---------------------------► K_ep	
Write(*,'(1x,2A,2x,A)', advance='no') repeat(char(219), 2),char(16),"Correction factor for pET, K_ep (default=1.0)? "
read(*,*) K_ep
If (K_ep==0.0) K_ep=1.0
par_val(4)=K_ep
par_items(4)='K_ep'
Write(*,*)	 ! ---------------------------► G0	
Write(*,'(1x,2A,2x,A)', advance='no') repeat(char(219), 2),char(16),"Initial groundwater storage, G0 (default=10 mm)? "
read(*,*) G0
If (G0==0.0) G0=10.0
par_val(5)=G0
par_items(5)='G0'
Write(*,*)	 ! ---------------------------► G_max	
Write(*,'(1x,2A,2x,A)', advance='no') repeat(char(219), 2),char(16),"Maximum groundwater storage, G_max (default=100 mm)? "
read(*,*) G_max
If (G_max==0.0) G_max=100.0
par_val(6)=G_max
par_items(6)='G_max'
Write(*,*)	 ! ---------------------------► T0	
Write(*,'(1x,2A,2x,A)', advance='no') repeat(char(219), 2),char(16),"Temperature threshold for calculating snow-melt, T0 (default=0.0 °C)? "
read(*,*) T0
If (T0==0.0) T0=0.0
par_val(7)=T0
par_items(7)='T0'
Write(*,*)	 ! ---------------------------► K_Snow	
Write(*,'(1x,2A,2x,A)', advance='no') repeat(char(219), 2),char(16),"Temperature degree-day coefficient, K_Snow (default=0.0 mm/°C/day)? "
read(*,*) K_Snow
If (K_Snow==0.0) K_Snow=-1
par_val(8)=K_Snow
par_items(8)='K_Snow'
Write(*,*)	 ! ---------------------------► K_rain	
Write(*,'(1x,2A,2x,A)', advance='no') repeat(char(219), 2),char(16),"Rainfall degree-day coefficient, K_rain (default=0.0 mm/mm/°C/day)? "
read(*,*) K_rain
If (K_rain==0.0) K_rain=0.0
par_val(9)=K_rain
par_items(9)='K_rain'
Write(*,*)	 ! ---------------------------► K_run	
Write(*,'(1x,2A,2x,A)', advance='no') repeat(char(219), 2),char(16),"Rainfall intensity adjusting coefficient, K_run (default=1.0)? "
read(*,*) K_run
If (K_run==0.0) K_run=0.0
par_val(10)=K_run
par_items(10)='K_run'
Write(*,*)	 ! ---------------------------► P_max	
If (Dt==1.0) then
	Write(*,'(1x,2A,2x,A)', advance='no') repeat(char(219), 2),char(16),"Rainfall intensity threshold, P_max (default=25 mm/hr)? "
	read(*,*) P_max
	If (P_max==0.0) P_max=25.0
else
	Write(*,'(1x,2A,2x,A)', advance='no') repeat(char(219), 2),char(16),"Rainfall intensity threshold, P_max (default=75 mm/Dt)? "
	read(*,*) P_max
	If (P_max==0.0) P_max=75.0
endif 
par_val(11)=P_max
par_items(11)='P_max'
Write(*,*)	 ! ---------------------------► GWS_Exp	
Write(*,'(1x,2A,2x,A)', advance='no') repeat(char(219), 2),char(16),"An exponent for a non-linear storage-discharge relationship, GWS_Exp (default=2.0)? "
read(*,*) GWS_Exp
Write(*,*) "Groundwater flow = kg_sub * Groundwater-storage^GWS_Exp" 
If (GWS_Exp==0.0) GWS_Exp=2.0
par_val(12)=GWS_Exp
par_items(12)='GWS_Exp'
Write(*,*)	 ! ---------------------------► nQ_sub	
Write(*,'(1x,2A,2x,A)', advance='no') repeat(char(219), 2),char(16),"What are the number of interested sub-catchments that you want to calculate outflow at their outlets, nQ_sub (default=0)? "
read(*,*) nQ_sub
par_val(13)=real(nQ_sub)
par_items(13)='nQ_sub'

If (nQ_sub>0) then
	Write(*,*) "Which are the specific sub-basins? (after entering each sub-basin's number press < Enter > ): "
	Do m=1,nQ_sub
		read(*,*) par_items(m+13)
	enddo
else
	par_items(13)=Tab
endif
Write(*,*)
! --------------------------------------------► Writing to INPUT.txt
Write(10,*) " Dt(hr) "
If (Dt==1.0) Write(10,'(F8.4,A)')  Dt,Tab//" --> the modelling Time-Step in hour"
If (Dt/=1.0) Write(10,'(F8.4,A)')  Dt,Tab//" --> the modelling Time-Step in hours"
Write(10,'(5x,100A)') (par_items(k),k=1,12)
Write(10,'(1F12.5,F12.8,100F12.5)') (par_val(k),k=1,12)
Write(10,'(A,I3,A)') "nQ_sub=",nQ_sub,Tab//" --> number of interested sub-catchments in order to get outflow at their outlets."
If (nQ_sub>0) then
	Write(10,'(100A)') (par_items(m+13),m=1,nQ_sub)
else
	Write(10,'(A)') par_items(13)
endif
Write(*,*)	 ! ---------------------------► Number of spatial maps	
Write(*,*) "Defining interested periods for spatial distribution of surface runoff, interflow, groundwater recharge, relative soil moisture and actual evapotranspiration: " 
Write(*,*) "The input time period is in the format of START year, month, day, hour and END year, month, day, hour. Press < Enter > after entering each element." 
Write(*,*)	!n_surf_runoff,n_interflow,n_grndwtr_recharge,n_soil_moist,n_actual_evapo
Do k=1,5
	If (k==1) Write(*,'(3x,A,1x,A)', advance='no') char(16),&
	"What are the number of interested periods for the accumulative surface runoff distribution (default=0)? "
	If (k==2) Write(*,'(3x,A,1x,A)', advance='no') char(16),&
	"What are the number of interested periods for the accumulative interflow distribution (default=0)? "
	If (k==3) Write(*,'(3x,A,1x,A)', advance='no') char(16),&
	"What are the number of interested periods for the accumulative groundwater recharge distribution (default=0)? "
	If (k==4) Write(*,'(3x,A,1x,A)', advance='no') char(16),&
	"What are the number of interested periods for the average moisture distribution (default=0)? "
	If (k==5) Write(*,'(3x,A,1x,A)', advance='no') char(16),&
	"What are the number of interested periods for the accumulative actual pET distribution (default=0)? "
	read(*,*) n_Spatial_Maps
	If (k==1) Write(10,'(A)') "Interested periods for 'surface runoff' distribution:"
	If (k==2) Write(10,'(A)') "Interested periods for 'interflow' distribution:"
	If (k==3) Write(10,'(A)') "Interested periods for 'groundwater recharge' distribution:"
	If (k==4) Write(10,'(A)') "Interested periods for 'relative soil moisture' distribution:"
	If (k==5) Write(10,'(A)') "Interested periods for 'actual pET' distribution:"
	Write(10,'(i5)') n_Spatial_Maps
	if(n_Spatial_Maps>0) then
		do j=1,n_Spatial_Maps
			Write(*,*)
			Write(*,'(1x,2A,2x,A,i4,A)') repeat(char(219), 2),char(16),"Starting time of the period: ", j," (Enter year, month, day and hour, respectively)?"
			Write(*,'(4x,A)', advance='no') char(16),"Year? "
			read(*,*) year1
!			Write(*,*)
			Write(*,'(4x,A)', advance='no') char(16),"Month? "
			read(*,*) month1
			Write(*,'(4x,A)', advance='no') char(16),"Day? "
			read(*,*) day1
			Write(*,'(4x,A)', advance='no') char(16),"Hour? "
			read(*,*) hour1 
			Write(*,*)
			Write(*,*)
			Write(*,'(1x,2A,2x,A,i4,A)') repeat(char(219), 2),char(16),"Ending time of the period: ", j," (Enter year, month, day and hour, respectively)?"
			Write(*,'(4x,A)', advance='no') char(16),"Year? "
			read(*,*) year2
!			Write(*,*)
			Write(*,'(4x,A)', advance='no') char(16),"Month? "
			read(*,*) month2
			Write(*,'(4x,A)', advance='no') char(16),"Day? "
			read(*,*) day2
			Write(*,'(4x,A)', advance='no') char(16),"Hour? "
			read(*,*) hour2
			Write(10,'(10(A,1x))') year1,month1,day1,hour1,Tab,Tab,year2,month2,day2,hour2
		enddo
	else
	endif
	Write(10,*)
	Write(*,*)
enddo
Close(10) 
return
end subroutine
!========================================================================!!========================================================================!
!========================================================================!!========================================================================!
!========================================================================!!========================================================================!
Subroutine Wait_aMoment()
implicit none
 integer*4 status,getc
 character*1 Key,Getchar,char
  CHARACTER (len=512):: Notification
	
	Notification= "Press RETURN/Enter key to start creating a new Input.txt file!"
	write(*,*) Notification
	call fget(key)
	
  end subroutine
!========================================================================!!========================================================================!
!========================================================================!!========================================================================!
!========================================================================!!========================================================================!
