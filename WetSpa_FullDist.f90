!=======================================================================!!==============================!
!|					 WetSpa Distributed Model															|
!=======================================================================!!==============================!
 Program WetSpa_Distributed												!	---► Program WetSpa_FullDist	
!=======================================================================!!==============================!
 Use WetSpa_Module
 Implicit None
 character*12		:: Ldate1_Cal_txt		,&
					   Ldate2_Cal_txt		,&
					   Ldate1_Val_txt		,&
					   Ldate2_Val_txt		 

 NotifyMe=.true.	!  by default notification option is ON!

! ---► Get the model start time 
 call CPU_TIME (T1)
 Call System_Clock (start_time)

! ---► Get the model working directory full-path 
 call Get_WrkDir(WetSpa_WrkDir		,&
				 Q_File				,&
				 Q_tot_File			,&
				 Q_sub_File			,&
				 Balance_File		,&
				 InfoFile			,&
				 UH_Cell_h			,&
				 UH_Sub_s			,&
				 Watershed_ASCii	,&
				 ASCii_Folder		,&
				 Input_Folder		,&
				 Output_Folder		,&
				 Input_txt			,&
				 UH_Sub_h			,&
				 UH_River_h			,&
				 UH_Watershed_h		,&
				 P_File				,&
				 pET_File			,&
				 UH_Cell_s			,&
				 T_File				,&
				 Program_Folder		,&
				 DistModelCalls		,&
				 Notification		 )	
nRPT=78

10 	Continue

Inquire (file =trim(Infofile),exist=SimInfo_exist)
Inquire (file =trim(Infofile),size=SimInfo_Size)
Inquire (file =trim(UH_Cell_h),exist=IUHcell_IsThere)
Inquire (file =trim(UH_Sub_s),exist=IUHsub_IsThere)
Inquire (file =trim(Watershed_ASCii),exist=ASCii_Exist)
inquire (file=ASCii_Folder, exist=ASCiiFolder_Exist)
inquire (file=Input_Folder, exist=Input_Exist)
inquire (file=Output_Folder, exist=Output_Exist)
inquire (file=Input_txt, exist=InputTXT_IsThere)
inquire (file=Input_txt, size=InputTXT_Size)

! ---► WetSpa Distributed Model begins:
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
! ---► Checking Input.txt file format and structure
if (InputTXT_IsThere) then
	if (InputTXT_Size>100) then
		Notification= "Obtaining time step, parameter values & interested periods from Input.txt"
		Call Notify(NotifyMe,Notification)
		open(10, file =trim(Input_txt),status='old',action='read')
		read(10,*) Skip
		read(10,*,IOSTAT=Check_Input) Modeling_Time_Step	! the modelling time step in hour
		If (Check_Input/=0) then
			Print*,"IOSTAT of Modeling_Time_Step is ",Check_Input
			close (10)
			Notification= "Input.txt, illegal data with supplying the value of 'Modeling_Time_Step'"
			Call Runtime_Error(Notification)
			Notification = " to create a new Input.txt file!"
			Call Wait_aMoment(Notification)
			Call Create_InputTXT(WetSpa_WrkDir)	! Check Input.txt, in case needed create Input.txt
			Goto 10
		endif
		read (10,*) 
		read (10,*,IOSTAT=Check_Input) (WGP(i), i=1,12)
		If (Check_Input/=0) then
			Print*,"IOSTAT of WGP is ",Check_Input
			close (10)
			Notification= "Input.txt, illegal data with supplying the model parameter values!"
			Call Runtime_Error(Notification)
			Notification =  " to create a new Input.txt file!"
			Call Wait_aMoment(Notification)
			Call Create_InputTXT(WetSpa_WrkDir)	! Check Input.txt, in case needed create Input.txt
			Goto 10
		endif
		read (10,*, IOSTAT=Check_Input) Skip, nQ_sub						
			if (NotifyMe) write (*,*) " "
			if (NotifyMe) write (*,'(2x,2a,f5.2)') char(16),"Modeling_Time_Step(hr):", Modeling_Time_Step
			if (NotifyMe) write (*,*) " "
			if (NotifyMe) write (*,'(a)') "Parameter                    values"
			Do i=1,12
				if (NotifyMe) write (*,'(2x,i3,20x,f12.6)') i, WGP(i)
			enddo
			if (NotifyMe) write (*,*) " "
			if (NotifyMe)  write (*,'(a,i4)') "Nr of specified sub-catchments to obtain spatial outputs: ", nQ_sub
		If (Check_Input/=0) then
			if (NotifyMe) write (*,*) " "
			Print*,"IOSTAT of nQ_sub is ",Check_Input
			close (10)
			Notification= "Input.txt, illegal data with supplying the value of 'nQ_sub'"
			Call Runtime_Error(Notification)
			Notification =  " to create a new Input.txt file!"
			Call Wait_aMoment(Notification)
			Call Create_InputTXT(WetSpa_WrkDir)	! Check Input.txt, in case needed create Input.txt
			Goto 10
		endif
		read (10,*) Skip
		Do i=1,5
			if (i==1) Help_1= "surface runoff spatial maps"
			if (i==2) Help_1= "interflow spatial maps"
			if (i==3) Help_1= "groundwater-recharge spatial maps"
			if (i==4) Help_1= "soil moisture spatial maps"
			if (i==5) Help_1= "actual evapotranspiration spatial maps"
			read (10,*) Skip
			read (10,*,IOSTAT=Check_Input) n_Spatial_Maps
			if (NotifyMe) write (*,'(i2,5x,a20,i3)') i,trim(Skip)//": ",n_Spatial_Maps
			If (Check_Input/=0) then
				close (10)
				Print*,"IOSTAT of "//trim(Help_1)//" is ",Check_Input
				Notification= "Error in Input.txt:---"//char(16)//" check number of "//trim(Help_1)
				Call Runtime_Error(Notification)
				Notification =  " to create a new Input.txt file!"
				Call Wait_aMoment(Notification)
				Call Create_InputTXT(WetSpa_WrkDir)	! Check Input.txt, in case needed create Input.txt
				Goto 10
			endif
			if(n_Spatial_Maps>0) then
				do k=1,n_Spatial_Maps
					read (10,*,IOSTAT=Check_Input)	year1,month1, day1, hour1,&
					year2,month2, day2, hour2
					If (Check_Input/=0) then
						write(Help3,'(i3.3)') k
						Print*,"IOSTAT of "//trim(Help_1)//", Nr."//trim(Help3)//" is ",Check_Input
						write(Help_2,'(i3.3)') k
						close (10)
						Notification= "Error in Input.txt:---"//char(16)//' '//trim(Help_1)//", Period # "//Help_2
						Call Runtime_Error(Notification)
						Notification =  " to create a new Input.txt file!"
						Call Wait_aMoment(Notification)
						Call Create_InputTXT(WetSpa_WrkDir)	! Check Input.txt, in case needed create Input.txt
						Goto 10
					endif
				enddo
			endif
		enddo
	else
		Notification= "File Input.txt is corrupted! The model will create a new one!"
		Call Runtime_Error(Notification)
		if (NotifyMe) write (*,'(A/A)') "Input.txt full-path: ", Input_txt
		Call Execute_Command_Line("Del "//trim(Input_txt))
		Notification =  " to create a new Input.txt file!"
		Call Wait_aMoment(Notification)
		Call Create_InputTXT(WetSpa_WrkDir)	! Check Input.txt, in case needed create Input.txt
		Goto 10
	endif 
else
	Notification= "The file Input.txt is missing!"
	Call Runtime_Error(Notification)
	if (NotifyMe) write (*,'(A/A)') "Input.txt full-path: ", Input_txt
	Notification =  " to create a new Input.txt file!"
	Call Wait_aMoment(Notification)
	Call Create_InputTXT(WetSpa_WrkDir)	! Check Input.txt, in case needed create Input.txt
	Goto 10
endif

! ---► Checking SimInfo.txt file and reading simulation info
if (SimInfo_exist .and. SimInfo_Size>1000) then
	NotifyMe=.true.
	Notification= "Reading simulation info from SimInfo.txt"
	Call Notify(NotifyMe,Notification)
	open(10, file =trim(Infofile),status='old',action='read')
	j=0
	do 
		read (SimInfo,'(A)',end=30) LineText
		ipos=scan(LineText,'#')
		ipos_T=scan(LineText,'#',.true.)
		ipos_F=scan(LineText,'#',.false.)
		if (ipos>0) then
			j=j+1 
			Item(j)=adjustL(LineText(ipos_F+1:ipos_T-1))
		endif 
	enddo 
30	continue	
	WatershedName=Item(2)
	read (Item(3),'(A)') Ldate1_Cal_txt
	Call Check_Sim_Periods(Ldate1_Cal_txt,Response)
	If( Response=="DoAgain!") write (*,'(a)') char(16)//trim(Ldate1_Cal_txt)//char(17)
	If( Response=="DoAgain!") Stop "Error: this date is not a valid date! Delete SimInfo.txt and run the program again!"
	read (Item(4),'(A)') Ldate2_Cal_txt
	Call Check_Sim_Periods(Ldate2_Cal_txt,Response)
	If( Response=="DoAgain!") write (*,'(a)') char(16)//trim(Ldate2_Cal_txt)//char(17)
	If( Response=="DoAgain!") Stop "Error: this date is not a valid date! Delete SimInfo.txt and run the program again!"
	read (Item(5),'(A)') Ldate1_Val_txt
	Call Check_Sim_Periods(Ldate1_Val_txt,Response)
	If( Response=="DoAgain!") write (*,'(a)') char(16)//trim(Ldate1_Val_txt)//char(17)
	If( Response=="DoAgain!") Stop "Error: this date is not a valid date! Delete SimInfo.txt and run the program again!"
	read (Item(6),'(A)') Ldate2_Val_txt
	Call Check_Sim_Periods(Ldate2_Val_txt,Response)
	If( Response=="DoAgain!") write (*,'(a)') char(16)//trim(Ldate2_Val_txt)//char(17)
	If( Response=="DoAgain!") Stop "Error: this date is not a valid date! Delete SimInfo.txt and run the program again!"
	read (Item(7), '(i1)') Lchoice
	str_low=trim(Item(8))
	call To_UpperCase (str_low,str_UP)
	Msg_Switch=str_UP
	If(.not. trim(Msg_Switch)=="OFF") then
		if(.not. trim(Msg_Switch)=="ON") then
			write (*,'(37x,a)') char(16)//trim(Msg_Switch)//char(17)
			Stop "Error: this switch value is not a valid message switch! Delete SimInfo.txt and run again the program!"
		Endif
	Endif 
	write (*,'(A)') ""
	write (*,'(A)', advance='no') "Runtime message switch is ----------"//char(16)
	write (*,'(A)')  Msg_Switch
	write (*,'(A)') ""
	if (Msg_Switch=="OFF") then 
		NotifyMe=.false.
	endif
	str_low=trim(Item(9))
	call To_UpperCase (str_low,str_UP)
	Evalu_Switch = str_UP
	If(.not. trim(Evalu_Switch)=="OFF") then
		if(.not. trim(Evalu_Switch)=="ON") then
			write (*,'(37x,a)') char(16)//trim(Evalu_Switch)//char(17)
			Stop "Error: this switch value is not a valid evaluation switch! Delete SimInfo.txt and run again the program!"
		Endif
	Endif 
	write (*,'(A)') ""
	write (*,'(A)', advance='no') "Model evaluation switch is ----------"//char(16)
	write (*,'(A)')  Evalu_Switch
	write (*,'(A)') ""
	close (SimInfo)
else
	NotifyMe=.true.
	Notification= Char(16)//"SimInfo.txt, the model simulation info file is missing!"
	Call Runtime_Error(Notification)
	Notification = " to create a new ..\Model\Input\SimInfo.txt!"
	Call Wait_aMoment(Notification)
	Call Simulation_Info(NotifyMe)	! ----------► Simulation_Info to create SimInfo.txt
	Goto 10
endif
 
! ---► Lchoice: choosing mode of modeling
If (NotifyMe) then
	write (*,*) 	
	write(*, '(" ---",A1," the model is applied to the catchment: ",A)') char(16),trim(WatershedName)	! Progress bar  1
	write (*,*) 	
	write (*,*) 	
	If (Lchoice==1) then
		write (*,*) 	
		Notification= "Distributed modelling type: Cell ->  Basin Outlet"
		Call Notify(NotifyMe,Notification)
	elseif (Lchoice==2) then
		write (*,*) 	
		Notification= "Distributed modelling type: Cell ->  Main River  ->  Basin Outlet"
		Call Notify(NotifyMe,Notification)
		write (*,*) 	
	else
		write (*,*) 	
		Notification= "Distributed modelling type: Cell ->  Main River  ->  Basin Outlet"
		Call Notify(NotifyMe,Notification)
		write (*,*) 	
		Lchoice=1
	endif
endif

! ---► Checking availability of main model folders
If (.not. Output_Exist) then
	write (*,*)
	Notification= "The model OUTPUT folder (..\Model\OUTPUT\) is missing!"
	Call Runtime_Error(Notification)
	Notification = "  to create the model output folder"
	Call Wait_aMoment(Notification)
	write (*,*)
	Call Execute_Command_Line('MD '//trim(Output_Folder))
Endif
If (.not. Input_Exist) then
	write (*,*)
	Notification= "The model INPUT folder (..\Model\INPUT\) is missing!"
	Call Runtime_Error(Notification)
	Notification = "  to create the model input folder"
	Call Wait_aMoment(Notification)
	write (*,*)
	Call Execute_Command_Line('MD '//trim(Input_Folder))
Endif

! ---► Checking availability of ASCII files
If (ASCii_Exist) then
	Notification= "Obtaining the number of rows, columns and grid cell size"
	Call Notify(NotifyMe,Notification)
	open (1, file =trim (Watershed_ASCii),status='old')
else
	Notification= "Either ASCII files are missing or the folder path is not correct!"
	Call Runtime_Error(Notification)
	Notification = " to fix the error!"
	Call Wait_aMoment(Notification)
	Write(*,*) "Copy the full path to the ASCII files and paste it here:"
	read(*,'(A)') ASCii_Source
	if(ASCiiFolder_Exist) then
		Notification= "Copying spatial maps to the model ASCII folder."
		Call Notify(NotifyMe,Notification)
		Call Execute_Command_Line('Copy '//trim(ASCii_Source)//'\*.asc '//trim(ASCii_Folder),Wait=.True.)
		open (1, file =trim (Watershed_ASCii),status='old')
	else
		Notification= "Creating ASCII folder & copying spatial maps to it."
		Call Notify(NotifyMe,Notification)
		Call Execute_Command_Line('MD '//trim(WetSpa_WrkDir)//'\ArcView')
		Call Execute_Command_Line('MD '//trim(WetSpa_WrkDir)//'\ArcView\ASCii')
		Call Execute_Command_Line('Copy '//trim(ASCii_Source)//'\*.asc '//trim(ASCii_Folder),Wait=.True.)
		open (1, file =trim (Watershed_ASCii),status='old')
	endif
endif
! ---► Getting number of rows, columns and the grid cell size from the file Watershed.asc 
read (1,*) Skip, ncols			!number of columns
read (1,*) Skip, nrows			!number of rows
do i=1,2
	read (1,*) Skip
enddo
read (1,*) Skip, nsize		!cell size
close (1)

do k=1,99
	Item(k)='0123456789'
enddo

! ---► Start counting model runs 
 call ModelCalls	(ModelCalls_nr		,&
					Date_call			,&
					Time_call			,&
					DistModelCalls		 )

! ---► Counting number of P_E_T stations, and nr of subbasins!
 call Counting_Nr_P_E_T_stations(nRows,nCols,nsize,nr,		&
								 n1,n2,n3,n4,n5,nSubs,		&
								 n_Par,nCell,WetSpa_WrkDir	)
 
	
! ----► check availability of IUH files
If(IUHcell_IsThere .and. IUHsub_IsThere) then 
	Notification= "obtaining maximum length of IUH"
	Call Notify(NotifyMe,Notification)
	! ---► counting number of cells and obtaining maximum length of IUH
	open (1, file =trim(UH_Cell_h),status='old')
	NU=0												!maximum length of IUH
	nCell=0												!number of catchment grid cells
	do
		read (1,*,end=70) Help,max_UH
		NU=max(NU,max_UH)
		nCell=nCell+1
	enddo
	70	close (1)
else
	Notification= Char(16)//" IUH files are missing!"
	Call Runtime_Error(Notification)
	write (*,*) 
	write (*,*) "The model first need to calculate the instantaneous"//&
	 " unit hydrographs..."
	Notification=" to calculate IUH files!"
	Call Wait_aMoment(Notification)
	Call IUH(Modeling_Time_Step,nrows,ncols,nSubs,ncell,NU)		! ----------► Call IUH
endif

n6=max(n1,n2,n3,n4,n5)
!********************************************************************************
! ! ----------► WetSpa_Distributed_Model begins to function! ___________________|
 call WetSpa_Distributed_Model(nRows,nCols,nsize,nr,	&!						|
							n1,n2,n3,n4,n5,n6,nSubs,NU,	&!						|
							n_Par,nCell,WetSpa_WrkDir,	&!						|
							NotifyMe,WatershedName,		&!						|
							ModelCalls_nr				)!						|
!|______________________________________________________________________________| 
100	continue

Inquire (file =trim(Q_File),exist=Q_exist)

If (Q_exist .and. trim(Evalu_Switch)=="ON") then
	Call Execute_Command_Line('Model_Evaluator.exe',&
	Exitstat=Exit_S,wait=.true.,CMDSTAT=CMD_S,CMDMSG=Message)
	If (CMD_S .NE. 0) then
		Print*,"Exitstat=",Exit_S
		Print*,"CMDSTAT=",CMD_S
		Print*,"CMDMSG=",trim(Message)
		
		If (CMD_S .EQ. -1) then
			write (*,*)
			Notification= "Command-line execution is not supported on this system"
			Call Notify(NotifyMe,Notification)
			write (*,*)
			Stop 1 
		endif
		write (*,*)
		Notification= Message
		Call Notify(NotifyMe,Notification)
		write (*,*)
		Print*, Message
		Stop 2 
	endif
	IF (Exit_S .NE. 0) then
		If (Exit_S .EQ. -1) then
			write (*,*)
			Notification= "Asynchronous execution is not supported"
			Call Notify(NotifyMe,Notification)
			write (*,*)
		endif
		Stop 3 
	endif
	print *, Repeat(CHAR(219), 78)
		write (*,*)
		Notification= "Now copying files in the background..."
		Call Notify(NotifyMe,Notification)
		write (*,*)
	print *, Repeat(CHAR(220), 78)
	write(MCalls_txt,'(I4.4)') ModelCalls_nr
	Destination_Path='MD '//trim(Output_Folder)//'PESTruns'
	Call Execute_Command_Line(trim(Destination_Path))
	Destination_Path=trim(Destination_Path)//'\'//trim(WatershedName)
	Call Execute_Command_Line(trim(Destination_Path))
	write (*,*)
	Notification= "Model call's number: "//trim(MCalls_txt)//", terminated successfully!"
	Call Notify(NotifyMe,Notification)
	write (*,*)
	 Len_Destination=Len(trim(Destination_Path))
	 Destination_Path=Destination_Path(3:Len_Destination)
	 
	 Target_Path='Copy '//trim(Output_Folder)//'Evaluation_CAL_'//trim(WatershedName)//'.txt'
	 Destination_Path=trim(Output_Folder)//'PESTruns\'//trim(WatershedName)//'\Evaluation_CAL_'//trim(MCalls_txt)//'.txt'
	 Call Execute_Command_Line(trim(Target_Path)//" "//trim(Destination_Path),wait=.true.)
	 Print*,Target_Path
	 Print*,Destination_Path
	 
	 Target_Path='Copy '//trim(Output_Folder)//'Evaluation_VAL_'//trim(WatershedName)//'.txt'
	 Destination_Path=trim(Output_Folder)//'PESTruns\'//trim(WatershedName)//'\Evaluation_VAL_'//trim(MCalls_txt)//'.txt'
	 Call Execute_Command_Line(trim(Target_Path)//" "//trim(Destination_Path),wait=.true.)
	 
	 Target_Path='Copy '//trim(Output_Folder)//'Q_tot.txt'
	 Destination_Path=trim(Output_Folder)//'PESTruns\'//trim(WatershedName)//'\Q_tot_'//trim(MCalls_txt)//'.txt'
	 Call Execute_Command_Line(trim(Target_Path)//" "//trim(Destination_Path),wait=.true.)
	 
	 Target_Path='Copy '//trim(Output_Folder)//'Balance.txt'
	 Destination_Path=trim(Output_Folder)//'PESTruns\'//trim(WatershedName)//'\Balance_'//trim(MCalls_txt)//'.txt'
	 Call Execute_Command_Line(trim(Target_Path)//" "//trim(Destination_Path),wait=.true.)
	 
	 Target_Path='Copy '//trim(Program_Folder)//'Distributed_ModelCalls.txt'
	 Destination_Path=trim(Output_Folder)//'PESTruns\'//trim(WatershedName)//'\DistCall_'//trim(MCalls_txt)//'.txt'
	 Call Execute_Command_Line(trim(Target_Path)//" "//trim(Destination_Path),wait=.true.)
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
!|____________________ reporting end time of modeling ____________________|
 Call ModelRunTime	(ModelCalls_nr		,&
					Date_call			,&
					Time_call			,&
					DistModelCalls		 )
!|_____________________________ The E N D ________________________________|
 print*, CHAR(7)
 print *
END program