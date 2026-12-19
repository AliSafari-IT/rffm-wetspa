!=======================================================================!!==============================!
Module WetSpa_Module													!	---► Module WetSpa_Module	
!=======================================================================!!==============================!
implicit none
! 			-------------► Type: Integer
integer		:: default,InputTXT_Size,SimInfo_Size
integer		:: i,j,m,n,k,l
integer		:: ipos,ipos_T,ipos_F
integer		:: n_Spatial_Maps,Spatial_periods
integer		:: n1,n2,n3,n4,n5,n6,ne,nt,np
integer		:: Nr_PS,Nr_ES,Nr_TS	!------> Nr of precipitation, evaporationand temperature stations
integer		:: nQ_sub,Nr,nsize,NU,ntt,nSubs,nc,ns
integer		:: ModelCalls_nr,n_Par
integer		:: Len_CWD,Len_WetSpa,nRPT,nCell,nCols,nRows
integer		:: start_time,end_time,current_time
integer		:: nd0,nRiver,nunit,nxx,ny
integer		:: Exit_S=0,my_IO_stat,err,Check_Input
integer		:: CMD_S=0
integer		:: Current_Days,Current_Hours,Current_Minutes,Current_Seconds
integer		:: TimePassed
integer		:: Length
integer		:: maxt,maxt_sub,max_uh,mint,maxT0,minT0,maxt_river
integer		:: year1,year2
integer		:: month1, day1, hour1, month2, day2, hour2
integer 	:: mmm,TimeJump,runtime,chunks
integer		:: Cr		! system_clock count rate
integer		:: Cm		! system_clock count max
integer		:: Len_Destination, Len_Target
Real(8)		:: Ldate,Ldate1_Cal,Ldate2_Cal, Ldate1_Val,Ldate2_Val	! start and end of calibration and validation periods
integer		:: lchoice	! 	Lchoice=1 ==> for simulating Cells --> Basin outlet / 
!							Lchoice=2 ==> for simulating Cells --> Main river --> Basin outlet
integer		:: RowCols,NLink
integer 	:: mon(12)
integer		:: values(8)
integer, parameter	:: SimInfo=10
integer, parameter	:: Perco_file=90991	! ---► to record v_Perco to a file.

! 			-------------► Allocatable Integers
integer,allocatable 	:: Subbasin_Code(:,:)		! (nRows,nCols)
integer,allocatable 	:: ThiessenP_code(:,:)
integer,allocatable 	:: ThiessenE_code(:,:)
integer,allocatable 	:: ThiessenT_code(:,:)
integer,allocatable 	:: thiessen_p(:,:)
integer,allocatable 	:: thiessen_e(:,:)
integer,allocatable 	:: thiessen_t(:,:)
integer,allocatable 	:: Year(:)			!Year(0:Nr)
integer,allocatable 	:: Month(:)
integer,allocatable 	:: Day(:)
integer,allocatable 	:: Hour(:)
integer,allocatable 	:: nd(:)			!nd(0:Nr)
integer,allocatable 	:: Spatial_outputs(:)		!Spatial_outputs(5)
integer,allocatable 	:: NSM(:)			!NSM(n4)
integer,allocatable 	:: Watershed(:,:)						!subwatersheds 
integer,allocatable 	:: Cell_sub(:)						!subwatershed cell account	! (nSubs)
integer,allocatable 	:: Nr_Intereseted_sub(:)						!Nr_Intereseted_sub(nSubs)	!number of subwatersheds for discharge output
integer,allocatable 	:: UH_max(:),UH_min(:)				!start and end time of IUH: UH_max(nCell),UH_min(nCell)
integer,allocatable 	:: UHR_max(:),UHR_min(:)			!start and end time of IUH river: UHR_max(nCell),UHR_min(nCell)
integer,allocatable 	:: Link(:)
integer,allocatable 	:: Watershed1D(:)
integer,allocatable 	:: L_Cell(:)

! 			-------------► Type: Real
real(8)		:: T1,T2,T3,Rate,T4,TimeLeft,Total_RunT
real(8)		:: Ki,Kg,GWS_Exp			!interflow scaling facter and baseflow recession coefficient
real(8)		:: k_ss,k_ep		!intial soil moisture vs field capacity and plant coefficient
real(8)		:: G0,g_max		!initial and maximum groundwater storage
real(8)		:: k_imp,kc,cg				!impervious percentage for urban areas
real(8)		:: K_Snow,k_rain						!temperature and rainfall coefficient for Snow melt
real(8)		:: k_run								!rainfall intensity adjusting coefficient for runoff coefficient	 
real(8)		:: p_max								!maximum rainfall intensity used for calculating runoff coefficient
real(8)		:: T0									!temperature shreshold for calculating snowmelt
real(8)		:: progress
real(8)		:: Help0,area
real(8)		:: c_max,c_min,cap_i,cp,Modeling_Time_Step,s_dep1,Slope_tot,t_cell,Temp1,Temp2
real(8)		:: v_crain,v_depre,v_ed,v_EG_min,v_ei,v_es,v_infil,v_interc
real(8)		:: v_netp,v_perco,WGP_13,WGP_14,WGP_15
real(8)		:: v_pet,v_rain,v_RG,v_ri,v_rs,v_run,v_sm
real(8)		:: Partial_Days
real(8)		:: Partial_Hours
real(8)		:: Partial_Minutes
real(8)		:: Partial_Seconds
real(8)		:: Q_Obs
real(8)		:: Q_tot
real(8)		:: AA1,AA2,AA3,AA4,AA5,AA6,AA7,AA8,AA9,AA10
real(8)		:: WGP(12)
real(8)		:: parameter, pi=3.14159265359
real(8)		:: par_val(999)
real(8)		:: Delta0,sum_run_co,sum_uh,T00,Ti,uh_sum
real(8)		:: tt0		!time step in the format of YyyYMmDdHH.hh
real(8),allocatable	:: output(:,:,:)!output(5,n6,8)	==> start of period for interested	&
!									spatial maps: output(5,n6,k) --► k=1 to 4 and for	&
!									ending time: output(5,n6,k) --► k=5 to 8
real(8),allocatable :: tt(:,:,:)		!tt(5,n6,2)
real(8),allocatable :: P(:,:)		!P(np,0:Nr),pET(ne,0:Nr),T(ntt,0:Nr)
real(8),allocatable :: pET(:,:)
real(8),allocatable :: T(:,:)
real(8),allocatable :: elevation(:,:)	!cell elevation
real(8),allocatable :: eleva_t(:)		!eleva_t(ntt)	elevation of temperature stations
real(8),allocatable :: eleva_p(:)		!eleva_p(np) 	elevation of precipitation and pET stations
real(8),allocatable :: eleva_e(:)		!eleva_e(ne)
real(8),allocatable :: runoff_co(:,:)		!runoff_co(nRows,nCols)
real(8),allocatable :: Runoff_Co1D(:)		!Runoff_Co1D(nCols)
real(8),allocatable :: slope(:,:)
real(8),allocatable :: conductivity(:,:)
real(8),allocatable :: Porosity(:,:)
real(8),allocatable :: FieldCapacity(:,:)
real(8),allocatable :: poreindex(:,:)
real(8),allocatable :: wilting(:,:)
real(8),allocatable :: residual(:,:)
real(8),allocatable :: Interception_max(:,:)
real(8),allocatable :: Interception_min(:,:)
real(8),allocatable :: depression(:,:)
real(8),allocatable :: rootdepth(:,:)
real(8),allocatable :: Interception_Storage(:,:)
real(8),allocatable :: Depression_Storage(:,:)
real(8),allocatable :: UH(:,:)			!UH(nCell,0:NU)
real(8),allocatable :: UH_River(:,:)		!UH_River(nSubs,0:NU)
real(8),allocatable :: QS_cell(:)		!(0:Nr)
real(8),allocatable :: QI_cell(:)
real(8),allocatable :: QS(:)
real(8),allocatable :: QI(:)
real(8),allocatable :: QG(:)
real(8),allocatable :: SoilMoisture(:,:)			!SoilMoisture(nRows,nCols)
real(8),allocatable :: v_EG(:)			!v_EG(nSubs)	
real(8),allocatable :: ET(:,:)			!ET(nRows,nCols)
real(8),allocatable :: Kg_sub(:)
real(8),allocatable :: Slope_sub(:)
real(8),allocatable :: Rain_h(:)
real(8),allocatable :: Interception_h(:)
real(8),allocatable :: Temp(:)
real(8),allocatable :: SM_h(:)
real(8),allocatable :: Infiltration_h(:)
real(8),allocatable :: ET_h(:)
real(8),allocatable :: Percolation_h(:)
real(8),allocatable :: RS_h(:)			!RS_h(0:Nr)
real(8),allocatable :: RI_h(:)
real(8),allocatable :: RG_h(:)
real(8),allocatable :: GT_h(:)
real(8),allocatable :: QG_s(:,:)
real(8),allocatable :: Snow(:,:)		!Snow(nRows,nCols)
real(8),allocatable :: Percolation_s(:,:)		!(0:Nr,nSubs)
real(8),allocatable :: GT_s(:,:)		!GT_s(0:Nr,nSubs)
real(8),allocatable :: QS_s(:,:)
real(8),allocatable :: QI_s(:,:)
real(8),allocatable :: pET_s(:,:)
real(8),allocatable :: ET_s(:,:)
real(8),allocatable :: Out_RS(:,:,:)	!(n1,nRows,nCols)
real(8),allocatable :: Out_RI(:,:,:)	!(n2,nRows,nCols)
real(8),allocatable :: Out_RG(:,:,:)	!(n3,nRows,nCols)
real(8),allocatable :: Out_SM(:,:,:)	!(n4,nRows,nCols)
real(8),allocatable :: Out_ET(:,:,:)	!(n5,nRows,nCols)
real(8),allocatable :: HHhh(:)	!HHhh(0:Nr)
real(8),allocatable :: WetSpaGParVal(:)	!WetSpaGParVal(n_Par)
real(8),allocatable :: k_imp_cell(:,:)	!k_imp_cell(nRows,nCols)	!impervious percentage for an urban cell
real(8),allocatable :: Runoff_Sub(:),UH_Cell(:),UH11(:),UH_SUB(:,:)
real(8),allocatable :: UH2(:,:),UH_Watershed(:),UH3(:)
real(8),allocatable :: Time_0(:),Delta1D(:)

character	:: &	! -------------► Type: Character
 CWD*512,WetSpa_WrkDir*512,Q_File*512,Help3*10,			&
 nCopy*10,WatershedName*512,Time_call*8,DATE*8,			&
 Date_Value*8,Date_call*10,Time*6,Elapsed_time*11,		&
 YyyY*4,Zone*5,SubUnit*5,CHARACTER_Year*4,Units*4,		&
 HrQr*5,character_Month*2,character_Day*2,DD*2,			&
 HH*2,MM*2,SS*2,Line*1000,Response*10,					&
 SpatialMap*24,FirstLine*1000,Karakter(0:10000)*1,		&
 Mean_Execuable*512,message*512,Target_Path*512,		&
 IUH_Execuable*512,Model1_Execuable*512,				&
 Model2_Execuable*512, Evalu_Executable*512,			&
 Thiessen_Execuable*512,Item(99)*512,InfoFile*512,		&
 Mean_SP*512,Subbasin_P*512,Subbasin_E*512,				&
 Subbasin_T*512,UH_Cell_h*512,UH_Sub_s*512,				&
 LineText*512,Notification*512,Watershed_ASCii*512,		&
 ASCii_Folder*512,ASCii_Source*512,MCalls_txt*10,		&
 Input_Folder*512,Output_Folder*512,Input_txt*512,		&
 my_IO_msg*1000,my_err_msg*1000,Help1(6)*13,			&
 Help2(6)*13,Help*13,Destination_Path*512,				&
 ModelCalls_txt*10,UH_Sub_h*512,UH_River_h*512,			&
 UH_Watershed_h*512,UH_Cell_s*512,filename*512,			&
 Line_Text*1000,par_items(999)*100,n_Par_txt*3,			&
 Program_Folder*512,ForTheCase*512,SubTitle*512,		&
 Title*512,Minute*2,Second*2,Date_call_end*10,			&
 Time_call_end*8,Help_1*100,Help_2*100,Skip*13,			&
 Line1*132,Line2*132,Line3*132,Line4*132,Line5*132,		&
 P_File*512,pET_File*512,T_File*512,DistModelCalls*512,	&
 Q_sub_File*512,Q_tot_File*512,Balance_File*512
  
  character(12),allocatable	:: WGParName(:)			! WGParName(n_Par)
  character(15),allocatable	:: YyyYMmDdHHhh(:)		! Time in format of text
  character(1)				:: name1(9)	
  character(2)				:: name2(31)	
  character(10)				:: Parameter_name(20)
  character(76)				:: Evalu_Switch,str_low,str_UP,Msg_Switch
! -------------► Type: Character: Data
  character,parameter	:: Tab=Char(9)	
 character(*),parameter	:: fmt_huge='99999999'
 data (name1(i),i=1,9) /"1","2","3","4","5","6","7","8","9"/
 data (name2(i),i=10,31) /"10","11","12","13","14","15",				&
 "16","17","18","19","20","21","22","23","24","25","26",				&
 "27","28","29","30","31"/
 data (mon(i),i=1,12) /31,28,31,30,31,30,31,31,30,31,30,31/
 data (Parameter_name(i),i=1,20) /'Ki','Kg','K_ss','K_ep','G0','g_max',	&
 'T0','K_Snow','K_rain','K_run','P_max','GWS_Exp','WGP_13','WGP_14',	&
 'WGP_15','WGP_16','WGP_17','WGP_18','WGP_19','WGP_20'/
 ! -------------► Type: Logical
 logical 	:: exist,IsThere,SimInfo_exist,Evalu_exist, Q_exist,		&
 Mean_IsThere,ThiessenP_IsThere,ThiessenE_IsThere,IUHcell_IsThere,		&
 IUHsub_IsThere,NotifyMe,ASCii_Exist,ASCiiFolder_Exist,Input_Exist,		&
 Output_Exist,InputTXT_IsThere
 
Type Evaluation
Integer	:: Nt0,Nt1,Nt2,Nq,Nt,Nb,LP, N_Cal, N_Val ! LP longest period of time in time series, N_Cal, N_Val:Length of Cal and Val period, respectively.
Integer	:: Timesteps,EventNr,Tobs,Tsim,TimeDif,DateValue
Integer	:: Q_StartTime,WB_StartTime	! Start Time of observed discharge and water balance time series
Integer	:: Evalu_StartTime,Evalu_EndTime,T_before,T_after
Integer	:: EndHydrograph,ObsPeakTime,SimPeakTime,z,zz,zzz
Integer	:: md1,mm1,my1,mh1,md2,mm2,my2,mh2,ly1,ly2,Lm1,lm2,Ld1,Ld2,lh1,lh2
Integer	:: wm_d1,wm_m1,wm_y1,wm_h1,wm_d2,wm_m2,wm_y2,wm_h2,Ldate1,Ldate2
Integer	:: Cal_Ld1,Cal_Lm1,Cal_ly1,Cal_lh1,Cal_Ld2,Cal_lm2,Cal_ly2,Cal_lh2
Integer	:: aa,bb,cc,dd,ee,ff,gg,hh,ii
!integer,parameter:: int8=selected_int_kind(1)
!integer,parameter:: int64=selected_int_kind(8)
!integer,parameter:: integer_kinds(4)=[int8,int64]
integer(8)	:: Ldate,Ldate1_Cal,Ldate2_Cal, Ldate1_Val,Ldate2_Val	! start and end of calibration and validation periods

real(8)	:: ki_sub,kg_tot,k_ss,K_Ep,g0,g_Max,T0,g01,g_Max1
real(8)	:: K_Snow,k_rain,k_run,P_Max,P_Max1,Rainfall
real(8)	:: T_Pm1, T_Em1, T_Qmh1, T_Qm1, Qpo, Qps, PeakDif
real(8)	:: Mqs, MQc, M_Correl, RMSE_mmh, ABS_Error, MAE, RMSE,MeanObservedFlow
real(8)	:: MSE_mmh, MSE,MAX_stdev, MIN_stdev, Inter1, Inter2, Inter_value, Qpeak
real(8)	::FlowCondition(10)

INTEGER, allocatable			:: WATERSHED(:,:)
INTEGER, allocatable			:: Year(:),Month(:),Day(:)
INTEGER, allocatable			:: Year_Q(:),Month_Q(:),Day_Q(:)
INTEGER, allocatable			:: Year_Bal(:),Month_Bal(:),Day_Bal(:)
INTEGER, allocatable			:: Year_Cal_Q(:),Month_Cal_Q(:),Day_Cal_Q(:)
INTEGER, allocatable			:: Year_Val_Q(:),Month_Val_Q(:),Day_Val_Q(:)
INTEGER, allocatable			:: Year_Cal_Bal(:),Month_Cal_Bal(:),Day_Cal_Bal(:)
INTEGER, allocatable			:: Year_Val_Bal(:),Month_Val_Bal(:),Day_Val_Bal(:)
real(8), allocatable			:: Hour(:),Hour_Bal(:),Hour_Cal_Q(:),Hour_Val_Q(:),Hour_Cal_Bal(:),Hour_Val_Bal(:),Hour_Q(:)
real(8), allocatable			:: Qm(:),Qc(:),Qm_mmh(:),Qc_mmh(:)
real(8), allocatable			:: Qm_Cal(:),Qc_Cal(:),Qm_mmh_Cal(:), Qc_mmh_Cal(:)
real(8), allocatable			:: Qm_Val(:),Qc_Val(:),Qm_mmh_Val(:), Qc_mmh_Val(:)

real(8), allocatable			:: Rain(:),Pm(:),Em(:),RS(:),RI(:),RG(:),RT(:)
real(8), allocatable			:: Grounwater_Storage(:),Interc(:),SM(:),Infil(:),EC(:),Perco(:)
real(8), allocatable			:: Rain_Bal(:),Pm_Cal(:),Em_Cal(:),PET_Bal(:),Pm_Bal(:),Em_Bal(:),rs_Bal(:),ri_Bal(:),rg_Bal(:)
real(8), allocatable			:: rt_Bal(:),Grounwater_Storage_Bal(:),Interc_Bal(:),sm_Bal(:),Infil_Bal(:),EC_Bal(:),Perco_Bal(:)
real(8), allocatable			:: Rain_Cal(:),EC_Cal(:),Pm_Cal_Bal(:),Em_Cal_Bal(:),RS_Cal(:),RI_Cal(:),RG_Cal(:)
real(8), allocatable			:: RT_Cal(:),Grounwater_Storage_Cal(:),Interc_Cal(:),SM_Cal(:),Infil_Cal(:),EC_Cal_Bal(:),Perco_Cal(:)
real(8), allocatable			:: Rain_Val(:),Pm_Val(:),Em_Val(:),RS_Val(:),RI_Val(:),RG_Val(:)
real(8), allocatable			:: RT_Val(:),Grounwater_Storage_Val(:),Interc_Val(:),SM_Val(:),Infil_Val(:),EC_Val(:),Perco_Val(:)
real(8), allocatable	:: WetSpaGParVal(:)	!WetSpa Global Parameter Values 
INTEGER							:: Len_CWD,Len_WetSpa,n_Par,Len_GP_Line,Length
 character(len=255) 			:: CWD,WetSpa_WrkDir,GP_headline,Net_Line,headline
 character(len=512) 			:: MetaData_M2,Mean_Spatial_Parameters,&
Mean_aerial_Precipitation,IUH_Subbasin_h,filename
character(len=10), allocatable 	:: WGParName(:) 	!WetSpa Global Parameter names 
character*1000					:: Line
character (len=82)			 	:: help,WatershedName,zzzz,kkkk
character(8)  					:: date
character(10) 					:: time
character(5)  					:: zone,str
 character (len=512)	:: Mean_Execuable,IUH_Execuable,Model1_Execuable,&
Model2_Execuable, Evalu_Execuable,Thiessen_Execuable
 character*1		:: Karakter(0:10000)
INTEGER, DIMENSION(8) 			:: values
logical :: exist,IsThere,simperiod_exist,Switch
End Type Evaluation
!________________________________________________________________________________________________________
 
 contains!---------------------► CONTAINS
!________________________________________________________________________________________________________
!---------------► S U B R O U T I N E   Counting_Nr_P_E_T_stations
!________________________________________________________________________________________________________
subroutine Counting_Nr_P_E_T_stations(nRows,nCols,nsize,Nr,		&
									 n1,n2,n3,n4,n5,nSubs,		&
									 n_Par,nCell,WetSpa_WrkDir	)
 
 integer	nRows,nCols,nsize,Nr,n1,n2,n3,n4,n5,nSubs,n_Par,nCell
 character*512			:: WetSpa_WrkDir,Notification
 
! ---► Memory Allocation
If (.not. Allocated (Subbasin_Code)) Allocate(Subbasin_Code(nRows,nCols))
If (.not. Allocated(ThiessenP_code)) Allocate(ThiessenP_code(nRows,nCols))
If (.not. Allocated(ThiessenE_code)) Allocate(ThiessenE_code(nRows,nCols))

	! ---► counting number of subbasins, precipitation and evaporation stations 
open (1,file =trim(Watershed_ASCii),status='old')
do i=1,6
	read (1,*)
enddo
nSubs=0
nCell=0											!number of subcatchment
do i=1,nRows
	read (1,*) (Subbasin_Code(i,j),j=1,nCols)
    do j=1,nCols
		nSubs=MAX(nSubs,Subbasin_Code(i,j))
		if ((Subbasin_Code(i,j)>0)) nCell=nCell+1
    enddo
enddo
close (1)
If (NotifyMe) then 
	nSubs=1 	!---► Assuming the whole basin as a one big subbasin!
	Notification= "Assuming the whole basin as a one big subbasin!"
	Call Notify(NotifyMe,Notification)
	write(*,*)
	write(*,*)
	write(*,*)
	write(*,*) "As in SimInfo.txt, the choice for runtime notifications is set to be shown,"
	write(*,*) "the whole basin will be treated as a one big subbasin for further calculations!"
	m=19
	do i=1,m
		write(*,'(2A)', advance='no') char(13),repeat(char(219),i*4)
		Call sleep(1)
	enddo
	write(*,*) char(16)
	write(*,*)
endif
! ---► counting length of precipitation time series
open (1,file =trim(P_File),status='old')
Nr=0												!length of rainfall series	
do
	read (1,*,end=50) 
	Nr=Nr+1
enddo
50	Nr=Nr-1
close (1)

! ---► obtaining number of parameters from the file input.txt
open(10, file =trim(Input_txt),status='old',action='read')
read(10,*) 
read(10,*) Modeling_Time_Step	! the modelling time step in Hour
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
write(n_Par_txt,'(i3)')n_Par
Notification= "Number of parameters obtained from Input.txt is: "//char(16)//trim(n_Par_txt)//char(17)
Call Notify(NotifyMe,Notification)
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
! ---► Memory Allocation
If (.not. Allocated (Spatial_outputs)) Allocate(Spatial_outputs(5)) 	! ---► Memory Allocation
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

n1=Spatial_outputs(1)+1		! Spatial outputs for Surface runoff
n2=Spatial_outputs(2)+1		! Spatial outputs for Interflow
n3=Spatial_outputs(3)+1		! Spatial outputs for Groundwater-recharge
n4=Spatial_outputs(4)+1		! Spatial outputs for Soil moisture
n5=Spatial_outputs(5)+1		! Spatial outputs for Evapotranspiration

 RETURN
 END Subroutine
!========================================================================!!========================================================================!
!========================================================================!!========================================================================!
!========================================================================!!========================================================================!
!------------------------------------------------------------------------------------
!------------------------- S U B R O U T I N E   F U L L  M O D E L -----------------
!___________________________________________________________________________________
 SUBROUTINE WetSpa_Distributed_Model(nRows,nCols,nsize,nr,	&!						|
								n1,n2,n3,n4,n5,n6,nSubs,NU,	&!						|
								n_Par,nCell,WetSpa_WrkDir,	&!						|
								NotifyMe,WatershedName,		&!						|
								ModelCalls_nr				)!						|
!___________________________________________________________________________________|
 integer nRows,nCols,nsize,Nr,n1,n2,n3,n4,n5,n6,nSubs,NU,	&!
 n_Par,nCell,L,ModelCalls_nr
 character WetSpa_WrkDir*512,WatershedName*512,Err_report*512
 Logical	NotifyMe
! \\ =========== Fully Distributed Model on Grid Scale =========== //
!========================================================================!
! ---► Memory Allocation
 If (.not. Allocated (Cell_sub)) 			Allocate(Cell_sub(nSubs))
 If (.not. Allocated (Slope_sub)) 			Allocate(Slope_sub(nSubs))
 If (.not. Allocated (WGParName)) 			Allocate(WGParName(n_Par))
 If (.not. Allocated (WetSpaGParVal)) 		Allocate(WetSpaGParVal(n_Par))

!------------------------------------------------------------------------------------
If(NotifyMe) then	! -------► Reporting  N O T I F I C A T I O N S!
	write(MCalls_txt,'(I4.4)') ModelCalls_nr
	Destination_Path=trim(Output_Folder)//'PESTruns'
	inquire (file =trim(Destination_Path),exist=IsThere)
	If (.not. IsThere) Call Execute_Command_Line('MD '//trim(Destination_Path))
	Destination_Path=trim(Destination_Path)//trim(WatershedName)
	inquire (file =trim(Destination_Path),exist=IsThere)
	If (.not. IsThere) Call Execute_Command_Line('MD '//trim(Destination_Path))
	Err_report=trim(Destination_Path)//'\Err_report_'//trim(MCalls_txt)//'.txt'
	open (Perco_file, file =trim(Err_report))	
	
	Notification= "If error occurs, see the file below for details:"
	Call Notify(NotifyMe,Notification)
	write (*,'(A)') trim(Err_report)
	write (*,*)
	write (Perco_file,*)
	Title="WetSpa Model simulation errors, can occur when the parameter values go beyound their feasible range."
	write (Perco_file,'(A)') trim(Title)
	write (Perco_file,*)
	write (Perco_file,*)
	write(Perco_file,'(A, F7.2)') "> Modeling time step (hr): ",Modeling_Time_Step
	write (Perco_file,*)
	write(Perco_file,'(A)') "> Global Model Parameter Values"
	Do i=1,n_Par
		write(Perco_file,'(A, F12.6)') WGParName(i)//Tab//Tab,WetSpaGParVal(i)
	enddo 
	write (Perco_file,'(A)') repeat("_", len_trim(Title))
	write (Perco_file,*) "Report:"
endif 
!------------------------------------------------------------------------------------
!----------------------------------- Initialization ----------------------------------
Notification= "Initializing the distributed model..."
Call Notify(NotifyMe,Notification)

Slope_tot=0.0
k_imp=0.0
cap_i=0.0
v_run=0.0

! ===> area of a grid cell 
area=REAL(nsize*nsize)
Do i=1, nSubs
	Cell_sub(i)=0
	Slope_sub(i)=0.0
enddo

! write(string, fmt) number
write(nCopy,'(i10)') nQ_sub	! Converting number of specific sub-catchments to a character string, nCopy!

! input global parameters 
open (1, file = trim(Input_txt), status='old')
read (1,*)
read (1,*)  Modeling_Time_Step						! Modelling time step
read (1,*) (WGParName(i),i=1,n_Par)
read (1,*) (WetSpaGParVal(j),j=1,n_Par)
read (1,*) Help,nQ_sub
If (.not. Allocated (Nr_Intereseted_sub)) 			Allocate(Nr_Intereseted_sub(nQ_sub))		! ---► Memory Allocation
If (.not. Allocated (Spatial_outputs)) 	Allocate(Spatial_outputs(5)) 	! ---► Memory Allocation
if (nQ_sub>0) then
	read (1,*) (Nr_Intereseted_sub(i),i=1,nQ_sub)
else
	read (1,*)
endif
! ===>	input the date and hours for spatial output
do i=1,5
	read (1,*) 
	read (1,*) Spatial_outputs(i)
	if (Spatial_outputs(i)>0) then
		If (.not. Allocated (output)) 	Allocate(output(5,n6,8))! ---► Memory Allocation
		If (.not. Allocated (tt)) 		Allocate(tt(5,n6,8)) 	! ---► Memory Allocation
		do j=1,Spatial_outputs(i)
			read (1,*) (output(i,j,k),k=1,8)
			tt(i,j,1)=	output(i,j,1)*1000000+	&
						output(i,j,2)*10000+	&
						output(i,j,3)*100+		&
						output(i,j,4)
			tt(i,j,2)=	output(i,j,5)*1000000+	&
						output(i,j,6)*10000+	&
						output(i,j,7)*100+		&
						output(i,j,8)
		enddo
	endif
	read (1,*) 
	If (Allocated (output)) 	Deallocate(output)	! ---► Memory Allocation
	If (Allocated (tt)) 		Deallocate(tt) 		! ---► Memory Allocation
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
		G0=WetSpaGParVal(5)
	case (6)
		Ki=WetSpaGParVal(1)
		Kg=WetSpaGParVal(2)
		K_ss=WetSpaGParVal(3)
		K_ep=WetSpaGParVal(4)
		G0=WetSpaGParVal(5)
		g_max=WetSpaGParVal(6)
	case (7)
		Ki=WetSpaGParVal(1)
		Kg=WetSpaGParVal(2)
		K_ss=WetSpaGParVal(3)
		K_ep=WetSpaGParVal(4)
		G0=WetSpaGParVal(5)
		g_max=WetSpaGParVal(6)
		T0=WetSpaGParVal(7)
	case (8)
		Ki=WetSpaGParVal(1)
		Kg=WetSpaGParVal(2)
		K_ss=WetSpaGParVal(3)
		K_ep=WetSpaGParVal(4)
		G0=WetSpaGParVal(5)
		g_max=WetSpaGParVal(6)
		T0=WetSpaGParVal(7)
		K_Snow=WetSpaGParVal(8)
	case (9)
		Ki=WetSpaGParVal(1)
		Kg=WetSpaGParVal(2)
		K_ss=WetSpaGParVal(3)
		K_ep=WetSpaGParVal(4)
		G0=WetSpaGParVal(5)
		g_max=WetSpaGParVal(6)
		T0=WetSpaGParVal(7)
		K_Snow=WetSpaGParVal(8)
		K_rain=WetSpaGParVal(9)
	case (10)
		Ki=WetSpaGParVal(1)
		Kg=WetSpaGParVal(2)
		K_ss=WetSpaGParVal(3)
		K_ep=WetSpaGParVal(4)
		G0=WetSpaGParVal(5)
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
		G0=WetSpaGParVal(5)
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
		G0=WetSpaGParVal(5)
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
		G0=WetSpaGParVal(5)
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
open (10,file=	trim(ASCii_Folder)//'runoff_co.asc',	status="old",action="read")
open (20,file=	trim(ASCii_Folder)//'FieldCap.asc',		status="old",action="read")
open (30,file=	trim(ASCii_Folder)//'Porosity.asc',		status="old",action="read")
open (40,file=	trim(ASCii_Folder)//'conductivity.asc',	status="old",action="read")
open (50,file=	trim(ASCii_Folder)//'poreindex.asc',	status="old",action="read")
open (60,file=	trim(ASCii_Folder)//'depression.asc',	status="old",action="read")
open (70,file=	trim(ASCii_Folder)//'Interc_max.asc',	status="old",action="read")
open (80,file=	trim(ASCii_Folder)//'Interc_min.asc',	status="old",action="read")
open (90,file=	trim(ASCii_Folder)//'residual.asc',		status="old",action="read")
open (100,file=	trim(ASCii_Folder)//'rootdepth.asc',	status="old",action="read")
open (110,file=	trim(ASCii_Folder)//'slope.asc',		status="old",action="read")
open (120,file=	trim(ASCii_Folder)//'wiltingpoint.asc',	status="old",action="read")
open (130,file=	trim(ASCii_Folder)//'thiessen_p.asc',	status="old",action="read")
open (140,file=	trim(ASCii_Folder)//'thiessen_e.asc',	status="old",action="read")
open (150,file=	trim(ASCii_Folder)//'watershed.asc',	status="old",action="read")
open (160,file=	trim(ASCii_Folder)//'elevation.asc',	status="old",action="read")
If (K_Snow>=0.0) open (170,file=trim(ASCii_Folder)//'thiessen_t.asc',status="old",action="read")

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
Notification= "ASCII files info:"
Call Notify(NotifyMe,Notification)
write (*,'(10x,a,i6)') "Number of columns:", nCols
write (*,'(10x,a,i6)') "Number of rows:", nRows
write (*,'(10x,a,i6)') "Number of grid cells within the catchment:", nCell
write (*,*) 	
write (*,*)
If(NotifyMe) then	! -------► Reporting
	write (Perco_file,*)
	write (Perco_file,'(A)') "> ASCII files info "
	write (Perco_file,'(3a,i6)') Tab,Tab,"Number of columns:", nCols
	write (Perco_file,'(3a,i6)') Tab,Tab,"Number of rows:", nRows
	write (Perco_file,'(3a,i6)') Tab,Tab,"Number of grid cells within the catchment:", nCell
endif
TimeJump = int(real(nRows)/17.0)
mmm=TimeJump +0  	! start row to announce model run time on screen
chunks=0
do m=1,nRows
	if (m>mmm) then
		mmm=mmm+TimeJump
		chunks=chunks+1
	endif
enddo
! ---► Allocating memory to load spatial maps!
If (.not. Allocated (runoff_co)) 	Allocate(runoff_co(nRows,nCols)) 			
If (.not. Allocated (FieldCapacity)) 	Allocate(FieldCapacity(nRows,nCols)) 			
If (.not. Allocated (Porosity)) 	Allocate(Porosity(nRows,nCols)) 			
If (.not. Allocated (conductivity)) Allocate(conductivity(nRows,nCols)) 			
If (.not. Allocated (poreindex)) 	Allocate(poreindex(nRows,nCols)) 			
If (.not. Allocated (depression)) 	Allocate(depression(nRows,nCols)) 			
If (.not. Allocated (Interception_max)) 	Allocate(Interception_max(nRows,nCols)) 			
If (.not. Allocated (Interception_min)) 	Allocate(Interception_min(nRows,nCols)) 			
If (.not. Allocated (residual)) 	Allocate(residual(nRows,nCols)) 			
If (.not. Allocated (rootdepth)) 	Allocate(rootdepth(nRows,nCols)) 			
If (.not. Allocated (slope)) 		Allocate(slope(nRows,nCols)) 			
If (.not. Allocated (wilting)) 		Allocate(wilting(nRows,nCols)) 			
If (.not. Allocated (ThiessenP_code)) 	Allocate(ThiessenP_code(nRows,nCols)) 			
If (.not. Allocated (ThiessenE_code)) 	Allocate(ThiessenE_code(nRows,nCols)) 			
If (.not. Allocated (Watershed)) 	Allocate(Watershed(nRows,nCols)) 			
If (.not. Allocated (elevation)) 	Allocate(elevation(nRows,nCols)) 			
If (.not. Allocated (k_imp_cell)) 	Allocate(k_imp_cell(nRows,nCols)) 			
If (K_Snow>=0.0 .and. .not. Allocated (ThiessenT_code)) 	Allocate(ThiessenT_code(nRows,nCols)) 			

Notification= "Spatial parameters (ASCII files) are being loaded!"
Call Notify(NotifyMe,Notification)
mmm=TimeJump +0  	! start row to announce model run time on screen
write (*,'(10x,a)') "% Progress      Nr of Rows        Loaded map"
write (*,'(10x,a)') Repeat(char(219), 55)
Nr_PS=0		!number of rainfall stations										
Nr_ES=0		!number of evaporation stations
Nr_TS=0		!number of temperature stations									
runtime=0
do i=1,nRows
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
		If (mmm>nRows) mmm=nRows
	endif
	read (10,*) (runoff_co(i,j),j=1,nCols)
	read (20,*) (FieldCapacity(i,j),j=1,nCols)
	read (30,*) (Porosity(i,j),j=1,nCols)
	read (40,*) (conductivity(i,j),j=1,nCols)
	read (50,*) (poreindex(i,j),j=1,nCols)
	read (60,*) (depression(i,j),j=1,nCols)
	read (70,*) (Interception_max(i,j),j=1,nCols)
	read (80,*) (Interception_min(i,j),j=1,nCols)
	read (90,*) (residual(i,j),j=1,nCols)
	read (100,*) (rootdepth(i,j),j=1,nCols)
	read (110,*) (slope(i,j),j=1,nCols)
	read (120,*) (wilting(i,j),j=1,nCols)
	read (130,*) (ThiessenP_code(i,j),j=1,nCols)
	read (140,*) (ThiessenE_code(i,j),j=1,nCols)
	read (150,*) (Watershed(i,j),j=1,nCols)
	read (160,*) (elevation(i,j),j=1,nCols)
	If (K_Snow>=0.0) read (170,*) (ThiessenT_code(i,j),j=1,nCols)
	 do j=1,nCols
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
		if (Watershed(i,j)>0 .and. rootdepth(i,j)>0 .and.runoff_co(i,j)>0) then
			FieldCapacity(i,j)=FieldCapacity(i,j)*rootdepth(i,j)*1000.0
!------------------------------------------------------------------------------------
			if(NotifyMe) then	! -------► Reporting  N O T I F I C A T I O N S!
				Watershed(i,j)=1 
			endif
!------------------------------------------------------------------------------------
			Porosity(i,j)=Porosity(i,j)*rootdepth(i,j)*1000.0
			wilting(i,j)=wilting(i,j)*rootdepth(i,j)*1000.0
			residual(i,j)=residual(i,j)*rootdepth(i,j)*1000.0
			conductivity(i,j)=conductivity(i,j)*Modeling_Time_Step
			slope(i,j)=slope(i,j)/100.0
			Slope_tot=Slope_tot+slope(i,j)
			Slope_sub(Watershed(i,j))=Slope_sub(Watershed(i,j))+slope(i,j)
			Cell_sub(Watershed(i,j))=Cell_sub(Watershed(i,j))+1			!subwatershed cell account
			Nr_PS=MAX(Nr_PS,ThiessenP_code(i,j))
			Nr_ES=MAX(Nr_ES,ThiessenE_code(i,j))
			If (K_Snow>=0.0) Nr_TS=MAX(Nr_TS,ThiessenT_code(i,j))
		endif
	enddo
enddo
do i=10,160,10
	close (i)
enddo
if (K_Snow>=0.0) then
	close (170)
endif
write (*,'(10x,a)') Repeat(char(219), 55)
write (*,*)
write (*,*)
write (*,'(1x,2a)') Char(219), " Step 2. calculating outflow at basin outlet on grid scale..."
write (*,*)
write (*,*)
write (*,*)
Slope_tot=Slope_tot/nCell

! ---► Allocating memory to load IUH hydrographs
If (.not. Allocated (UH_min)) 	Allocate(UH_min(nCell)) 			
If (.not. Allocated (UH_max)) 	Allocate(UH_max(nCell)) 			
If (.not. Allocated (UH)) 		Allocate(UH(nCell,0:NU)) 			
If (.not. Allocated (UHR_min)) 	Allocate(UHR_min(nSubs)) 			
If (.not. Allocated (UHR_max)) 	Allocate(UHR_max(nSubs)) 			
If (.not. Allocated (UH_River)) Allocate(UH_River(nSubs,0:NU)) 			
Notification= "Instantaneous unit hydrographs are being loaded!"
Call Notify(NotifyMe,Notification)
if (lchoice==1) then
	open (3, file =trim(UH_cell_h),status='old')
else
	open (3, file =trim(UH_cell_s),status='old')
endif
do i=1,nCell
	read (3,*) UH_min(i),UH_max(i),(UH(i,j),j=UH_min(i),UH_max(i))
enddo
 close (3)
open (4, file =trim(UH_River_h),status='old')
do i=1,nSubs
	read (4,*) UHR_min(i),UHR_max(i),(UH_River(i,j),j=UHR_min(i),UHR_max(i))		! =====> Corrected by Ali July 2018		(Do j=1,nSubs to Do i=1,nSubs)
enddo
 close (4)
! ---► Allocating memory to load meteorological data
If (.not. Allocated (Year)) 		Allocate(Year(0:Nr)) 			
If (.not. Allocated (Month)) 		Allocate(Month(0:Nr)) 			
If (.not. Allocated (Day)) 			Allocate(Day(0:Nr)) 			
If (.not. Allocated (ND)) 			Allocate(ND(0:Nr)) 			
If (.not. Allocated (HHhh)) 		Allocate(HHhh(0:Nr)) 			
If (.not. Allocated (YyyYMmDdHHhh))	Allocate(YyyYMmDdHHhh(0:Nr)) 			
If (.not. Allocated (P)) 			Allocate(P(Nr_PS,0:Nr)) 			
If (.not. Allocated (pET)) 			Allocate(pET(Nr_ES,0:Nr)) 	
If (K_Snow>=0.0 .and. .not. Allocated (T)) 	Allocate(T(Nr_TS,0:Nr)) 			
Notification= "Meteorological data are being loaded!"
Call Notify(NotifyMe,Notification)
open (1,file =trim(P_File),status='old')
open (2,file =trim(pET_File),status='old')
read (1,*) 
read (2,*)
if (K_Snow >= 0.0) then
	open (3,file =trim(T_File),status='old')
	read (3,*)
endif
Year(0)=1900
Month(0)=1
Day(0)=1
HHhh(0)=0
YyyYMmDdHHhh(0)="1900.01.01.0000"
nd(0)=0
Do j=1,Nr_PS
	P(j,0)=0.0 ! of time step 0
enddo
Do j=1,Nr_ES
	pET(j,0)=0.0 ! of time step 0
enddo
if (K_Snow>=0.0) then
	Do j=1,Nr_TS
		T(j,0)=0.0 ! of time step 0
	enddo
endif
do i=1,Nr
	read (1,*) Year(i),Month(i),Day(i),HHhh(i),(P(j,i),j=1,Nr_PS)
	read (2,*) Help,Help,Help,Help,(pET(j,i),j=1,Nr_ES)
	if (K_Snow>=0.0) then
		read (3,*) Help,Help,Help,Help,(T(j,i), j=1,Nr_TS)
	endif
	write(YyyY,'(i4.4)') Year(i)
	write(MM,'(i2.2)') Month(i)
	write(DD,'(i2.2)') Day(i)
	write(HrQr,'(i4.4)') int(HHhh(i)*100)
	YyyYMmDdHHhh(i)=YyyY//'.'//MM//'.'//DD//'.'//HrQr
!		calculate the date of the Year
	if (i>1 .and. Year(i)==Year(i-1)) then
		GOTO 110
	endif
	nxx=1900
	do ny=1900,Year(i)
		if (ny==nxx+4) then
			nxx=ny
		endif
	enddo
	if (Year(i)==nxx) then								!test the date in February
		mon(2)=29
	endif
110			nd(i)=0
	if (Month(i)==1) then
		nd(i)=Day(i)
	else
		do j=1,Month(i)-1
			nd(i)=nd(i)+mon(j)
		enddo
		nd(i)=nd(i)+Day(i)
	endif
enddo
close (1)
close (2)
close (3)

! ---► Allocating memory to calculate hydrological processes
Notification= "Hydrological processes are being calculated!"
 Call Notify(NotifyMe,Notification)
If (.not. Allocated (Interception_Storage)) 	Allocate(Interception_Storage(nRows,nCols)) 			
If (.not. Allocated (Depression_Storage)) 		Allocate(Depression_Storage(nRows,nCols)) 			
If (.not. Allocated (SoilMoisture)) 			Allocate(SoilMoisture(nRows,nCols)) 			
If (.not. Allocated (Porosity)) 				Allocate(Porosity(nRows,nCols)) 			
If (.not. Allocated (FieldCapacity)) 			Allocate(FieldCapacity(nRows,nCols)) 			
If (.not. Allocated (Snow)) 					Allocate(Snow(nRows,nCols)) 			
If (.not. Allocated (Out_RS)) 					Allocate(Out_RS(n1,nRows,nCols)) 			
If (.not. Allocated (Out_RI)) 					Allocate(Out_RI(n2,nRows,nCols)) 			
If (.not. Allocated (Out_RG)) 					Allocate(Out_RG(n3,nRows,nCols)) 			
If (.not. Allocated (Out_SM)) 					Allocate(Out_SM(n4,nRows,nCols)) 			
If (.not. Allocated (Out_ET)) 					Allocate(Out_ET(n5,nRows,nCols)) 			
If (.not. Allocated (tt)) 						Allocate(tt(5,n6,8)) 
If (.not. Allocated (Spatial_outputs)) 			Allocate(Spatial_outputs(5)) 
If (.not. Allocated (Rain_h)) 					Allocate(Rain_h(0:Nr)) 			
If (.not. Allocated (Temp)) 					Allocate(Temp(0:Nr)) 			
If (.not. Allocated (Interception_h)) 			Allocate(Interception_h(0:Nr)) 			
If (.not. Allocated (Infiltration_h)) 			Allocate(Infiltration_h(0:Nr)) 			
If (.not. Allocated (ET_h)) 					Allocate(ET_h(0:Nr)) 			
If (.not. Allocated (Percolation_h)) 			Allocate(Percolation_h(0:Nr)) 			
If (.not. Allocated (RS_h)) 					Allocate(RS_h(0:Nr)) 			
If (.not. Allocated (RI_h)) 					Allocate(RI_h(0:Nr)) 			
If (.not. Allocated (RG_h)) 					Allocate(RG_h(0:Nr)) 			
If (.not. Allocated (GT_h)) 					Allocate(GT_h(0:Nr)) 			
If (.not. Allocated (QS)) 						Allocate(QS(0:Nr)) 			
If (.not. Allocated (QI)) 						Allocate(QI(0:Nr)) 			
If (.not. Allocated (QG)) 						Allocate(QG(0:Nr)) 			
If (.not. Allocated (SM_h)) 					Allocate(SM_h(0:Nr)) 			
If (.not. Allocated (Percolation_s)) 			Allocate(Percolation_s(0:Nr,nSubs)) 			
If (.not. Allocated (pET_s)) 					Allocate(pET_s(0:Nr,nSubs)) 			
If (.not. Allocated (ET_s)) 					Allocate(ET_s(0:Nr,nSubs)) 			
If (.not. Allocated (QS_s)) 					Allocate(QS_s(0:Nr,nSubs)) 			
If (.not. Allocated (QI_s)) 					Allocate(QI_s(0:Nr,nSubs)) 			
If (.not. Allocated (QG_s)) 					Allocate(QG_s(0:Nr,nSubs)) 			
If (.not. Allocated (GT_s)) 					Allocate(GT_s(0:Nr,nSubs)) 			
If (.not. Allocated (Slope_sub)) 				Allocate(Slope_sub(nSubs)) 			
If (.not. Allocated (Kg_sub)) 					Allocate(Kg_sub(nSubs)) 			
If (.not. Allocated (Cell_sub)) 				Allocate(Cell_sub(nSubs)) 			
If (.not. Allocated (v_EG)) 					Allocate(v_EG(nSubs)) 			
If (.not. Allocated (NSM)) 						Allocate(NSM(n4)) 			
If (.not. Allocated (QS_cell)) 					Allocate(QS_cell(0:Nr)) 			
If (.not. Allocated (QI_cell)) 					Allocate(QI_cell(0:Nr)) 			
If (.not. Allocated (Interception_min)) 		Allocate(Interception_min(nRows,nCols)) 			
If (.not. Allocated (Interception_max)) 		Allocate(Interception_max(nRows,nCols)) 			
If (.not. Allocated (ET)) 						Allocate(ET(nRows,nCols)) 			

!   ------------------► model simulation ◄--------------------
do i=1,nRows
	do j=1,nCols
		Interception_Storage(i,j)=0.0	 	!initial interception storage
		Depression_Storage(i,j)=0.0			!initial depression storage
		if (n1>0) then
			do k=1,n1
				Out_RS(k,i,j)=0.0
			enddo
		endif
		if (n2>0) then
			do k=1,n2
				Out_RI(k,i,j)=0.0
			enddo
		endif
		if (n3>0) then
			do k=1,n3
				Out_RG(k,i,j)=0.0
			enddo
		endif
		if (n4>0) then
			do k=1,n4
				Out_SM(k,i,j)=0.0
			enddo
		endif
		if (n5>0) then
			do k=1,n5
				Out_ET(k,i,j)=0.0
			enddo
		endif
	enddo
enddo

if (k_ss<0.0) then
	open (16,file =trim(ASCii_Folder)//'moisture.asc',status='old')
    do j=1,6
	read (16,*) Help1(j), Help2(j)
    enddo
	do i=1,nRows
		read (16,*) (SoilMoisture(i,j),j=1,nCols)
		do j=1,nCols
			if (Porosity(i,j)>0.0 .and. SoilMoisture(i,j)>0.0) then
				SoilMoisture(i,j)=SoilMoisture(i,j)*Porosity(i,j)		!initial soil moisture
			else
				SoilMoisture(i,j)=-999.0
			endif
		enddo
	enddo
	close (16)
else
	do i=1,nRows
		do j=1,nCols
			if (FieldCapacity(i,j)>0.0) then
				SoilMoisture(i,j)=max(0.0,FieldCapacity(i,j)*k_ss)		!initial soil moisture
			else
				SoilMoisture(i,j)=-999.0
		endif
		enddo
	enddo
endif

do i=0,Nr
	Rain_h(i)=0.0
	Temp(i)=0.0
	Interception_h(i)=0.0
	Infiltration_h(i)=0.0
	ET_h(i)=0.0 
	Percolation_h(i)=0.0
	RS_h(i)=0.0
	RI_h(i)=0.0
	RG_h(i)=0.0
	GT_h(i)=0.0
	QS(i)=0.0
	QI(i)=0.0
	QG(i)=0.0
	SM_h(i)=0.0
	do j=1,nSubs
		Percolation_s(i,j)=0.0
		pET_s(i,j)=0.0
		ET_s(i,j)=0.0
		QS_s(i,j)=0.0
		QI_s(i,j)=0.0
		QG_s(i,j)=0.0
	enddo
enddo
do k=1,nSubs
	Slope_sub(k)=Slope_sub(k)/Cell_sub(k)
	Kg_sub(k)=Kg*Slope_sub(k)/Slope_tot	! base-flow recession coefficient
	v_EG(k)=0.0
	GT_s(0,k)=G0
enddo
If(NotifyMe) then	! -------► Reporting
	write (Perco_file,*)
	write (Perco_file,'(A,f8.6,A)') "> Basin's mean slope is ", Slope_tot," (m/m)"
	write (Perco_file,*)
	write (Perco_file,'(A)') Repeat('_',100)
	write(Perco_file, *) "nRows	","nCols	","timestep		YyyYMmDdHHhh(i)		v_perco"
endif

do i=1,n4
	NSM(i)=0
enddo
do m=1,nRows
	do n=1,nCols
		if (Month(1)==11) then
			Snow(m,n)=15.0
		else if (Month(1)==12) then
			Snow(m,n)=25.0
		else if (Month(1)==1) then
			Snow(m,n)=35.0
		else if (Month(1)==2) then
			Snow(m,n)=45.0
		else
			Snow(m,n)=0.0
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
write (*,'(11x,a)')     "% Accomplished!      nRows         Cell#            Elapsed-time"
write (*,'(10x,a,6x,a)') Repeat(char(219), 45),"( Dd:Hh:Mm:Ss )"
Temp1=0.0 
Temp2=0.0 
do m=1,nRows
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
	DO n=1,nCols
		if 	(Watershed(m,n)<0 			.or.&
			runoff_co(m,n)<0.0 			.or.&
			ThiessenP_code(m,n)<0.0 	.or.&
			slope(m,n)<0.0 				.or.&
			Porosity(m,n)<0.0			.or.&
			rootdepth(m,n)<0.0			.or.&
			conductivity(m,n)<0.0 		.or.&
			residual(m,n)<0.0 			.or.&
			poreindex(m,n)<0.0 				&
			) 						  GOTO 200
		nunit=nunit+1				!cell unit
		do j=0,Nr
			QS_cell(j)=0.0
			QI_cell(j)=0.0
		enddo
		do i=0,Nr
			tt0=Year(i)*1000000+Month(i)*10000+Day(i)*100+HHhh(i)
!			Precipitation and pET for each grid cell
			v_rain=P(ThiessenP_code(m,n),i)
			If( v_rain<0.0) then
				Print*,"Error: There is negative value(s) in rainfall time series! Line:",i+1
				Print*," This is a continuous modelling, hence there can be neither missing values nor gaps in the rain series."
				Print*," First, construct the missing values, then run the model again!"
				Stop
			endif
			v_pet=pET(ThiessenE_code(m,n),i)*k_ep
!			snowmelt
			if (K_Snow>=0.0) then
				t_cell=T(ThiessenT_code(m,n),i)
				if (t_cell<=T0) then
					v_sm=0.0
					Snow(m,n)=Snow(m,n)+v_rain		
					v_ei=0.0
					v_interc=0.0
					Interception_Storage(m,n)=0.0		
					v_netp=0.0
					v_rs=0.0
					v_infil=0.0
					v_ed=0.0
					v_depre=0.0
					Depression_Storage(m,n)=0.0	
					v_es=0.0
					v_ri=0.0
					v_perco=0.0
					goto 180
				else if (Snow(m,n)>0.0) then
					v_sm=K_Snow*(t_cell-T0)*Modeling_Time_Step/24.0+k_rain*v_rain*(t_cell-T0)*Modeling_Time_Step/24.0
					v_sm=min(v_sm,Snow(m,n))
					Snow(m,n)=Snow(m,n)-v_sm
					Snow(m,n)=max(0.0,Snow(m,n))
				endif
			else
				v_sm=0.0
			endif
	!       interception
			if (v_rain>0.0 .or. Interception_Storage(m,n)>0.0) then
				Help0=(1.0+sin(2.0*pi*(nd(i)-87.0)/365.0))**1.35
				cap_i=Interception_min(m,n)+(Interception_max(m,n)-Interception_min(m,n))*Help0/2.55
				if (v_pet<Interception_Storage(m,n)) then
					v_ei=v_pet				!evaporation from interception storage						
				else
					v_ei=Interception_Storage(m,n)
				endif
				if (v_rain<=(cap_i-Interception_Storage(m,n))) then
					v_interc=v_rain				!interception
				else
					v_interc=cap_i-Interception_Storage(m,n)
				endif
				Interception_Storage(m,n)=Interception_Storage(m,n)+v_interc-v_ei	!interception storage
				v_netp=v_rain-v_interc				!net rainfall to the ground
			else
				v_ei=0.0
				v_interc=0.0
				Interception_Storage(m,n)=0.0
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
				else if (Interception_max(m,n)<0.01) then		! for urban and built-up area or Snow and icy cover or water bodies
					v_run=k_imp_cell(m,n)+(runoff_co(m,n)-k_imp_cell(m,n))*&
					(SoilMoisture(m,n)/Porosity(m,n))**cp    
					v_run=max(0.0,v_run)
				else 	
					v_run=runoff_co(m,n)*(SoilMoisture(m,n)/Porosity(m,n))**cp
					v_run=max(0.0,v_run)
				endif   
				v_rs=v_netp*v_run				!rainfall excess
				v_infil=v_netp*(1.0-v_run)			!infiltration
				if (SoilMoisture(m,n)>0.9*Porosity(m,n)) then		!for saturation overland flow
					v_rs=v_netp
					v_infil=0.0
				endif
			else
				v_rs=0.0
				v_infil=0.0
			endif
	!   depression and overland flow
			if (v_rs>0.0 .and. depression(m,n)>0.0) then
				if ((v_pet-v_ei)<Depression_Storage(m,n)) then
					v_ed=v_pet-v_ei			!evaporation from depression storage
				else
					v_ed=Depression_Storage(m,n)
				endif
				s_dep1=Depression_Storage(m,n)
				v_crain=v_rs-depression(m,n)*LOG(1.0-Depression_Storage(m,n)/depression(m,n))
				v_depre=v_rs*EXP(0.0-v_crain/depression(m,n))	!depression
				Depression_Storage(m,n)=max(0.0,Depression_Storage(m,n)+v_depre-v_ed)	!depression storage
				if (Depression_Storage(m,n)>=depression(m,n)) then
					v_depre=depression(m,n)-s_dep1
					Depression_Storage(m,n)=depression(m,n)
				endif
				v_rs=max(0.0,v_rs-v_depre)				!overland flow
			else if (Depression_Storage(m,n)>0.0) then
				if ((v_pet-v_ei)<Depression_Storage(m,n)) then
					v_ed=v_pet-v_ei
				else
					v_ed=Depression_Storage(m,n)
				endif
				v_run=runoff_co(m,n)*SoilMoisture(m,n)/Porosity(m,n)		       
				v_infil=max(0.0,(Depression_Storage(m,n)-v_ed)*(1-v_run))	!infiltration
				v_depre=0.0
				Depression_Storage(m,n)=Depression_Storage(m,n)-v_ed-v_infil
				v_rs=0.0
			else
				v_ed=0.0
				v_depre=0.0
				Depression_Storage(m,n)=0.0
				v_rs=0.0
			endif
!			evapo+transpiration from soil
			if (SoilMoisture(m,n)>residual(m,n)) then
				if (SoilMoisture(m,n)<FieldCapacity(m,n)) then
					v_es=(v_pet-v_ei-v_ed)*((SoilMoisture(m,n)-wilting(m,n))/(FieldCapacity(m,n)-wilting(m,n)))
				else
					v_es=max(0.0,v_pet-v_ei-v_ed)
				endif
			else
				v_es=0.0
			endif
			if (Interception_max(m,n)<0.01) then
				v_es=v_es*0.3	!for urban areas				
			endif
			!			groundwater recharge and interflow
			AA1=Temp1
			Temp1=Porosity(m,n)-v_es-residual(m,n)
			call If_isNAN (Temp1,"Temp1=Porosity(m,n)-v_es-residual(m,n)",m,n,i,AA1)
			if ((SoilMoisture(m,n)-v_es)>FieldCapacity(m,n)) then	!percolation
				AA1=v_perco
				v_perco=conductivity(m,n)*((SoilMoisture(m,n)-v_es-residual(m,n))/Temp1)**poreindex(m,n)	! Percolation out of root zone over the time interval (mm)
				! ---► Reporting to Perco_file
				call If_isNAN (v_perco,"percolation out of root zone",m,n,i,AA1)
			else
				v_perco=0.0
			endif
			AA1=Temp2
			Temp2=SoilMoisture(m,n)-v_es-v_perco-residual(m,n)
			call If_isNAN (Temp2,"Temp2=SoilMoisture(m,n)-v_es-v_perco-residual(m,n)",m,n,i,AA1)
			if ((SoilMoisture(m,n)-v_es-v_perco)>FieldCapacity(m,n)) then	!inter-flow	is assumed to occur after percolation and cease when soil moisture is lower than the field capacity.
				AA1=Temp2
				v_ri=Ki*slope(m,n)*conductivity(m,n)*(Temp2/Temp1)**poreindex(m,n)	! v_ri: Amount of inter-flow out of the cell (mm)
				call If_isNAN (v_ri,"amount of inter-flow out of the cell",m,n,i,AA1)
			else
				v_ri=0.0
			endif
!			flow routing
			if (v_rs>0.0) then						
				do k=UH_min(nunit),UH_max(nunit)
					nt=k+i+1		!time step 
					if (nt <= Nr) QS_cell(nt)=QS_cell(nt)+v_rs/1000.0*UH(nunit,k)*area/Modeling_Time_Step/3600.0
				enddo
			endif
			if (v_ri>0.0) then
				do k=UH_min(nunit),UH_max(nunit)
					nt=k+i+1		!time step 
					if (nt <= Nr) QI_cell(nt)=QI_cell(nt)+v_ri/1000.0*UH(nunit,k)*area/Modeling_Time_Step/3600.0
				enddo
			endif									
			if (lchoice==1) then	
				QS(i)=QS(i)+QS_cell(i)		!summation of QS_cell	
				QI(i)=QI(i)+QI_cell(i)		!summation of QI_cell
			else
				QS_s(i,Watershed(m,n))=QS_s(i,Watershed(m,n))+QS_cell(i)
				QI_s(i,Watershed(m,n))=QI_s(i,Watershed(m,n))+QI_cell(i)
			endif
!			water balance
180			SoilMoisture(m,n)=SoilMoisture(m,n)+v_infil-v_es-v_perco-v_ri
			Rain_h(i)=Rain_h(i)+v_rain/nCell
			if (K_Snow>=0.0) then
				Temp(i)=Temp(i)+t_cell/nCell
			endif
			Interception_h(i)=Interception_h(i)+v_interc/nCell
			SM_h(i)=SM_h(i)+SoilMoisture(m,n)/nCell
			Infiltration_h(i)=Infiltration_h(i)+v_infil/nCell
			ET(m,n)=(v_ei+v_ed+v_es)
			ET_h(i)=ET_h(i)+ET(m,n)/nCell
			RS_h(i)=RS_h(i)+v_rs/nCell
			RI_h(i)=RI_h(i)+v_ri/nCell
			Percolation_s(i,Watershed(m,n))=Percolation_s(i,Watershed(m,n))+v_perco/Cell_sub(Watershed(m,n))
				call If_isNAN (Percolation_s(i,Watershed(m,n)),"Percolation_s",m,n,i,AA1)
				AA1=Percolation_s(i,Watershed(m,n))
			pET_s(i,Watershed(m,n))=pET_s(i,Watershed(m,n))+v_pet/Cell_sub(Watershed(m,n))
			ET_s(i,Watershed(m,n))=ET_s(i,Watershed(m,n))+ET(m,n)/Cell_sub(Watershed(m,n))
!			Spatial output calculation
			if (Spatial_outputs(1)>0) then
				do k=1,Spatial_outputs(1)
					if (tt0>=tt(1,k,1) .and. tt0<=tt(1,k,2)) then
						Out_RS(k,m,n)=Out_RS(k,m,n)+v_rs
					endif
				enddo
			endif
			if (Spatial_outputs(2)>0) then
				do k=1,Spatial_outputs(2)
					if (tt0>=tt(2,k,1) .and. tt0<=tt(2,k,2)) then
						Out_RI(k,m,n)=Out_RI(k,m,n)+v_ri
					endif
				enddo
			endif
			if (Spatial_outputs(3)>0) then
				do k=1,Spatial_outputs(3)
					if (tt0>=tt(3,k,1) .and. tt0<=tt(3,k,2)) then
						Out_RG(k,m,n)=Out_RG(k,m,n)+v_perco
					endif
				enddo
			endif
			if (Spatial_outputs(4)>0) then
				do k=1,Spatial_outputs(4)
					if (tt0>=tt(4,k,1) .and. tt0<=tt(4,k,2)) then
						Out_SM(k,m,n)=Out_SM(k,m,n)+SoilMoisture(m,n)
						if (nunit==1) then
							NSM(k)=NSM(k)+1
						endif
					endif
				enddo
			endif
			if (Spatial_outputs(5)>0) then
				do k=1,Spatial_outputs(5)
					if (tt0>=tt(5,k,1) .and. tt0<=tt(5,k,2)) then
						Out_ET(k,m,n)=Out_ET(k,m,n)+ET(m,n)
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
Inquire (file =trim(Q_File),exist=Q_exist)
if (Q_exist) then
	open(10, file =trim(Q_File),status='old',action='read')
	read(10,*)
else
	write (*,'(A)') "Warning: file Q.txt doesn'T exist in the Model input folder for evaluating the model performance."
endif
open (3,file =trim(Balance_File))
open (4,file =trim(Q_tot_File))
if (lchoice==1 .and. nQ_sub>0) then
	open (8,file =trim(Q_sub_File))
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
120     format ('YyyY Mm Dd Hh.Qr    Rainfall    Intercep    SoilMois    Infiltra    Evaporat    Percolat    S_runoff    IntrFlow    GWaterFl    Runoff_T    Delta_GW')
1400     format ('YyyY Mm Dd Hh.Qr    Rainfall    S.Runoff    Intrflow    G_WaterF    Tot_Flow    Residual')

125     format ('YyyY Mm Dd Hh.Qr    Rainfall    Intercep    SoilMois    Infiltra    Evaporat    Percolat    S_runoff    IntrFlow    GWaterFl    Runoff_T    Delta_GW        T(у)')
1450     format ('YyyY Mm Dd Hh.Qr    Rainfall    S.Runoff    Intrflow    G_WaterF    Tot_Flow    Residual    T(ѣ)')

130     format ('YyyY Mm Dd Hh.Qr    Rainfall    S.Runoff    Intrflow    G_WaterF    Tot_Flow')

135     format ('YyyY Mm Dd Hh.Qr    Rainfall    S.Runoff    Intrflow    G_WaterF    Tot_Flow        T(ѣ)')

!-------► Writing subbasins outflows
If (.not. Allocated (Nr_Intereseted_sub)) Allocate(Nr_Intereseted_sub(nQ_sub)) 			
if (lchoice==2 .and. nQ_sub>0) then
	write(8,80) (Nr_Intereseted_sub(i),i=1,nQ_sub)
80	format("YyyY Mm Dd Hh.Qr ",'//nCopy//'I12.2)
endif
 write (*,*)
 write(nCopy,'(i10)') nQ_sub	

if((nSubs-4)>0) write(*,'(a)') '0 |'//Repeat('-',nSubs-4)//Char(16)//'100%'
do i=1,Nr
	nRiver=0													!number of channels
	v_EG_min=0.0
	do j=1,nSubs
		if(i==j) write (*,'(a)',advance='no') Char(219)
		nRiver=nRiver+1
		v_RG=Kg_sub(j)*GT_s(i-1,j)**GWS_Exp		!non-linear reservoir groundwater storage 
!		v_RG=Kg_sub(j)*GT_s(i-1,j)**1.0		!linear reservoir
		QG_s(i,j)=v_RG*Cell_sub(j)*area/1000.0/Modeling_Time_Step/3600.0	
		v_EG(j)=(pET_s(i,j)-ET_s(i,j))*GT_s(i-1,j)/g_max		! Average evapotranspiration from groundwater storage (mm)
		GT_s(i,j)=GT_s(i-1,j)+Percolation_s(i,j)-v_RG-v_EG(j)			! Average groundwater storage of the subbasin j at time i (mm)
		Percolation_h(i)=Percolation_h(i)+Percolation_s(i,j)*Cell_sub(j)/nCell
		RG_h(i)=RG_h(i)+v_RG*Cell_sub(j)/nCell
		GT_h(i)=GT_h(i)+GT_s(i,j)*Cell_sub(j)/nCell
		if (v_EG(j)>0.0) then	!total evapotranspiration
			ET_h(i)=ET_h(i)+v_EG(j)*Cell_sub(j)/nCell
			v_EG_min=max(v_EG_min,v_EG(j))
		endif
		!base-flow routing
		do k=UHR_min(nRiver),UHR_max(nRiver)
			nt=k+i
			if (nt <= Nr) QG(nt)= QG(nt) + QG_s(i,j) * UH_River(nRiver,k)
		enddo
!		discharge at sub-watershed outlet
		if (Lchoice .NE. 1) then
			if (nQ_sub>0) then						
				do m=1,nQ_sub
					if (j==Nr_Intereseted_sub(m)) then
						QS_s(i,m)=QS_s(i,m)+QI_s(i,m)+QG_s(i,m)
					endif
				enddo
			endif
!			outflow at watershed outlet
			do k=UHR_min(nRiver),UHR_max(nRiver)			!river damping
				nt=k+i
				if (nt <= Nr) QS(nt)=QS(nt)+QS_s(i,j)*UH_River(nRiver,k)
				if (nt <= Nr) QI(nt)=QI(nt)+QI_s(i,j)*UH_River(nRiver,k)
			enddo
		endif
	enddo
	if (Spatial_outputs(5)>0 .and. v_EG_min>0.0) then	 
		do k=1,Spatial_outputs(5)
			do m=1,nRows
				do n=1,nCols
					if (Watershed(m,n)>0 .and. tt0>=tt(5,k,1) .and. tt0<=tt(5,k,2)) then
						Out_ET(k,m,n)=Out_ET(k,m,n)+v_EG(Watershed(m,n))
					endif
				enddo
			enddo
		enddo
	endif
	!	discharge and water balane output
	Q_tot=QS(i)+QI(i)+QG(i)

	if (Q_exist) then
		read(10,*) Help,Help,Help,HHhh(i),Q_Obs
		if (K_Snow>=0.0) then
			write(4,'(i4,1x,i2.2,1x,i2.2,1x,f5.2,1x,100(f11.4,1x))') Year(i),Month(i),Day(i),HHhh(i),&
			Rain_h(i),QS(i),QI(i),QG(i),Q_tot,Q_Obs-Q_tot,Temp(i)
			write(3,'(i4,1x,i2.2,1x,i2.2,1x,f5.2,1x,100(f11.4,1x))') Year(i),Month(i),Day(i),HHhh(i),&
			Rain_h(i),Interception_h(i),SM_h(i),Infiltration_h(i),ET_h(i),Percolation_h(i),RS_h(i),RI_h(i),RG_h(i),&
			RS_h(i)+RI_h(i)+RG_h(i),GT_h(i),Temp(i)
		else
			write(4,'(i4,1x,i2.2,1x,i2.2,1x,f5.2,1x,100(f11.4,1x))') Year(i),Month(i),Day(i),HHhh(i),&
			Rain_h(i),QS(i),QI(i),QG(i),Q_tot,Q_Obs-Q_tot
			write(3,'(i4,1x,i2.2,1x,i2.2,1x,f5.2,1x,100(f11.4,1x))') Year(i),Month(i),Day(i),HHhh(i),&
			Rain_h(i),Interception_h(i),SM_h(i),Infiltration_h(i),ET_h(i),Percolation_h(i),RS_h(i),RI_h(i),RG_h(i),&
			RS_h(i)+RI_h(i)+RG_h(i),GT_h(i)
		endif
	else
		if (K_Snow>=0.0) then
			write(4,'(i4,1x,i2.2,1x,i2.2,1x,f5.2,1x,100(f11.4,1x))') Year(i),Month(i),Day(i),HHhh(i),&
			Rain_h(i),QS(i),QI(i),QG(i),Q_tot,Temp(i)
			write(3,'(i4,1x,i2.2,1x,i2.2,1x,f5.2,1x,100(f11.4,1x))') Year(i),Month(i),Day(i),HHhh(i),&
			Rain_h(i),Interception_h(i),SM_h(i),Infiltration_h(i),ET_h(i),Percolation_h(i),RS_h(i),RI_h(i),RG_h(i),&
			RS_h(i)+RI_h(i)+RG_h(i),GT_h(i),Temp(i)
		else
			write(4,'(i4,1x,i2.2,1x,i2.2,1x,f5.2,1x,100(f11.4,1x))') Year(i),Month(i),Day(i),HHhh(i),&
			Rain_h(i),QS(i),QI(i),QG(i),Q_tot
			write(3,'(i4,1x,i2.2,1x,i2.2,1x,f5.2,1x,100(f11.4,1x))') Year(i),Month(i),Day(i),HHhh(i),&
			Rain_h(i),Interception_h(i),SM_h(i),Infiltration_h(i),ET_h(i),Percolation_h(i),RS_h(i),RI_h(i),RG_h(i),&
			RS_h(i)+RI_h(i)+RG_h(i),GT_h(i)
		endif
	endif
	! Converting number of columns to a character string, nCopy!
	if (nQ_sub>0) then
		write(8,'(i4,1x,i2.2,1x,i2.2,1x,f5.2,1x,'//nCopy//'(f11.4,1x))') Year(i),Month(i),Day(i),HHhh(i),&
		(QS_s(i,j),j=1,nQ_sub)
	endif
enddo
close (3)
close (4)
close (8)
close (Perco_file)
 write (*,*)
!________________________________________________________________________________________________________
!                                      Spatial output 
!________________________________________________________________________________________________________
! write(string, fmt) number
write(nCopy,'(i10)') nCols	! Converting number of columns to a character string, nCopy!
	if (Spatial_outputs(1)>0) then
		do k=1,Spatial_outputs(1)
			if (k<10) then		 
				open (5,file =trim(Output_Folder)//'Runoff'//name1(k)//'.asc')
			else
				open (5,file =trim(Output_Folder)//'Runoff'//name2(k)//'.asc')
			end if
			do j=1,5
				write (5,*) Help1(j),Help2(j)
			enddo
			write (5,*) Help1(6),"-1.0"
			do m=1,nRows
				do n=1,nCols
					if (Watershed(m,n)<0.0 .or. Out_RS(k,m,n)<0.0) then
						Out_RS(k,m,n)=-1.0
					end if
				end do
				write (5,230) (Out_RS(k,m,n), n=1,nCols) 
			end do
			close(5)
		end do
	end if
230	format ('//nCopy//'f10.3)
	if (Spatial_outputs(2)>0) then
		do k=1,Spatial_outputs(2)
			if (k<10) then		 
				open (5,file =trim(Output_Folder)//'Interflow'//name1(k)//'.asc')
			else
				open (5,file =trim(Output_Folder)//'Interflow'//name2(k)//'.asc')
			end if
			do j=1,5
				write (5,*) Help1(j),Help2(j)
			enddo
			write (5,*) Help1(6),"-1.0"
			do m=1,nRows
				do n=1,nCols
					if (Watershed(m,n)<0.0 .or. Out_RI(k,m,n)<0.0) then
						Out_RI(k,m,n)=-1.0
					end if
				end do
				write (5,230) (Out_RI(k,m,n), n=1,nCols) 
			end do
			close(5)
		end do
	end if
	if (Spatial_outputs(3)>0) then
		do k=1,Spatial_outputs(3)
			if (k<10) then		 
				open (5,file =trim(Output_Folder)//'Recharge'//name1(k)//'.asc')
			else
				open (5,file =trim(Output_Folder)//'Recharge'//name2(k)//'.asc')
			end if
			do j=1,5
				write (5,*) Help1(j),Help2(j)
			enddo
			write (5,*) Help1(6),"-1.0"
			do m=1,nRows
				do n=1,nCols
					if (Watershed(m,n)<0.0 .or. Out_RG(k,m,n)<0.0) then
						Out_RG(k,m,n)=-1.0
					end if
				end do
				write (5,230) (Out_RG(k,m,n), n=1,nCols) 
			end do
			close(5)
		end do
	end if
	if (Spatial_outputs(4)>0) then
		do k=1,Spatial_outputs(4)
			if (k<10) then		 
				open (5,file =trim(Output_Folder)//'Moisture'//name1(k)//'.asc')
			else
				open (5,file =trim(Output_Folder)//'Moisture'//name2(k)//'.asc')
			end if
			do j=1,5
				write (5,*) Help1(j),Help2(j)
			enddo
			write (5,*) Help1(6),"-1.0"
			do m=1,nRows
				do n=1,nCols
					if (Watershed(m,n)<0.0 .or. Out_SM(k,m,n)<0.0) then
						Out_SM(k,m,n)=-1.0
					else
						Out_SM(k,m,n)=Out_SM(k,m,n)/NSM(k)/Porosity(m,n)		!relative saturation
					end if
				end do
				write (5,230) (Out_SM(k,m,n), n=1,nCols) 
			end do
			close(5)
		end do
	end if
	if (Spatial_outputs(5)>0) then
		do k=1,Spatial_outputs(5)
			if (k<10) then		 
				open (5,file =trim(Output_Folder)//'Evaporation'//name1(k)//'.asc')
			else
				open (5,file =trim(Output_Folder)//'Evaporation'//name2(k)//'.asc')
			end if
			do j=1,5
				write (5,*) Help1(j),Help2(j)
			enddo
			write (5,*) Help1(6),"-1.0"
			do m=1,nRows
				do n=1,nCols
					if (Watershed(m,n)<0.0 .or. Out_ET(k,m,n)<0.0) then
						Out_ET(k,m,n)=-1.0
					end if
				end do
				write (5,230) (Out_ET(k,m,n), n=1,nCols) 
			end do
			close(5)
		end do
	end if
	close (3)
	close (4)
	close (8)
500 continue

 return
end subroutine WetSpa_Distributed_Model

!========================================================================!
!========================================================================!
!========================================================================!
Subroutine ModelCalls	(ModelCalls_nr		,&
						Date_call			,&
						Time_call			,&
						DistModelCalls		 )
 integer k,ModelCalls_nr
 character DistModelCalls*512,Date_call*10,Time_call*8,Program_Folder*512
 logical CallLog_IsThere

 !-----------> Get date and time
 call date_and_time(date,time,zone,values)
 call date_and_time(DATE=date,ZONE=zone)
 call date_and_time(TIME=time)
 call date_and_time(VALUES=values)
 call date_and_time(VALUES=values)
write (YyyY, '(i4)') values(1)
write (MM, '(i2.2)') values(2)
write (DD,'(i2.2)') values(3)
Date_call=DD//'/'//MM//'/'//YyyY
write (HH,'(i2.2)') values(5)
write (Minute,'(i2.2)') values(6)
write (Second,'(i2.2)') values(7)
Time_call=HH//':'//Minute//':'//Second

!         ----► writing call info to the file "Distributed_ModelCalls.txt" ◄----
Inquire( file = trim (DistModelCalls), exist=CallLog_IsThere)

Title="=== Total WetSpa distributed model runs called by PEST program ==="
subTitle="Model run   Call#      Date       Time    Runtime"
ForTheCase='for the case: '// trim(WatershedName)

Length=66-Len(trim(ForTheCase))
If (Length>3) Length=int(length/2) - 2
If (Length<=0) Length=0

FirstLine=' '
If (CallLog_IsThere) then
	open(10, file=trim(DistModelCalls),status='old',action='read')
	read (10,'(A)', end=11) FirstLine
11	close(10)
else
	open(10, file =trim(DistModelCalls))
	close(10)
endif
 Notification= "The model start time is recorded: "//Time_call
 Call Notify(NotifyMe,Notification)


if (FirstLine/=Title) then
	call system ('echo '//Title//' >>'//trim(DistModelCalls))
	call system ('echo '//Repeat('=',66)//' >>'//trim(DistModelCalls))
	call system ("echo "//subTitle//" >>"//trim(DistModelCalls))
	open(10, file =trim(DistModelCalls),status='old',position='append',action='write')
	write (10,'(A10,1x,i6,2x,A10,2x,A8)') "Start---->",1,Date_call,Time_call
	close (10)
else
	open(10, file =trim(DistModelCalls),status='old',action='read')
	ModelCalls_nr=0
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
	ModelCalls_nr=ModelCalls_nr+1
	open(10, file =trim(DistModelCalls),status='old',position='append',&
	action='write')
	if (ModelCalls_nr==1) Write(10,*) 
	if (ModelCalls_nr==1) Write(10,'(a)') Title
	if (ModelCalls_nr==1 .and. Length>0) Write(10,'(1x,3(a,1x))') Repeat('_',length),&
	trim(ForTheCase), Repeat('_',length)
	if (ModelCalls_nr==1 .and. Length==0) Write(10,'(a)') trim(ForTheCase)	
	if (ModelCalls_nr==1) Write(10,'(a)') Repeat('=',66)
	if (ModelCalls_nr==1) Write(10,'(a)') subTitle
	write (10,'(A10,1x,i6,2x,A10,2x,A8)') "Start---->",ModelCalls_nr,&
	Date_call,Time_call
	print*
	close (10)
endif
Print*
500 continue
 Notification= "Model calls number: "//ModelCalls_txt
 Call Notify(NotifyMe,Notification)

return
end Subroutine ModelCalls
!========================================================================!!========================================================================!
!========================================================================!!========================================================================!
!========================================================================!!========================================================================!
Subroutine ModelRunTime	(ModelCalls_nr		,&
						Date_call			,&
						Time_call			,&
						DistModelCalls		 )
 integer ModelCalls_nr
 character DistModelCalls*512,Date_call*10,Time_call*8,Program_Folder*512
 logical CallLog_IsThere
 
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
write (YyyY, '(i4)') values(1)
write (MM, '(i2.2)') values(2)
write (DD,'(i2.2)') values(3)
Date_call_end=DD//'/'//MM//'/'//YyyY
write (HH,'(i2.2)') values(5)
write (Minute,'(i2.2)') values(6)
write (Second,'(i2.2)') values(7)
Time_call_end=HH//':'//Minute//':'//Second
Total_RunT=(end_time-start_time)/Rate

Title="=== Total WetSpa distributed model runs called by PEST program ==="
subTitle="Model run   Call#      Date       Time    Runtime"
ForTheCase='for the case: '// trim(WatershedName)

Inquire (file =trim(DistModelCalls),exist=CallLog_IsThere)
if (CallLog_IsThere) then
	open(10, file=trim(DistModelCalls),status='old',position='append',action='write')
else
	open(10, file=trim(DistModelCalls))
	close(10)
	call system ('echo '//Title//' >>'//trim(DistModelCalls))
	call system ('echo '//Repeat('=',66)//' >>'//trim(DistModelCalls))
	call system ("echo "//subTitle//" >>"//trim(DistModelCalls))
	open(10, file=trim(DistModelCalls),status='old',position='append',action='write')
	write(10,'(5A10)') "Model run ","  Call#   ","   Date  ","    Time  ", "  Runtime "
	write(10,'(A10,1x,i6,2x,A10,2x,A8)') "Start---->",ModelCalls_nr,Date_call,Time_call
endif

if ((Total_RunT)<60.001) write (10,'(A10,1x,A6,2x,A10,2x,A8,1x,F4.1,9a)') "Finish--->",&
"",Date_call_end,Time_call_end,(Total_RunT)," seconds."

if ((Total_RunT)>60.001 .and. (Total_RunT)<3600.01) write (10,'(A10,1x,A6,2x,A10,2x,A8,1x,F5.2,9a)') &
"Finish--->","",Date_call_end,Time_call_end,(Total_RunT)/60.0," minutes."

if ((Total_RunT)>3600.001 .and. (Total_RunT)<86400.01) write (10,'(A10,1x,A6,2x,A10,2x,A8,1x,F7.3,7a)') &
"Finish--->","",Date_call_end,Time_call_end,(Total_RunT)/3600.0," hours."

if ((Total_RunT)>86400.001) write (10,'(A10,1x,A6,2x,A10,2x,A8,1x,F10.4,6a)') "Finish--->","",Date_call_end,&
Time_call_end,(Total_RunT)/86400.0," days."

 Notification= "Run-time info:"
 Call Notify(NotifyMe,Notification)
print*
write(*,'(5A10)') "Model run ","  Call#   ","   Date  ","    Time  ","  Runtime "
write(*,'(A10,1x,i6,2x,A10,2x,A8)') "Start---->",ModelCalls_nr,Date_call,Time_call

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
end Subroutine ModelRunTime

!_______________________________________________________________________________________________________|
 Subroutine IUH(Modeling_Time_Step,nRows,nCols,nSubs,nCell,NU)	! --------------►  Subroutine IUH													|
 real(8)			:: Modeling_Time_Step
 integer			:: nRows,nCols,nSubs,nCell,NU
 
WRITE (*,*) 	
WRITE (*,*) Repeat(char(219), 78)
WRITE (*,*) 
WRITE (*,'(18x,A)') "Calculating Instantaneous Unit Hydrographs"
WRITE (*,*) 
WRITE (*,*) 
WRITE (*,*) ' Last up-date: Aug. 2018'
WRITE (*,*) ' Compiled by MinGW/GFortran version: 4.8.1'
WRITE (*,*) 
WRITE (*,*) Repeat(char(219), 78)
WRITE (*,*) 	
WRITE (*,*) 

RowCols=nCols*nRows					!maximum length of IUH

! ---► Memory Allocation
If (.not. Allocated (Watershed1D)) 			Allocate(Watershed1D(nCols))		
If (.not. Allocated (Delta1D)) 				Allocate(Delta1D(nCols))		! ---► Memory Allocation
If (.not. Allocated (Runoff_Co1D)) 			Allocate(Runoff_Co1D(nCols))		! ---► Memory Allocation
If (.not. Allocated (Link)) 				Allocate(Link(nCols))		! ---► Memory Allocation

Open (10,file=trim(ASCii_Folder)//'Watershed.asc',STATUS='old')
Open (20,file=trim(ASCii_Folder)//'Link.asc',STATUS='old')

DO i=1,6
	Read (10,*)
	Read (20,*)
ENDDO
nSubs=0		!number of subWatersheds
nCell=0		!number of cells
NLink=0												
DO i=1,nRows
	Read (10,*) (Watershed1D(k),k=1,nCols)
	Read (20,*) (Link(k),k=1,nCols)
	DO j=1,nCols
		IF (Watershed1D(j)>0) THEN
			nSubs=MAX(nSubs,Watershed1D(j))
			nCell=nCell+1
		ENDIF
		IF (Link(j)>0) THEN
			NLink=NLink+1
		ENDIF
	ENDDO
ENDDO
CLOSE (10)
CLOSE (20)

LChoice=1
Print*,"A. Calculating IUH from cell to Watershed outlet"
Print*," output files are:"
Print*
Print*,"                 1. UH_Cell_h.txt"
Print*,"                 2. UH_Sub_h.txt"
Print*,"                 3. UH_Watershed.txt"
!=============================================================================
If (.not. Allocated (Runoff_Sub)) 		Allocate(Runoff_Sub(nSubs))		! ---► Memory Allocation
If (.not. Allocated (L_Cell)) 			Allocate(L_Cell(nSubs))		! ---► Memory Allocation
If (.not. Allocated (UH_Cell)) 			Allocate(UH_Cell(0:RowCols))	! ---► Memory Allocation
If (.not. Allocated (UH11)) 			Allocate(UH11(0:RowCols))		! ---► Memory Allocation
If (.not. Allocated (UH_SUB)) 			Allocate(UH_SUB(nSubs,0:RowCols))! ---► Memory Allocation
If (.not. Allocated (UH2)) 				Allocate(UH2(nSubs,0:RowCols))	! ---► Memory Allocation
If (.not. Allocated (UH_River)) 		Allocate(UH_River(nSubs,0:RowCols))! ---► Memory Allocation
If (.not. Allocated (UH)) 				Allocate(UH(nSubs,0:RowCols))		! ---► Memory Allocation
If (.not. Allocated (UH_Watershed)) 	Allocate(UH_Watershed(0:RowCols))	! ---► Memory Allocation
If (.not. Allocated (Time_0)) 			Allocate(Time_0(nCols))				! ---► Memory Allocation
If (.not. Allocated (Delta1D)) 			Allocate(Delta1D(nCols))			! ---► Memory Allocation
If (.not. Allocated (UH3)) 				Allocate(UH3(0:RowCols))			! ---► Memory Allocation
!=============================================================================
	UH_Watershed(i)=0.0
	UH3(i)=0.0

!IUH of Watershed
DO i=1,2
	Print*, ' '
ENDDO 

! Input Data Of Watershed, Time_0, Delta1D And Runoff_Co1D 
1000	CONTINUE
Open (10,file=trim(ASCii_Folder)//'Watershed.asc',STATUS='old')
Open (20,file=trim(ASCii_Folder)//'Runoff_Co.asc',STATUS='old')

if (LChoice==1) THEN
	Open (30,file=trim(ASCii_Folder)//'T0_h.asc',STATUS='old')
	Open (40,file=trim(ASCii_Folder)//'Delta_h.asc',STATUS='old')
	Open (50,file=TRIM(UH_Cell_H), Action='Write')
	Open (60,file=TRIM(UH_Sub_h), Action='Write')
	Open (70,file=TRIM(UH_Watershed_h), Action='Write')
else
	Open (30,file=trim(ASCii_Folder)//'T0_s.asc',STATUS='old')
	Open (40,file=trim(ASCii_Folder)//'Delta_s.asc',STATUS='old')
	Open (50,file=TRIM(UH_Cell_s), Action='Write')
	Open (60,file=TRIM(UH_SUB_s), Action='Write')
endif
! input data
do i=1,6
	Read (10,*)
	Read (20,*)
	Read (30,*)
	Read (40,*)
enddo
 DO j=0,RowCols
	UH11(j)=0.0
	UH_Cell(j)=0.0
 ENDDO
 DO i=1,nSubs
	Runoff_Sub(i)=0.0
	DO j=0,RowCols
		UH_SUB(i,j)=0.0
		UH2(i,j)=0.0
	ENDDO
 ENDDO
	print*,nSubs,RowCols
 DO i=0,RowCols
	UH_Watershed(i)=0.0
	UH3(i)=0.0
 ENDDO
! Calculate IUH for each cell
nc=0		!number of cell										
maxt_sub=0.0	!maximum length of UH_SUB
mint=0
maxt=0
maxT0=0
DO i=1,nRows
	Read (10,*) (Watershed1D(k),k=1,nCols)
	Read (20,*) (Runoff_Co1D(k),k=1,nCols)
	Read (30,*) (Time_0(k),k=1,nCols)
	Read (40,*) (Delta1D(k),k=1,nCols)
	DO j=1,nCols
		IF (Watershed1D(j)<0 .or. Runoff_Co1D(j)<0.0 .or. Time_0(j)<0) THEN
			GOTO 200
		ENDIF
		nc=nc+1											!cell number
		mint=int(max(0.0,Time_0(j)-3*Delta1D(j))+0.5)		!start time of IUH
		maxt=min(int(Time_0(j)+5*Delta1D(j)+0.5),NLink)		!end time of IUH
		maxt=max(maxt,1)
		sum_uh=0.0
		DO m=mint,maxt
			ti=MAX(0.01,real(m))						!time step
			Delta0=MAX(0.01,Delta1D(j))
			T00=MAX(0.01,Time_0(j))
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

!------------►		Cell IUH integration
		IF (INT(Modeling_Time_Step) > 1) THEN
			uh_sum=0.0
			DO k=0,int(maxt/INT(Modeling_Time_Step))
				DO l=1,INT(Modeling_Time_Step)
					UH11(k)=UH11(k)+UH_Cell(k*INT(Modeling_Time_Step)+l-1)	
				ENDDO
				uh_sum=uh_sum+UH11(k)
			ENDDO
			minT0=0
			maxT0=int(maxt/INT(Modeling_Time_Step))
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
			ns=Watershed1D(j)
			UH_SUB(ns,m)=UH_SUB(ns,m)+UH_Cell(m)*Runoff_Co1D(j)
		ENDDO
		Runoff_Sub(ns)=Runoff_Sub(ns)+Runoff_Co1D(j)
200	CONTINUE
	ENDDO
ENDDO
CLOSE (10) 
CLOSE (20)
CLOSE (30)
CLOSE (40)

!	CALCULATE IUH FOR EACH SUBWATERSHED				                
sum_run_co=0.0												
DO i=1,nSubs
	uh_sum=0.0
	DO j=0,maxt_sub
		UH_SUB(i,j)=UH_SUB(i,j)/Runoff_Sub(i)
		IF (UH_SUB(i,j)>=0.001) THEN
			uh_sum=uh_sum+UH_SUB(i,j)
		ENDIF
		UH_Watershed(j)=UH_Watershed(j)+UH_SUB(i,j)*Runoff_Sub(i)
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
	IF (INT(Modeling_Time_Step) > 1) THEN
		uh_sum=0.0
		DO k=0,int(maxt/INT(Modeling_Time_Step))
			DO l=1,INT(Modeling_Time_Step)
				UH2(i,k)=UH2(i,k)+UH_SUB(i,k*INT(Modeling_Time_Step)+l-1)	
			ENDDO
			uh_sum=uh_sum+UH2(i,k)
		ENDDO
		mint=0
		maxt=int(maxt/INT(Modeling_Time_Step))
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
	UH_Watershed(i)=UH_Watershed(i)/sum_run_co
	IF (UH_Watershed(i)>=0.001) THEN
		uh_sum=uh_sum+UH_Watershed(i)
		Print*,uh_sum

	ENDIF
ENDDO
DO i=0,maxt_sub
	IF (UH_Watershed(i)>0.001) THEN
		mint=i
		GOTO 230
	ENDIF
ENDDO
230	Continue	
DO i=mint,maxt_sub
	UH_Watershed(i)=UH_Watershed(i)/uh_sum
	IF (UH_Watershed(i)<0.001) THEN
		maxt=max(mint,i-1)
		GOTO 240
	ENDIF
ENDDO

!-------------►	Watershed IUH integration
240	Continue	
IF (INT(Modeling_Time_Step) > 1) THEN
	uh_sum=0.0
	DO k=0,int(maxt/INT(Modeling_Time_Step))
		DO l=1,INT(Modeling_Time_Step)
			UH3(k)=UH3(k)+UH_Watershed(k*INT(Modeling_Time_Step)+l-1)	
			ENDDO
			uh_sum=uh_sum+UH3(k)
		ENDDO
		mint=0
		maxt=int(maxt/INT(Modeling_Time_Step))
		DO k=mint,maxt
			UH3(k)=UH3(k)/uh_sum
		ENDDO
	else
		DO j=mint,maxt
			UH3(j)=UH_Watershed(j)
		ENDDO
	ENDIF

 write(nCopy,'(i10)') (maxt+1)	! Converting number of columns to a character string, nCopy!
 WRITE(70,'(i3,1x,i6,2x,'//nCopy//'(F6.4,1x))') mint,maxt,(UH3(i),i=mint,maxt)	!write Watershed UH	

CLOSE (50)
CLOSE (60)
CLOSE (70)
!-------------►		calculate UH for main river
DO i=1,2
	Print*, ' '
ENDDO 
	Print*,"C. Calculating IUH for routing water from  subcatchment outlet to the basin outlet"
	Print*," output files are:"
	Print*
	Print*,"                 1. UH_River.txt"

! Input data of streamLink,T0 and Delta1D
Open (10,file=trim(ASCii_Folder)//'Link.asc',STATUS='old')
Open (20,file=trim(ASCii_Folder)//'T0_h.asc',STATUS='old')
Open (30,file=trim(ASCii_Folder)//'Delta_h.asc',STATUS='old')
DO i=1,6
	Read (10,*)
	Read (20,*)
	Read (30,*)
ENDDO

Open (50,file=TRIM(UH_River_h), Action='Write',STATUS='unknown')	! UH for main river
DO i=1,4
	Print*
ENDDO 

! initialization
DO j=0,RowCols
	UH_Cell(j)=0.0	
ENDDO

DO i=1,nSubs
	L_Cell(i)=0.0
	DO j=0,RowCols
		UH_River(i,j)=0.0
		UH(i,j)=0.0
	ENDDO
ENDDO

!--------------► Calculate IUH for each river cell
nc=0													!number of cell										
maxt_river=0.0	!maximum length of IUH
mint=0
maxt=0
minT0=0
maxT0=0
DO i=1,nRows
	Read (10,*) (Link(j),j=1,nCols)
	Read (20,*) (Time_0(j),j=1,nCols)
	Read (30,*) (Delta1D(j),j=1,nCols)
	DO j=1,nCols
		IF (Link(j)<0) THEN
			GOTO 400
		ENDIF
		nc=nc+1											!cell number
		mint=int(max(0.0,Time_0(j)-3*Delta1D(j))+0.5)		!start time of IUH
		maxt=min(int(Time_0(j)+5*Delta1D(j)+0.5),RowCols)	!end time of IUH
		maxt=max(maxt,1)
		sum_uh=0.0
		DO m=mint,maxt
		    ti=MAX(0.01,real(m))	!time step
		    Delta0=MAX(0.01,Delta1D(j))
		    T00=MAX(0.01,Time_0(j))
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
			UH_River(ns,m)=UH_River(ns,m)+UH_Cell(m)
		ENDDO
		L_Cell(ns)=L_Cell(ns)+1
400		CONTINUE
	ENDDO
ENDDO
CLOSE (10)
CLOSE (20)
CLOSE (30)

!-------------------► Calculate IUH for each streamLink				                
DO i=1,nSubs
	uh_sum=0.0
	DO j=0,maxt_river
		UH_River(i,j)=UH_River(i,j)/L_Cell(i)
		IF (UH_River(i,j)>=0.001) THEN
			uh_sum=uh_sum+UH_River(i,j)
		ENDIF
	ENDDO
	DO j=0,maxt_river
		IF (UH_River(i,j)>0.001) THEN
			mint=j
			GOTO 410
		ENDIF
	ENDDO
410 	CONTINUE
	DO j=mint,maxt_river
		UH_River(i,j)=UH_River(i,j)/uh_sum
		IF (UH_River(i,j)<0.001) THEN
			maxt=max(mint+1,j-1)
			GOTO 420
		ENDIF
	ENDDO
420 	CONTINUE
! 	River IUH integration
	IF (INT(Modeling_Time_Step) > 1) THEN
		uh_sum=0.0
		DO k=0,int(maxt/INT(Modeling_Time_Step))
			DO l=1,INT(Modeling_Time_Step)
				UH(i,k)=UH(i,k)+UH_River(i,k*INT(Modeling_Time_Step)+l-1)	
			ENDDO
			uh_sum=uh_sum+UH(i,k)
		ENDDO
		mint=0
		maxt=int(maxt/INT(Modeling_Time_Step))
		DO k=mint,maxt
			UH(i,k)=UH(i,k)/uh_sum
		ENDDO
	ELSE
		DO j=mint,maxt
			UH(i,j)=UH_River(i,j)
		ENDDO
	ENDIF

	WRITE(50,'(i3,1x,i6,2x,'//nCopy//'(F6.4,1x))') mint,maxt,(UH(i,j),j=mint,maxt)	!write IUH of each streamLink
ENDDO		
CLOSE (50)

! ---► counting number of cells and obtaining maximum length of IUH
open (1, file =trim(UH_Cell_h),status='old')
NU=0												!maximum length of IUH
nCell=0												!number of catchment grid cells
do
	read (1,*,end=70) Help,max_uh
	NU=max(NU,max_uh)
	nCell=nCell+1
enddo
70	close (1)


CALL CPU_TIME(T2)

Print *, '( The program run-time: ',int(T2-T1), ' seconds.)'
Print *
Print *
return
end subroutine IUH
!========================================================================!!========================================================================!
!========================================================================!!========================================================================!
!========================================================================!!========================================================================!
! calculate IUH for time step ti
FUNCTION Ti_IUH(Delta0,T00,ti)	! ----------► FUNCTION Ti_IUH

real(8)				:: Ti_IUH
real(8)				:: Help1
real(8)				:: Help2
real(8)				:: Delta0
real(8)				:: T00
real(8)				:: ti

	Help1=1/(Delta0*SQRT(2*3.1416*ti**3/T00**3))
	Help2=(ti-T00)**2/(2.0*Delta0**2*ti/T00)
	Ti_IUH=Help1*EXP(0.0-Help2)

END
!========================================================================!!========================================================================!
!========================================================================!!========================================================================!
!========================================================================!!========================================================================!
Subroutine Notify(NotifyMe,Notification)

 integer		:: Note_Length, i,j,k, Blank_Length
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

 integer				:: Note_Length, i,j,k, Blank_Length
 integer, parameter		:: LineWidth=78
 Character*512			:: Notification
 Character*1,parameter 	:: AsciiSymbol=Char(177) 
 Character*1,parameter 	:: Blankee=Char(255) 
 Logical				:: NotifyMe
 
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
 
return
end subroutine Runtime_Error
!========================================================================!!========================================================================!
!========================================================================!!========================================================================!
!========================================================================!!========================================================================!
Subroutine Simulation_Info(NotifyMe)
 character*76		:: Ldate1_Cal_txt		,&	! the start time of the calibration period
					   Ldate2_Cal_txt		,&	! the end time of the calibration period
					   Ldate1_Val_txt		,&	! the start time for the validation period
					   Ldate2_Val_txt		,&	! the end time of the validation period
					   str_low				,&	! string in lowercase
					   str_UP				,&	! string in UPPERCASE
					   Msg_Switch			,&	! Switch for runtime messages
					   Evalu_Switch				! Switch for model performance evaluation

					   logical 			:: NotifyMe, Correct_Response
!----------------► Creating SimInfo.txt
	NotifyMe=.true.
	write (*,*) 	
	write (*,*)
	Line1= "For the very first model run, you need to provide the information below,"
	Line2= "which are recorded in a file (..\Model\Input\SimInfo.txt), to be used"
	Line3= "for the future model runs."
	Line4= "  "//char(16)//repeat(char(30)//char(31), 37)//char(17)
	write (*,'(a)') trim(Line1)
	write (*,'(a)') trim(Line2)
	write (*,'(a)') trim(Line3)
	write (*,'(a)') trim(Line4)
	write (*,*)
49	write(*,'(a)') "Nr. 1 of 5. What is the catchment name:"
	write(*,'(2a)',advance='no') " (use '_' to connect words)? "
	read(*,'(a)')  WatershedName
	Print*
	If (Len_trim(WatershedName)==0) Goto 49
	write (*,'(A)') "Nr. 2 of 5. WetSpa Simulation Periods:"
	write (*,'(A)') "III. use this format yyyymmddhhhh to define start-time and  end-time of"
	write (*,'(A)') "the simulation periods. In this 12 digits number 'hhhh' stands for hour"
	write (*,'(A)') "in the 24 hour time format; for example a time of 2pm and 45 minutes at"
	write (*,'(A)') "this format becomes 1475, (i.e., 2pm and 45 minutes is the hour 14.75)."
	write (*,'(A)') "'dd' denotes  the day number of month and 'mm' the number of month, for"
	write (*,'(A)') "example 4th of July becomes 0704, and  the symbol 'yyyy' represents the"
	write (*,'(A)') "a 4 digits number of year."
50	write (*,'(A)') "As an example, you may consider that a  calibration period  starts at 7"
	write (*,'(A)') "o'clock on May 13, 2012 and  ends  at quarter past 10pm, on the 15th of"
	write (*,'(A)') "April, 2017, then referring to the time format the  calibration  period"
	write (*,'(A)') "is from: 201205137000 to: 201704152225."
 	write (*,'(A)') "Enter the start time of the calibration period:"
	 read (*,'(A)') Ldate1_Cal_txt
	Call Check_Sim_Periods(Ldate1_Cal_txt,Response)
	If( Response=="DoAgain!") Goto 50
51	write (*,'(A)') "Now enter the end time of the calibration period:"
	read(*,'(A)')  Ldate2_Cal_txt
	Call Check_Sim_Periods(Ldate2_Cal_txt,Response)
	If( Response=="DoAgain!") Goto 51
52	write (*,'(A)') "For the validation period, enter the start time:"
	read(*,'(A)')  Ldate1_Val_txt
	Call Check_Sim_Periods(Ldate1_Val_txt,Response)
	If( Response=="DoAgain!") Goto 52
53	write (*,'(A)') "and the end time of the validation period:"
	read(*,'(A)')  Ldate2_Val_txt
	Call Check_Sim_Periods(Ldate2_Val_txt,Response)
	If( Response=="DoAgain!") Goto 53
 	write (*,'(A)') Tab//""
54	write(*,'(A)') "Nr. 3 of 5. Calculations at interior points:"
	write(*,'(A)') "(Enter 1 to get outflow at basin outlet or 2 to get outflow hydrographs at basin outlet &
as well as  sub basins outlets. These sub-basins should have been specified in the file:  ..\Model\input\Input.txt)"
	write(*,'(A)',advance='no') " ? "
	read(*,'(i1)',IOSTAT=Check_Input)  Lchoice
	If (Check_Input/=0) then
		Print*
		Print*
		write (*,'(A)') char(16)//" Error: not an integer value with 1 digit! "
		Print*
		Goto 54
	endif
	if(Lchoice>2 .or. Lchoice<1) Goto 54
55 	write (*,'(A)') ""
	write (*,'(A)') "Nr. 4 of 5. Runtime messages:"
	write (*,'(A)') "Should WetSpa shows runtime notifications and give error reports?"
	write (*,'(A)') "Sometimes, assigning values that are beyound the feasible range for the"
	write (*,'(A)') "WetSpa global parameters, cause some processes to return NAN error. NAN"
	write (*,'(A)') "stands for Not A Number, is a numeric data type value happens when zero"
	write (*,'(A)') "is deviding some number, leading to infinite! In this case, in place of"
	write (*,'(A)') "zero a very small number is assigned to avoid devision by zero. "
	write (*,'(A)') "Check Error_report.txt, located in the folder ..\PESTruns\CatchmentName"
	write (*,'(A)') "for details."
	write (*,'(A)') "Thus, if you want to see runtime messages then turn the switch 'ON', if"
	write (*,'(A)') "not set it 'OFF'."
	write(*,'(A)',advance='no') " [ON or OFF]? "
	read(*,'(A)')  str_low
	Call To_UpperCase (str_low,str_UP)
	Msg_Switch=str_UP
	Correct_Response=.false.
	If(trim(Msg_Switch)== "ON") Correct_Response=.true.
	If(trim(Msg_Switch)== "OFF") Correct_Response=.true.
	If(trim(Msg_Switch)== "YES") Correct_Response=.true.
	If(trim(Msg_Switch)== "NO") Correct_Response=.true.
	If (.not. Correct_Response) goto 55
	If (trim(Msg_Switch) == "YES") Msg_Switch = "ON"
	if (trim(Msg_Switch)=="OFF" .or. trim(Msg_Switch)=="NO") then 
		NotifyMe=.false.
	endif
	write (*,'(A)') ""
	write (*,'(A)', advance='no') "Runtime message switch is ----------"//char(16)
	write (*,'(A)')  Msg_Switch
	write (*,'(A)') ""
	write (*,'(A)') ""
56	write (*,'(A)') "Nr. 5 of 5. Model performance evaluation:"
	write (*,'(A)') "By the end of each model run WetSpa evaluation program can evaluate the"
	write (*,'(A)') "model performance, statistically. Model performance evaluation results,"
	write (*,'(A)') "will be saved for both calibration and validation periods, in  separete"
	write (*,'(A)') "files stored in the directory ..\PESTruns\CatchmentName. So, switch 'On'"
	write (*,'(A)') "will evaluate the WetSpa model performance, and 'Off' won't do so."
	write(*,'(A)',advance='no') " [ON or OFF]? "
	read(*,'(A)') str_low
	Call To_UpperCase (str_low,str_UP)
	Evalu_Switch = str_UP
	Correct_Response=.false.
	If(trim(Evalu_Switch)== "ON") Correct_Response=.true.
	If(trim(Evalu_Switch)== "OFF") Correct_Response=.true.
	If(trim(Evalu_Switch)== "YES") Correct_Response=.true.
	If(trim(Evalu_Switch)== "NO") Correct_Response=.true.
	If (.not. Correct_Response) goto 56
	write (*,'(A)') ""
	write (*,'(A)', advance='no') "Model Evaluation Switch is ----------"//char(16)
	write (*,'(A)') Evalu_Switch
	write (*,'(A)') ""
	
	Print*
	write (*,*)
	Notification= "Creating ..\Model\Input\SimInfo.txt"
	Call Notify(NotifyMe,Notification)
	write (*,*)
	open(SimInfo, file =trim(Infofile),status='new',action='write')
	write (SimInfo,'(A)') Tab//repeat ('_', 71)
	Title='________ W_e_t_S_p_a___S_i_m_u_l_a_t_i_o_n___I_n_f_o___P_a_g_e ________'
	write (SimInfo,'(A)') Tab//Title
	write (SimInfo,'(A)') Tab//char(123)//"If YOU mess up with the format of this page, you deserve what you get!"//char(125)	
	write (SimInfo,'(A)') Tab//repeat ("*", 71)
	write (SimInfo,'(A)') Tab//"Help:"
	write (SimInfo,'(A)') Tab//"  I. write all information between two hash symbols like #catchment_01#"
	write (SimInfo,'(A)') " "
	write (SimInfo,'(A)') Tab//" II. use underscore '_' to connect words"
	write (SimInfo,'(A)') " "
	write (SimInfo,'(A)') Tab//"III. use this format yyyymmddhhhh to define start-time and  end-time of"
	write (SimInfo,'(A)') Tab//"the simulation periods. In this 12 digits number 'hhhh' stands for hour"
	write (SimInfo,'(A)') Tab//"in the 24 hour time format; for example a time of 2pm and 45 minutes at"
	write (SimInfo,'(A)') Tab//"this format becomes 1475, (i.e., 2pm and 45 minutes is the hour 14.75)."
	write (SimInfo,'(A)') Tab//"'dd' denotes  the day number of month and 'mm' the number of month, for"
	write (SimInfo,'(A)') Tab//"example 4th of July becomes 0704, and  the symbol 'yyyy' represents the"
	write (SimInfo,'(A)') Tab//"a 4 digits number of year."
	write (SimInfo,'(A)') Tab//"As an example, you may consider that a  calibration period  starts at 7"
	write (SimInfo,'(A)') Tab//"o'clock on May 13, 2012 and  ends  at quarter past 10pm, on the 15th of"
	write (SimInfo,'(A)') Tab//"April, 2017, then referring to the time format the  calibration  period"
	write (SimInfo,'(A)') Tab//"is from: 201205137000 to: 201704152225."
 	write (SimInfo,'(A)') Tab//""
	write (SimInfo,'(A)') Tab//"IV. the WetSpa model retrive the information below in the order of:"
	write (SimInfo,'(A)') Tab//"1. Catchment name,   2. WetSpa Simulation Periods,   3. Calculations at"
	write (SimInfo,'(A)') Tab//"interior points   4. Runtime messages   5. Model performance evaluation"
	write (SimInfo,'(A)') Tab//repeat ("*", 71)
	write (SimInfo,'(A)') Tab//"1. Catchment name:"
	write (SimInfo,'(A)') Tab//" #"//trim(WatershedName)//"#"
	write (SimInfo,'(A)') Tab//" "
	write (SimInfo,'(A)') Tab//"2. WetSpa Simulation Periods (Time format: YYYYMMDDHH):"
	write (SimInfo,'(A)') Tab//" A) Calibration period:"
  	write (SimInfo,'(2A,A1)') Tab//Tab//"from: #",Ldate1_Cal_txt,"#"
 	write (SimInfo,'(2A,A1)') Tab//Tab//"  to: #",Ldate2_Cal_txt,"#"
	write (SimInfo,'(A)') Tab//" B) Validation period:"
  	write (SimInfo,'(2A,A1)') Tab//Tab//"from: #",Ldate1_Val_txt,"#"
 	write (SimInfo,'(2A,A1)') Tab//Tab//"  to: #",Ldate2_Val_txt,"#"
	write (SimInfo,'(A)') " "
	write (SimInfo,'(A)') Tab//"3. Calculations at interior points:"
	write (SimInfo,'(A)') Tab//"WetSpa outflow outputs can be either of outflow hydrograph at the basin"
	write (SimInfo,'(A)') Tab//"outlet or at the basin and subbasins outlets. Note that these subbasins"
	write (SimInfo,'(A)') Tab//"are the ones that should have already been specified in Input.txt.   "
	write (SimInfo,'(A)') Tab//"So, if you opt for getting outflow at basin outlet then enter 1, but if"
	write (SimInfo,'(A)') Tab//"you would want to get outflow at basin as well as subbasin outlets then"
	write (SimInfo,'(A)') Tab//"enter 2."
 	write (SimInfo,'(A,I1,A1)') Tab//" #",Lchoice,"#"
	write (SimInfo,'(A)') " "
	write (SimInfo,'(A)') Tab//"4. Runtime messages:"
	write (SimInfo,'(A)') Tab//"Should WetSpa shows runtime notifications and give error reports?"
	write (SimInfo,'(A)') Tab//"Sometimes, assigning values that are beyound the feasible range for the"
	write (SimInfo,'(A)') Tab//"WetSpa global parameters, cause some processes to return NAN error. NAN"
	write (SimInfo,'(A)') Tab//"stands for Not A Number, is a numeric data type value happens when zero"
	write (SimInfo,'(A)') Tab//"is deviding some number, leading to infinite! In this case, in place of"
	write (SimInfo,'(A)') Tab//"zero a very small number is assigned to avoid devision by zero. "
	write (SimInfo,'(A)') Tab//"Check Error_report.txt, located in the folder ..\PESTruns\CatchmentName"
	write (SimInfo,'(A)') Tab//"for details."
	write (SimInfo,'(A)') Tab//"Thus, if you want to see runtime messages then turn the switch 'ON', if"
	write (SimInfo,'(A)') Tab//"not set it 'OFF'."
	write (SimInfo,'(A)') Tab//" #"//trim(Msg_Switch)//"#"
 	write (SimInfo,'(A)') Tab//""
	write (SimInfo,'(A)') Tab//"5. Model performance evaluation:"
	write (SimInfo,'(A)') Tab//"By the end of each model run WetSpa evaluation program can evaluate the"
	write (SimInfo,'(A)') Tab//"model performance, statistically. Model performance evaluation results,"
	write (SimInfo,'(A)') Tab//"will be saved for both calibration and validation periods, in  separete"
	write (SimInfo,'(A)') Tab//"files stored in the directory ..\PESTruns\CatchmentName. So, enter 'On'"
	write (SimInfo,'(A)') Tab//"to switch on the model performance evaluation, otherwise use 'Off'!"
	write (SimInfo,'(A)') Tab//" #"//trim(Evalu_Switch)//"#"
	write (SimInfo,'(A)') Tab//Repeat("*",71)
	close (SimInfo)
	
	return
end subroutine
!========================================================================!!========================================================================!
!========================================================================!!========================================================================!
!========================================================================!!========================================================================!
Subroutine Create_InputTXT(WetSpa_WrkDir)
 character*512			:: WetSpa_WrkDir
!------------------------------------------------------------------------------► Creating Input.txt
do i=1,999
	par_val(i)=1.0 
	par_items(i) = "K_WGP"
enddo
open(10, file =trim(Input_txt),action='write')
If(Msg_Switch=="ON") print*, "Message Switch is ON ",Char(16), NotifyMe
Write(*,*) "Before running WetSpa Model, several global model parameters must be prepared, &
which are applied to each grid cell or each sub catchment."
Write(*,*)
Write(*,*) "Answer to the questions below in order to make a new Input.txt;"
Write(*,*)	
Write(*,*)	 ! ---------------------------► Modeling_Time_Step
Write(*,'(1x,2A,2x,A)', advance='no') repeat(char(219), 2),char(16),"What is the modelling time step in hours? "
read(*,*) Modeling_Time_Step
Write(*,*)	
Write(*,*)	
Write(*,*)	
Write(*,'(1x,2A)') repeat(':', 2), " What are the initial values for the following parameters? "
Write(*,*)	
Write(*,'(2x,3a)') char(16)," If you want to start with DEFAULT values for the WetSpa global parameters, then enter 0 ", char(17)
Write(*,*)	
Write(*,*)	
Write(*,*)	 ! ---------------------------► Ki	
Write(*,'(1x,2A,2x,A)', advance='no') repeat(char(219), 2),char(16),"Interflow scaling factor, Ki (default=1.0)? "
read(*,*) Ki
If (Ki==0.0) Ki=1.0
par_val(1)=Ki
par_items(1)='Ki'
Write(*,*)	 ! ---------------------------► Kg
If (Modeling_Time_Step==1.0) then
	Write(*,'(1x,2A,2x,A)', advance='no') repeat(char(219), 2),char(16),"Baseflow recession coefficient, Kg (default=0.001 hr^-1)? "
	read(*,*) Kg
	If (Kg==0.0) Kg=0.001
else
	Write(*,'(1x,2A,2x,A)', advance='no') repeat(char(219), 2),char(16),"Baseflow recession coefficient, Kg (default=0.01 Modeling_Time_Step^-1)? "
	read(*,*) Kg
	If (Kg==0.0) Kg=0.01
endif 
par_val(2)=Kg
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
Write(*,'(1x,2A,2x,A)', advance='no') repeat(char(219), 2),char(16),"Temperature threshold for calculating Snow-melt, T0 (default=0.0 °C)? "
read(*,*) T0
If (T0==0.0) T0=0.0
par_val(7)=T0
par_items(7)='T0'
Write(*,*)	 ! ---------------------------► K_Snow	
Write(*,'(1x,2A,2x,A)', advance='no') repeat(char(219), 2),char(16),"Temperature degree-Day coefficient, K_Snow (default=0.0 mm/°C/Day)? "
read(*,*) K_Snow
If (K_Snow==0.0) K_Snow=-1
par_val(8)=K_Snow
par_items(8)='K_Snow'
Write(*,*)	 ! ---------------------------► K_rain	
Write(*,'(1x,2A,2x,A)', advance='no') repeat(char(219), 2),char(16),"Rainfall degree-Day coefficient, K_rain (default=0.0 mm/mm/°C/Day)? "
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
If (Modeling_Time_Step==1.0) then
	Write(*,'(1x,2A,2x,A)', advance='no') repeat(char(219), 2),char(16),"Rainfall intensity threshold, P_max (default=25 mm/hr)? "
	read(*,*) P_max
	If (P_max==0.0) P_max=25.0
else
	Write(*,'(1x,2A,2x,A)', advance='no') repeat(char(219), 2),char(16),"Rainfall intensity threshold, P_max (default=75 mm/Modeling_Time_Step)? "
	read(*,*) P_max
	If (P_max==0.0) P_max=75.0
endif 
par_val(11)=P_max
par_items(11)='P_max'
Write(*,*)	 ! ---------------------------► GWS_Exp	
Write(*,'(1x,2A,2x,A)', advance='no') repeat(char(219), 2),char(16),"An exponent for a non-linear storage-discharge relationship, GWS_Exp (default=2.0)? "
read(*,*) GWS_Exp
Write(*,*) "Groundwater flow = Kg_sub * Groundwater-storage^GWS_Exp" 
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
Write(10,*) " Modeling_Time_Step(hr) "
If (Modeling_Time_Step==1.0) Write(10,'(F8.4,A)')  Modeling_Time_Step,Tab//" --> the modelling Time-Step in Hour"
If (Modeling_Time_Step/=1.0) Write(10,'(F8.4,A)')  Modeling_Time_Step,Tab//" --> the modelling Time-Step in hours"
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
Write(*,*) "The input time period is in the format of START Year, Month, Day, Hour and END Year, Month, Day, Hour. Press < Enter > after entering each element." 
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
			Write(*,'(1x,2A,2x,A,i4,A)') repeat(char(219), 2),char(16),"Starting time of the period: ", j," (Enter Year, Month, Day and Hour, respectively)?"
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
			Write(*,'(1x,2A,2x,A,i4,A)') repeat(char(219), 2),char(16),"Ending time of the period: ", j," (Enter Year, Month, Day and Hour, respectively)?"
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
Subroutine Wait_aMoment(Notification)

 character Key*1,Notification*512
	write(*,*)
	Notification= "Press RETURN/Enter key"// Notification
	write(*,*) Notification
	call fget(key)
	write (*,*)

	end subroutine
  
!========================================================================!!========================================================================!
!========================================================================!!========================================================================!
!========================================================================!!========================================================================!
Subroutine Press_return(Notification)

 character Key*1,Notification*512
	write(*,*)
	write(*,*) Notification
	write(*,*) "Press RETURN/Enter key to continue!"
	call fget(key)
	write (*,*)

	end subroutine
  
!========================================================================!!========================================================================!
!========================================================================!!========================================================================!
!========================================================================!!========================================================================!
Subroutine Get_WrkDir(WetSpa_WrkDir		,&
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
 character	:: 											&
  Q_File*512,InfoFile*512,UH_Cell_h*512,UH_Sub_s*512,	&
 Watershed_ASCii*512,ASCii_Folder*512,					&
 Input_Folder*512,Output_Folder*512,Input_txt*512,		&
 UH_Sub_h*512,UH_River_h*512,UH_Watershed_h*512,		&
 P_File*512,pET_File*512,UH_Cell_s*512,T_File*512,		&
 Program_Folder*512,WetSpa_WrkDir*512,Notification*512,	&
 DistModelCalls*512,Q_sub_File*512,Q_tot_File*512,		&
 Balance_File*512
 
 integer*4 Len_CWD,Len_WetSpa,status
 
! ---► Get the model working directory full-path 
 call GETCWD(CWD, status)
 
If (status/=0) then
	Notification="WetSpa cannot get to the home directory path!"
	call Runtime_Error(Notification)
	Stop ' #Move the project folder to a shorter path or another drive!'
end if	
 Len_CWD=Len(trim(CWD))
 if (NotifyMe) write(*,*) "Length of working directory:", Len_CWD
 If(CWD(Len_CWD:Len_CWD)=="m" .or. CWD(Len_CWD:Len_CWD)=="M") then
	if (NotifyMe) write(*,*) "CWD(Len_CWD:Len_CWD):", CWD(Len_CWD:Len_CWD)
	Len_WetSpa=Len_CWD-14
 else
	if (NotifyMe) write(*,*) "CWD(Len_CWD:Len_CWD):", CWD(Len_CWD:Len_CWD)
	Len_WetSpa=Len_CWD-15
 endif	
WetSpa_WrkDir=CWD(1:Len_WetSpa)	! finding location of WetSpa folder	..\..\WetSpa
 if (NotifyMe) write(*,*) "Len_WetSpa, length of working directory ending ..\..\WetSpa :", Len_WetSpa

 ! file and folders:
 Input_Folder =trim(WetSpa_WrkDir)//'\Model\Input\'
 Q_File=trim(Input_Folder)//'Q.txt'
 InfoFile =trim(Input_Folder)//'SimInfo.txt'
 Input_txt=trim(Input_Folder)//'Input.txt'
 P_File=trim(Input_Folder)//'P.txt'
 pET_File=trim(Input_Folder)//'pET.txt'
 T_File=trim(Input_Folder)//'T.txt'

 Output_Folder=trim(WetSpa_WrkDir)//'\Model\Output\'
 Q_sub_File=trim(Output_Folder)//'Q_sub.txt'
 Q_tot_File=trim(Output_Folder)//'Q_tot.txt'
 Balance_File=trim(Output_Folder)//'Balance.txt'
 UH_Cell_h=trim(Output_Folder)//'UH_Cell_h.txt'
 UH_Sub_s =trim(Output_Folder)//'UH_Sub_s.txt'
 UH_Sub_h=TRIM(Output_Folder)//'UH_Sub_h.txt'
 UH_Watershed_H=TRIM(Output_Folder)//'UH_Watershed.txt'
 UH_Cell_s=TRIM(Output_Folder)//'UH_Cell_s.txt'
 UH_River_h=TRIM(Output_Folder)//'UH_River.txt'
 
 Program_Folder=trim(WetSpa_WrkDir)//'\Model\Program\'
 DistModelCalls=trim(Program_Folder)//'Distributed_ModelCalls.txt'

 ASCii_Folder =trim(WetSpa_WrkDir)//'\ArcView\ASCii\'
 Watershed_ASCii=trim(ASCii_Folder)//'Watershed.asc'

	return
  end subroutine
   
!========================================================================!!========================================================================!
!========================================================================!!========================================================================!
!========================================================================!!========================================================================!
Pure Function To_Upper (str_low) Result (str_UP)

! Changes a string to upper case 
	Implicit None
	character(*), Intent(in)	:: str_low
	character(Len(str_low))		:: str_UP
	integer 					:: ic,i
	
	Character(26),parameter		:: CAP= 'ABCDEFGHIJKLMNOPQRSTUVWXYZ'
	Character(26),parameter		:: low= 'abcdefghijklmnopqrstuvwxyz'
	str_UP=str_low
	do i = 1, Len_Trim(str_low)
		ic= INDEX(low,str_low(i:i))
		if (ic>0) str_UP(i:i) = CAP(ic:ic)
	enddo 
End Function To_Upper
!========================================================================!!========================================================================!
!========================================================================!!========================================================================!
!========================================================================!!========================================================================!
Subroutine If_isNAN (checkItem,ItemName,m,n,i,newValue)

! checking if a variable or process returns a value of NAN or 'Not A Number' !
	Implicit None
	character(*), Intent(in)	:: ItemName
	integer 					:: m,n,i
	real(8)						:: checkItem
	real(8)						:: newValue
If (isNAN(checkItem)) then
	Notification="Error NAN for "//ItemName
	call Runtime_Error(Notification)
	write(*,*) "err@" 
	write(*,'("nRows:",I4,", nCols:",I4, " at time step#",I6)') m,n,i
	 CheckItem = newValue
endif 
End Subroutine If_isNAN 

!=======================================================================!!==============================!
Subroutine To_UpperCase (str_low,str_UP)
! Changes a string to upper case 
	Implicit None
	character(*), Intent(in)	:: str_low
	character(Len(str_low))		:: str_UP
	integer 					:: ic,i
	Character(26),parameter		:: CAP= 'ABCDEFGHIJKLMNOPQRSTUVWXYZ'
	Character(26),parameter		:: low= 'abcdefghijklmnopqrstuvwxyz'

 	str_UP=str_low
	do i = 1, Len_Trim(str_low)
		ic= INDEX(low,str_low(i:i))
		if (ic>0) str_UP(i:i) = CAP(ic:ic)
	enddo
	return
End Subroutine To_UpperCase

!=======================================================================!!==============================!
Subroutine Check_Sim_Periods(time_string,Response)
 character*12		:: time_string
 character*10		:: Response
	
	Response="DoAgain!"
 	k=len_trim(time_string)
	If (k/=12) then
		Response="DoAgain!"
		Notification= "The enterd value is not a 12 digits integer!"
		Call Runtime_Error(Notification)
		return
	endif
	read(time_string,*) AA1
	If (AA1<190001010000.0 .and. k==12) then
		Notification="to review the date again!"
		Call Wait_aMoment(Notification)
		write (*,'(a)', advance='no') " If the date is correct, enter Y(es); if not N(o) ?"
		read (*,'(a1)') Response
		if(trim(Response)=="y" .or. trim(Response)=="Y") then
			Response="ItIsOK!"
		else 
			Response="DoAgain!"
		endif
		write (*,*)
		return
	else 
		Response="ItIsOK!"
	endif
return 	
End Subroutine Check_Sim_Periods


!=======================================================================!!==============================!
 End Module WetSpa_Module												!	----------------► End Module
!=======================================================================!!==============================!