Program SimInfo_txt
 integer, parameter	:: SimInfo=10
 integer			:: ipos_F,ipos_T,ipos,Lchoice,k
 integer*8			:: Ldate,Ldate1_Cal,Ldate2_Cal, Ldate1_Val,Ldate2_Val	! start and end of calibration and validation periods
 character			:: LineText*140,Item(99)*140,WatershedName*140,Title*140
 character			:: Evalu_Switch*3,str_low*3,str_UP*3,Notification*140,Msg_Switch*3
 character,parameter:: Tab=Char(9)	
 Logical NotifyMe
 
	open(10, file ="G:\TEMP\Ali\27062018\WetSpaModeling\Parallel#2\WetSpa\Model\Input\SimInfo.txt",status='old',action='read')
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
	str_low=trim(Item(8))
	Notification="Runtime message switch is"
	call To_Upper (str_low,str_UP,Notification)
	Msg_Switch=str_UP
	NotifyMe=.true.
	if (Msg_Switch=="OFF") then 
		NotifyMe=.false.
	endif
	str_low=trim(Item(9))
	Notification="Model evaluation switch is"
	call To_Upper (str_low,str_UP,Notification)
	Evalu_Switch = str_UP ! To_Upper (Item(9))
	Notification= " The model evaluation switch is "//char(16)//trim(Evalu_Switch)//char(17)
	open(SimInfo, file ="G:\TEMP\Ali\27062018\WetSpaModeling\Parallel#2\WetSpa\Model\Input\SimInfo1.txt",action='write')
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
  	write (SimInfo,'(A,I10,A1)') Tab//Tab//"from: #",Ldate1_Cal,"#"
 	write (SimInfo,'(A,I10,A1)') Tab//Tab//"  to: #",Ldate2_Cal,"#"
	write (SimInfo,'(A)') Tab//" B) Validation period:"
  	write (SimInfo,'(A,I10,A1)') Tab//Tab//"from: #",Ldate1_Val,"#"
 	write (SimInfo,'(A,I10,A1)') Tab//Tab//"  to: #",Ldate2_Val,"#"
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
End Program

Subroutine To_Upper (str_low,str_UP,Notification)

! Changes a string to upper case 
	Implicit None
	character(*), Intent(in)	:: str_low,Notification
	character(Len(str_low))		:: str_UP
	integer 					:: ic,i
	Character(26),parameter		:: CAP= 'ABCDEFGHIJKLMNOPQRSTUVWXYZ'
	Character(26),parameter		:: low= 'abcdefghijklmnopqrstuvwxyz'

	write(*,*)
	write (*,'(A)', advance='no') char(16)//Trim(Notification)//': '
 	str_UP=str_low
	do i = 1, Len_Trim(str_low)
		ic= INDEX(low,str_low(i:i))
		if (ic>0) str_UP(i:i) = CAP(ic:ic)
		write(*,'(A)', advance='no')  str_UP(i:i)
	enddo
	write(*,*)
	return
End Subroutine To_Upper
