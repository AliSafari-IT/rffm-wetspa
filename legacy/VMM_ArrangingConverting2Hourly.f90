		PROGRAM VMM_15min2HourlyData
!==========================================================
INTEGER 		:: i,m,d,h,Q,Qr,Repeat_Nr,AAA,Gap,Nr_Hours,NoValue
INTEGER 		:: Nr_TS,StartTime,EndTime,InitialYear,Years
INTEGER 		:: StartYear,StartMonth,StartDay,StartHour,StartQuarter
INTEGER 		:: EndYear,EndMonth,EndDay,Endhour,EndQuarter
INTEGER			:: Year,Month,Day,Hour,Quarters,Nr_HQ
INTEGER			:: Year_TS,Month_TS,Day_TS,Quarters_TS
INTEGER			:: Year_Template,Month_Template,Day_Template,Hour_Template,Quarters_Template
INTEGER			:: InpFile_NoExt,InpFile_Length !Length of filenames
INTEGER 		:: MON(12)		!Month and date of the Year
INTEGER*8 		:: Nr

INTEGER,ALLOCATABLE	:: Quality_Code(:)

REAL, ALLOCATABLE	:: Variable(:),Variable_Hourly(:)
REAL*8			:: DateTime,StartDateTime,EndDateTime,NowDateTime,NowDateTime_TS
REAL			:: HrQr,HrQr_TS
REAL			:: StartHrQr,EndHrQr,Quarter(4),Dt

Character*1		:: LChoice
Character*2		:: StartM,StartD,StartH,StartQ,EndM,EndD,EndH,EndQ
Character*4		:: StartY,EndY
Character*12		:: DateTime_Data,DateTime_Template,DATE_TIME,DATE_TIME_TS
Character*15		:: help,xx,yy,yyyy,MM,DD,HH
Character*15		:: FMT_Huge,BBB
Character*36		:: Filename,Hourly_Template,Quarterly_template
Character*120		:: FileName_rawDATA,Quarterly_rawDATA,Gapless_Timeseries,TS_QuarterlyTemplate,zz,Response
Character*120		:: Arranged_Gapless_Timeseries,Arranged_Quarterly
FMT_Huge='99999999'
Repeat_Nr=64
DATA (MON(i),i=1,12)/31,28,31,30,31,30,31,31,30,31,30,31/
!=========================================================
!                                                        !
!  Creating a format for hourly & quarerly time series   !
!                                                        !
!                                                        !
!     Developed by Ali Safari                            !
!     21 May 2018 / Brussels                             !
!                                                        !
!=========================================================
!*****************************************************************
!=========================================================
!                                                        !
! Checking the data time series for Duplicated Steps     !
!                                                        !
!                                                        !
!  Developed by Ali Safari                            !
!  23 May 2018 / Brussels                             !
!                                                        !
!=========================================================
!*****************************************************************
!======> Convert "FMT_Huge" string to a numeric value: Character-to-integer conversion
READ (FMT_Huge,'(I10)') Nr
Quarter(1)=0.0
Quarter(2)=0.25
Quarter(3)=0.50
Quarter(4)=0.75
	! -----------------------------------------------------------------
!===============================================================!
!                                                               !
!  Creating an hourly time series from a 15 minutes time series !
!                                                               !
!                                                               !
!     Developed by Ali Safari                                   !
!     23 May 2018 / Brussels                                    !
!                                                               !
!===============================================================!
! --------------------------------------------------------------
! --------------------------------------------------------------
Call system ("CLS")
!---------------------------------------------------------------
Print*
Print*
Write(*,*) REPEAT("-", Repeat_Nr)
Print*,"                                                        "
Print*," Creating an time series from HOURLY or 15 minutes time series   "
Print*,"                                                        "
Print*,"                                                        "
Print*,"   Developed by Ali Safari                     "
Print*,"   24 May 2018 / Brussels                      "
Print*,"                                                        "
Write(*,*) REPEAT("-", Repeat_Nr)
Print*
Print*
Print*,' the input file should have the following format (columns): '
Print*,' For hourly time series:'
Print*,' Year  MM  DD  HH  DateTime  Variable Quality_Code'
Print*
Print*,' For 15-Minutes time series:'
Print*,' Year  MM  DD  H.Q.  DateTime  Variable Quality_Code	(*:Hour.quarter=> 6 and 15 minutes ==> 6.25'
Print*
Print*
Print*


Hourly_Template='NoFile'
Quarterly_template='NoFile'
Quarterly_rawDATA='NoFile'
FileName_rawDATA='NoFile'
Gapless_Timeseries='NoFile'
TS_QuarterlyTemplate='NoFile'

Print*,'Enter the data file for checking gaps in the time series:'
READ*,FileName_rawDATA

!------------------------- S T A R T ----------------------
Allocate	(Variable(Nr),Quality_Code(Nr))
Nr_Template=0
Nr_Data=0
Nr_Missing=0
Nr_HQ=0
OPEN (10,FILE=FileName_rawDATA,STATUS='old',action="read")
Read (10,*)
Do i=1,Nr
	Read (10,*,END=100) Year,Month,Day,HrQr,Variable(i),Quality_Code(i)
	Nr_Data=Nr_Data+1
	IF (i==1) StartYear=Year
	IF (i==1) StartMonth=Month
	IF (i==1) StartDay=Day
	IF (i==1) StartHrQr=HrQr
	EndYear=Year
	EndMonth=Month
	EndDay=Day
	EndHrQr=HrQr
	IF (i==2) Then
		StartDateTime=1000000*StartYear+10000*StartMonth+100*StartDay+StartHrQr
		EndDateTime=1000000*EndYear+10000*EndMonth+100*EndDay+EndHrQr
		Dt=EndDateTime-StartDateTime
		IF(Dt<1.0) Then
			Nr_HQ=4			! if the time step is les than 1 hour, e.g, 15 minutes
			Nr_HQ = int(1.0/Dt)
		ELSE
			Nr_HQ=1
		ENDIF
	ENDIF
ENDDO
100	Continue
Close (10)
StartDateTime=1000000*StartYear+10000*StartMonth+100*StartDay+StartHrQr
EndDateTime=1000000*EndYear+10000*EndMonth+100*EndDay+EndHrQr
!======> Convert "StartYear" numeric value to a string: Integer-to-Character conversion
!	Convert a value to a formatted string
WRITE (StartY,'(I4)') 	StartYear
WRITE (StartM,'(I2.2)') StartMonth
WRITE (StartD,'(I2.2)') StartDay
WRITE (EndY,'(I4)') 	EndYear
WRITE (EndM,'(I2.2)') 	EndMonth
WRITE (EndD,'(I2.2)') 	EndDay
!=============== Creating a template time series =======================
NR_TS=0
Response=FileName_rawDATA
InpFile_Length=Len(Trim(Response))
InpFile_NoExt=InpFile_Length-4
If (InpFile_Length<3) InpFile_NoExt=Len(Response)
zz = Trim(StartY)//'.'//Trim(StartM)//'.'//Trim(StartD)//'-'//Trim(EndY)//'.'//Trim(EndM)//'.'//Trim(EndD)
Print*
Gapless_Timeseries='Gapless_Timeseries_'//trim(Response(:InpFile_NoExt))//'-'//Trim(zz)//'.TXT'
Print*
Print*
Write(*,*) REPEAT("-", Repeat_Nr) !--------------------------
Print*
Print*,' Creating a gapless template for the time series'
Print*, 'A template for discovering gaps in data series.'
Write(*,*) REPEAT("-", Repeat_Nr) !--------------------------
Print*
Print*
OPEN (20,FILE=Gapless_Timeseries,action="write")
Print 10, StartYear,EndYear,Gapless_Timeseries
Write(20,*) "Year  MM  DD  H.Q  Date_Value		*A template to discover gaps in data series!"
Do i=StartYear, EndYear
	InitialYear=1900
	DO Years=1900,i
		IF (Years==InitialYear+4) THEN
			InitialYear=Years
		ENDIF
	ENDDO
	MON(2)=28
	IF (i==InitialYear) MON(2)=29			!test the date in February
	Do m=1, 12
		Do d=1, MON(m)
			Do h=0,23
				HrQr=0.0
				Do j=1,Nr_HQ
					HrQr=h+Quarter(j)
					NowDateTime=1000000*i+10000*m+100*d+HrQr
					IF (NowDateTime>=StartDateTime .and. NowDateTime<=EndDateTime) Then
						Write (20,1000) i,m,d,HrQr,NowDateTime
						NR_TS=NR_TS+1
					ENDIF
				ENDDO
			ENDDO
		ENDDO
	ENDDO
ENDDO
Print*
Print*
Print*
Print*, 'See the output file .\Gapless_Timeseries_'//Trim(zz)//'.TXT','!'
Print*
10	FORMAT('Creating Gapless Time Series  for the period of ', I4,' to ', I4,/' Saved as ',A)
1000	FORMAT(1x,I4,2x,2(I2.2,2x),F5.2,2x,f13.2)

CLOSE (10)
CLOSE (20)

Nr=Max(NR_TS,Nr_Data)
Deallocate	(Variable,Quality_Code)
Allocate	(Variable(Nr),Quality_Code(Nr))

! -----------------------------------------------------------------
Print*,"==========================================================="
Print*,"                                                        "
Print*," Creating arranged Hourly or Quarterly Time Series      "
Print*,"                                                        "
Print*,"                                                        "
Print*," Developed by Ali Safari                                "
Print*," 18 May 2018 / Brussels                                 "
Print*,"                                                        "
Print*,"==========================================================="
Print* 
Print*
Print*
Print*,' Arranging the time series for the period of: ', zz
Print*,' by comparing the data time series to the generated gapless time series.'	
Print*
Print*
OPEN (10,FILE=Gapless_Timeseries,Action='READ',STATUS='old' )
READ (10,*)
OPEN (20,FILE=FileName_rawDATA,Action='READ',STATUS='old' )
READ (20,*)
Arranged_Gapless_Timeseries='Arranged_Gapless_Timeseries_'//trim(Response(:InpFile_NoExt))//'-'//Trim(zz)//'.TXT'
OPEN (30,FILE=Arranged_Gapless_Timeseries,Action='WRITE')
Write(30,*) "Year  MM  DD  H.Q     Variable Quality_Code		*(Gap & NoData are shown as -2)"
If (Dt < 1.0) Then
	ALLOCATE(Variable_Hourly(Nr))
	OPEN (40,FILE='Converted2Hourly_'//trim(Response(:InpFile_NoExt))//'_Period '//Trim(zz)//'.TXT',Action='WRITE') !====> Converting 15min to hourly time series
	Write(40,*) "Year  MM  DD  H.Q  Variable Quality_Code		*(Gap & NoData are shown as -2)"
End if
j=1
Gap=-2
READ (20,*) Year,Month,Day,HrQr,Variable(j),Quality_Code(j)	!,Quarters
DO i=1,Nr
	READ (10,*) Year_TS,Month_TS,Day_TS,HrQr_TS	!,Quarters_TS
	NowDateTime_TS=1000000*Year_TS+10000*Month_TS+100*Day_TS+HrQr_TS
	NowDateTime=1000000*Year+10000*Month+100*Day+HrQr
	IF (NowDateTime_TS==NowDateTime) THEN
		Write (30,300) Year,Month,Day,HrQr,Variable(j),Quality_Code(j)
		IF (Dt < 1.0 .AND. HrQr-int(HrQr)==0.0 .AND. (i+3)<=Nr) THEN  !==> Converting 15min to hourly time series
			IF (Quality_Code(j)/=-1 .AND. Quality_Code(j+1)/=-1 .AND. Quality_Code(j+2)/=-1 .AND. Quality_Code(j+3)/=-1) THEN
				Variable_Hourly(j)=Variable(j)+Variable(j+1)+Variable(j+2)+Variable(j+3)
				Write (40,400) Year_TS,Month_TS,Day_TS,HrQr_TS,Variable_Hourly(j),Quality_Code(j)
			ELSE
				Write (40,402) Year_TS,Month_TS,Day_TS,HrQr_TS,Gap,Gap
			ENDIF
		ENDIF
		j=j+1
		If (j<=Nr_Data) READ (20,*) Year,Month,Day,HrQr,Variable(j),Quality_Code(j)	!,Quarters

	ELSE
		Write (30,401) Year_TS,Month_TS,Day_TS,HrQr_TS,Gap,Gap
	ENDIF
ENDDO
Print*, 'results are stored in the file:'
Print*, '          ',Arranged_Gapless_Timeseries
Print*
Print*
Print*
300	FORMAT(1x,I4,2x,2(I2.2,2x),F5.2,2x,F8.3,2x,I7)
400	FORMAT(1x,I4,2x,2(I2.2,2x),F5.0,2x,F8.3,2x,I7)
401	FORMAT(1x,I4,2x,2(I2.2,2x),F5.2,2x,I8,I7)
402	FORMAT(1x,I4,2x,2(I2.2,2x),F5.0,2x,I8,I7)
CLOSE (10)
CLOSE (20)
CLOSE (30)
CLOSE (40)
IF (ALLOCATED (Variable_Hourly)) DEALLOCATE (Variable_Hourly)
IF (ALLOCATED(Quality_Code))  DEALLOCATE (Quality_Code)
IF (ALLOCATED(Variable))  DEALLOCATE (Variable)
PRINT*, CHAR(7)

! Last update 28/05/2018
!--------------------- T H E  E N D ----------------------

!==========================================================
		END PROGRAM VMM_15min2HourlyData
!==========================================================
