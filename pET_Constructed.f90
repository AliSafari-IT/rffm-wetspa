		PROGRAM VMM_15min2HourlyData
!==========================================================
INTEGER 		:: i,m,d,h,Q,Qr,Repeat_Nr,AAA,Gap,Nr_Hours,NoValue
INTEGER 		:: Nr_TS,StartTime,EndTime,InitialYear,Years
INTEGER 		:: StartYear,StartMonth,StartDay,StartHour,StartQuarter
INTEGER 		:: EndYear,EndMonth,EndDay,Endhour,EndQuarter
INTEGER			:: Year,Month,Day
INTEGER			:: Quality_Code
INTEGER			:: Year_Template,Month_Template,Day_Template,Hour_Template,Quarters_Template
INTEGER			:: InpFile_NoExt,InpFile_Length !Length of filenames
INTEGER 		:: MON(12)		!to fill days of each month
INTEGER*8 		:: Nr

INTEGER,ALLOCATABLE	:: Month_Nr(:)

REAL, ALLOCATABLE	:: Variable(:),Variable_Hourly(:)
REAL*8			:: DateTime,StartDateTime,EndDateTime,NowDateTime,NowDateTime_TS
REAL			:: HrQr,HrQr_TS
REAL			:: StartHrQr,EndHrQr,Quarter(4),Dt
REAL			:: pET_ave(12)

Character*1		:: LChoice
Character*2		:: StartM,StartD,StartH,StartQ,EndM,EndD,EndH,EndQ
Character*4		:: StartY,EndY
Character*12		:: DateTime_Data,DateTime_Template,DATE_TIME,DATE_TIME_TS
Character*15		:: help,xx,yy,yyyy,MM,DD,HH
Character*15		:: FMT_Huge,BBB
Character*36		:: Filename,Hourly_Template,Quarterly_template
Character*120		:: FileName_rawDATA,Quarterly_rawDATA,Constructed_Timeseries,TS_QuarterlyTemplate,zz,Response
Character*120		:: Arranged_Constructed_Timeseries,Arranged_Quarterly
FMT_Huge='99999999'
Repeat_Nr=64
DATA (MON(i),i=1,12)/31,28,31,30,31,30,31,31,30,31,30,31/
!======> Convert "FMT_Huge" string to a numeric value: Character-to-integer conversion
READ (FMT_Huge,'(I10)') Nr
Quarter(1)=0.0
Quarter(2)=0.25
Quarter(3)=0.50
Quarter(4)=0.75
!---------------------------------------------------------------
Print*
Print*
Write(*,*) REPEAT("-", Repeat_Nr)
Print*,"                                                        "
Print*," Constructing missing pET data for HOURLY and daily time steps! "
Print*,"                                                        "
Print*,"                                                        "
Print*,"   Developed by Ali Safari                     "
Print*,"   29 May 2018 / Brussels                      "
Print*,"                                                        "
Write(*,*) REPEAT("-", Repeat_Nr)
Print*
Print*
Print*,' the input file should have the following format (columns): '
Print*,' For hourly time series:'
Print*,' Year  MM  DD  HH  DateTime  pET'
Print*
Print*,' For 15-Minutes time series:'
Print*,' Year  MM  DD  H.Q.	pET 	(*:Hour.quarter=> 6 and 15 minutes ==> 6.25'
Print*
Print*
Print*

!Print*,'Enter the data file for checking gaps in the time series:'
!Print*
!READ*,FileName_rawDATA
FileName_rawDATA='pET.txt'
!------------------------- S T A R T ----------------------
Allocate	(Month_Nr(Nr))

DO i=1,12
	pET_ave (i) = 0.0
ENDDO
DO i=1,Nr
	Month_Nr(i) = 0
ENDDO
Nr_Data=0

OPEN (10,FILE='pET.txt',Action='READ',STATUS='old' )
READ (10,*)
DO i=1,Nr
	READ (10,*,END=100) help,Month,help,help,pET
	Nr_Data=Nr_Data+1
	IF (Month==ii) THEN
		pET_ave (Month) = pET_ave (Month) + pET
		Month_Nr(Month) = Month_Nr(Month) + 1
	ENDIF
ENDDO
100	Continue
Close(10)

Do i=1,12
	pET_ave (i)= pET_ave (i) /Month_Nr(i)	
ENDDO		

Arranged_Constructed_Timeseries=Trim(FileName_rawDATA)//'_Constructed.txt'
OPEN (10,FILE=FileName_rawDATA,Action='READ',STATUS='old' )
READ (10,*)
OPEN (20,FILE=Arranged_Constructed_Timeseries,Action='WRITE')
Write(20,'(A100)') "Year  MM  DD  H.Q  Variable Quality_Code	*(Gaps are shown as -2 and Missing values as -1 in quality codes.)"
DO i=1,Nr_Data
	READ (10,*)Year,Month,Day,HrQr,pET,Quality_Code
	IF (pET==-1 .OR. pET==-2) pET=pET_ave (Month)
	Write (20,200) Year,Month,Day,HrQr,pET,Quality_Code
ENDDO
200	FORMAT(1x,I4,2x,2(I2.2,2x),F5.2,2x,F9.4,2x,I7)
CLOSE (10)
CLOSE (20)

Print*, 'results are stored in the file:'
Print*, '          ',Arranged_Constructed_Timeseries
Print*
Print*
Print*
PRINT*, CHAR(7)

! Last update 28/05/2018
!--------------------- T H E  E N D ----------------------

!==========================================================
		END PROGRAM VMM_15min2HourlyData
!==========================================================
