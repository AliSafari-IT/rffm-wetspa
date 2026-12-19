PROGRAM Arranging_TimeSeries

!=========================================================
!                                                        !
!        Arranging hourly & quarterly time series        !
!                                                        !
!                                                        !
!  Developed by Ali Safari                               !
!  18 May 2018 / Brussels                                !
!                                                        !
!=========================================================

INTEGER 			:: i,j,m,n,Nr_TS,AA,BB,Gap
INTEGER 			:: StartTime,EndTime,InitialYear
INTEGER				:: Date_Quarterly,Date_Hourly
INTEGER				:: StartDate_Quarterly,EndDate_Quarterly,StartDate_Hourly,EndDate_Hourly

INTEGER 			:: Ldate,TimeDiff,StartYear,EndYear,StartDate,EndDate
INTEGER, ALLOCATABLE		:: Year_Data(:),Month_Data(:),Day_Data(:),Hour_Data(:)
INTEGER, ALLOCATABLE		:: Year_Bench(:),Month_Bench(:),Day_Bench(:),Hour_Bench(:),Quarter_Bench(:),Quality_Code(:)
INTEGER, ALLOCATABLE		:: Quarter_Data(:),Date_Data(:)
INTEGER, ALLOCATABLE		:: DateValue_Data(:),DateValue_Bench(:),BenchNR(:), DataNR(:)

REAL, ALLOCATABLE		:: Variable(:)

CHARACTER(len=15)		:: FMT_Huge,help,xx,yy,zz,Response,Quarter(4)
!CHARACTER*12, ALLOCATABLE	:: DateValue_Data(:),DateValue_Bench(:)
FMT_Huge='9999999'
!*****************************************************************
Call system ("CLS")
Quarter(1)='00'
Quarter(2)='15'
Quarter(3)='30'
Quarter(4)='45'
Print*,"==========================================================="
Print*,"                                                        "
Print*," Creating arranged Hourly and Quarterly Time Series     "
Print*,"                                                        "
Print*,"                                                        "
Print*," Developed by Ali Safari                                "
Print*," 18 May 2018 / Brussels                                 "
Print*,"                                                        "
Print*,"==========================================================="
Print*

Print*
Print*
print*,'Is your time series hourly based or quarterly based?'
print*,'Press "H" if it''s hourly or "Q" if it''s quarterly.'
read*,Response
Print*
IF  (Response=='H' .or. Response=='h') THEN
	Call system ("CLS")
	Print*
	Print*
	Print*
	Print*,'     Arranging HOURLY time series'
	Print*	
	Print*,' Provide the base time series as .\TS_HourlyTemplate.TXT.'
	Print*,' It is the output of the program TS_BenchTime.exe'
	Print*
	Print*,' Provide your data time series as .\Data_Hourly.txt'
	Print*,' the data file should have the following format (columns): '
	Print*,' Year Month Day Hour DateValue Variable Quality_Code'
	Print*
	Print*
	Print*
	!======> Convert "FMT_Huge" string to a numeric value: Character-to-integer conversion
	READ (FMT_Huge,'(I10)') Nr
	OPEN (10,FILE='.\TS_HourlyTemplate.TXT',STATUS='old' )
	N_Bench=0
	Do
		Read (10,*,END=100)
		N_Bench=N_Bench+1
	ENDDO
100	N_Bench=N_Bench-1
	Close (10)

	OPEN (20,FILE='.\Data_Hourly.txt',STATUS='old')
	N_Data=0
	Do
		Read (20,*,END=200)
		N_Data=N_Data+1
	ENDDO
200	N_Data=N_Data-1
	Close (20)
!----------=============> Allocating Memories
	Allocate	(Year_Data(N_Data),Month_Data(N_Data),Day_Data(N_Data),Hour_Data(N_Data),Quarter_Data(N_Data))
	Allocate	(DateValue_Data(N_Data),DateValue_Bench(N_Bench),BenchNR(N_Bench), DataNR(N_Data))
	Allocate	(Year_Bench(N_Bench),Month_Bench(N_Bench),Day_Bench(N_Bench),Hour_Bench(N_Bench),Quarter_Bench(N_Bench))
	Allocate	(Variable(N_Data),Quality_Code(N_Data),Date_Data(N_Data))
	! -----------------------------------------------------------------
	OPEN (10,FILE='.\TS_HourlyTemplate.TXT',STATUS='old' )
	READ (10,*)
	DO i=1,N_Bench
		READ (10,*) Year_Bench(i),Month_Bench(i),Day_Bench(i),Hour_Bench(i)
		BenchNR(i)=i
	ENDDO
	Close (10)

	OPEN (20,FILE='.\Data_Hourly.txt',STATUS='old' )
	READ (20,*)
	DO i=1,N_Data
		READ (20,*) Year_Data(i),Month_Data(i),Day_Data(i),Hour_Data(i),help,Variable(i),Quality_Code(i)
		DataNR(i)=i
		StartYear=Year_Data(1)
		EndYear=Year_Data(i)
		StartDate=Year_Data(1)*1000000+Month_Data(1)*10000+Day_Data(1)*100+Hour_Data(i)
		EndDate=Year_Data(i)*1000000+Month_Data(i)*10000+Day_Data(i)*100+Hour_Data(i)
	ENDDO
	Close (20)
	!======> Convert "StartYear" numeric value to a string: Integer-to-Character conversion
	 ! Convert a value to a formatted string
	WRITE (xx,'(I4)') StartYear
	WRITE (yy,'(I4)') EndYear
	zz = trim(xx)//'-'// trim(yy)
	Print*, "Arranging data for the period of: ", zz
	Print*
	Print*
	OPEN (30,FILE='.\Arranged_Hourly_'//Trim(zz)//'.TXT')
	Write(30,*) "Year  MM  DD  HH     Variable Quality_Code		*(Gap & NoData are shown with -2)"
	j=1
	Gap=-2
	DO i=1, N_Bench
		IF(Year_Bench(i)==Year_Data(j)) THEN
			IF(Month_Bench(i)==Month_Data(j)) THEN
				IF(Day_Bench(i)==Day_Data(j)) THEN
					IF(Hour_Bench(i)==Hour_Data(j)) THEN
						Write (30,300) Year_Bench(i),Month_Bench(i),Day_Bench(i),Hour_Bench(i),Variable(j),Quality_Code(j)
						j=j+1
					ELSE
						Write (30,400) Year_Bench(i),Month_Bench(i),Day_Bench(i),Hour_Bench(i),Gap,Gap
					ENDIF
				ELSE
					Write (30,400) Year_Bench(i),Month_Bench(i),Day_Bench(i),Hour_Bench(i),Gap,Gap
				ENDIF
			ELSE
				Write (30,400) Year_Bench(i),Month_Bench(i),Day_Bench(i),Hour_Bench(i),Gap,Gap
			ENDIF
		ELSE
			Write (30,400) Year_Bench(i),Month_Bench(i),Day_Bench(i),Hour_Bench(i),Gap,Gap
		ENDIF
	ENDDO
	Print*, 'results are stored in the file:'
	Print*, '          .\Arranged_Hourly_'//Trim(zz)//'.TXT'
	Print*
	Print*
	Print*
ELSEIF  (Response=='Q' .or. Response=='q') THEN
	Call system ("CLS")
	Print*
	Print*
	Print*
	Print*,'     Arranging QUARTERLY time series'
	Print*	
	Print*,' Provide the base time series as .\TS_QuarterlyTemplate.TXT.'
	Print*,' It is the output of the program TS_BenchTime.exe'
	Print*
	Print*,' Provide your data time series as .\Data_QUARTERLY.txt'
	Print*,' the data file should have the following format (columns): '
	Print*,' Year Month Day Hour Quarter DateValue Variable Quality Code'
	Print*
	Print*
	Print*
	!======> Convert "FMT_Huge" string to a numeric value: Character-to-integer conversion
	READ (FMT_Huge,'(I10)') Nr
	OPEN (10,FILE='.\TS_QuarterlyTemplate.TXT',STATUS='old' )
	N_Bench=0
	Do
		Read (10,*,END=150)
		N_Bench=N_Bench+1
	ENDDO
150	N_Bench=N_Bench-1
	Close (10)

	OPEN (20,FILE='.\Data_Quarterly.txt',STATUS='old')
	N_Data=0
	Do
		Read (20,*,END=250)
		N_Data=N_Data+1
	ENDDO
250	N_Data=N_Data-1
	Close (20)
!----------=============> Allocating Memories
	Allocate	(Year_Data(N_Data),Month_Data(N_Data),Day_Data(N_Data),Hour_Data(N_Data),Quarter_Data(N_Data))
	Allocate	(DateValue_Data(N_Data),DateValue_Bench(N_Bench))
	Allocate	(Year_Bench(N_Bench),Month_Bench(N_Bench),Day_Bench(N_Bench),Hour_Bench(N_Bench),Quarter_Bench(N_Bench))
	Allocate	(Variable(N_Data),Quality_Code(N_Data),Date_Data(N_Data))
	! -----------------------------------------------------------------
	OPEN (10,FILE='.\TS_QuarterlyTemplate.TXT',STATUS='old' )
	READ (10,*)
	DO i=1,N_Bench
		READ (10,*) Year_Bench(i),Month_Bench(i),Day_Bench(i),Hour_Bench(i),Quarter_Bench(i)
	ENDDO
	Close (10)

	OPEN (20,FILE='.\Data_Quarterly.txt',STATUS='old' )
	READ (20,*)
	DO i=1,N_Data
		READ (20,*) Year_Data(i),Month_Data(i),Day_Data(i),Hour_Data(i),Quarter_Data(i),help,Variable(i),Quality_Code(i)
		StartYear=Year_Data(1)
		EndYear=Year_Data(i)
		StartDate_Quarterly=DateValue_Data(1)
		EndDate_Quarterly=DateValue_Data(i)
!		READ (DateValue_Data(i),'(I12)') Date_Data(i)
	ENDDO 
!	READ (DateValue_Data(1),'(I12)') StartDate_Quarterly
!	READ (DateValue_Data(N_Data),'(I12)') EndDate_Quarterly
!	Print*,StartDate_Quarterly,EndDate_Quarterly
	Close (20)
	!======> Convert "StartYear" numeric value to a string: Integer-to-Character conversion
	 ! Convert a value to a formatted string
	WRITE (xx,'(I4)') StartYear
	WRITE (yy,'(I4)') EndYear
	zz = trim(xx)//'-'// trim(yy)
	Print*, "Arranging data for the period of: ", zz
	Print*
	Print*
	OPEN (30,FILE='.\Arranged_Quarterly_'//Trim(zz)//'.TXT')
	Write(30,*) "Year  MM  DD  HH  QQ     Variable Quality_Code		*(Gap & NoData are shown with -2)"
	j=1
	Gap=-2
	DO i=1, N_Bench
		IF(Year_Bench(i)==Year_Data(j)) THEN
			IF(Month_Bench(i)==Month_Data(j)) THEN
				IF(Day_Bench(i)==Day_Data(j)) THEN
					IF(Hour_Bench(i)==Hour_Data(j)) THEN
						IF(Quarter_Bench(i)==Quarter_Data(j)) THEN
							Write (30,500) Year_Bench(i),Month_Bench(i),Day_Bench(i),Hour_Bench(i),Quarter_Bench(i),Variable(j),Quality_Code(j)
							j=j+1
						ELSE
							AA=-1
							BB=-9
							Write (30,600) Year_Bench(i),Month_Bench(i),Day_Bench(i),Hour_Bench(i),Quarter_Bench(i),Gap,Gap
						ENDIF
					ELSE
						AA=-1
						BB=-9
						Write (30,600) Year_Bench(i),Month_Bench(i),Day_Bench(i),Hour_Bench(i),Quarter_Bench(i),Gap,Gap
					ENDIF
				ELSE
					AA=-1
					BB=-9
					Write (30,600) Year_Bench(i),Month_Bench(i),Day_Bench(i),Hour_Bench(i),Quarter_Bench(i),Gap,Gap
				ENDIF
			ELSE
				AA=-1
				BB=-9
				Write (30,600) Year_Bench(i),Month_Bench(i),Day_Bench(i),Hour_Bench(i),Quarter_Bench(i),Gap,Gap
			ENDIF
		ELSE
			AA=-1
			BB=-9
			Write (30,600) Year_Bench(i),Month_Bench(i),Day_Bench(i),Hour_Bench(i),Quarter_Bench(i),Gap,Gap
		ENDIF
	ENDDO
	Print*, '          .\Arranged_Quarterly_'//Trim(zz)//'.TXT'
	Print*
	Print*
	Print*
ELSE
	STOP
ENDIF
300	FORMAT(1x,I4,2x,3(I2.2,2x),F12.3,2x,I7)
400	FORMAT(1x,I4,2x,3(I2.2,2x),I10,2x,I10)
500	FORMAT(1x,I4,2x,4(I2.2,2x),F12.3,2x,I7)
600	FORMAT(1x,I4,2x,4(I2.2,2x),I10,2x,I10)
CLOSE (30)

PRINT*, CHAR(7)

END PROGRAM Arranging_TimeSeries
