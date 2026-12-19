PROGRAM VMM_Evaluation_2018a

!         evaluate model performance
!		Input files
!		from subdirectory E:\Input\       
	!	1. P.txt, rainfall measurmeNts
	!	2. Pet.txt, poteNtial evapotranspiration series
	!	3. Q.txt, discharge measurmeNts
	!	4. Input.txt, Input parameters
!		from subdirectory E:\output\
	!	4. q_tot.txt, simulated outflow hydrograph
	!	5. balance.txt, simulated watershed water balance
!		from subdirectory D:\ham\aa\arcviewl\ascii\
	!	6. watershed.asc, definition of subwatershed
	!	7. Thiessen_P.asc, Thiessen polygon for precipitation
	!	8. Thiessen_E.asc, Thiessen polygon for evaporation
!		output files (stored in the subdirectory E:\output\)
	!	1. evaluation.txt, results of model evaluation
CHARACTER (LEN=15) :: HELP, HELP10

REAL:: Time_of_Writing
!========================================================================!
!========================================================================!
!========================================================================!
	
OPEN (10,FILE='..\..\ArcView\ASCII\watershed.asc',STATUS='old')
	READ (10,*) help, ncols	!number of columns
	READ (10,*) help, nrows	!number of rows
	DO i=1,2
		READ (10,*)
	ENDDO
	READ (10,*) help, nsize								!Cell size
CLOSE (10)

OPEN (20,FILE='..\..\Model\Input\Input.txt',STATUS='old')
	READ (20,*)
	READ (20,*) dt										!time interval
CLOSE (20)


CALL HEADER(nrows,ncols,dt,nsize,Nq, Np, Ne,Nt, NpS, NeS, ly1,ly2,lm1,lm2,ld1,ld2,lh1,lh2)
CALL PERFORMANCE(ncols,nrows,nsize,Nt,Ne,Nq,Np,NpS,NeS,dt,ly1,ly2,lm1,lm2,ld1,ld2,lh1,lh2)

WRITE (*,*) 
WRITE (*,*) 
WRITE (*,*) "Program terminated successfully!"
WRITE (*,*) 

END PROGRAM
!========================================================================!
!========================================================================!
SUBROUTINE HEADER(nrows,ncols,dt,nsize,Nq, Np,Ne, Nt, NpS, NeS, ly1,ly2,lm1,lm2,ld1,ld2,lh1,lh2)
!	calculate data length and station numbers

Character (len=15) :: help
Integer :: Nq, Np,Ne, Nt, NpS, NeS
Integer :: Thiessen_P(nrows,ncols),Thiessen_E(nrows,ncols)
!========================================================================!

OPEN (10, FILE='..\..\Model\Input\Q.txt',STATUS='old')
OPEN (20, FILE='..\..\Model\Input\Pet.txt',STATUS='old')
OPEN (30, FILE='..\..\Model\Input\P.txt',STATUS='old')

	READ (10,*)
	READ (10,*) ly1,lm1,ld1,lh1
	Nq=1		!length of discharge time series
	DO
		READ (10,*,END=10000) ly2,lm2,ld2,lh2
		Nq=Nq+1
	ENDDO
10000	Continue

	Ne=0		!length of evaporation time series
	DO
		READ (20,*,END=10500)
		Ne=Ne+1
	ENDDO
10500	Ne=Ne-1


	Np=0		!length of precipitation time series
	DO
		READ (30,*,END=11000) 
		Np = Np + 1
	ENDDO
11000	Np = Np - 1
	Nt=MIN(Nq,Np)

CLOSE (10)
CLOSE (20)
CLOSE (30)

OPEN (40,FILE='..\..\ArcView\ASCII\Thiessen_P.asc',STATUS='old')
OPEN (50,FILE='..\..\ArcView\ASCII\Thiessen_E.asc',STATUS='old')

	NpS=0
	NeS=0

	DO i=1,6
		READ (40,*)
		READ (50,*)
	ENDDO

	DO i=1, nrows
		READ (40,*) (Thiessen_P(i,j),j=1,ncols)
		READ (50,*) (Thiessen_E(i,j),j=1,ncols)
		DO j=1,ncols
			NpS=MAX(NpS,Thiessen_P(i,j))
			NeS=MAX(NeS,Thiessen_E(i,j))
		ENDDO
	ENDDO
CLOSE (40)
CLOSE (50)

DO i=1,6
	PRINT*, ' '
ENDDO
PRINT*, '       ------------------------------------------------'
PRINT*, ' '
PRINT*, '           Comprehensive Model Performance Evaluation'
PRINT*, '        '
PRINT*, '        '
PRINT*, '       ------------------------------------------------'
PRINT*, ' '
PRINT*, 'Results are given in ..\Model\Output\Comprehensive_Model_Evaluation.txt'
PRINT*, ' '
PRINT*, ' '
PRINT*, ' '
PRINT*, ' Last up-date: APR. 2018'
PRINT*, ' Compiled by MinGW/GFortran v5.0.3'
PRINT*, ' '
PRINT*, ' '
RETURN
END

!========================================================================!
!========================================================================!
!========================================================================!
SUBROUTINE PERFORMANCE(ncols,nrows,nsize,Nt,Ne,Nq,Np,NpS,NeS,dt,&
ly1,ly2,lm1,lm2,ld1,ld2,lh1,lh2)
!		evaluate model performance
Integer :: shed(nrows,ncols)		!watershed
Integer :: year(Nt),Month(Nt),Day(Nt),Hour(Nt),second
Integer:: Timesteps, EventNr, Tobs, Tsim, TimeDif, Nt, Nt0, Nt1, Nt2
Integer:: EndHydrograph,ObsPeakTime,SimPeakTime,z,zz,zzz

REAL :: Rain(Nt,NpS),PET(Nt,NeS)		!measured precipitation and Potential Evapotranspiration
REAL :: Weight_p(NpS),Weight_e(NeS)		!weight of rainfall and pet polygon
REAL :: Pm(Nt),Em(Nt)			!mean precipitation and pet 
REAL :: qc(Nt),Qm(0:Nt)			!calculated and measured discharge
REAL :: rs(Nt),ri(Nt),rg(Nt)	!surface runoff, interflow and baseflow
REAL :: rt(Nt),gt(Nt)			!total runoff and groundwater storage
REAL :: Interc(Nt),sm(Nt)		!interception and soil moisture
REAL :: infil(Nt),ec(Nt)		!infiltration and evaprotranspiration
REAL :: perco(Nt)				!percolation
REAL :: ki_sub,kg_tot,k_ss,K_Ep,g0,g_Max,T0,g01,g_Max1
REAL :: K_Snow,k_rain,k_run,P_Max,P_Max1,Rainfall
REAL :: T_Pm1, T_Em1, T_Qmh1, T_Qm1, Qpo, Qps, PeakDif
REAL:: qc_mmh(Nt), qm_mmh(Nt)
REAL:: Mqs, Mqc, M_correl, RMSE_mmh, ABS_Error, MAE, RMSE,MeanObservedFlow
REAL:: MSE_mmh, MSE,MAX_stdev, MIN_stdev, Inter1, Inter2, Inter_value, Qpeak
REAL::FlowCondition(10)

CHARACTER (LEN=10) 		:: Performance_Category
CHARACTER (LEN=10), DIMENSION(5):: Performance_Array

CHARACTER(8)  :: date
CHARACTER(10) :: time
CHARACTER(5)  :: zone
INTEGER,dimension(8) :: values
!==================================================

Ldate1=ly1*1000000+lm1*10000+ld1*100+lh1
Ldate2=ly2*1000000+lm2*10000+ld2*100+lh2

OPEN (10, FILE='..\..\ArcView\ASCII\Watershed.asc',STATUS='old')
OPEN (20, FILE='..\..\ArcView\ASCII\Thiessen_P.asc',STATUS='old')
OPEN (30, FILE='..\..\ArcView\ASCII\Thiessen_E.asc',STATUS='old')
OPEN (40, FILE='..\..\Model\Input\P.txt',STATUS='old')
OPEN (50, FILE='..\..\Model\Input\Pet.txt',STATUS='old')
OPEN (60, FILE='..\..\Model\Input\Q.txt',STATUS='old')
OPEN (70, FILE='..\..\Model\Output\Balance.txt',STATUS='old')
OPEN (80, FILE='..\..\Model\Output\Q_tot.txt',STATUS='old')
OPEN (90, FILE='..\..\Model\Output\Comprehensive_Model_Evaluation.txt')

!	watershed area
Cell=0.0

DO i=1,6
	READ(10,*)
ENDDO

DO i=1,nrows
	READ (10,*) (shed(i,j),j=1,ncols)
	DO j=1,ncols
		if (shed(i,j)>0) THEN
			Cell = Cell + 1.0
		ENDIF 
	ENDDO			
ENDDO
CLOSE (10)

T_Area = Cell * (nsize * nsize) / 1000000.0			!watershed area
        
WRITE (90,120) T_Area
120     FORMAT ("Watershed:                                              Area=",f10.3," (km^2)")
WRITE (90,*)"=================================================================================================================="
  
OPEN (100,FILE='..\..\Model\Input\Input.txt',STATUS='old')
READ (100,*)
READ (100,*) dt	!Modeling timestep
READ (100,*)
READ (100,*) ki_sub,kg_tot,k_ss,K_Ep,g0,g_Max,T0,K_Snow,k_rain,k_run,P_Max		!global parameters

WRITE (90,12000)'     Ki      Kg       K_ss     K_ep       g0     g_Max     T0     K_Snow   k_rain    k_run    P_MAX  '
12000	FORMAT (a99)

WRITE (90,13000) ki_sub,kg_tot,k_ss,K_Ep,g0,g_Max,T0,K_Snow,k_rain,k_run,P_Max
13000  FORMAT (1f9.3,1f9.5,1f9.4,1f9.4,2f9.1,1f9.2,1f9.3,1f9.5,1f9.5,1f9.1)
CLOSE (100)
WRITE (90,*)"=================================================================================================================="
!***********************************************
!	Weight of precipitation Thiessen polygon
DO i=1,NpS
	Weight_p(i)=0.0
ENDDO

DO i=1,6
	READ(20,*)
ENDDO

DO i=1,nrows
	READ (20,*) (shed(i,j),j=1,ncols)
	DO j=1,ncols
		IF (shed(i,j)>0) THEN
			Weight_p(shed(i,j)) = Weight_p(shed(i,j))+1.0
		ENDIF
	ENDDO			
ENDDO

DO i=1,NpS
	Weight_p(i)=Weight_p(i)/Cell
ENDDO
CLOSE (20)
!***********************************************
!	Weight of evaporation Thiessen polygon
DO i=1,NeS
	Weight_e(i)=0.0
ENDDO

DO i=1,6
	READ(30,*)
ENDDO

DO i=1,nrows
	READ (30,*) (shed(i,j),j=1,ncols)
	DO j=1,ncols
		if (shed(i,j)>0) THEN
			Weight_e(shed(i,j))=Weight_e(shed(i,j))+1.0
		ENDIF
	ENDDO			
ENDDO

DO i=1,NeS
	Weight_e(i)=Weight_e(i)/Cell
ENDDO
CLOSE (30)
!***********************************************
!	READ measured data		
READ(40,*)
READ(50,*)
READ(60,*)

Ldate=0
Nt1=0
Nt2=0

DO i=1, Nt
	Pm(i)=0.0
	Em(i)=0.0
	READ (40,*) Year(i), Month(i), Day(i), Hour(i), (Rain(i,j),j=1,NpS)
	READ (50,*) help,help,help,help,(PET(i,j),j=1,NeS)
	READ (60,*) help,help,help,help, Qm(i)
	
	Ldate=year(i)*1000000+Month(i)*10000+Day(i)*100+Hour(i)
	
	IF (Ldate==Ldate1) THEN
		Nt1=i
	ENDIF
	IF (Ldate==Ldate2) THEN
		Nt2=i
	ENDIF
	
	DO j=1,NpS
		IF (Qm(i)>0.0) THEN
			Pm(i) = Pm(i) + Rain(i,j) * Weight_p(j)
		ENDIF
	ENDDO
	
	DO j=1,NeS
		if (Qm(i)>0.0) THEN
			Em(i)=Em(i)+PET(i,j)*Weight_e(j)
		ENDIF
	ENDDO
ENDDO
CLOSE (40)
CLOSE (50)
CLOSE (60)
!***********************************************
!                  analysis of measured data
WRITE (90,*) "Period of missing discharge data"
T_Pm=0.0									!total rainfall
T_Em=0.0									!total pet
T_Qm=0.0									!total discharge
Pmax=0.0									!Maximum rainfall
Emax=0.0									!Maximum pet
Qmax=0.0									!MAXmum discharge
Nt0=0
DO i=1,Nt
	Ldate=year(i)*1000000+Month(i)*10000+Day(i)*100+Hour(i)
	if (Ldate>=Ldate1 .and. Ldate<=Ldate2) THEN
		if (Qm(i)>0.0) THEN				!missing discharge data
			Nt0=Nt0+1
			Pmax=MAX(Pmax,Pm(i))						
			Emax=MAX(Emax,Em(i))
			Qmax=MAX(Qmax,Qm(i))
			if (Qm(i-1)<=0.0 .and. i>1) THEN
				my2=year(i-1)
				mm2=Month(i-1)
				md2=Day(i-1)
				mh2=Hour(i-1)
				WRITE (90,210) md1,mm1,my1,mh1,md2,mm2,my2,mh2
			ENDIF
			T_Pm=T_Pm+Pm(i)
			T_Em=T_Em+Em(i)
			T_Qm=T_Qm+Qm(i)
		ELSE
			if (Qm(i-1)>0.0) THEN
				my1=year(i)
				mm1=Month(i)
				md1=Day(i)
				mh1=Hour(i)
			ENDIF
		ENDIF
	ENDIF
ENDDO

WRITE (90,*)

If ((Nt-Nt0)==0) THEN 
	WRITE (90,*)
	WRITE (90,*) " 		No missing Data!"
	WRITE (90,*)
ENDIF

WRITE (90,*) "Period of simulation"
WRITE (90,210) ld1,lm1,ly1,lh1,ld2,lm2,ly2,lh2
210	FORMAT ( " from ",i2,"/",i2,"/",i4," :",i2," to ",i2,"/",i2,"/",i4," :",i2)
WRITE (90,*)"=================================================================================================================="
em_perc=T_Em/T_Pm*100.0					!pet perceNtage of P
pm_mean=T_Pm/Nt0							!mean precipitation
em_mean=T_Em/Nt0							!mean pet
Qm_mean=T_Qm/Nt0
T_Qmh=T_Qm/T_Area/1000.0*3600.0*dt
qmh_perc=T_Qmh/T_Pm*100.0					!dischage perceNtage of p	
qmh_mean=Qm_mean/T_Area/1000.0*3600.0*dt	!mean discharge
qmh_MAX=Qmax/T_Area/1000.0*3600.0*dt		!Maximum discharge in mm
WRITE (90,*) "Measured precipitation, evaporation and discharge"
WRITE (90,*) "                  P(mm)        Em(mm)        Qm(mm)      Qm(m3/s)"
WRITE (90,220) T_Pm,T_Em,T_Qmh,T_Qm
WRITE (90,230) em_perc,qmh_perc
WRITE (90,240) pm_mean,em_mean,qmh_mean,Qm_mean
WRITE (90,250) Pmax,Emax,qmh_MAX,Qmax
WRITE (90,*)"=================================================================================================================="
220	FORMAT ("Sum       ",4f14.0)
230	FORMAT ("% of P	      ----------",2f14.3,"     ---------")
240	FORMAT ("Mean      ",4f14.3)
250	FORMAT ("Max       ",4f14.3)
!***********************************************
!     Water balance analysis for model simulation
T_Pm=0.0	!total precipitation
t_ic=0.0	!total interception
t_sc=0.0	!soil moisture
t_fc=0.0	!total infiltration
t_ec=0.0	!total evapotranspiration
t_per=0.0	!total percolation
t_rs=0.0	!total surface runoff
t_ri=0.0	!total interflow
t_rg=0.0	!total groundwater flow
t_rc=0.0	!total runoff
t_gc=0.0	!groundwater storage
d_Pmax=0.0	!Maximum precipitation
d_Imax=0.0	!Maximum interception
d_Smax=0.0	!Maximum soil moisture
d_Fmax=0.0	!Maximum infiltration
d_Emax=0.0	!Maximum evapotranspiration
d_perMAX=0.0	!Maximum percolation
d_RSmax=0.0	!MAXmum surface runoff
d_RImax=0.0	!MAXmum interflow
d_RGmax=0.0	!Maximum groundwater flow
d_RCmax=0.0	!Maximum runoff
d_GCmax=0.0	!Maximum groundwater storage

READ (70,*)
DO i=1,Nt
	READ (70,*) help,help,help,help,Pm(i),Interc(i),sm(i),infil(i),ec(i),perco(i),rs(i),ri(i),rg(i),rt(i),gt(i)
	Ldate=year(i)*1000000+Month(i)*10000+Day(i)*100+Hour(i)
	IF (Ldate>=Ldate1 .and. Ldate<=Ldate2) THEN
		IF (Qm(i)>0.0) THEN
			T_Pm=T_Pm+Pm(i)
			t_ic=t_ic+Interc(i)
			t_sc=t_sc+sm(i)
			t_fc=t_fc+infil(i)
			t_ec=t_ec+ec(i)
			t_per=t_per+perco(i)
			t_rs=t_rs+rs(i)
			t_ri=t_ri+ri(i)
			t_rg=t_rg+rg(i)
			t_rc=t_rc+rt(i)
			t_gc=t_gc+gt(i)
			d_Pmax=MAX(d_Pmax,Pm(i))
			d_Imax=MAX(d_Imax,Interc(i))
			d_Smax=MAX(d_Smax,sm(i))
			d_Fmax=MAX(d_Fmax,infil(i))
			d_Emax=MAX(d_Emax,ec(i))
			d_perMAX=MAX(d_perMAX,perco(i))
			d_RSmax=MAX(d_RSmax,rs(i))
			d_RImax=MAX(d_RImax,ri(i))
			d_RGmax=MAX(d_RGmax,rg(i))
			d_RCmax=MAX(d_RCmax,rt(i))
			d_GCmax=MAX(d_GCmax,gt(i))
		ENDIF
	ENDIF
ENDDO

delta_s=sm(Nt2)-sm(Nt1)				!soil moisture difference
delta_g=gt(Nt2)-gt(Nt1)				!groundwater storage difference
perc_ic=t_ic/T_Pm*100.0				!perceNtage of interception
perc_sc=delta_s/T_Pm*100.0			!perceNtage of moisture difference
perc_fc=t_fc/T_Pm*100.0				!perceNtage of infiltration
perc_ec=t_ec/T_Pm*100.0				!perceNtage of evaprotranspiration
perc_per=t_per/T_Pm*100.0				!perceNtage of percolation
perc_rs=t_rs/T_Pm*100.0				!perceNtage of surface runoff
perc_ri=t_ri/T_Pm*100.0				!perceNtage of interflow
perc_rg=t_rg/T_Pm*100.0				!perceNtage of groundwater flow
perc_rc=t_rc/T_Pm*100.0				!perceNtage of runoff
perc_gc=delta_g/T_Pm*100.0			!perceNtage of groundwater storage

av_pm=T_Pm/Nt0						!average precipitation
av_ic=t_ic/Nt0						!average interception
av_sc=t_sc/Nt0						!average soil moisture
av_fc=t_fc/Nt0						!average infiltration
av_ec=t_ec/Nt0						!average evapotranspiration
av_per=t_per/Nt0					!average precolation
av_rs=t_rs/Nt0						!average surface runoff
av_ri=t_ri/Nt0						!average interflow
av_rg=t_rg/Nt0						!average groundwater flow
av_rc=t_rc/Nt0						!average runoff
av_gc=t_gc/Nt0						!average groundwater storage
!***********************************************
WRITE (90,*) "Calculated water balance during the simulation period"
WRITE (90,14000) "P(mm)     I(mm)   SD(mm)   F(mm)    E(mm)  PERC(mm)   SR(mm)   IR(mm)   GR(mm)   R(mm)    GD(mm)          "

WRITE (90,320) T_Pm,t_ic,delta_s,t_fc,t_ec,t_per,t_rs,t_ri,t_rg,t_rc,delta_g
WRITE (90,330) perc_ic,perc_sc,perc_fc,perc_ec,perc_per,perc_rs,perc_ri,perc_rg,perc_rc,perc_gc
WRITE (90,340) av_pm,av_ic,av_sc,av_fc,av_ec,av_per,av_rs,av_ri,av_rg,av_rc,av_gc
WRITE (90,350) d_Pmax,d_Imax,d_Smax,d_Fmax,d_Emax,d_perMAX,d_RSmax,d_RImax,d_RGmax,d_RCmax,d_GCmax
WRITE (90,*)
14000	FORMAT (a116)
320     FORMAT ("Sum    ",11f9.1)
330     FORMAT ("% of P ","         ",12f9.2)
340     FORMAT ("Mean   ",12f9.3)
350     FORMAT ("Max    ",12f9.2)
CLOSE (70)
!***********************************************

WRITE (90,360) "{P: total precipitation; I: total interception; SD: soil moisture difference; F: total infiltration"
WRITE (90,360) "E: total evapotranspiration; Perc: total percolation; SR: total surface runoff; IR: total interflow" 
WRITE (90,370)"GR: total groundwater flow; R: total runoff; GD: groundwater storage difference}"
360	  FORMAT (a100)
370	  FORMAT (a81)
!***********************************************
!       Model evaluation
sum1=0.0
sum2=0.0
sum3=0.0
sum4=0.0
sum5=0.0
sum6=0.0
sum7=0.0
sum8=0.0
sum9=0.0

READ (80,*)
DO i=1,Nt
	READ (80,*) help,help,help,help,help,help,help,help,qc(i)
	Ldate=year(i)*1000000+Month(i)*10000+Day(i)*100+Hour(i)
	if (Qm(i)>0.0 .and. qc(i)>0.0 .and. Ldate>=Ldate1 .and. Ldate<=Ldate2) THEN
		sum1=sum1+qc(i)
		sum2=sum2+Qm(i)
		sum3=sum3+(qc(i)-Qm(i))**2
		sum4=sum4+(Qm(i)-Qm_mean)**2
		sum5=sum5+(LOG(qc(i))-LOG(Qm(i)))**2
		sum6=sum6+(LOG(Qm(i))-LOG(Qm_mean))**2
		sum7=sum7+(Qm(i)+Qm_mean)*(qc(i)-Qm(i))**2
		sum8=sum8+(Qm(i)+Qm_mean)*(Qm(i)-Qm_mean)**2
		sum9=sum9+(qc(i)-Qm_mean)**2
	ENDIF
ENDDO

c1=sum1/sum2-1.0	!model bias
c2=sum9/sum4		!model deterMINation coefficieNt
c3=1.0-sum3/sum4	!model efficiency for the time evolution				
c4=1.0-sum5/sum6	!model efficiency for low flows
c5=1.0-sum7/sum8	!model efficiency for high flows
Qc_mean= sum1 / REAL(Nt0)
Qm_mean= sum2 / REAL(Nt0)
Bias= Qc_mean - Qm_mean
Mqs = Qc_mean*1.0
Mqo = Qm_mean*1.0
MSE = sum3 / REAL(Nt0)					! Error Variance or Mean Squared Error
RMSE= MSE ** 0.5					! Root Mean Squared Error
RMSEp=(RMSE / Qm_mean) * 100.0
CLOSE (80)

YY=0.0
XX=0.0
XY=0.0
XiX=0.0
YiY=0.0
ABS_Error=0.0
sum10=0.0
sum11=0.0

DO i=1, Nt
	Ldate=year(i)*1000000+Month(i)*10000+Day(i)*100+Hour(i)
	if (Qm(i)>0.0 .and. qc(i)>0.0 .and.Ldate>=Ldate1 .and. Ldate<=Ldate2) THEN
		if (Qm(i)>0.0) THEN
			YY=YY+ (qc(i)**2)	! Qc * Qc
			XX=XX+ (Qm(i)**2)		! Qm * Qm	
			XY=XY+ (qc(i)*Qm(i))	! Qc * Qm
			XiX=XiX + (Qm(i)- Qm_mean)**2
			YiY=YiY + (qc(i)- Qc_mean)**2
			ABS_Error= (ABS_Error+ ABS(qc(i)-Qm(i)))*1.0
			qc_mmh(i)= (qc(i) *3.6) / T_Area
			qm_mmh(i)= (Qm(i) *3.6) / T_Area
			sum10=sum10 + (qc_mmh(i) -qm_mmh(i))**2.0
			sum11=sum11+qm_mmh(i)
		ENDIF	
	ENDIF
ENDDO
!Correlation(r) = N*XY - (X)(Y) / Sqrt([N*X**2 - (X)**2][NY2 - (Y)**2])
!Correlation Co-efficieNt calculation
correl1=(Nt0*XY)
correl2=(sum1*sum2)
correl_up=correl1 - correl2
correl3=(Nt0*XX-sum2**2.0)
correl4=(Nt0*YY-sum1**2.0)
correl5=correl3*correl4
correl_DOwn=correl5**0.5
Correl=correl_up/correl_DOwn
MSE_mmh = sum10 / REAL(Nt0)	! Error Variance or Mean Squared Error in mm/h				
RMSE_mmh= MSE_mmh ** 0.5				
Qm_mean_mmh= sum11 / Nt0
RMSEp_mmh=(RMSE_mmh / Qm_mean_mmh) * 100.0
! Modified Correlation Co-efficieNt
Qc_STDEV=sqrt(YiY/Nt0)
Qm_STDEV=sqrt(XiX/Nt0)
MAX_stdev=MAX(Qc_STDEV, Qm_STDEV)*1.0
MIN_stdev=MIN(Qc_STDEV, Qm_STDEV)*1.0
M_correl= correl * (MIN_stdev / MAX_stdev)*1.0
MAE= ABS_Error / REAL(Nt0)
RMAE= (MAE / Qm_mean) * 100.0
Variance= MSE - (Bias**2.0)
Forecast_Efficiency=1- (MSE/Variance)
MeanObservedFlow = Qm_mean * 1.0
WRITE (90,*) '____________________________________________________________________________________________________________________'

WRITE (90,*) "G)	Model evaluation (excluding the period of missing discharge)"
WRITE (90,*)''
WRITE (90,500) Qm_mean
500	Format ('Mean of the observed stream flow---------> MQo: ', f12.4)
WRITE (90,550) Qc_mean
550	Format ('Mean of the simulated stream flow--------> MQs: ', f12.4)
WRITE (90,441) Qm_STDEV
441	Format ("Standard deviation of observed data------> SDO: ", F12.4)
WRITE (90,442) Qc_STDEV
442	Format ("Standard deviation of simulated data-----> SDs: ", F12.4)
WRITE (90,450) MAE, RMAE
450	Format ("Mean Absolute Error----------------------> MAE: ", F12.4, "	( % Relative MAE:", F10.2, " )")
WRITE (90,455) Variance
455	Format ("Variance---------------------------------> VAR: ", F12.4)
WRITE (90,460) Forecast_Efficiency
460	Format ("Forecast Efficiency---------------------->  FE: ", F12.4)
WRITE (90,430) MSE
430	Format ("Mean Squared Error (Error Variance)------> MSE: ", F12.4)
WRITE (90,*)
WRITE (90,435) RMSE , RMSEp
435	Format ("Root Mean Squared Error(if unit is m3/s)->RMSE: ", F12.4, "	( % RMSE:", F10.2, " )")
WRITE (90,433) RMSE_mmh
433	Format ("Root Mean Squared Error(if unit is mm/h)->RMSE: ", F12.4)
WRITE (90,440) Correl
440	Format ("Correlation Co-efficieNt----------------->   r: ", F12.4)
WRITE (90,445) M_correl
445	Format ("Modified Correlation Co-efficieNt-------->Rmod: ", F12.4)
WRITE (90,405) Bias, (c1 * 100.0)
405	Format ("Model bias------------------------------->Bias: ", F12.4, "	( % Bias:", F10.3, " )")
WRITE (90,410) c2
410	Format ("Model DeterMINation CoefficieNt----------> MDC: ", F12.4)
WRITE (90,415) c3
415	Format ("Nash-Sutcliffe model efficiency---------->  NS: ", F12.4)
WRITE (90,420) c4
420	Format ("Modified Nash-Sutcliffe for low flows----> NSL: ", F12.4)
WRITE (90,425) c5
425	Format ("Modified Nash-Sutcliffe for high flows---> NSH: ", F12.4)
WRITE (90,*)
WRITE (90,*) '____________________________________________________________________________________________________________________'

WRITE (90,*) "                        Model performance results in brief for the whole period"
WRITE (90,*)
WRITE (90,*) "     Bias (%)     RMSE(mm/h)   RMSE (%)     Nash(%)    Nash-LF(%)   Nash-HF(%)     Rmod(%)   Runoff_m(%)  Runoff_c(%)"
WRITE (90,424) c1*100.0,RMSE_mmh,RMSEp,c3*100.0,c4*100.0,c5*100.0,M_correl*100.0,qmh_perc,perc_rc
WRITE (90,14000) 
!	Table 3 ==> A. Safari et al. / Journal of Hydrology 418–419 (2012) 78–89
!	Model performance categories to indicate the goodness of fit.
!	Category 	Aggregated Measure (AM)
!	Excellent 		>0.85
!	Very good 		0.70–0.85
!	Good 			0.55–0.70
!	Poor 			0.40–0.55
!	Very poor 		<0.40
Performance_Array(1) = 'Excellent'
Performance_Array(2) = 'Very Good'
Performance_Array(3) = 'Good'
Performance_Array(4) = 'Poor'
Performance_Array(5) = 'Very Poor'

AggregatedMeasure =((c3+M_correl+(1-ABS(c1)))/3.0) * 100.0
IF (AggregatedMeasure>=85.0) THEN
	Performance_Category = Performance_Array(1)
ELSEIF (AggregatedMeasure>=70.0) THEN
	Performance_Category = Performance_Array(2)
ELSEIF (AggregatedMeasure>=55.0) THEN
	Performance_Category = Performance_Array(3)
ELSEIF (AggregatedMeasure>=40.0) THEN
	Performance_Category = Performance_Array(4)
ELSE
	Performance_Category = Performance_Array(5)
ENDIF
		
WRITE (90,1000) AggregatedMeasure,Performance_Category
424	Format (9f13.3,1f10.4,1f12.3,1f8.3,1f9.3,1f8.3,1f7.3,10f14.3)
1000	Format ("Aggregated Measure, AM=[ (1-ABS(Bias)) + Nash + rmod)/3 ]=", F10.3,"%, which falls in the category of ",A10)
WRITE (90,*) '____________________________________________________________________________________________________________________'
WRITE (90,*)
WRITE (90,*)
WRITE (90,*) "                                 Yearly model performance evaluation"
WRITE (90,*) '____________________________________________________________________________________________________________________'
WRITE (90,*)
WRITE (90,1100) "Year      Bias      MDC*      Nash    Nash-LF   Nash-HF  RMSE(%)    Qo_ave   Qs_ave   QMAX  Rainfall(mm)  Case"
1100   Format (a110)

Qpeak=0.0
DO i=1,Nt
	Qpeak=MAX(Qm(i),Qpeak)
ENDDO

DO j=ly1, ly2
        sum1=0.0
        sum2=0.0
        sum3=0.0
        sum4=0.0
        sum5=0.0
        sum6=0.0
        sum7=0.0
        sum8=0.0
	sum9=0.0
	Nt0=0
	QMAX=0.0
	rainfall=0.0
        DO i=1,Nt
		if (year(i) .EQ. j) THEN
			if (Qm(i)>0.0) THEN
				Nt0=Nt0+1
				sum1=sum1+qc(i)
				sum2=sum2+Qm(i)
				rainfall=rainfall + Pm(i)
				Qmax=MAX(Qmax,Qm(i))
			ENDIF
		ENDIF
        ENDDO
	Qc_mean= sum1 / REAL(Nt0)
	Qm_mean= sum2 / REAL(Nt0)
        sum1=0.0
        sum2=0.0
	Nt0=0
        DO i=1,Nt
		if (year(i) .EQ. j) THEN
			if (Qm(i)>0.0) THEN
				Nt0=Nt0+1
				sum1=sum1+qc(i)
				sum2=sum2+Qm(i)
				sum3=sum3+(qc(i)-Qm(i))**2
				sum4=sum4+(Qm(i)-Qm_mean)**2
				sum5=sum5+(LOG(qc(i)+0.0001)-LOG(Qm(i)))**2
				sum6=sum6+(LOG(Qm(i))-LOG(Qm_mean))**2
				sum7=sum7+(Qm(i)+Qm_mean)*(qc(i)-Qm(i))**2
				sum8=sum8+(Qm(i)+Qm_mean)*(Qm(i)-Qm_mean)**2
				sum9=sum9+(qc(i)-Qm_mean)**2
			ENDIF
		ENDIF
        ENDDO
	Timesteps = Nt0
	c1=sum1/sum2-1.0				!model bias
	c2=sum9/sum4				!model deterMINation coefficieNt
	c3=1.0-sum3/sum4				!model efficiency for the time evolution				
	c4=1.0-sum5/sum6				!model efficiency for low flows
	c5=1.0-sum7/sum8				!model efficiency for high flows
	Qc_mean= sum1 / REAL(Nt0)
	Qm_mean= sum2 / REAL(Nt0)
	Bias= Qc_mean - Qm_mean
	MSE = sum3 / REAL(Nt0)					! Error Variance or Mean Squared Error
	RMSE= MSE ** 0.5					! Root Mean Squared Error
	RMSEp=(RMSE / Qm_mean) * 100.0
!	--------------------------------------------------------
! 	Aggregated Measure & the model performance categories
	AggregatedMeasure =((c3+M_correl+(1-ABS(c1)))/3.0) * 100.0
	IF (AggregatedMeasure>=85.0) THEN
		Performance_Category = Performance_Array(1)
	ELSEIF (AggregatedMeasure>=70.0) THEN
		Performance_Category = Performance_Array(2)
	ELSEIF (AggregatedMeasure>=55.0) THEN
		Performance_Category = Performance_Array(3)
	ELSEIF (AggregatedMeasure>=40.0) THEN
		Performance_Category = Performance_Array(4)
	ELSE
		Performance_Category = Performance_Array(5)
	ENDIF
!	--------------------------------------------------------
	WRITE (90,1200) j,c1, c2,c3,c4,c5,RMSEp, Qm_mean, Qc_mean,QMAX, INT(rainfall),INT(Timesteps)
ENDDO

1200   Format (I4,1x,5F10.4,1x,F8.2,1x,2F9.3,F8.1,1x, I8, I10)
WRITE (90,*) "*: Model Determination Coefficient"
WRITE (90,*)
WRITE (90,*)
!*************************************************************************************
WRITE (90,*) "                                 Monthly model performance evaluation"
WRITE (90,*) '____________________________________________________________________________________________________________________'
WRITE (90,*)
WRITE (90,*) "Month     Bias       MDC      Nash    Nash-LF   Nash-HF  RMSE(%)    Qo_ave   Qs_ave   QMAX  Rainfall(mm)  Case"
DO j=1, 12
        sum1=0.0
        sum2=0.0
        sum3=0.0
        sum4=0.0
        sum5=0.0
        sum6=0.0
        sum7=0.0
        sum8=0.0
	sum9=0.0
	Nt0=0
	QMAX=0.0
	rainfall=0.0
        DO i=1,Nt
		if (Month(i) .EQ. j) THEN
			if (Qm(i)>0.0) THEN
				Nt0=Nt0+1
				sum1=sum1+qc(i)
				sum2=sum2+Qm(i)
				rainfall=rainfall + Pm(i)
				Qmax=MAX(Qmax,Qm(i))
			ENDIF
		ENDIF
        ENDDO
	Qc_mean= sum1 / REAL(Nt0)
	Qm_mean= sum2 / REAL(Nt0)
	sum1=0.0
	sum2=0.0
	Nt0=0
        DO i=1,Nt
		if (Month(i) .EQ. j) THEN
			if (Qm(i)>0.0) THEN
				Nt0=Nt0+1
				sum1=sum1+qc(i)
				sum2=sum2+Qm(i)
				sum3=sum3+(qc(i)-Qm(i))**2
				sum4=sum4+(Qm(i)-Qm_mean)**2
				sum5=sum5+(LOG(qc(i)+0.0001)-LOG(Qm(i)))**2
				sum6=sum6+(LOG(Qm(i))-LOG(Qm_mean))**2
				sum7=sum7+(Qm(i)+Qm_mean)*(qc(i)-Qm(i))**2
				sum8=sum8+(Qm(i)+Qm_mean)*(Qm(i)-Qm_mean)**2
				sum9=sum9+(qc(i)-Qm_mean)**2
			ENDIF
		ENDIF
        ENDDO
	Timesteps = Nt0
	c1=sum1/sum2-1.0				!model bias
	c2=sum9/sum4				!model deterMINation coefficieNt
	c3=1.0-sum3/sum4				!model efficiency for the time evolution				
	c4=1.0-sum5/sum6				!model efficiency for low flows
	c5=1.0-sum7/sum8				!model efficiency for high flows
	Qc_mean= sum1 / REAL(Nt0)
	Qm_mean= sum2 / REAL(Nt0)
	Bias= Qc_mean - Qm_mean
	MSE = sum3 / REAL(Nt0)					! Error Variance or Mean Squared Error
	RMSE= MSE ** 0.5					! Root Mean Squared Error
	RMSEp=(RMSE / Qm_mean) * 100.0
	WRITE (90,1200) j,c1, c2,c3,c4,c5,RMSEp, Qm_mean, Qc_mean,QMAX, INT(rainfall),INT(Timesteps)
ENDDO
WRITE (90,*)
WRITE (90,*)
!*************************************************************************************
WRITE (90,*) "                                 Statistics for 10 flow Intervals"
WRITE (90,*) '____________________________________________________________________________________________________________________'
WRITE (90,*)
WRITE (90,*) "Flow Intervals    Bias       MDC      Nash    Nash-LF   Nash-HF RMSE(%)    Qo_ave   Qs_ave   QMAX  Rainfall(mm)  Case"

Intervals = INT(Qpeak/Qm_mean)
If (Intervals > 10) THEN
	Intervals = 10
ENDIF
Inter_value = Qpeak / Intervals
DO j=1, Intervals
        sum1=0.0
        sum2=0.0
        sum3=0.0
        sum4=0.0
        sum5=0.0
        sum6=0.0
        sum7=0.0
        sum8=0.0
	sum9=0.0
	Nt0=0
	QMAX=0.0
	rainfall=0.0
	m=j
	Inter1 = Inter_value * (m-1)
	If (M==10) THEN
		Inter2 = Inter_Value * M +1.0
	ELSE
		Inter2 = Inter_value * m
	ENDIF
        Do I=1,Nt
		If (Qm(I) > Inter1 .And. Qm(I) <= Inter2) THEN
			Nt0=Nt0+1
			Sum1=Sum1+Qc(I)
			Sum2=Sum2+Qm(I)
			Rainfall=Rainfall + Pm(I)
			Qmax=Max(Qmax,Qm(I))
		ENDIF
        ENDDO
	Qc_Mean= Sum1 / Real(Nt0)
	Qm_Mean= Sum2 / Real(Nt0)
	Sum1=0.0
	Sum2=0.0
	Nt0=0
        Do I=1,Nt
		If (Qm(I) > Inter1 .And. Qm(I) <= Inter2) THEN
			Nt0=Nt0+1
			Sum1=Sum1+Qc(I)
			Sum2=Sum2+Qm(I)
			Sum3=Sum3+(Qc(I)-Qm(I))**2
			Sum4=Sum4+(Qm(I)-Qm_Mean)**2
			Sum5=Sum5+(Log(Qc(I)+0.0001)-Log(Qm(I)))**2
			Sum6=Sum6+(Log(Qm(I))-Log(Qm_Mean))**2
			Sum7=Sum7+(Qm(I)+Qm_Mean)*(Qc(I)-Qm(I))**2
			Sum8=Sum8+(Qm(I)+Qm_Mean)*(Qm(I)-Qm_Mean)**2
			Sum9=Sum9+(Qc(I)-Qm_Mean)**2
		ENDIF
        ENDDO
	Timesteps = Nt0
	If (Timesteps<3) THEN 
		GOTO 19750
	ENDIF
	C1=Sum1/Sum2-1.0		!Model Bias
	C2=Sum9/Sum4			!Model Determination Coefficient
	C3=1.0-Sum3/Sum4		!Model Efficiency For The Time Evolution				
	C4=1.0-Sum5/Sum6		!Model Efficiency For Low Flows
	C5=1.0-Sum7/Sum8		!Model Efficiency For High Flows
	Qc_Mean= Sum1 / Real(Nt0)
	Qm_Mean= Sum2 / Real(Nt0)
	Bias= Qc_Mean - Qm_Mean
	Mse = Sum3 / Real(Nt0)		! Error Variance Or Mean Squared Error
	RMSE= Mse ** 0.5		! Root Mean Squared Error
	RMSEp=(RMSE / Qm_Mean) * 100.0

	If ( Abs(C1)>10.0 .Or. Abs(C2)>10.0 .Or. Abs(C3)>10.0 .Or. Abs(C4)>10.0 .Or. Abs(C5)>10.0) THEN 
		WRITE (90,19000) Int(Inter1),Int(Inter2),C1, C2,C3,C4,C5,RMSEp, Qm_Mean, Qc_Mean,Qmax, Int(Rainfall),Int(Timesteps)
	ELSE
		WRITE (90,20000) Int(Inter1),Int(Inter2),C1, C2,C3,C4,C5,RMSEp, Qm_Mean, Qc_Mean,Qmax, Int(Rainfall),Int(Timesteps)
	ENDIF
ENDDO
20000   Format (I5," --",I5,5F10.2,1X,F7.1,1X,2F9.3,1X,F7.1,1X, I8,1X, I9)
19000   Format (I5," --",I5,F10.2,4F10.1,1X,F7.1,1X,2F9.3,1X,F7.1,1X, I8,1X, I9)
19750 Continue
WRITE (90,*)
WRITE (90,*)
!*************************************************************************************
WRITE (90,*) "                         The Statistics For Flows Greater Than Given Values"
WRITE (90,*) '____________________________________________________________________________________________________________________'
WRITE (90,*)
WRITE (90,1130) "Condition    Bias       Mdc      Nash    Nash-Lf   Nash-Hf  RMSE(%)    Qo_Ave   Qs_Ave   Qmax  Rainfall(Mm)  Case"
1130   Format (A113)

Flowcondition(1) = 0.0
Flowcondition(2) = 2.0
Flowcondition(3) = 5.0
Flowcondition(4) = 10.0
Flowcondition(5) = 20.0
Flowcondition(6) = 50.0
Flowcondition(7) = 100.0
Flowcondition(8) = 200.0
Flowcondition(9) = 300.0
Flowcondition(10) = 500.0
Do J=1, 10
        Sum1=0.0
        Sum2=0.0
        Sum3=0.0
        Sum4=0.0
        Sum5=0.0
        Sum6=0.0
        Sum7=0.0
        Sum8=0.0
	Sum9=0.0
	Nt0=0
	Qmax=0.0
	Rainfall=0.0
        Do I=1,Nt
		If (Qm(I) > Flowcondition(J)) THEN
			Nt0=Nt0+1
			Sum1=Sum1+Qc(I)
			Sum2=Sum2+Qm(I)
			Rainfall=Rainfall + Pm(I)
			Qmax=Max(Qmax,Qm(I))
		ENDIF
        ENDDO
	Qc_Mean= Sum1 / Real(Nt0)
	Qm_Mean= Sum2 / Real(Nt0)
	Sum1=0.0
	Sum2=0.0
	Nt0=0
        Do I=1,Nt
		If (Qm(I) > Flowcondition(J)) THEN
			Nt0=Nt0+1
			Sum1=Sum1+Qc(I)
			Sum2=Sum2+Qm(I)
			Sum3=Sum3+(Qc(I)-Qm(I))**2
			Sum4=Sum4+(Qm(I)-Qm_Mean)**2
			Sum5=Sum5+(Log(Qc(I)+0.0001)-Log(Qm(I)))**2
			Sum6=Sum6+(Log(Qm(I))-Log(Qm_Mean))**2
			Sum7=Sum7+(Qm(I)+Qm_Mean)*(Qc(I)-Qm(I))**2
			Sum8=Sum8+(Qm(I)+Qm_Mean)*(Qm(I)-Qm_Mean)**2
			Sum9=Sum9+(Qc(I)-Qm_Mean)**2
		ENDIF
        ENDDO
	If (Nt0 <= 1) THEN
		WRITE (90,1290) Int(Flowcondition(J))
1290 		Format ("Flow>",I3,"    ----      ----      ----      ----      ----      ----     ----     ----     ----     ----")
		GOTO 1350
	ENDIF
	Timesteps = Nt0
	C1=Sum1/Sum2-1.0				!Model Bias
	C2=Sum9/Sum4				    !Model Determination Coefficient
	C3=1.0-Sum3/Sum4				!Model Efficiency For The Time Evolution				
	C4=1.0-Sum5/Sum6				!Model Efficiency For Low Flows
	C5=1.0-Sum7/Sum8				!Model Efficiency For High Flows
	Bias= Qc_Mean - Qm_Mean
	Mse = Sum3 / Real(Nt0)			! Error Variance Or Mean Squared Error
	RMSE= Mse ** 0.5				! Root Mean Squared Error
	RMSEp=(RMSE / Qm_Mean) * 100.0
	WRITE (90,1400) Int(Flowcondition(J)),C1, C2,C3,C4,C5,RMSEp, Qm_Mean, Qc_Mean,Qmax, Int(Rainfall),Int(Timesteps)
	1400   Format ("Flow>",I3,5F10.4,1X,F8.3,1X,2F9.3,1X,F7.1,1X, I8,1X, I9)
	1350 Continue
ENDDO
WRITE (90,*)
WRITE (90,*)
!*************************************************************************************
WRITE (90,'("Hydrograph analysis for the peaks larger than 3 times mean flow discharge (i.e., >",F7.2," m³/s.)")') 3.0*MeanObservedFlow
WRITE (90,*) '____________________________________________________________________________________________________________________'
WRITE (90,1450) "Event   Observed       Date        Simulated       Date       Timedif(Hr) Peakdif(%) Peakratio    Bias      Mdc      Nash      Nash-Lf   Nash-Hf      RMSE(%)    Qo_Ave   Qs_Ave Rainfall(Mm)  Case"
1450   Format (A195)

Eventnr = 0
M=0
Do WHILE (M<Nt)
	Sum1=0.0
	Sum2=0.0
	Sum3=0.0
	Sum4=0.0
	Sum5=0.0
	Sum6=0.0
	Sum7=0.0
	Sum8=0.0
	Sum9=0.0
	Nt0=0
	Qpo=0.0
	Qps=0.0
	Qmax=0.0
	Rainfall=0.0
	ObsPeakTime=0
	SimPeakTime=0
	If (Dt>23) THEN
		EndHydrograph=M+30
	ELSE
		EndHydrograph=M+120
	ENDIF
	Do K=M+1, EndHydrograph
		If (Qm(K)>0.0) THEN
			Nt0=Nt0+1
			Qpo=Max(Qpo,Qm(K))
			Qps=Max(Qps,Qc(K))
		ENDIF
	ENDDO
	IF (Qpo >= (3.0*MeanObservedFlow)) THEN
		Do K=M+1, EndHydrograph
			IF (Qm(K)==Qpo) THEN
				ObsPeakTime=K
				Ly1 = Year(K)
				Lm1 = Month(K)
				Ld1 = Day(K)
				Lh1 = Hour(K)
			ENDIF
			IF (Qc(K)==Qps) THEN
				SimPeakTime=K
				Ly2 = Year(K)
				Lm2 = Month(K)
				Ld2 = Day(K)
				Lh2 = Hour(K)
			ENDIF			
		ENDDO
		If (Dt>23) THEN
			zz=int(ObsPeakTime-10)
			IF (zz<1) Then
				zz=1
			ENDIF
			zzz=int(ObsPeakTime+20)
			IF (zzz> Nt) Then
				zzz=Nt
			ENDIF
		ELSE
			zz=int(ObsPeakTime-40)
			IF (zz<1) Then
				zz=1
			ENDIF
			zzz=int(ObsPeakTime+80)
			IF (zzz> Nt) Then
				zzz=Nt
			ENDIF
		ENDIF
		DO z = zz, zzz
			IF (Qm(z)>0.0 .and. Qc(z)>0.0) THEN
				Rainfall=Rainfall + Pm(z)
				Sum1=Sum1+Qc(z)
				Sum2=Sum2+Qm(z)
			ENDIF
		ENDDO
		Qc_Mean= Sum1 / Real(Nt0)
		Qm_Mean= Sum2 / Real(Nt0)
		DO z=zz, zzz
			IF (Qm(z)>0.0 .and. Qc(z)>0.0) THEN
				Sum3=Sum3+(Qc(z)-Qm(z))**2
				Sum4=Sum4+(Qm(z)-Qm_Mean)**2
				Temp001=Log(Qc(z))
				Temp002=Log(Qm(z))
				Temp003=Log(Qm_Mean)
				Sum5=Sum5+(Temp001-Temp002)**2
				Sum6=Sum6+(Temp002-Temp003)**2
				Sum7=Sum7+(Qm(z)+Qm_Mean)*(Qc(z)-Qm(z))**2
				Sum8=Sum8+(Qm(z)+Qm_Mean)*(Qm(z)-Qm_Mean)**2
				Sum9=Sum9+(Qc(z)-Qm_Mean)**2
			ENDIF
		ENDDO
		Timedif = SimPeakTime-ObsPeakTime 
		Peakdif = (Qps - Qpo) / Qpo * 100.0
		Peakratio = Qps / Qpo
		Timesteps = Nt0
		C1=Sum1/Sum2-1.0		!Model Bias
		C2=Sum9/Sum4			!Model Determination Coefficient
		C3=1.0-Sum3/Sum4		!Model Efficiency For The Time Evolution				
		C4=1.0-Sum5/Sum6		!Model Efficiency For Low Flows
		C5=1.0-Sum7/Sum8		!Model Efficiency For High Flows
		Bias= Qc_Mean - Qm_Mean
		Mse = Sum3 / Real(Nt0)		! Error Variance Or Mean Squared Error
		RMSE= Mse ** 0.5		! Root Mean Squared Error
		RMSEp=(RMSE / Qm_Mean) * 100.0
		Eventnr=Eventnr+1
		WRITE (90,1500) Eventnr,Qpo,Ly1, Lm1, Ld1, Lh1,Qps,Ly2, Lm2, Ld2, &
		Lh2,Timedif,Peakdif,Peakratio,C1,C2,C3,C4,C5,RMSEp, Qm_Mean, &
		Qc_Mean,Int(Rainfall),Int(Timesteps)
1500		Format (I5,1X,F10.3,2X,I4,"/",I2,"/",I2,":",I2,3X,F10.3,2X,&
		I4,"/",I2,"/",I2,":",I2,3X,I8,2X,F10.2,2X,F9.4,1X,5F10.4,1X,&
		F12.3,1X,2F9.3,1X,I8,1X, I9)
	ENDIF
	If (Dt>23) THEN
		M=M+30
	ELSE
		M=M+120
	ENDIF
ENDDO

Call Cpu_Time(Time_Of_Writing)
Call Date_And_Time(Date,Time,Zone,Values)
Call Date_And_Time(Date=Date,Zone=Zone)
Call Date_And_Time(Time=Time)
Call Date_And_Time(Values=Values)

WRITE (90,*) '____________________________________________________________________________________________________________________'
WRITE (90,*) 'Remarks:'
If (Dt>23) THEN
	WRITE (90,'("* Modeling window size for analyzing peak flows is:",I2, " days.")') 30
ELSE
	WRITE (90,'("* Modeling window size for analyzing peak flows is:",I3, " hours.")') 120
ENDIF
WRITE (90,*)

WRITE (90,*) '......'
WRITE (90,*) '.....'
WRITE (90,*) '....'
WRITE (90,*) '...'
WRITE (90,*) '..'
WRITE (90,*) '.'
WRITE (90,*) '..'
WRITE (90,*) '...'
WRITE (90,*) '....'
WRITE (90,*) '.....'
WRITE (90,*) '......'

Print*, Char(7)
Print*, Char(7)
WRITE (90, '(A57,A8,A16,A6,A2)' ) "Program Terminated Successfully! ***** (Date (Yyyymmdd):", Date,", Time (Hhmmss):", Time,")."

Close (90)

Return
End

