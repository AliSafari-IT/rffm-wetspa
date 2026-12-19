PROGRAM RelDir_VMM_Model2_KiKg
!		WetSpa Extention, Fully-distributed model on grid cell scale 

!		Some cleanup: 8/1/2009, F. De Smedt
!		Last change:  27/11/2008, Jef Dams (spatial OUTPUT name optimalisation)
!		Second last change: 11/04/2007, Jiri Nossent

!		input files
!		from subdirectory ..\..\model\input\       
	!	1. p.txt, Rainfall series
	!	2. pet.txt, potential evapotraNSPiration series
	!	3. t.txt; TEMPerature series
	!	4. input.txt, input lumped parameters 
!		from subdirectory ..\..\model\OUTPUT\
	!	5. UH_Cell_h.txt, IUH to the watershed outlet from each subwatershed
	!	6. uh_sub_s.txt, IUH of each subwatershed
	!	7. UH_River.txt, IUH of main rivers
!		from subdirectory ..\..\arcviewl\ascii\
	!   8. Watershed.asc, definition of watershed and subwatersheds
	!	9. Runoff_Co.asc, potential runoff coefficient
	!	10. Slope.asc, Slope
	!	11. Conductivity.asc, saturation Conductivity
	!	12. Porosity.asc, soil Porosity
	!	13. FieldCap.asc, field capacity
	!	14. Poreindex.asc, soil pore size distribution index
	!	15. Wiltingpoint.asc, moisture content at plant Wilting point
	!	16. Residual.asc, Residual soil moisture content
	!	17. Interc_max.asc, maximum interception storage capacity
	!	18. Interc_min.asc, minimum interception storage capacity
	!	19. Depression.asc, Depression storage capacity
	!	20. Rootdepth.asc, root depth
	!	21. Thiessen_p.asc, Thiessen polygon for precipitation
	!	22. Thiessen_e.asc, Thiessen polygon for potential evapotraNSPiration

!		OUTPUT files (stored in the subdirectory ..\..\model\OUTPUT\)
	!	1. q_tot.txt, predicted watershed outflow hydrograph
	!	2. Q_Sub.txt, predicted subwatershed outflow hydrograph
	!	3. balace.txt, water balance for the simulation period
	!	4. rs+time.txt, spatial distribution of surface runoff, time=Year+Month+Day+Hour
	!	5. ri+time.txt, spatial distribution of interflow
	!	6. rg+time.txt, spatial distribution of groundwater recharge
	!	7. sm+time.txt, spatial distribution of soil moisture
	!	8. et+time.txt, spatial distribution of evapotraNSPiration

!****************************************************
!****************************************************
!****************************************************
CHARACTER (LEN=15)	:: HELP
CHARACTER*16		:: FILENAME
REAL				:: START, FINISH,RUNTIME,NSize
REAL 				:: T1, T2
CHARACTER(8)		:: DATE
CHARACTER(6)		:: TIME
CHARACTER(5)		:: ZONE
INTEGER :: n1,n2,n3,n4,n5,n6,nRPT
INTEGER			:: NCols, NRows
INTEGER,DIMENSION(8) :: VALUES
INTEGER			:: Len_CWD,Len_WetSpa
CHARACTER(len=512) 	:: CWD,WetSpa_WrkDir
!****************************************************
!****************************************************
!****************************************************
  
CALL CPU_TIME(T1)
CALL GETCWD(CWD)
Len_CWD=Len(Trim(CWD))
Len_WetSpa=Len_CWD-13
WetSpa_WrkDir=CWD(1:Len_WetSpa)

call date_and_time(date,time,zone,values)
call date_and_time(DATE=date,ZONE=zone)
call date_and_time(TIME=time)
call date_and_time(VALUES=values)

nRPT=80
OPEN (101,FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\Runtime_'//Trim(DATE)//'-'//Trim(TIME)//'.txt', Action='Write',STATUS='unknown')
    WRITE (101, *)
    WRITE (101, *)
    WRITE (101, *)' WetSpa-Fully Distributed Modeling using the program RelDir_VMM_Model2_KiKg.EXE'
	WRITE(101,*) Repeat("-", nRPT)
    WRITE (101, *)    
	WRITE (101, *) 'The program started on (YearMmDd)',Trim(DATE), ' at (HhMmSs)', Trim(TIME)
    WRITE (101, *)    


!*********************************************
OPEN (1,FILE=TRIM(WetSpa_WrkDir)//'\Arcview\ASCii\Watershed.asc',STATUS='old')

	READ (1,*) HELP, NCols								!number of columns
	READ (1,*) HELP, NRows								!number of rows
	DO i=1,2
		READ (1,*)
	END DO
CLOSE (1)

LChoice = 1
 
DO i=1,30
	Print*
END DO

Print*,"                     Fully-distributed model simulation"
	Print*, ' '
Print*,"                           Cells ->Basin Outlet"

DO i=1,10
	Print*, ' '
END DO

print '("Program started on: ", a," at: ",a)', date, time
Print*, ' '
Print*, ' '
PRINT '("Working directory: ",A)', TRIM(WetSpa_WrkDir)

CALL HEADER (NRows,NCols,NSubs,NCell,np,ne,NTT,nr,nu,NQ_Sub,n1,n2,n3,n4,n5,WetSpa_WrkDir)	
if (NSubs>nn) then
	nn=NSubs
ENDIF

n6=max(n1,n2,n3,n4,n5)
CALL FULLMODEL(NSubs,NCols,NRows,NCell,nr,nu,np,ne,NTT,NQ_Sub,LChoice,n1,n2,n3,n4,n5,n6,WetSpa_WrkDir)
!*********************************************

10000 Continue

PRINT *
PRINT *
PRINT *
Print *
Print *

PRINT *, 'WetSpa-Fully Distributed Model Program terminated successfully!'
WRITE(101,*) 'WetSpa-Fully Distributed Model Program terminated successfully!'
WRITE(101,*)

CALL CPU_TIME(T2)

If ((T2-T1)<60.001) THEN	
	WRITE(*, 10001) (T2-T1)
	WRITE(101, 10001) (T2-T1)
ELSEIF ((T2-T1)>60.001 .and. (T2-T1)<3600.01) THEN
	WRITE(*, 10002) (T2-T1)/60.0
	WRITE(101, 10002) (T2-T1)/60.0
ELSE
	WRITE(*, 10003) (T2-T1)/3600.0
	WRITE(101, 10003) (T2-T1)/3600.0
ENDIF
WRITE(101,*) Repeat("-", nRPT)
CLOSE (101)
10001	FORMAT('  Run-time:', F4.1," seconds.")
10002	FORMAT('  Run-time:', F5.2," minutes.")
10003	FORMAT('  Run-time:', F10.2," hours.")
10004  FORMAT("Program started on: ", a," at: ",a)
PRINT*
PRINT*, CHAR(7)
End PROGRAM

!========================================================================!
!========================================================================!
!========================================================================!

SUBROUTINE HEADER(NRows,NCols,NSubs,NCell,np,ne,NTT,nr,nu,NQ_Sub,n1,n2,n3,n4,n5,WetSpa_WrkDir)

!========================================================================!
!========================================================================!
!========================================================================!
INTEGER		 :: no1(NRows,NCols),NO_2(NRows,NCols),NO_3(NRows,NCols),NO_4(5),NO_5(NRows,NCols)
REAL 		 :: K_Snow
CHARACTER(LEN=15):: HELP
INTEGER			:: Len_CWD,Len_WetSpa
CHARACTER(len=512) 	:: CWD,WetSpa_WrkDir

	OPEN (1,FILE=TRIM(WetSpa_WrkDir)//'\Arcview\ASCii\Watershed.asc',STATUS='old')
	OPEN (2,FILE=TRIM(WetSpa_WrkDir)//'\Arcview\ASCii\Thiessen_p.asc',STATUS='old')
	OPEN (3,FILE=TRIM(WetSpa_WrkDir)//'\Arcview\ASCii\Thiessen_e.asc',STATUS='old')
 
    DO i=1,6
		DO j=1,3
			READ (j,*)
		END DO
    END DO

NSubs=0		!number of subcatchment
NP=0		!number of Rainfall stations
NE=0		!number of evaporation stations
Print *,"."		! Progress bar

DO i=1,NRows
	READ (1,*) (no1(i,j),j=1,NCols)
	READ (2,*) (NO_2(i,j),j=1,NCols)
	READ (3,*) (NO_3(i,j),j=1,NCols)
    DO j=1,NCols
		NSubs=MAX(NSubs,no1(i,j))
		NP=MAX(NP,NO_2(i,j))
		NE=MAX(NE,NO_3(i,j))
    END DO
END DO

CLOSE (1)
CLOSE (2)
CLOSE (3)


OPEN (1,FILE=TRIM(WetSpa_WrkDir)//'\model\input\p.txt',STATUS='old')

NR=0												!length of Rainfall series	
DO 
   READ (1,*,END=1000)
   NR=NR+1
END DO

1000 NR=NR-1	
CLOSE (1)


OPEN (1,FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\UH_Cell_h.txt',STATUS='old')

NU=0	!maximum length of IUH
NCell=0	!number of cells

DO
	READ (1,*,END=2000) HELP,Max_UH
	NU = MAX (NU,Max_UH)
	NCell = NCell + 1
END DO
2000	CLOSE (1)
 
OPEN (10,FILE=TRIM(WetSpa_WrkDir)//'\model\input\Input.txt',STATUS='old')
	READ (10,*) 
	READ (10,*) 								
	READ (10,*) 
	READ (10,*) HELP,HELP,HELP,HELP,HELP,HELP,HELP,K_Snow
	READ (10,*) HELP,NQ_Sub						

	IF (K_Snow >= 0.0) then
		OPEN (40,FILE=TRIM(WetSpa_WrkDir)//'\Arcview\ASCii\Thiessen_t.asc',STATUS='old')
			DO i=1,6
				READ (40,*)
			END DO

			NTT=0
			DO i=1,NRows
				READ (40,*) (NO_5(i,j),j=1,NCols)
				do j=1,NCols
					NTT=MAX(NTT,NO_5(i,j))
				END DO
			END DO
		CLOSE (40)
	ELSE
		NTT=0
	ENDIF

	IF (NQ_Sub > 0) then
		DO i=1,5
			READ (10,*)
			READ (10,*)
			READ (10,*) NO_4(i)
			IF (NO_4(i)>0) THEN
				DO j=1,NO_4(i)
					READ (10,*)
				ENDDO
			ENDIF
		ENDDO
		n1=NO_4(1)+1
		n2=NO_4(2)+1
		n3=NO_4(3)+1
		n4=NO_4(4)+1
		n5=NO_4(5)+1
	ELSE
		n1=0
		n2=0
		n3=0
		n4=0
		n5=0
	ENDIF
CLOSE (10)
Print *,".."		! Progress bar

RETURN
END
!****************************************************************** 
!      =========== Fully Distributed Model on Grid Scale ===========
!========================================================================!
SUBROUTINE FULLMODEL(NSubs,NCols,NRows,NCell,nr,nu,np,ne,NTT,NQ_Sub,LChoice,n1,n2,n3,n4,n5,n6,WetSpa_WrkDir)

REAL :: ki,Kg			!interflow scaling facter and baseflow recession coefficient
REAL :: K_ss,K_ep		!intial soil moisture vs field capacity and plant coefficient
REAL :: g0,g_Max		!initial and maximum groundwater storage
REAL :: K_IMP,kc,cg							!impervious percentage for urban Areas
REAL :: K_Snow,K_Rain						!TEMPerature and Rainfall coefficient for Snow melt
REAL :: K_run								!Rainfall intensity adjusting coefficient for runoff coefficient	 
REAL :: P_max								!maximum Rainfall intensity used for calculating runoff coefficient
REAL :: T0									!TEMPerature shreshold for calculating Snowmelt
REAL :: p(np,nr),pet(ne,nr),t(NTT,nr)								!Rainfall and potential evapotraNSPiration
REAL :: elevation(NRows,NCols),eleva_t(NTT)				!cell elevation and elevation of TEMPerature stations
!REAL :: eleva_p(np),eleva_e(ne)			  			!elevation of precipitation and PET stations
REAL :: Runoff_Co(NRows,NCols),Slope(NRows,NCols)		!potential runoff coefficient and Slope
REAL :: Conductivity(NRows,NCols),Porosity(NRows,NCols)	!Conductivity and porasity
REAL :: FieldCap(NRows,NCols),Poreindex(NRows,NCols)	!field capacity and pore distribution index
REAL :: Wilting(NRows,NCols),Residual(NRows,NCols)		!Wilting point and Residual moisture
REAL :: Interc_max(NRows,NCols),Interc_min(NRows,NCols)	!maximum and minimum interception capacity
REAL :: Depression(NRows,NCols),Rootdepth(NRows,NCols)	!Depression capacity and root depth
REAL :: s_int(NRows,NCols),s_dep(NRows,NCols)			!interception and Depression storage
REAL :: uh(NCell,0:nu),UH_River(NSubs,0:nu)				!IUH of grid cell and river
REAL :: Qs_cell(nr),Qi_cell(nr)				!cell overland flow, interflow 
REAL :: qs(nr),qi(nr),QG(nr)				!overland flow, interflow and groundwater flow
REAL :: sm(NRows,NCols),v_eg(NSubs)			!soil moisture and GW evapotraNSPiration
REAL :: et(NRows,NCols),Kg_Sub(NSubs),Slope_Sub(NSubs)		!evapotranspiration	and subwatershed Kg, Slope
REAL :: Rain_h(nr),Interc_h(nr),TEMP(nr)	!watershed average Rainfall, interception and TEMPerature
REAL :: sm_h(nr),Infil_h(nr)				!watershed soil moisture and infiltration
REAL :: et_h(nr),Perco_h(nr)				!watershed evapotraNSPiration and percolation
REAL :: rs_h(nr),ri_h(nr)					!watershed surface runoff and interflow
REAL :: rg_h(nr),gt_h(nr),QG_s(nr,NSubs)	!watershed groundwater flow and storage
REAL :: Snow(NRows,NCols)					!Snow storage
REAL :: Perco_S(nr,NSubs),gt_s(0:nr,NSubs)	!subwatershed percolation and storage
REAL :: Qs_S(nr,NSubs),Qi_S(nr,NSubs)		!subwatershed qs and qi
REAL :: PET_S(nr,NSubs),et_s(nr,NSubs)		!potential and actual subwatershed evapotraNSPiration
REAL :: out_rs(n1,NRows,NCols),OUT_RI(n2,NRows,NCols),OUT_RG(n3,NRows,NCols)
REAL :: OUT_SM(n4,NRows,NCols),OUT_Et(n5,NRows,NCols)
REAL :: Percentage,KgNL,KiNL,Ki_SUB(NSubs)
INTEGER :: Watershed(NRows,NCols)				!subwatersheds 
INTEGER :: cell_sub(NSubs)					!subwatershed cell account
INTEGER :: No_Sub(NSubs)					!number of subwatersheds for discharge OUTPUT
INTEGER :: UH_Max(NCell),UH_Min(NCell)		!start and end time of IUH
INTEGER :: UHR_Max(NCell),UHR_Min(NCell)	!start and end time of IUH river
INTEGER :: Thiessen_p(NRows,NCols),Thiessen_e(NRows,NCols),Thiessen_t(NRows,NCols),PPP
INTEGER :: Year(nr),Month(nr),Day(nr),Hour(nr),mon(12),nd(nr)
INTEGER :: OUTPUT(5,n6,8),tt(5,n6,2),tt0,NSP(5),nsm(n4)		!numbers and time for spatial OUTPUT
INTEGER :: n1,n2,n3,n4,n5,n6,RowCol	
INTEGER			:: Len_CWD,Len_WetSpa
CHARACTER(len=512) 	:: CWD,WetSpa_WrkDir
CHARACTER(LEN=13) :: HELP1(6), HELP2(6), HELP				!HELP variables
CHARACTER :: name1*1							!file names for spatial OUTPUT
CHARACTER :: name2*2							!file names for spatial OUTPUT
CHARACTER :: name3*3							!file names for spatial OUTPUT
CHARACTER :: name4*4							!file names for spatial OUTPUT
CHARACTER(len=*), PARAMETER :: fmt_huge='999999'
!****************************************************************** 
!****************************************************************** 
!****************************************************************** 
OPEN (10,FILE=TRIM(WetSpa_WrkDir)//'\Arcview\ASCii\Watershed.asc',STATUS='old')
	DO i=1,4
	READ (10,*)							!number of columns
	END DO
	READ (10,*) HELP, NSize				!cell size
CLOSE (10)

Area=REAL(NSize*NSize)

!		input global parameters 
OPEN (1,FILE=TRIM(WetSpa_WrkDir)//'\model\input\input.txt',STATUS='old')
	READ (1,*) 
	READ (1,*) dt			!time interval
	READ (1,*) 
	READ (1,*) Ki,Kg,K_ss,K_ep,g0,g_Max,T0,K_Snow,K_Rain,K_run,P_max,KgNL,KiNL	!global parameters
	READ (1,*) HELP,NQ_Sub	
	IF (NQ_Sub>0) THEN
		READ (1,*) (No_Sub(i),i=1,NQ_Sub)
	ELSE
		READ (1,*)
	ENDIF
!			input the date and Hours for spatial OUTPUT
	READ (1,*)
	DO i=1,5
		READ (1,*) NSP(i)
		IF (NSP(i)>0) THEN
			DO j=1,NSP(i)
				READ (1,*) (OUTPUT(i,j,k), k=1,8)
				tt(i,j,1)=OUTPUT(i,j,1)*1000000+OUTPUT(i,j,2)*10000+OUTPUT(i,j,3)*100+OUTPUT(i,j,4)
				tt(i,j,2)=OUTPUT(i,j,5)*1000000+OUTPUT(i,j,6)*10000+OUTPUT(i,j,7)*100+OUTPUT(i,j,8)
			ENDDO
		ENDIF
		IF (i<5) THEN
			READ (1,*)
			READ (1,*)
		ENDIF
	ENDDO
CLOSE (1)

!		input spatial parameters
OPEN (10,FILE=TRIM(WetSpa_WrkDir)//'\Arcview\ASCii\Runoff_Co.asc',STATUS='old',Action='Read')
OPEN (20,FILE=TRIM(WetSpa_WrkDir)//'\Arcview\ASCii\FieldCap.asc',STATUS='old',Action='Read')
OPEN (30,FILE=TRIM(WetSpa_WrkDir)//'\Arcview\ASCii\Porosity.asc',STATUS='old',Action='Read')
OPEN (40,FILE=TRIM(WetSpa_WrkDir)//'\Arcview\ASCii\Conductivity.asc',STATUS='old',Action='Read')
OPEN (50,FILE=TRIM(WetSpa_WrkDir)//'\Arcview\ASCii\Poreindex.asc',STATUS='old',Action='Read')
OPEN (60,FILE=TRIM(WetSpa_WrkDir)//'\Arcview\ASCii\Depression.asc',STATUS='old',Action='Read')
OPEN (70,FILE=TRIM(WetSpa_WrkDir)//'\Arcview\ASCii\Interc_max.asc',STATUS='old',Action='Read')
OPEN (80,FILE=TRIM(WetSpa_WrkDir)//'\Arcview\ASCii\Interc_min.asc',STATUS='old',Action='Read')
OPEN (90,FILE=TRIM(WetSpa_WrkDir)//'\Arcview\ASCii\Residual.asc',STATUS='old',Action='Read')
OPEN (100,FILE=TRIM(WetSpa_WrkDir)//'\Arcview\ASCii\Rootdepth.asc',STATUS='old',Action='Read')
OPEN (110,FILE=TRIM(WetSpa_WrkDir)//'\Arcview\ASCii\Slope.asc',STATUS='old',Action='Read')
OPEN (120,FILE=TRIM(WetSpa_WrkDir)//'\Arcview\ASCii\Wiltingpoint.asc',STATUS='old',Action='Read')
OPEN (130,FILE=TRIM(WetSpa_WrkDir)//'\Arcview\ASCii\Thiessen_p.asc',STATUS='old',Action='Read')
OPEN (140,FILE=TRIM(WetSpa_WrkDir)//'\Arcview\ASCii\Thiessen_e.asc',STATUS='old',Action='Read')
OPEN (150,FILE=TRIM(WetSpa_WrkDir)//'\Arcview\ASCii\Watershed.asc',STATUS='old',Action='Read')
OPEN (160,FILE=TRIM(WetSpa_WrkDir)//'\Arcview\ASCii\elevation.asc',STATUS='old',Action='Read')

DO i=1,NSubs
	cell_sub(i)=0.0
	Slope_Sub(i)=0.0
END DO
Print *,"..."		! Progress bar

Slope_tot = 0.0
K_IMP = 1.0

DO i=10,160,10
    DO j=1,6
		READ (i,*) HELP1(j),HELP2(j)
	END DO
ENDDO

DO i=1,NRows
	READ (10,*) (Runoff_Co(i,j),j=1,NCols)
	READ (20,*) (FieldCap(i,j),j=1,NCols)
	READ (30,*) (Porosity(i,j),j=1,NCols)
	READ (40,*) (Conductivity(i,j),j=1,NCols)
	READ (50,*) (Poreindex(i,j),j=1,NCols)
	READ (60,*) (Depression(i,j),j=1,NCols)
	READ (70,*) (Interc_max(i,j),j=1,NCols)
	READ (80,*) (Interc_min(i,j),j=1,NCols)
	READ (90,*) (Residual(i,j),j=1,NCols)
	READ (100,*) (Rootdepth(i,j),j=1,NCols)
	READ (110,*) (Slope(i,j),j=1,NCols)
	READ (120,*) (Wilting(i,j),j=1,NCols)
	READ (130,*) (Thiessen_p(i,j),j=1,NCols)
	READ (140,*) (Thiessen_e(i,j),j=1,NCols)
	READ (150,*) (Watershed(i,j),j=1,NCols)
	READ (160,*) (elevation(i,j),j=1,NCols)

    DO j=1,NCols
		IF (Runoff_Co(i,j)>0.0 .and. Interc_max(i,j)<0.01) then
			K_IMP=min(K_IMP, Runoff_Co(i,j))
			kc=Conductivity(i,j)
		ENDIF
		IF (Watershed(i,j)>0 .and. Rootdepth(i,j)>0 .and.Runoff_Co(i,j)>0) then
			FieldCap(i,j) = FieldCap(i,j) * Rootdepth(i,j) * 1000.0
			Porosity(i,j) = Porosity(i,j) * Rootdepth(i,j) * 1000.0
			Wilting(i,j) = Wilting(i,j) * Rootdepth(i,j) * 1000.0
			Residual(i,j) = Residual(i,j) * Rootdepth(i,j) * 1000.0
			Conductivity(i,j) = Conductivity(i,j) * dt
			Slope(i,j) = Slope(i,j) / 100.0
			Slope_tot = Slope_tot + Slope(i,j)
			Slope_Sub(Watershed(i,j)) = Slope_Sub(Watershed(i,j)) + Slope(i,j)
			cell_sub(Watershed(i,j)) = cell_sub(Watershed(i,j)) + 1			!subwatershed cell account
		ENDIF
    END DO
END DO
Print *,"...."		! Progress bar

Slope_tot = Slope_tot / NCell

DO K=1,NSubs
	Slope_Sub(k)=Slope_Sub(K)/cell_sub(K)
END DO

IF (kc>100.0) then
	cg=0.14
ELSEIF (kc>50.0) then
	cg=0.18
ELSEIF (kc>20.0) then
	cg=0.21
ELSEIF (kc>10.0) then
	cg=0.24
ELSEIF (kc>5.0) then
	cg=0.28
ELSEIF (kc>4.0) then
	cg=0.31
ELSEIF (kc>3.0) then
	cg=0.34
ELSEIF (kc>2.0) then
	cg=0.38
ELSEIF (kc>1.3) then
	cg=0.41
ELSEIF (kc>1.0) then
	cg=0.44
ELSEIF (kc>0.5) then
	cg=0.48
ELSE
	cg=0.51
ENDIF		

K_IMP=int((K_IMP-cg)/(1.0-cg)*100)/100.0

if (K_Snow>=0.0) then
	OPEN (170,FILE=TRIM(WetSpa_WrkDir)//'\Arcview\ASCii\Thiessen_t.asc',STATUS='old',Action='Read')
	DO i=1,6
		READ (170,*) HELP
	END DO

	DO i=1,NRows
		READ (170,*) (Thiessen_t(i,j),j=1,NCols)
	END DO
	CLOSE (170)
ENDIF

DO i=10,160,10
	CLOSE (i)
ENDDO

!**************************************************
!	              	input IUH
!**************************************************
IF (LChoice==1) THEN
	OPEN (3, FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\UH_Cell_h.txt',STATUS='old',Action='Read')
ELSE
	OPEN (3, FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\UH_Cell_s.txt',STATUS='old',Action='Read')
	IF (NQ_Sub>0) THEN
		OPEN (8,FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\Q_Sub.txt',Action='Write')
		WRITE(8,80) (No_Sub(i),i=1,NQ_Sub)
	ENDIF
80	FORMAT("    Year   Month      Day     Hour",'//fmt_huge//'(i8))
ENDIF

DO i=1,NCell
	READ (3,*) UH_Min(i),UH_Max(i),(uh(i,j),j=UH_Min(i),UH_Max(i))
END DO
CLOSE (3)
Print *,"..."		! Progress bar

OPEN (4, FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\UH_River.txt',STATUS='old',Action='Read')
do i=1,NSubs
	READ (4,*) UHR_Min(i),UHR_Max(i),(UH_River(i,j),j=UHR_Min(i),UHR_Max(i))
END DO
CLOSE (4)
Print *,".."		! Progress bar
!**************************************************
! input Rainfall and Potential Evapotranspiration data
!**************************************************
OPEN (1,FILE=TRIM(WetSpa_WrkDir)//'\model\input\p.txt',STATUS='old',Action='Read')
OPEN (2,FILE=TRIM(WetSpa_WrkDir)//'\model\input\pet.txt',STATUS='old',Action='Read')
	if (K_Snow >= 0.0) then
		OPEN (3,FILE=TRIM(WetSpa_WrkDir)//'\model\input\t.txt',STATUS='old',Action='Read')
		READ (3,*)
	ENDIF
	READ (1,*) 
	READ (2,*)

DO i=1,Nr
	READ (1,*) Year(i),Month(i),Day(i),Hour(i),(p(j,i),j=1,NP)
	READ (2,*) HELP,HELP,HELP,HELP,(pet(j,i),j=1,NE)
	IF (K_Snow>=0.0) THEN
		READ (3,*) HELP,HELP,HELP,HELP,(t(j,i), j=1,NTT)
	ENDIF
!			calculate the date of the Year
	IF (i>1 .and. Year(i)==Year(i-1)) THEN
		GOTO 110
	ENDIF
	NXX=1900
	do NY=1900,Year(i)
		if (ny==NXX+4) then
			NXX=NY
		ENDIF
	END DO
	if (Year(i)==NXX) then					!test the date in February
		MON(2)=29
	ENDIF
110			ND(i)=0
	if (Month(i)==1) then
		ND(i)=Day(i)
	ELSE
		do j=1,Month(i)-1
			ND(i)=ND(i)+MON(j)
		END DO
		ND(i)=ND(i)+Day(i)
	ENDIF
END DO

CLOSE (1)
CLOSE (2)
CLOSE (3)

!		initialization
DO i=1,NRows
   DO j=1,NCols
		IF (n1>0) THEN
			DO k=1,n1
				out_rs(k,i,j) =0.0
				Print*, k,i,j
			ENDDO
		ENDIF
		IF (n2>0) THEN
			DO k=1,n2
				OUT_RI(k,i,j)=0.0
			END DO
				Print*, k,i,j
		ENDIF
		IF (n3>0) THEN
			DO k=1,n3
				OUT_RG(k,i,j)=0.0
			END DO
				Print*, k,i,j
		ENDIF
		IF (n4>0) THEN
			DO k=1,n4
				OUT_SM(k,i,j)=0.0
			END DO
				Print*, k,i,j
		ENDIF
		IF (n5>0) THEN
			DO k=1,n5
				OUT_Et(k,i,j)=0.0
			END DO
				Print*, k,i,j
		ENDIF
		s_int(i,j)=0.0						!initial interception storage
		s_dep(i,j)=0.0						!initial Depression storage
	END DO
END DO
		
if (K_ss<0.0) then
	OPEN (180,FILE=TRIM(WetSpa_WrkDir)//'\Arcview\ASCii\moisture.asc',STATUS='old')
    do j=1,6
		READ (180,*) HELP1(j), HELP2(j)
    END DO
	do i=1,NRows
		READ (180,*) (sm(i,j),j=1,NCols)
	    do j=1,NCols
			if (Porosity(i,j)>0.0) then
				sm(i,j)=sm(i,j)*Porosity(i,j)	!initial soil moisture
			ENDIF
		END DO
	END DO
	CLOSE (180)
ELSE
	do i=1,NRows
	    do j=1,NCols
			if (FieldCap(i,j)>0.0) then
				sm(i,j)=FieldCap(i,j)*K_ss			!initial soil moisture
			ENDIF
		END DO
	END DO
ENDIF

do i=1,nr
	Rain_h(i)=0.0
	TEMP(i)=0.0
	Interc_h(i)=0.0
	Infil_h(i)=0.0
	et_h(i)=0.0 
	Perco_h(i)=0.0
	rs_h(i)=0.0
	ri_h(i)=0.0
	rg_h(i)=0.0
	gt_h(i)=0.0
	qs(i)=0.0
	qi(i)=0.0
	QG(i)=0.0
	sm_h(i)=0.0
	do j=1,NSubs
		Perco_S(i,j)=0.0
		PET_S(i,j)=0.0
		et_s(i,j)=0.0
		Qs_S(i,j)=0.0
		Qi_S(i,j)=0.0
	END DO
END DO

DO i=1,NSubs
!	Kg_Sub(i)=Kg*Slope_Sub(i)/Slope_tot				!baseflow flow recession coefficient
!   Kg_Sub(i)=Kg*(Slope_Sub(i)/Slope_tot)**0.5		!non-linear
	Kg_Sub(i)=Kg*(Slope_Sub(i)/Slope_tot)**KgNL	! Linear or Non-Linear
	Ki_SUB(i)=Ki*(Slope_Sub(i)/Slope_tot)**KiNL
	v_eg(i)=0.0
	gt_s(0,i)=g0
END DO

DO i=1,n4
	nsm(i)=0
END DO

DO m=1,NRows
	DO n=1,NCols
		if (Month(1)==11) then
			Snow(m,n)=15.0
		ELSEIF (Month(1)==12) then
			Snow(m,n)=25.0
		ELSEIF (Month(1)==1) then
			Snow(m,n)=35.0
		ELSEIF (Month(1)==2) then
			Snow(m,n)=45.0
		ELSE
			Snow(m,n)=0.0
		ENDIF
	END DO
END DO
Print *,"."		! Progress bar
Print *
Print *
Print *
!	========================================================
!      ************* model simulation *************
!	========================================================
OPEN (3,FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\Balance.txt')
OPEN (4,FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\Q_tot.txt')
if (K_Snow>=0.0) then
	write (3,125)
	write (4,135)
ELSE
	write (3,120)
	write (4,130)
ENDIF
120     FORMAT ("    Year   Month      Day     Hour   Rain      inte     s_mo       infi      evap      ",&
        "perc      RS        RI        RG        R        GT")
125     FORMAT ("    Year   Month      Day     Hour   Rain      inte     s_mo       infi      evap      ",&
        "perc      RS        RI        RG        R        GT        TEMP")
130     FORMAT ("    Year   Month      Day     Hour   Rain       Qs        Qi       QG         Q")
135     FORMAT ("    Year   Month      Day     Hour   Rain       Qs        Qi       QG         Q        TEMP")

NUnit=0												!cell unit
PPP=0
CellnumberTemP=0
!		Loop over all rows and columns
RowCol=NRows*NCols
DO m=1,NRows
	DO n=1,NCols
		CellnumberTemP=CellnumberTemP+1
		Percentage = (REAL(CellnumberTemP)/(REAL(NRows)*REAL(NCols)))*100.0
		IF (CellnumberTemP>PPP .or. REAL(CellnumberTemP)>((REAL(NRows)*REAL(NCols))-3)) Then
			Print 150, Percentage, m,n
150			FORMAT (f6.2,"% Completed! (rows:", i6,"     cols:",i6,")")
			PPP = PPP + int(rand()*RowCol/50.0)
		ENDIF

		IF (Watershed(m,n)<0 .or. Runoff_Co(m,n)<0.0 .or. Thiessen_p(m,n)<0.0 .or. &
		Slope(m,n)<0.0 .or. Porosity(m,n)<0.0 .or. Rootdepth(m,n)<0.0) THEN
			GOTO 200
		ENDIF

		NUnit=NUnit+1								!cell unit
		DO j=1,nr
			Qs_cell(j)=0.0
			Qi_cell(j)=0.0
		END DO

!				Loop over all time periods
		DO i=1,nr
			tt0=Year(i)*1000000+Month(i)*10000+Day(i)*100+Hour(i)

!********************** Precipitation and PET for each grid cell
				v_Rain=P(Thiessen_p(m,n),i)
				v_PET=PET(Thiessen_e(m,n),i)*K_ep

!********************** Snowmelt *******************
			IF (K_Snow<0.0) THEN
				v_sm=0.0
				GOTO 152
			ELSE
				T_cell=T(Thiessen_t(m,n),i)
			ENDIF

			IF (T_cell<=T0) THEN
				v_sm=0.0
				Snow(m,n)=Snow(m,n)+v_Rain		
				v_ei=0.0
				v_Interc=0.0
				s_int(m,n)=0.0		
				v_netP=0.0
				v_RS=0.0
				v_Infil=0.0
				v_ed=0.0
				v_Depre=0.0
				s_dep(m,n)=0.0	
				v_es=0.0
				v_RI=0.0
				v_Perco=0.0
				GOTO 180
			ELSEIF (Snow(m,n)<=0.0) then
				v_sm=0.0
				GOTO 152 
			ELSE
				v_sm=min((K_Snow*(T_cell-T0)*dt/24+K_Rain*v_Rain*(T_cell-T0)*dt/24),Snow(m,n))
				Snow(m,n)=Snow(m,n)-v_sm
			ENDIF


!					interception
152			if (v_Rain>0.0 .or. s_int(m,n)>0.0) then
				C_max=Interc_max(m,n)
				C_min=Interc_min(m,n)
				ND0=nd(i)
				Cap_i=Capacity_i(ND0,C_max,C_min)		!calculate interception capacity
				if (v_PET<s_int(m,n)) then
 					v_ei=v_PET							!evaporation from interception storage						
				ELSE
					v_ei=s_int(m,n)
				ENDIF
				if (v_Rain<=(Cap_i-s_int(m,n))) then
					v_Interc=v_Rain						!interception
				ELSE
					v_Interc=max(0.0,Cap_i-s_int(m,n))
				ENDIF
				s_int(m,n)=MAX(0.0,s_int(m,n)+v_Interc-v_ei)	!interception storage
				v_netP=v_Rain-v_Interc							!net Rainfall to the ground
			ELSE
				v_ei=0.0
				v_Interc=0.0
				s_int(m,n)=0.0
				v_netP=0.0
			ENDIF

!					Rainfall excess and infiltration
			v_netP=v_netP+v_sm			!!!!!!!!!!!!!!!!!!!!!!!!!!!!

			if (v_netP>0.0) then
				if (v_netP>=P_max) then
					cp=1.0
				ELSE
					cp=K_run-(K_run-1.0)*v_Rain/P_max
				ENDIF

				if (Runoff_Co(m,n)>0.99) then
					v_run=1.0
				ELSEIF (Interc_max(m,n)<0.0001) then
					v_run=K_IMP+(Runoff_Co(m,n)-K_IMP)*(sm(m,n)/Porosity(m,n))**cp    
				ELSE 	
					v_run=Runoff_Co(m,n)*(sm(m,n)/Porosity(m,n))**cp    
				ENDIF   
				v_RS = v_netP*v_run								!Rainfall excess
				v_Infil=v_netP*(1-v_run)						!infiltration
				sm(m,n)=sm(m,n)+v_Infil							!add to water content
				if (sm(m,n)>Porosity(m,n)) then					!for saturation overland flow
					TEMP1 = sm(m,n)-Porosity(m,n)
					v_RS=v_RS+TEMP1
					v_Infil=v_Infil-TEMP1
					sm(m,n)=Porosity(m,n)
				ENDIF
			ELSE
				v_RS=0.0
				v_Infil=0.0
			ENDIF
!					Depression and overland flow
			IF (v_RS>0.0 .and. Depression(m,n)>0.0) then
				IF ((v_PET-v_ei)<s_dep(m,n)) then
					v_ed=v_PET-v_ei				!evaporation from Depression storage
				ELSE
					v_ed=s_dep(m,n)
				ENDIF
				s_dep1=s_dep(m,n)
				IF (s_dep1> Depression(m,n)) Then
					s_dep1=0.9*Depression(m,n)
				ENDIF
				v_cRain=v_RS-Depression(m,n)*LOG(1.0-s_dep1/Depression(m,n))
				v_Depre=v_RS*EXP(0.0-v_cRain/Depression(m,n))	!Depression
				s_dep(m,n)=MAX(0.0,s_dep(m,n)+v_Depre-v_ed)		!Depression storage
				if (s_dep(m,n)>=Depression(m,n)) then
					v_Depre=Depression(m,n)-s_dep1
					s_dep(m,n)=Depression(m,n)
				ENDIF
				v_RS=v_RS-v_Depre								!overland flow
			ELSEIF (s_dep(m,n)>0.0) then
				if ((v_PET-v_ei)<s_dep(m,n)) then
					v_ed=v_PET-v_ei
				ELSE
					v_ed=s_dep(m,n)
				ENDIF
				v_run=Runoff_Co(m,n)*sm(m,n)/Porosity(m,n)		       
				v_Infil=max(0.0,(s_dep(m,n)-v_ed)*(1-v_run))	!infiltration
				v_Depre=0.0
				s_dep(m,n)=s_dep(m,n)-v_ed-v_Infil
				v_RS=0.0
			ELSE
				v_ed=0.0
				v_Depre=0.0
				s_dep(m,n)=0.0
				v_RS=0.0
			ENDIF

!					interflow
			TEMP1=Porosity(m,n)-Residual(m,n)
			TEMP2=sm(m,n)-Residual(m,n)
			if (TEMP2>0) then			!interflow
				v_RI=Ki_SUB(Watershed(m,n))*Slope(m,n)*Conductivity(m,n)*(TEMP2/TEMP1)**Poreindex(m,n)  
			ELSE
				v_RI=0.0
			ENDIF
			if (v_RI>TEMP2) v_RI = TEMP2 !maximum possible
			sm(m,n) = sm(m,n)-v_RI

!					evapotraNSPiration from soil
			if (sm(m,n)>Residual(m,n)) then
				if (sm(m,n)<FieldCap(m,n)) then
					v_es=(v_PET-v_ei-v_ed)*((sm(m,n)-Wilting(m,n))/(FieldCap(m,n)-Wilting(m,n)))
				ELSE
					v_es=max(0.0,v_PET-v_ei-v_ed)
				ENDIF
			ELSE
				v_es=0.0
			endif
		 	if (Interc_max(m,n)<0.01) then
				v_es=v_es*0.3									!for urban Areas				
			ENDIF
			if (v_es>(sm(m,n)-Residual(m,n))) v_es = sm(m,n)-Residual(m,n) !maximum possible
				sm(m,n) = sm(m,n)-v_es

!					groundwater recharge
			if (sm(m,n)>Residual(m,n)) then						!percolation
				v_Perco = Conductivity(m,n)*((sm(m,n)-Residual(m,n))/TEMP1)**Poreindex(m,n) 
			ELSE
				v_Perco = 0.0
			ENDIF

			if (v_Perco > (sm(m,n)-Residual(m,n))) v_Perco = sm(m,n)-Residual(m,n) !maximum possible
			sm(m,n) = sm(m,n)-v_Perco

!					flow routing
			if (v_RS>0.0) then						
				do k=UH_Min(NUnit),UH_Max(NUnit)
					nt=k+i+1										!time step 
					if (nt>nr) then
						GOTO 160
					ENDIF
					Qs_cell(nt)=Qs_cell(nt)+v_RS/1000.0*uh(NUnit,k)*Area/dt/3600.0
				END DO
			ENDIF
			
160			if (v_RI>0.0) then
				do k=UH_Min(NUnit),UH_Max(NUnit)
					nt=k+i+1										!time step 
					if (nt>nr) then
						GOTO 180
					ENDIF
					Qi_cell(nt)=Qi_cell(nt)+v_RI/1000.0*uh(NUnit,k)*Area/dt/3600.0
				END DO
			ENDIF									

			if (LChoice==1) then	
				qs(i)=qs(i)+Qs_cell(i)				!summation of Qs_cell	
				qi(i)=qi(i)+Qi_cell(i)				!summation of Qi_cell
			ELSE
				Qs_S(i,Watershed(m,n))=Qs_S(i,Watershed(m,n))+Qs_cell(i)
				Qi_S(i,Watershed(m,n))=Qi_S(i,Watershed(m,n))+Qi_cell(i)
			ENDIF

!					water balance
180			Rain_h(i)=Rain_h(i)+v_Rain/NCell
			if (K_Snow>=0.0) then
				TEMP(i)=TEMP(i)+T_cell/NCell
			ENDIF
			Interc_h(i)=Interc_h(i)+v_Interc/NCell
			sm_h(i)=sm_h(i)+sm(m,n)/NCell
			Infil_h(i)=Infil_h(i)+v_Infil/NCell
			et_h(i)=et_h(i)+(v_ei+v_ed+v_es)/NCell
			rs_h(i)=rs_h(i)+v_RS/NCell
			ri_h(i)=ri_h(i)+v_RI/NCell
			Perco_S(i,Watershed(m,n))=Perco_S(i,Watershed(m,n))+v_Perco/cell_sub(Watershed(m,n))
			PET_S(i,Watershed(m,n))=PET_S(i,Watershed(m,n))+v_PET/cell_sub(Watershed(m,n))
			et_s(i,Watershed(m,n))=et_s(i,Watershed(m,n))+(v_ei+v_ed+v_es)/cell_sub(Watershed(m,n))
			et(m,n)=v_ei+v_ed+v_es

!					spatial OUTPUT calculation
			if (NSP(1)>0) then
				do k=1,NSP(1)
					if (tt0>=tt(1,k,1) .and. tt0<=tt(1,k,2)) then
						out_rs(k,m,n)=out_rs(k,m,n)+v_RS
					ENDIF
				END DO
			ENDIF
			if (NSP(2)>0) then
				do k=1,NSP(2)
					if (tt0>=tt(2,k,1) .and. tt0<=tt(2,k,2)) then
						OUT_RI(k,m,n)=OUT_RI(k,m,n)+v_RI
					ENDIF
				END DO
			ENDIF
			if (NSP(3)>0) then
				do k=1,NSP(3)
					if (tt0>=tt(3,k,1) .and. tt0<=tt(3,k,2)) then
						OUT_RG(k,m,n)=OUT_RG(k,m,n)+v_Perco
					ENDIF
				END DO
			ENDIF
			if (NSP(4)>0) then
				do k=1,NSP(4)
					if (tt0>=tt(4,k,1) .and. tt0<=tt(4,k,2)) then
						OUT_SM(k,m,n)=OUT_SM(k,m,n)+sm(m,n)
						if (NUnit==1) then
							nsm(k)=nsm(k)+1
						ENDIF
					ENDIF
				END DO
			ENDIF
			if (NSP(5)>0) then
				do k=1,NSP(5)
					if (tt0>=tt(5,k,1) .and. tt0<=tt(5,k,2)) then
						OUT_Et(k,m,n)=OUT_Et(k,m,n)+et(m,n)
					ENDIF
				END DO
			ENDIF
		END DO
200	continue
	END DO
END DO

!	integration
		do i=1,nr
!	groundwater reservoir
			NRiver=0													!number of channels
			v_EGmin=0.0
			do j=1,NSubs
				NRiver=NRiver+1
		!		v_rg=Kg_Sub(j)*gt_s(i-1,j)**2.0							!non-linear
				v_rg=Kg_Sub(j)*gt_s(i-1,j)
				QG_s(i,j)=v_rg*cell_sub(j)*Area/1000/dt/3600			
				v_eg(j)=(PET_S(i,j)-et_s(i,j))*gt_s(i-1,j)/g_Max
				gt_s(i,j)=gt_s(i-1,j)+Perco_S(i,j)-v_rg-v_eg(j)
				Perco_h(i)=Perco_h(i)+Perco_S(i,j)*cell_sub(j)/NCell
				rg_h(i)=rg_h(i)+v_rg*cell_sub(j)/NCell
				gt_h(i)=gt_h(i)+gt_s(i,j)*cell_sub(j)/NCell
				if (v_eg(j)>0.0) then										!total evapotraNSPiration
					et_h(i)=et_h(i)+v_eg(j)*cell_sub(j)/NCell
					v_EGmin=max(v_EGmin,v_eg(j))
				ENDIF

				do k=UHR_Min(NRiver),UHR_Max(NRiver)						!baseflow routing
					nt=k+i	
					if (nt>nr) then
						GOTO 210
					ENDIF
					QG(nt)=QG(nt)+QG_s(i,j)*UH_River(NRiver,k)
				END DO

!		discharge at subwatershed outlet
210				if (LChoice==2) then						
					if (NQ_Sub>0) then												
						do m=1,NQ_Sub
							if (j==No_Sub(m)) then
								Qs_S(i,m)=Qs_S(i,m)+Qi_S(i,m)+QG_s(i,m)
							ENDIF
						END DO
					ENDIF	
!		outflow at watershed outlet
					do k=UHR_Min(NRiver),UHR_Max(NRiver)			!river damping
           				nt=k+i
						if (nt>nr) then
							GOTO 220
						ENDIF
           				qs(nt)=qs(nt)+Qs_S(i,j)*UH_River(NRiver,k)
           				qi(nt)=qi(nt)+Qi_S(i,j)*UH_River(NRiver,k)
  					END DO
				ENDIF
220				continue
			END DO

			if (NSP(5)>0 .and.v_EGmin>0.0) then	 
				do k=1,NSP(5)
					do m=1,NRows
						do n=1,NCols
							if (Watershed(m,n)>0 .and. tt0>=tt(5,k,1) .and. tt0<=tt(5,k,2)) then
								OUT_Et(k,m,n)=OUT_Et(k,m,n)+v_eg(Watershed(m,n))
							ENDIF
						END DO
					END DO
				END DO
			ENDIF

!		discharge and water balane OUTPUT
			if (K_Snow>=0.0) then
				write(4,300) Year(i),Month(i),Day(i),Hour(i),Rain_h(i),qs(i), &
					qi(i),QG(i),qs(i)+qi(i)+QG(i),TEMP(i)
				write(3,300) Year(i),Month(i),Day(i),Hour(i),Rain_h(i),Interc_h(i),sm_h(i),Infil_h(i), &
          			et_h(i),Perco_h(i),rs_h(i),ri_h(i),rg_h(i),rs_h(i)+ri_h(i)+rg_h(i),gt_h(i),TEMP(i)
			ELSE
				write(4,300) Year(i),Month(i),Day(i),Hour(i),Rain_h(i),qs(i), &
					qi(i),QG(i),qs(i)+qi(i)+QG(i)
				write(3,300) Year(i),Month(i),Day(i),Hour(i),Rain_h(i),Interc_h(i),sm_h(i),Infil_h(i), &
          			et_h(i),Perco_h(i),rs_h(i),ri_h(i),rg_h(i),rs_h(i)+ri_h(i)+rg_h(i),gt_h(i)
			ENDIF
300			FORMAT (4i8,25f10.3)

			if (LChoice==2 .and. NQ_Sub>0) then
				write(8,350) Year(i),Month(i),Day(i),Hour(i),(Qs_S(i,j),j=1,NQ_Sub)
			ENDIF
350			FORMAT(4i8,100f10.3)	

		END DO

!       Spatial OUTPUT 
		if (NSP(1)>0) then
			do k=1,NSP(1)
				if (k<10) then
					write (name1, '(I1)') k		 
					OPEN (5,FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\runoff000'//name1//'.asc')
				ELSEIF (k<100) then
					write (name2, '(I2)') k
					OPEN (5,FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\runoff00'//name2//'.asc')
				ELSEIF (k<1000) then
					write (name3, '(I3)') k
					OPEN (5,FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\runoff0'//name3//'.asc')
				ELSE 
					write (name4, '(I4)') k
					OPEN (5,FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\runoff'//name4//'.asc')
				ENDIF
				do j=1,5
					write (5,*) HELP1(j),HELP2(j)
				ENDDO
				write (5,*) HELP1(6),"-1.0"
				do m=1,NRows
					do n=1,NCols
						if (Watershed(m,n)<0.0 .or. out_rs(k,m,n)<0.0) then
							out_rs(k,m,n)=-1.0
						ENDIF
					END DO
					write (5,230) (out_rs(k,m,n), n=1,NCols) 
				END DO
				CLOSE(5)
			END DO
		ENDIF
230		FORMAT (1000f10.2)

		if (NSP(2)>0) then
			do k=1,NSP(2)
				if (k<10) then		
					write (name1, '(I1)') k		 
					OPEN (5,FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\interflow000'//name1//'.asc')
				ELSEIF (k<100) then
					write (name2, '(I2)') k
					OPEN (5,FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\interflow00'//name2//'.asc')
				ELSEIF (k<1000) then
					write (name3, '(I3)') k
					OPEN (5,FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\interflow0'//name3//'.asc')
				ELSE
					write (name4, '(I4)') k
					OPEN (5,FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\interflow'//name4//'.asc')					
				ENDIF
				do j=1,5
					write (5,*) HELP1(j),HELP2(j)
				ENDDO
				write (5,*) HELP1(6),"-1.0"
				do m=1,NRows
					do n=1,NCols
						if (Watershed(m,n)<0.0 .or. OUT_RI(k,m,n)<0.0) then
							OUT_RI(k,m,n)=-1.0
						ENDIF
					END DO
					write (5,230) (OUT_RI(k,m,n), n=1,NCols) 
				END DO
				CLOSE(5)
			END DO
		ENDIF

		if (NSP(3)>0) then
			do k=1,NSP(3)
				if (k<10) then		 
					write (name1, '(I1)') k		 
					OPEN (5,FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\recharge000'//name1//'.asc')
				ELSEIF (k<100) then
					write (name2, '(I2)') k
					OPEN (5,FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\recharge00'//name2//'.asc')
				ELSEIF (k<1000) then
					write (name3, '(I3)') k
					OPEN (5,FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\recharge0'//name3//'.asc')
				ELSE
					write (name4, '(I4)') k
					OPEN (5,FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\recharge'//name4//'.asc')
				ENDIF
				do j=1,5
					write (5,*) HELP1(j),HELP2(j)
				ENDDO
				write (5,*) HELP1(6),"-1.0"
				do m=1,NRows
					do n=1,NCols
						if (Watershed(m,n)<0.0 .or. OUT_RG(k,m,n)<0.0) then
							OUT_RG(k,m,n)=-1.0
						ENDIF
					END DO
					write (5,230) (OUT_RG(k,m,n), n=1,NCols) 
				END DO
				CLOSE(5)
			END DO
		ENDIF

		if (NSP(4)>0) then
			do k=1,NSP(4)
				if (k<10) then		 
					write (name1, '(I1)') k		 
					OPEN (5,FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\moisture000'//name1//'.asc')
				ELSEIF (k<100) then
					write (name2, '(I2)') k
					OPEN (5,FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\moisture00'//name2//'.asc')
				ELSEIF (k<1000) then
					write (name3, '(I3)') k
					OPEN (5,FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\moisture0'//name3//'.asc')
				ELSE
					write (name4, '(I4)') k
					OPEN (5,FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\moisture'//name4//'.asc')
				ENDIF
				do j=1,5
					write (5,*) HELP1(j),HELP2(j)
				ENDDO
				write (5,*) HELP1(6),"-1.0"
				do m=1,NRows
					do n=1,NCols
						if (Watershed(m,n)<0.0 .or. OUT_SM(k,m,n)<0.0) then
							OUT_SM(k,m,n)=-1.0
						ELSE
							OUT_SM(k,m,n)=OUT_SM(k,m,n)/nsm(k)/Porosity(m,n)		!relative saturation
						ENDIF
					END DO
					write (5,230) (OUT_SM(k,m,n), n=1,NCols) 
				END DO
				CLOSE(5)
			END DO
		ENDIF

		if (NSP(5)>0) then
			do k=1,NSP(5)
				if (k<10) then		 
					write (name1, '(I1)') k		 
					OPEN (5,FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\evaporation000'//name1//'.asc')
				ELSEIF (k<100) then
					write (name2, '(I2)') k
					OPEN (5,FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\evaporation00'//name2//'.asc')
				ELSEIF (k<1000) then
					write (name3, '(I3)') k
					OPEN (5,FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\evaporation0'//name3//'.asc')
				ELSE
					write (name4, '(I4)') k
					OPEN (5,FILE=TRIM(WetSpa_WrkDir)//'\model\OUTPUT\evaporation'//name4//'.asc')
				ENDIF
				do j=1,5
					write (5,*) HELP1(j),HELP2(j)
				ENDDO
				write (5,*) HELP1(6),"-1.0"
				do m=1,NRows
					do n=1,NCols
						if (Watershed(m,n)<0.0 .or. OUT_Et(k,m,n)<0.0) then
							OUT_Et(k,m,n)=-1.0
						ENDIF
					END DO
					write (5,230) (OUT_Et(k,m,n), n=1,NCols) 
				END DO
				CLOSE(5)
			END DO
		ENDIF
		CLOSE (3)
		CLOSE (4)
		CLOSE (8)

500     RETURN
Print *,"..... ended successfully!"		! Progress bar

END

!========================================================================!
        FUNCTION Capacity_i(ND0,C_max,C_min)
        PARAMETER (pi=3.14159)
        HELP0=(1.0+SIN(2.0*Pi*(ND0-87.0)/365.0))**1.35
        Capacity_i=C_min+(C_max-C_min)*HELP0/2.55
        END
!========================================================================!
