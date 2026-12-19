        PROGRAM STATISTICS

		CHARACTER (LEN=30) :: help,X, Y, Z
		PARAMETER (OBS=87648)
		PARAMETER (N=46)
		INTEGER::i,j,k,N_OBS,t
		REAL:: Q(OBS),Q_AVE(N),Q_SUM,Q_MAX(N),Q_MIN(N),DELTA,STDEV(N)

print*,"Statsitica"

!================================================================================== 
open (1,FILE='Bluo2_Calib5_Sqin.vub',STATUS='old')
open (2,FILE='Bluo2_Unclb5_Sqin.vub',STATUS='old')
open (3,FILE='Blup1_Calib5_Sqin.vub',STATUS='old')
open (4,FILE='Blup1_Unclb5_Sqin.vub',STATUS='old')
open (5,FILE='Caves_Calib2_Sqin.vub',STATUS='old')
open (6,FILE='Caves_Calib3_Sqin.vub',STATUS='old')
open (7,FILE='Caves_Unclb2_Sqin.vub',STATUS='old')
open (8,FILE='Caves_Unclb3_Sqin.vub',STATUS='old')
open (9,FILE='Connr_Calib5_Sqin.vub',STATUS='old')
open (10,FILE='Connr_Unclb5_Sqin.vub',STATUS='old')
open (11,FILE='Dutch_Calib1_Sqin.vub',STATUS='old')
open (12,FILE='Dutch_Unclb1_Sqin.vub',STATUS='old')
open (13,FILE='Eldo2_Calib1_Sqin.vub',STATUS='old')
open (14,FILE='Eldo2_Unclb1_Sqin.vub',STATUS='old')
open (15,FILE='ElmSp_Calib2_Sqin.vub',STATUS='old')
open (16,FILE='ElmSp_Calib3_Sqin.vub',STATUS='old')
open (17,FILE='ElmSp_Unclb2_Sqin.vub',STATUS='old')
open (18,FILE='ElmSp_Unclb3_Sqin.vub',STATUS='old')
open (19,FILE='Knso2_Calib3_Sqin.vub',STATUS='old')
open (20,FILE='Knso2_Unclb3_Sqin.vub',STATUS='old')
open (21,FILE='Lanag_Calib4_Sqin.vub',STATUS='old')
open (22,FILE='Lanag_Unclb4_Sqin.vub',STATUS='old')
open (23,FILE='Peach_Calib1_Sqin.vub',STATUS='old')
open (24,FILE='Peach_Unclb1_Sqin.vub',STATUS='old')
open (25,FILE='Powel_Calib4_Sqin.vub',STATUS='old')
open (26,FILE='Powel_Unclb4_Sqin.vub',STATUS='old')
open (27,FILE='Savoy_Calib2_Sqin.vub',STATUS='old')
open (28,FILE='Savoy_Calib3_Sqin.vub',STATUS='old')
open (29,FILE='Savoy_Unclb2_Sqin.vub',STATUS='old')
open (30,FILE='Savoy_Unclb3_Sqin.vub',STATUS='old')
open (31,FILE='Sloa4_Calib2_Sqin.vub',STATUS='old')
open (32,FILE='Sloa4_Calib3_Sqin.vub',STATUS='old')
open (33,FILE='Sloa4_Unclb2_Sqin.vub',STATUS='old')
open (34,FILE='Sloa4_Unclb3_Sqin.vub',STATUS='old')
open (35,FILE='Sprin_Calib3_Sqin.vub',STATUS='old')
open (36,FILE='Sprin_Unclb3_Sqin.vub',STATUS='old')
open (37,FILE='Talo2_Calib3_Sqin.vub',STATUS='old')
open (38,FILE='Talo2_Unclb3_Sqin.vub',STATUS='old')
open (39,FILE='Tifm7_Calib4_Sqin.vub',STATUS='old')
open (40,FILE='Tifm7_Unclb4_Sqin.vub',STATUS='old')
open (41,FILE='Wsilo_Calib3_Sqin.vub',STATUS='old')
open (42,FILE='Wsilo_Unclb3_Sqin.vub',STATUS='old')
open (43,FILE='Wtto2_Calib2_Sqin.vub',STATUS='old')
open (44,FILE='Wtto2_Calib3_Sqin.vub',STATUS='old')
open (45,FILE='Wtto2_Unclb2_Sqin.vub',STATUS='old')
open (46,FILE='Wtto2_Unclb3_Sqin.vub',STATUS='old')

do i=1,5
READ (1,*) HELP
READ (2,*) HELP
READ (3,*) HELP
READ (4,*) HELP
READ (5,*) HELP
READ (6,*) HELP
READ (7,*) HELP
READ (8,*) HELP
READ (9,*) HELP
READ (10,*) HELP
READ (11,*) HELP
READ (12,*) HELP
READ (13,*) HELP
READ (14,*) HELP
READ (15,*) HELP
READ (16,*) HELP
READ (17,*) HELP
READ (18,*) HELP
READ (19,*) HELP
READ (20,*) HELP
READ (21,*) HELP
READ (22,*) HELP
READ (23,*) HELP
READ (24,*) HELP
READ (25,*) HELP
READ (26,*) HELP
READ (27,*) HELP
READ (28,*) HELP
READ (29,*) HELP
READ (30,*) HELP
READ (31,*) HELP
READ (32,*) HELP
READ (33,*) HELP
READ (34,*) HELP
READ (35,*) HELP
READ (36,*) HELP
READ (37,*) HELP
READ (38,*) HELP
READ (39,*) HELP
READ (40,*) HELP
READ (41,*) HELP
READ (42,*) HELP
READ (43,*) HELP
READ (44,*) HELP
READ (45,*) HELP
READ (46,*) HELP
end do

!================================================================================== 
call system ("del statistics.txt")

open (47,FILE='statistics.txt',STATUS='NEW')
write(47,*)"NO. OF SIMULATION	Q_AVE	   Q_MAX	 Q_MIN	  STDEV"	

DO I=1,N
Q_SUM(i)=0
QMAX(i)=0
QMIN(i)=0

print*,i
		READ (I,*) X, Y, Z,Q(J)
		Q_SUM(i)=sum(/Q(i,J)/, j=1,obs)
		QMAX(i)=MAX(QMAX,Q(i,J),j=1,obs)
		QMIN(i)=MIN(QMIN,Q(i,J),j=1,obs)
		Q_AVE(I)=Q_SUM(i)/OBS
write(47,10) I,Q_AVE(I),Q_MAX(I),Q_MIN(I)
END DO
10 FORMAT(I10,10X,I10,3F12.3)
close(47)



close (1)
close (2)
close (3)
close (4)
close (5)
close (6)
close (7)
close (8)
close (9)
close (10)
close (11)
close (12)
close (13)
close (14)
close (15)
close (16)
close (17)
close (18)
close (19)
close (20)
close (21)
close (22)
close (23)
close (24)
close (25)
close (26)
close (27)
close (28)
close (29)
close (30)
close (31)
close (32)
close (33)
close (34)
close (35)
close (36)
close (37)
close (38)
close (39)
close (40)
close (41)
close (42)
close (43)
close (44)
close (45)
close (46)

!================================================================================== 

call system ("statistics.txt")

End