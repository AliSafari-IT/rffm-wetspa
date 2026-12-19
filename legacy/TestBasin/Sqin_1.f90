program DataFormat

	character (LEN=15) :: help 
print*, '		 File Formats for Oklahoma Streamflow simulatiions'

	open (1, FILE='q_tot.txt',STATUS='old') 
	read (1,*) help 

		NR=0			! length of data series    
		do i=1,100000 
		read (1,*,end=10) help 
		end do 
10		NR=i-1 
		close (1) 
call HEAD(NR,I)
        
print*, '                ================================================='
print*, '	                Program terminated correctly!'
end program


!##############################################################################################
Subroutine head(NR,I)

Character (LEN=15) :: help 
Integer::NR,I
Real::rain(NR),Qs(NR),Qi(NR),Qg(NR),Q(NR)
Integer::year(i),month(i),day(i),hour(i)

OPEN (3, FILE='q_tot.txt',STATUS='old') 
READ (3,*) help 
	DO i=1,NR
       READ (3,*) year(i),month(i),day(i),hour(i),rain(i),Qs(i),Qi(i),Qg(i),Q(i)
	ENDDO 
CLOSE (3) 


OPEN (2,FILE='Sqin_1.vub') 

DO i=8785,NR 
	IF (year(i)<2000) THEN
	WRITE(2,*) day(i),month(i),year(i)-1900,hour(i)+1,Q(i)
	ELSE
	WRITE(2,*) day(i),month(i),year(i)-2000,hour(i)+1,Q(i)
	ENDIF
ENDDO 

 close (2) 
!========================================================================
OPEN (4, FILE='Sqin_1.vub',STATUS='old') 

DO i=1,87648
	READ(4,*) day(i),month(i),year(i),hour(i),Q(i)
ENDDO 
CLOSE (4)

OPEN (5,FILE='Sqin_2.vub') 
DO i=1,87648
IF (DAY(I)<10) THEN
	WRITE(5,20) day(i),month(i),year(i),hour(i),Q(i)
	ELSE
	WRITE(5,30) day(i),month(i),year(i),hour(i),Q(i)
	ENDIF
ENDDO 
20 FORMAT ("0",I1,3I,F10.3)
30 FORMAT(I2,3I,F10.3)
CLOSE (5)
!========================================================================
OPEN (6, FILE='Sqin_2.vub',STATUS='old') 

DO i=1,87648
	READ(6,*) day(i),month(i),year(i),hour(i),Q(i)
ENDDO 
CLOSE (6)

OPEN (7,FILE='Sqin_3.vub') 
DO i=1,87648
IF (MONTH(I)<10) THEN
	WRITE(7,40) day(i),month(i),year(i),hour(i),Q(i)
	ELSE
	WRITE(7,50) day(i),month(i),year(i),hour(i),Q(i)
	ENDIF
ENDDO 
40 FORMAT (I2,"0",I1,I,I4,F10.3)
50 FORMAT(I2,I2,I,I4,F10.3)
CLOSE (7)
!========================================================================
OPEN (8, FILE='Sqin_3.vub',STATUS='old') 

DO i=1,87648
	READ(8,*) month(i),year(i),hour(i),Q(i)
ENDDO 
CLOSE (8)

OPEN (9,FILE='Sqin_4.vub') 
DO i=1,87648
IF (YEAR(I)<10) THEN
	WRITE(9,60) month(i),year(i),hour(i),Q(i)
	ELSE
	WRITE(9,70) month(i),year(i),hour(i),Q(i)
	ENDIF
ENDDO 
60 FORMAT (I4,"0",I1,I4,F10.3)
70 FORMAT(I4,I2,I4,F10.3)
CLOSE (9)
!========================================================================
OPEN (12, FILE='Sqin_4.vub',STATUS='old') 

DO i=1,87648
	READ(12,*) year(i),hour(i),Q(i)
ENDDO 
CLOSE (12)

OPEN (13,FILE='Sqin.vub') 

	Write (13,*)"$ Application of the WetSpa model to the DMIP project, phase 2"
	Write (13,*)"$ Modelers: Alireza Safari & Prof. F. De Smedt from the VUB, Belgium"
	Write (13,*)"$ Type of simulation: Hourly Streamflow Simulation"
	Write(13,100)'SQIN ','L3/T ','CMS  ','1    ',"BASIN          "
100	FORMAT(14x,A5,A5,A5,A5,A15)
	Write(13,110) 10,1996,9,2006,1,"F10.3"
110	FORMAT(I2,2X,I4,X,I2,3X,I4,X,I2,3X,A5)

	DO i=1,87648 
		WRITE(13,120) "BASIN", year(i),hour(i),Q(i)
	ENDDO 

120 FORMAT(A5,5x, I6,I4, F10.3)

 close (13) 
!========================================================================
CALL SYSTEM ("DEL SQIN_1.VUB")
CALL SYSTEM ("DEL SQIN_2.VUB")
CALL SYSTEM ("DEL SQIN_3.VUB")
CALL SYSTEM ("DEL SQIN_4.VUB")

END 




