			PROGRAM GWD
!========================================================================!
! *******************************************************************************************
! *******************************************************************************************
CHARACTER(len=512) 	:: CWD	!current working directory
! *******************************************************************************************
CALL GETCWD(CWD)
DO I=1,4
	PRINT*, ' '
END DO

PRINT*,"          Get current working directory!"
PRINT*,""
PRINT*, ' '
PRINT*, ' '
PRINT*, ' '
PRINT*, ' Compiled by MinGW/GFortran v5.0.3 (30/May/2018)'
PRINT*, ' '
PRINT*, ' '
PRINT*, ' '
Print*
Do i=1,10
	write(*,*) repeat(".", i)
ENDDO
Print*, "          Current working directory is:"
WRITE(*,*) "          ", TRIM(CWD)
Do i=0,9
	j=10-i
	write(*,*) repeat(".", j)
ENDDO


OPEN (10,FILE='CWD.txt',Action='WRITE')
	write(10,*) TRIM(CWD)
CLOSE (10)
Call system('CWD.txt')
END PROGRAM

