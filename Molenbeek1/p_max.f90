program mAXIMUMrAINFALL

character (LEN=15) :: help 
open (1, FILE='..\..\model\input\p_characteristics.txt',STATUS='old')
read (1,*)help, NP
read (1,*)help, NR
CLOSE (1)
CALL  header(NR,NP)

End program

!****************************************************************************
SUBROUTINE header(NR,NP)
REAL :: p(nr,np)
integer :: year(nr),month(nr),day(nr),hour(nr)

		call system ("del ..\..\model\input\p_max.txt")
        open (2, FILE='..\..\model\input\p.txt',STATUS='old')
        open (3, FILE='..\..\model\input\p_max.txt',STATUS='new')
		write(3,*) "Length of precipitation series is: ",NR
		write(3,*) "Number of effective precipitation stations is: ",NP

		read (2,*) help
		 PMAX=0.0
		DO I=1,NR
			DO J=1,NP
			READ (2,*) year(i),month(i),day(i),hour(i),P(I,J)
			PMAX=MAX(PMAX,P(I,J))
			ENDDO
		ENDDO

		WRITE(3,*) "P_max is: ",PMAX

		CLOSE (2)
		CLOSE (3)
END 


!****************************************************************************

