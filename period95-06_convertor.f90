
Program DMIP2_TimeSeries_Extractor
character (LEN=15) :: help 

        print*, '                A. Safari (March 2007)/ asafarim@vub.ac.be '
        print*, '                Department of Hydrology and Hydraulic Engineering'
        print*, '                Faculty of Engineering Sciences'
        print*, '                Vrije Universiteit Brussel '
        print*, '                Pleinlaan 2, 1050, Brussels , Belgium'
        print*, '                Date: 09 Nov. 2007'
        print*, '*****************************************************************'
        print*, 'Extracting DMIP2 time series for: Wtto2.txt'


open (1, FILE='Wtto2.txt',STATUS='old') 

do k=1,22  ! need to be adjusted !!!!!!!!!!!!!!!!!!!!!!!!
read (1,*) help 
end do
nr=0     
do i=1,1000000 
 read (1,*,end=20) help 
end do 
20 nr=i-1 
close (1) 
call head(nr,i)
end program
!************************************************************************************************

subroutine head(nr,i)
character (LEN=15) :: help
integer::nr,i
real::Q(nr)
integer::hour(i),DD(i),MM(i),YY(i)

open (3, FILE='Wtto2.txt',STATUS='old') 
	do k=1,22          ! need to be adjusted !!!!!!!!!!!!!!!!!!!!!!!!
	read (3,*) help 
	end do
	 do i=1,nr
		read (3,10) help,DD(i),MM(i),YY(i),hour(i),Q(i)
		if (Q(i) < 0) then
		Q(i)=0
		endif
	 end do 
 10 format (A5,5x, I2,I2,I2,I4,F13.2)	!!!!!!!

close (3) 

open (2,FILE='Wtto2_timeseries.TXT') 
   write (2,135)
135   format ("Year  Month Day Hour        Qm")
! output 
  do i=1,nr 
		if (YY(i) < 10) then
   WRITE(2,22) YY(i)+2000,MM(i),DD(i),hour(i),Q(i)
		Else
   WRITE(2,22) YY(i)+1900,MM(i),DD(i),hour(i),Q(i)
		endif
  end do 
 22 format (I4,2x,I2,4x,I2,2x,I2,4x,F13.2)      !!!!!!!!!!
 close (2) 
! return 

		StartPoint=1995*1000000+10*10000+1*100+1
		EndPoint=2006*1000000+9*10000+30*100+24

open (4, FILE='Wtto2_timeseries.TXT',STATUS='old') 
open (5, FILE='Wtto2_DMIP2_timeseries.TXT') 
write (5,135)
read (4,*) help 
  do i=1,nr 
		read (4,32) YY(i),MM(i),DD(i),hour(i),Q(i)
		
		date=YY(i)*1000000+MM(i)*10000+DD(i)*100+hour(i)
			if (date >= StartPoint .and. date <= EndPoint) then
				WRITE(5,32) YY(i),MM(i),DD(i),hour(i),Q(i)
			endif
  end do
 32 format (I4,2x,I2,4x,I2,2x,I2,4x,F13.2)  !!!!!!!!!!!!!!!!!!!
close (4)
close (5)
call system('del Wtto2_timeseries.TXT')

        print*, '*****************************************************************'
        print*, '                Program terminated correctly!'
        print*, '                 To see the result Open: Wtto2_timeseries.TXT'
call system('Wtto2_DMIP2_timeseries.TXT')

end 

