
Program WarCal2Cal 
character (LEN=15) :: help 
Integer::YYYY1, MM1, DD1, HH1 
Integer::YYYY2, MM2, DD2, HH2 

        print*, ' '
        print*, ' '
        print*, 'Extracting Q_tot_Valid.txt from Q_tot.txt '
        print*, ' '
        print*, ' '



open (1, FILE='..\..\model\input\P.txt',STATUS='old') 
read (1,*) help 
nq=0     
do i=1,10000000 
 read (1,*,end=20) help
end do 
20 nq=i-1 
close (1) 
call head(nq,i)
end program
!******************************************************

subroutine head(nq,i)
character (LEN=15) :: help 
integer::nq,i,ns,ne
real::rain(nq),Qs(nq),Qi(nq),Qg(nq),Q(nq)
integer::year(nq),month(nq),day(nq),hour(nq)

open (1, FILE='..\..\model\input\Running_periods.txt',STATUS='old') 
do i=1,12
 read (1,*) help 
end do 
read (1,*) YYYY1, MM1, DD1, HH1 
read (1,*) help
read (1,*) YYYY2, MM2, DD2, HH2
close (1) 
 
ldate1 = 1000000*YYYY1+10000*MM1+100*DD1+HH1 
ldate2 = 1000000*YYYY2+10000*MM2+100*DD2+HH2 


open (2, FILE='..\..\model\output\Q_tot.txt',STATUS='old') 
read (2,*) help 
open (3,FILE='..\..\model\output\Q_tot_Val.txt') 
   write (3,135)
135   format ("    year   month      day     hour   rain       Qs        Qi       Qg        Q(m3/s)")

do i=1,nq
	read (2,*) year(i),month(i),day(i),hour(i), rain(i),Qs(i),Qi(i),Qg(i),Q(i)
	ldate=1000000*year(i)+10000*month(i)+100*day(i)+hour(i)
	if (ldate>=ldate1 .and. ldate<=ldate2) then
	   WRITE(3,22) year(i),month(i),day(i),hour(i),rain(i),Qs(i),Qi(i),Qg(i),Q(i)
	end if
end do 
 22 format (4i8,4f10.3,1f12.4) 
close (2) 
close (3)
        print*, '                ================================================='
        print*, '                Program terminated correctly!'

end 

