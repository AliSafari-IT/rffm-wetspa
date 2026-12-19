
Program Pet_Valid
character (LEN=15) :: help 
Integer::YYYY1, MM1, DD1, HH1 
Integer::YYYY2, MM2, DD2, HH2 

        print*, ' '
        print*, ' '
        print*, 'Extracting Pet_Valid.txt from Pet.txt '
        print*, ' '
        print*, ' '

open (1, FILE='..\..\model\input\Running_periods.txt',STATUS='old') 
do i=1,26
 read (1,*) help 
end do 
 read (1,*) nr
close (1) 
 


open (1, FILE='..\..\model\input\P.txt',STATUS='old') 
read (1,*) help 
nq=0     
do i=1,10000000 
 read (1,*,end=20) help
end do 
20 nq=i-1 
close (1) 
call head(nq,nr,i)
end program
!******************************************************

subroutine head(nq,nr,i)
character (LEN=15) :: help 
integer::nq,i,ns,ne, nr, j
real::rain(nq, nr),Qs(nq),Qi(nq),Qg(nq),Q(nq)
integer::year(nq),month(nq),day(nq),hour(nq),Staion_nr(nr)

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


do j=1,nr
Staion_nr(j)=j
enddo

open (2, FILE='..\..\model\input\Pet.txt',STATUS='old') 
read (2,*) help 
open (3,FILE='..\..\model\input\Pet_Val.txt') 
   write (3,135)"year month day hour", (Staion_nr(j),j=1,nr)
135   format (a19,1000i9)

do i=1,nq
read (2,*) year(i),month(i),day(i),hour(i), (rain(i,j),j=1,nr)
ldate=1000000*year(i)+10000*month(i)+100*day(i)+hour(i)
if (ldate>=ldate1 .and. ldate<=ldate2) then
   WRITE(3,22) year(i),month(i),day(i),hour(i),(rain(i,j),j=1,nr)
end if

end do 
close (2) 
close (3)
 22 format (i4,2X,i2,3X,i2,2X,i2,2X,<nr>f9.4) 
        print*, '                ================================================='
        print*, '                Program terminated correctly!'

end 

