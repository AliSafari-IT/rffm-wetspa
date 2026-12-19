
Program WarCal2Cal 
character (LEN=15) :: help 

        print*, '                A. Safari (March 2007)/ asafarim@vub.ac.be '
        print*, '                Department of Hydrology and Hydraulic Engineering'
        print*, '                Faculty of Engineering Sciences'
        print*, '                Vrije Universiteit Brussel '
        print*, '                Pleinlaan 2, 1050, Brussels , Belgium'


open (1, FILE='q_tot.txt',STATUS='old') 
read (1,*) help 
nr=0     
do i=1,10000000 
 read (1,*,end=20) help 
end do 
20 nr=i-1 
close (1) 
call head(nr,i)
end program


subroutine head(nr,i)
character (LEN=15) :: help 
integer::nr,i,ns,ne
real::rain(nr),Qs(nr),Qi(nr),Qg(nr),Q(nr)
integer::year(i),month(i),day(i),hour(i)
open (3, FILE='q_tot.txt',STATUS='old') 
read (3,*) help 
 do i=1,nr
 read (3,*) year(i),month(i),day(i),hour(i),rain(i),Qs(i),Qi(i),Qg(i),Q(i)
end do 
close (3) 
open (2,FILE='Q_TOT_Cal.TXT') 
   write (2,135)
135   format ("    year   month      day     hour   rain       Qs        Qi       Qg         Q")
! output 
  do i=35066,61368 
   WRITE(2,22) year(i),month(i),day(i),hour(i),rain(i),Qs(i),Qi(i),Qg(i),Q(i)
  end do 
 22 format (4i8,6f10.3) 
 close (2) 
! return 

        print*, '                ================================================='
        print*, '                Program terminated correctly!'

end 

