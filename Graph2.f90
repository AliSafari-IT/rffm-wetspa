!  graphs.f90 - QuickWin package, plotting of data
!
!  Compile using:
!    df /libs:qwin Graph.f90
!
! Anja Cosemans: 21 december 2008
    
Program graphs

	  USE DFLIB
      LOGICAL             statusmode
      TYPE (windowconfig) myscreen
      COMMON              myscreen

	  INTEGER(2)            status, halfx, halfy ! INTEGER(1) = 1 byte, value is max 2**8 = 256
      INTEGER(2)            xwidth, yheight, cols, rows
      INTEGER(4)            rgbcolor, oldcolor
	  integer				i, m

	  integer(4)			day, month, year, hour, date_start, date_stop, date_current, test

      REAL(8)               x, v, c, offset, offset2	! begin position of the plot, distance between consecutive points

      TYPE (wxycoord)       wxy
      TYPE (rccoord)        curpos

	  integer		::		k, l !length of the array, elements per cell in X-direction
	  real::ki,Kg,K_ss,K_ep,g0,g_max,T0,k_snow,k_rain,k_run,P_max

		character (LEN=12) :: help	! dummy value
		integer(4) :: tijd(100000)
		real(8) :: q(100000) ! array for values of the file
		real(8) :: qm(100000) ! array for values of the file
		integer j, datalength, Qmax_obs_date, Qmax_sim_date

		real(8) :: min1, max1, rmin1, rmax1, min2, max2, rmin2, rmax2,rmax, Observed, Simulated
save
		! initialising period values
		test = 1
		open (1, FILE='..\..\model\input\Running_periods.txt',STATUS='old',form='FORMATTED')
		do i=1,34
			read (1,*) help
		end do
			read (1,*) help,date_start,help,date_stop
		close (1)
		date_stop = date_stop - 100
		c = 1.0	 ! elements per cell
		v = 30.0	 ! distance between consecutive points
		offset = v/2 ! space left side
		offset2 = v/2 ! space right side

	  	! toegevoegde code

		min1 = 0.0
		max1 = 0.0
		rmin1 = 0.0
		rmax1 = 0.0
		
		min2 = 0.0
		max2 = 0.0
		rmin2 = 0.0
		rmax2 = 0.0

		open (1, FILE='..\..\model\input\input.txt',STATUS='old',form='FORMATTED')
		do i=1,3
			read (1,*) help
		end do
			read (1,*) ki,Kg,K_ss,K_ep,g0,g_max,T0,k_snow,k_rain,k_run,P_max
		close (1)



		open (1, FILE='..\..\model\output\Q_tot.txt',STATUS='old') 

		read (1,*) help 

		read (1,*) year,month,day,hour,help,help,help,help,q(1)

		date_current = year*1000000 + month*10000 + day*100 + hour

		open (2, FILE='..\..\model\input\Q.txt',STATUS='old') 

		read (2,*) help,help,help,help,help ! first line can be ignored
		
		read (2,*) help,help,help,help,qm(1) ! only fifth column is important

		do while (date_current < date_start)
			read (1,*) year,month,day,hour,help,help,help,help,q(1)
			date_current = year*1000000 + month*10000 + day*100 + hour
			tijd(1) = date_current

			read (2,*) help,help,help,help,qm(1)
		end do

		min1 = q(1)
		max1 = q(1)

		min2 = qm(1)
		max2 = qm(1)

		j = 2




		do while (date_current <= date_stop)
			read (1,*) year,month,day,hour,help,help,help,help,q(j) 
			date_current = year*1000000 + month*10000 + day*100 + hour
			tijd(j) = date_current
			min1 = min(min1,q(j))
			max1 = max(max1,q(j))
Qmax_sim = max1 * 1.0
			read (2,*) help,help,help,help,qm(j) 
			min2 = min(min2,qm(j))
			max2 = max(max2,qm(j))
Qmax_obs = max2 * 1.0

			j = j + 1
			test = test + 1
		end do

		close (1)
		close (2)


date_current = date_start
		open (1, FILE='..\..\model\output\Q_tot.txt',STATUS='old') 
		read (1,*) help 
		do while (date_current <= date_stop)
			read (1,*) year,month,day,hour,help,help,help,help,Simulated
			date_current = year*1000000 + month*10000 + day*100 + hour
			if (Qmax_sim .EQ. Simulated) then
				Qmax_sim_date = date_current
			end if
		end do
		close (1)

		rmin1 = int(min1)
		rmax1 = int(max1) + 1

		rmin2 = int(min2)
		rmax2 = int(max2) + 1


!
!     Set the screen to the best resolution and maximum number of 
!     available colors.
      myscreen.numxpixels   = -1
      myscreen.numypixels   = -1
      myscreen.numtextcols  = -1
      myscreen.numtextrows  = -1
      myscreen.numcolors    = -1
	  myscreen.fontsize = -1
      myscreen.title = " "C

	  statusmode = SETWINDOWCONFIG(myscreen)
      IF(.NOT. statusmode) statusmode = SETWINDOWCONFIG(myscreen)

      statusmode = GETWINDOWCONFIG( myscreen )


!		opzetten van het scherm
      CALL CLEARSCREEN( $GCLEARSCREEN )
      xwidth  = myscreen.numxpixels ! schermresolutie 1280
      yheight = myscreen.numypixels ! schermresolutie 1024
      cols    = myscreen.numtextcols ! bij mij 160
      rows    = myscreen.numtextrows ! bij mij 64
      !halfx   = xwidth / 2
      !halfy   = (yheight / rows) * ( rows / 2 )
      halfx   = xwidth /1.25
      halfy   = (yheight / rows) * ( rows /1.25 )

		! k and l or number of elements in both files
	  	k = test - 1
		l = k
		! v is the distance in pixels between the points, is related to the width of the screen
		v = (xwidth - 60 -60)/(real(k))
		
		
! Horizontal increment
		datalength = test
		if (datalength < 10.0) then
		c =1
		else if (datalength < 20.0) then
		c=2
		else if (datalength < 50.0) then
		c=4
		else if (datalength < 100.0) then
		c=10
		else if (datalength < 200.0) then
		c=15
		else if (datalength < 500.0) then
		c=20
		else if (datalength < 1000.0) then
		c=50
		else if (datalength < 2500.0) then
		c=75
		else if (datalength < 5000.0) then
		c=100
		else if (datalength < 10000.0) then
		c=200
		else if (datalength < 25000.0) then
		c=1000
		else if (datalength < 50000.0) then
		c=5000
		else if (datalength < 100000.0) then
		c=10000
		else
		c=20000
		end if

	  rmin1 = min(rmin1,rmin2)
	  rmax1 = max(rmax1,rmax2)
! vertical increment
		if ((rmax1-rmin1) < 10) then
		cc =1
		else if ((rmax1-rmin1) < 20) then
		cc=2
		else if ((rmax1-rmin1) < 50) then
		cc=4
		else if ((rmax1-rmin1) < 100) then
		cc=10
		else if ((rmax1-rmin1) < 200) then
		cc=15
		else if ((rmax1-rmin1) < 500) then
		cc=20
		else if ((rmax1-rmin1) < 1000) then
		cc=50
		else if ((rmax1-rmin1) < 5000) then
		cc=100
		else
		cc=200
		end if

      CALL SETVIEWPORT( INT2(60), INT2(160), v*(k-1)+offset+offset2, halfy - 1 ) ! position and size of the drawing area on the screen of the user

	  CALL SETTEXTWINDOW( INT2(1), INT2(1), rows, cols) ! nothing...? text area?

	  status = SETWINDOW( .TRUE., 0, rmin1, v*(k-1)+offset+offset2, rmax1) ! y-waarde negatief opdat y-waarde in grafiek loopt zoals we gewend zijn!

	  status = RECTANGLE_W( $GBORDER, 0, rmin1, v*(k-1)+offset+offset2, rmax1) ! yellow square

!
!     Plot the points.
!
	  print *,'For the calibration period from:',date_start,' to',date_stop+100
	  print *,'Number of time-steps:',int(test) 
	  write (*,100) int(rmin1),int(rmax1)
100	  Format(' Lower Y-value:',i4,' & ','Higher Y-value:',i7)
      print *,'Simulated (red), Observed (blue)'
	  write (*,105) Qmax_obs,Qmax_sim,Qmax_sim_date
105	  Format(' Observed peak flow:',f7.1,' Simulated peak flow',f7.1, ' m3/s',' (occured on:',i10,').')
	  write (*,110) int(c),int(cc)
110	  Format(' Grid cell sizes:',i5,' hours by',i3 ' m3/s.')
	  write (*,115)
115   Format('Model parameters:    ki      Kg    K_ss  K_ep     g0     g_max   T0     k_snow   k_rain   k_run  P_max')
	  write (*,120) ki,Kg,K_ss,K_ep,g0,g_max,T0,k_snow,k_rain,k_run,P_max
120   Format(17x, f8.3,x,f8.6,x,f5.3,x,f5.3,2(x,f7.1),x,f6.3,x,f8.3,x,f8.5,x,f7.3,x,f6.1)

	  if (k .ne. l) then
		print *,'Files contain different number of elements!'
	  endif
	  if (k >= 100000) then
		print *,'Check size of the file, file is to big, adjust array size!'
	  endif 
	  if (l >= 100000) then
		print *,'Check size of the file, file is to big, adjust array size!' 
	  endif

	  oldcolor = SETCOLORRGB( #3F3F00)   ! full green

	  ! vertical lines
	  x = 1.0_8 + offset
      DO i = 1, k   ! number of values from the array
		 if (((i/c) - int(i/c))== 0) then ! grootte is standaard c
			CALL MOVETO_W( x, rmin1, wxy ) 
			status = LINETO_W( x, rmax1 ) 
		 end if
			x = x + v	! c elementen per cel
	  END DO

	  ! horizontale lijnen
	  x = rmin1 ! lijnen beginnen vanaf laagste y-waarde = rmin1
	  DO i = 1,(rmax1-rmin1+1)
		 if (((i/cc) - int(i/cc))== 0) then ! grootte is standaard c
			CALL MOVETO_W( 0.0_8, x, wxy ) ! real(8) voor 0-waarde van x-coordinaat
			status   = LINETO_W(  v*k, x)
		 end if
			x = x + 1
	  END DO

	  x = offset2 ! plotten begint vanaf x-waarde nul
	  oldcolor = SETCOLORRGB( #FF0000 )      ! licht blauw / paars
	  DO i = 1,k
			if (i .NE. k) then
				CALL MOVETO_W( x , qm( i ), wxy )
				status = LINETO_W( x + v, qm( i + 1 ) )	! v is afstand tussen verschillende punten	
				x = x + v
			end if
      END DO

	  x = offset2 ! plotten begint vanaf x-waarde nul
	  oldcolor = SETCOLORRGB( #0000FF )      ! full blue
	  DO i = 1,k
			if (i .NE. k) then
				CALL MOVETO_W( x , q( i ), wxy )
				status = LINETO_W( x + v, q( i + 1 ) )	! v is afstand tussen verschillende punten	
				x = x + v
			end if
      END DO
Stop
      END
