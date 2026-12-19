
do j=1,nsubs
	k=10000+j
	Write(Units, '(i4.4)') j
	open(k, file='Balance_Subs_'//Units//'.txt', action="write")
	write(k, '(a)') "        i         gt_s(i-1,j)           gt_s(i-1,j)**GWS_Exp        area/1000.0/dt/3600.0    gt_s(i-1,j)/g_max"
 Enddo

!write(10000+j, *) i,AA1,AA2,AA3,AA4	! TEST 
do j=1,nsubs
	k=10000+j
	close (k)
Enddo




Print*, " Test   2.1: Open file Test"
	Write(Units, '(i4.4)') ModelCalls_nr
Do k=10000,10001
	Write(SubUnit, '(i5.5)') k
	open(k, file='Test_Subbasin_'//SubUnit//'_#'//Units//'.txt', action="write")
	write (k, *) "tt0	 	    v_rain		  		v_pet		    v_sm	    	cap_i	     	v_ei	   		 s_int(m,n)	     v_interc			cp				v_run			k_imp_cell(m,n)	     v_rs		    v_infil			  v_ed	   	  s_dep(m,n)			v_crain			v_depre			v_es			temp1		   	  temp2				v_perco		    v_ri				AA1				AA2				qs(i)			qi(i)			sm(m,n)			rain_h(i)		interc_h(i)	   		 sm_h(i)	     infil_h(i)		  et_h(i)		     rs_h(i)		ri_h(i)		      AA3		       		AA4				AA5			AA6					AA7		  		 AA8		  	 AA9		  		 AA10"
Enddo
		If (i<60) Write(10000,*) tt0,v_rain,v_pet,v_sm,cap_i,v_ei,s_int(m,n),v_interc,cp,v_run,k_imp_cell(m,n),v_rs,v_infil,v_ed,s_dep(m,n),v_crain,v_depre,v_es,temp1,temp2,v_perco,v_ri,AA1,AA2,qs(i),qi(i),sm(m,n),rain_h(i),interc_h(i),sm_h(i),infil_h(i),et_h(i),rs_h(i),ri_h(i),AA3,AA4,AA5,AA6,AA7,AA8,AA9,AA10
		If (i>5000) Write(10001,*) tt0,v_rain,v_pet,v_sm,cap_i,v_ei,s_int(m,n),v_interc,cp,v_run,k_imp_cell(m,n),v_rs,v_infil,v_ed,s_dep(m,n),v_crain,v_depre,v_es,temp1,temp2,v_perco,v_ri,AA1,AA2,qs(i),qi(i),sm(m,n),rain_h(i),interc_h(i),sm_h(i),infil_h(i),et_h(i),rs_h(i),ri_h(i),AA3,AA4,AA5,AA6,AA7,AA8,AA9,AA10
