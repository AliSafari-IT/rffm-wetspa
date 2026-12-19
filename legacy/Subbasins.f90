Program Modelling_of_all_basins_and_Sub_basins_for_the_DMIP2

REAL T1, T2
     

        print*, '        Modelling of All basins and Sub basins for the DMIP2, Oklahoma '
        print*, '              ----------------------------------------------------'
        print*, ' '

!########### MODEL 1 #################################################################

!	Subbasins of BaronFork
call system('H:\DMIP2\RUN30\BaronFork\Wetspa\model\input\inp_Eldo2\Eldo2_Model1.bat')
call system('H:\DMIP2\RUN30\BaronFork\Wetspa\model\input\inp_peach\Peach_Model1.bat')
call system('H:\DMIP2\RUN30\BaronFork\Wetspa\model\input\inp_dutch\dutch_Model1.bat')

!	Subbasins of Blue
call system('H:\DMIP2\RUN30\Blue\Wetspa\model\input\inp_Bluo2\Bluo2_Model1.bat')
call system('H:\DMIP2\RUN30\Blue\Wetspa\model\input\inp_Connr\Connr_Model1.bat')
call system('H:\DMIP2\RUN30\Blue\Wetspa\model\input\inp_Blup1\Blup1_Model1.bat')

!	Subbasins of ElkTiff
call system('H:\DMIP2\RUN30\ElkTiff\Wetspa\model\input\inp_Tifm7\Tifm7_Model1.bat')
call system('H:\DMIP2\RUN30\ElkTiff\Wetspa\model\input\inp_Powel\Powel_Model1.bat')
call system('H:\DMIP2\RUN30\ElkTiff\Wetspa\model\input\inp_Lanag\Lanag_Model1.bat')

!	Subbasins of Tahlequah
call system('H:\DMIP2\RUN30\Tahlequah\Wetspa\model\input\inp_Talo2\Talo2_Model1.bat')
call system('H:\DMIP2\RUN30\Tahlequah\Wetspa\model\input\inp_Sloa4\Sloa4_Model1.bat')
call system('H:\DMIP2\RUN30\Tahlequah\Wetspa\model\input\inp_Wtto2\Wtto2_Model1.bat')
call system('H:\DMIP2\RUN30\Tahlequah\Wetspa\model\input\inp_Savoy\Savoy_Model1.bat')
call system('H:\DMIP2\RUN30\Tahlequah\Wetspa\model\input\inp_Caves\Caves_Model1.bat')
call system('H:\DMIP2\RUN30\Tahlequah\Wetspa\model\input\inp_ElmSp\ElmSp_Model1.bat')
call system('H:\DMIP2\RUN30\Tahlequah\Wetspa\model\input\inp_Knso2\Knso2_Model1.bat')
call system('H:\DMIP2\RUN30\Tahlequah\Wetspa\model\input\inp_Sprin\Sprin_Model1.bat')
call system('H:\DMIP2\RUN30\Tahlequah\Wetspa\model\input\inp_Wsilo\Wsilo_Model1.bat')


!	Subbasins of Watts
call system('H:\DMIP2\RUN30\Watts\Wetspa\model\input\inp_Wtto2\Wtto2_Model1.bat')
call system('H:\DMIP2\RUN30\Watts\Wetspa\model\input\inp_Sloa4\Sloa4_Model1.bat')
call system('H:\DMIP2\RUN30\Watts\Wetspa\model\input\inp_Savoy\Savoy_Model1.bat')
call system('H:\DMIP2\RUN30\Watts\Wetspa\model\input\inp_Caves\Caves_Model1.bat')
call system('H:\DMIP2\RUN30\Watts\Wetspa\model\input\inp_ElmSp\ElmSp_Model1.bat')





pause



End 
