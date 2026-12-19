cd K:\DMIP2New\Tahlequah\WetSpa\ArcView\ascii
del *.asc
cd K:\DMIP2New\Tahlequah\WetSpa\ArcView\ascii\Caves
copy *.asc K:\DMIP2New\Tahlequah\WetSpa\ArcView\ascii\
cd K:\DMIP2New\Tahlequah\WetSpa\Model\INPUT
del *.txt
cd K:\DMIP2New\Tahlequah\WetSpa\Model\INPUT\Caves
copy Inp_PEST.txt K:\DMIP2New\Tahlequah\WetSpa\Model\INPUT\Input.txt
copy P.txt K:\DMIP2New\Tahlequah\WetSpa\Model\INPUT\
copy Q.txt K:\DMIP2New\Tahlequah\WetSpa\Model\INPUT\
copy PET.txt K:\DMIP2New\Tahlequah\WetSpa\Model\INPUT\
copy Running_periods.txt K:\DMIP2New\Tahlequah\WetSpa\Model\INPUT\
cd K:\DMIP2New\Tahlequah\WetSpa\Model\PROGRAM
Mean.exe
IUH_V1.0.exe
Model1_option1_V1.0_Thiessen-V2.exe
Balance_cal
Balance_val
P_Calib.exe
P_Valid.exe
Pet_Calib.exe
Pet_Valid.exe
Q_Calib.exe
Q_tot_Calib.exe
Q_tot_Valid.exe
Q_Valid.exe
Evaluator_Cal.exe
Evaluator_Val.exe
cd K:\DMIP2New\Tahlequah\WetSpa\Model\OUTPUT\
Copy Balance_Cal.TXT K:\DMIP2New\Tahlequah\WetSpa\Model\OUTPUT\Caves\Calibrated\
Copy Balance_Val.TXT K:\DMIP2New\Tahlequah\WetSpa\Model\OUTPUT\Caves\Calibrated\
Copy Evaluation_Cal.txt K:\DMIP2New\Tahlequah\WetSpa\Model\OUTPUT\Caves\Calibrated\
Copy Evaluation_Val.txt K:\DMIP2New\Tahlequah\WetSpa\Model\OUTPUT\Caves\Calibrated\
Copy Q_TOT_Cal.TXT K:\DMIP2New\Tahlequah\WetSpa\Model\OUTPUT\Caves\Calibrated\
Copy Q_TOT_Val.TXT K:\DMIP2New\Tahlequah\WetSpa\Model\OUTPUT\Caves\Calibrated\

cd K:\DMIP2New\Tahlequah\WetSpa\Model\INPUT
del input.txt
cd K:\DMIP2New\Tahlequah\WetSpa\Model\INPUT\Caves
copy Inp_Default.txt K:\DMIP2New\Tahlequah\WetSpa\Model\INPUT\Input.txt
cd K:\DMIP2New\Tahlequah\WetSpa\Model\PROGRAM
Model1_option1_V1.0_Thiessen-V2.exe
Balance_cal
Balance_val
Q_tot_Calib.exe
Q_tot_Valid.exe
Evaluator_Cal.exe
Evaluator_Val.exe
cd K:\DMIP2New\Tahlequah\WetSpa\Model\OUTPUT\
Copy Balance_Cal.TXT K:\DMIP2New\Tahlequah\WetSpa\Model\OUTPUT\Caves\Uncalibrated\
Copy Balance_Val.TXT K:\DMIP2New\Tahlequah\WetSpa\Model\OUTPUT\Caves\Uncalibrated\
Copy Evaluation_Cal.txt K:\DMIP2New\Tahlequah\WetSpa\Model\OUTPUT\Caves\Uncalibrated\
Copy Evaluation_Val.txt K:\DMIP2New\Tahlequah\WetSpa\Model\OUTPUT\Caves\Uncalibrated\
Copy Q_TOT_Cal.TXT K:\DMIP2New\Tahlequah\WetSpa\Model\OUTPUT\Caves\Uncalibrated\
Copy Q_TOT_Val.TXT K:\DMIP2New\Tahlequah\WetSpa\Model\OUTPUT\Caves\Uncalibrated\
pause

