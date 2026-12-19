g:
cd G:\TEMP\Ali\27062018\WetSpaModeling\Parallel#2\WetSpa\Model\Program\
CLS

Del Temp_Dist4PEST.txt
Del WetSpa_Distributed_CalVal.exe
del WetSpa_FullyDist.exe

GFortran -ffree-line-length-512 WetSpa_Distributed_CalVal.f90 -o WetSpa_Distributed_CalVal.exe

Copy Mean_SP.exe							Mean_SP.exe
Copy RelDir_VMM_IUH_2018.exe				IUH.exe
Copy RelDir_VMM_Subbasins_P_PET_T.exe		Thiessen_P_E_T.exe
Copy RelDir_VMM_Model1_PEST.exe				WetSpa_SemiDist.exe
Copy WetSpa_Distributed_CalVal.exe			WetSpa_FullyDist.exe
Copy RelDir_VMM_Evaluation_CalVal.exe		Model_Evalu.exe

WetSpa_FullyDist.exe

pause 

