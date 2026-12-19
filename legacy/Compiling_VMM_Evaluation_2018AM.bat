cd C:\MinGW\bin
GFortran VMM_Evaluation_2018AM.f90 -o VMM_Evaluation_2018AM.exe
copy VMM_Evaluation_2018AM.exe C:\ESRI\VMM\Projects\WetSpa\Model\Program
copy VMM_Evaluation_2018AM.f90 C:\ESRI\VMM\Projects\WetSpa\Model\Program
cd C:\ESRI\VMM\Projects\WetSpa\Model\Program
VMM_Evaluation_2018AM.exe
cd C:\MinGW\bin
copy VMM_Evaluation_2018AM.exe C:\ESRI\VMM\4Sync\VMM
copy VMM_Evaluation_2018AM.f90 C:\ESRI\VMM\4Sync\VMM

pause

