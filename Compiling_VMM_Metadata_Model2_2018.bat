cd C:\MinGW\bin
del VMM_Metadata_Model2_2018.exe
cls
GFortran VMM_Metadata_Model2_2018.f90 -o VMM_Metadata_Model2_2018.exe
copy VMM_Metadata_Model2_2018.exe C:\ESRI\VMM\Projects\WetSpa\Model\Program
copy VMM_Metadata_Model2_2018.f90 C:\ESRI\VMM\Projects\WetSpa\Model\Program
cd C:\ESRI\VMM\Projects\WetSpa\Model\Program
VMM_Metadata_Model2_2018.exe
cd C:\MinGW\bin

copy VMM_Metadata_Model2_2018.exe C:\ESRI\VMM\4Sync\VMM
copy VMM_Metadata_Model2_2018.f90 C:\ESRI\VMM\4Sync\VMM

pause

