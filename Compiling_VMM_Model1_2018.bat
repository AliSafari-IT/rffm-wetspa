CLS
cd C:\MinGW\bin
del VMM_Model1_2018.exe
cd C:\ESRI\VMM\Projects\WetSpa\Model\Program
del VMM_Model1_2018.exe
cd C:\MinGW\bin
GFortran VMM_Model1_2018.f90 -o VMM_Model1_2018.exe
copy VMM_Model1_2018.exe C:\ESRI\VMM\Projects\WetSpa\Model\Program
copy VMM_Model1_2018.f90 C:\ESRI\VMM\Projects\WetSpa\Model\Program
cd C:\ESRI\VMM\Projects\WetSpa\Model\Program
VMM_Model1_2018.exe
cd C:\MinGW\bin

copy VMM_Model1_2018.exe C:\ESRI\VMM\4Sync\VMM
copy VMM_Model1_2018.f90 C:\ESRI\VMM\4Sync\VMM

pause

