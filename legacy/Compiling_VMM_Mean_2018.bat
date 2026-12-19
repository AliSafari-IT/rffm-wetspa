CLS
cd C:\MinGW\bin
del VMM_Mean_2018.exe
cd C:\ESRI\VMM\Projects\WetSpa\Model\Program
del VMM_Mean_2018.exe
cd C:\MinGW\bin
GFortran VMM_Mean_2018.f90 -o VMM_Mean_2018.exe
copy VMM_Mean_2018.exe C:\ESRI\VMM\Projects\WetSpa\Model\Program
copy VMM_Mean_2018.f90 C:\ESRI\VMM\Projects\WetSpa\Model\Program
cd C:\ESRI\VMM\Projects\WetSpa\Model\Program
VMM_Mean_2018.exe
cd C:\MinGW\bin

copy VMM_Mean_2018.exe C:\ESRI\VMM\4Sync\VMM
copy VMM_Mean_2018.f90 C:\ESRI\VMM\4Sync\VMM

pause

