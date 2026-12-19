CLS
cd C:\MinGW\bin
del GWD.exe
cd C:\ESRI\VMM\Projects\WetSpa\Model\Program
del GWD.exe
cd C:\MinGW\bin
GFortran -ffree-line-length-512 GWD.f90 -o GWD.exe
copy GWD.exe C:\ESRI\VMM\Projects\WetSpa\Model\Program
copy GWD.f90 C:\ESRI\VMM\Projects\WetSpa\Model\Program
cd C:\ESRI\VMM\Projects\WetSpa\Model\Program
GWD.exe
cd C:\MinGW\bin

copy GWD.exe C:\ESRI\VMM\4Sync\VMM
copy GWD.f90 C:\ESRI\VMM\4Sync\VMM

pause

