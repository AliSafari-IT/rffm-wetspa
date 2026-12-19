g:
cd G:\TEMP\Ali\27062018\WetSpaModeling\Parallel#2\WetSpa\Model\Program\
CLS

Del Make_SimInfo.exe

GFortran -ffree-line-length-none Make_SimInfo.f90 -o Make_SimInfo.exe

Make_SimInfo.exe

pause 

