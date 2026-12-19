@echo off
echo           ______ Compiling WetSpa_Module.f90 ______
g:
cd G:\TEMP\Ali\27062018\WetSpaModeling\Parallel#2\WetSpa\Model\Program\
Del WetSpa_Module.mod
Del WetSpa_Module.o
Del WetSpa_FullDist.exe

echo(
echo           ______ Compiling WetSpa_Module.f90 ______
GFortran -ffree-line-length-512 -c WetSpa_Module.f90
echo(
echo           ______ Compiling WetSpa_Module and WetSpa_FullDist.f90 ______
GFortran -ffree-line-length-512 WetSpa_FullDist.f90 WetSpa_Module.f90 -o WetSpa_FullDist.exe
WetSpa_FullDist.exe

pause 

