Echo OFF 
Del RelDir_VMM_Model1_PEST.exe
Cls
Echo ...
Echo .....
Echo ------ Building RelDir_VMM_Model1_PEST.f90 using GFortran/MinGW -------
Echo .....
Echo ...
GFortran -ffree-line-length-512 RelDir_VMM_Model1_PEST.f90 -o RelDir_VMM_Model1_PEST.exe

RelDir_VMM_Model1_PEST.exe

gfortran --version
Pause



