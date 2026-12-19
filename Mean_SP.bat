Echo OFF
Del Mean_SP.exe
Cls
Echo ...
Echo .....
Echo ------ Building Mean_SP.f90 using GFortran/MinGW -------
Echo .....
Echo ...
GFortran -ffree-line-length-512 Mean_SP.f90 -o Mean_SP.exe
Mean_SP.exe

Pause



