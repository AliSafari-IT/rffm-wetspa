Echo OFF
Del WetSpa_SemiDist.exe
Cls
Echo ...
Echo .....
Echo ------ Building WetSpa_SemiDist.f90 using GFortran/MinGW -------
Echo .....
Echo ...
GFortran -ffree-line-length-512 WetSpa_SemiDist.f90 -o WetSpa_SemiDist.exe

WetSpa_SemiDist.exe
Pause



