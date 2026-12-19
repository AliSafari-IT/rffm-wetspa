Echo OFF
Echo ...
Echo .....
Echo -------- Building FloodFrequencyAnalysis.f90 using GFortran/MinGW ---------
Echo .....
Echo ...
cd C:\MinGW\bin
del FloodFrequencyAnalysis.exe
cd C:\ESRI\VMM\Projects\WetSpa\Model\Program
del FloodFrequencyAnalysis.exe
cd C:\MinGW\bin
GFortran -ffree-line-length-512 FloodFrequencyAnalysis.f90 -o FloodFrequencyAnalysis.exe
copy FloodFrequencyAnalysis.exe C:\ESRI\VMM\Projects\WetSpa\Model\Program
copy FloodFrequencyAnalysis.f90 C:\ESRI\VMM\Projects\WetSpa\Model\Program
copy FloodFrequencyAnalysis.exe C:\ESRI\VMM\4Sync\VMM\Program
copy FloodFrequencyAnalysis.f90 C:\ESRI\VMM\4Sync\VMM\Program
cd C:\ESRI\VMM\Projects\WetSpa\Model\Program
FloodFrequencyAnalysis.exe
cd C:\MinGW\bin
pause
