Echo OFF
Echo ...
Echo .....
Echo ------ Building RelDir_VMM_Mean_Spatial_Parameters.f90 using GFortran/MinGW -------
Echo .....
Echo ...
cd C:\MinGW\bin
del RelDir_VMM_Mean_Spatial_Parameters.exe
cd C:\ESRI\VMM\Projects\WetSpa\Model\Program
del RelDir_VMM_Mean_Spatial_Parameters.exe
cd C:\MinGW\bin
GFortran -ffree-line-length-512 RelDir_VMM_Mean_Spatial_Parameters.f90 -o RelDir_VMM_Mean_Spatial_Parameters.exe
copy RelDir_VMM_Mean_Spatial_Parameters.exe C:\ESRI\VMM\Projects\WetSpa\Model\Program
copy RelDir_VMM_Mean_Spatial_Parameters.f90 C:\ESRI\VMM\Projects\WetSpa\Model\Program
copy RelDir_VMM_Mean_Spatial_Parameters.exe C:\ESRI\VMM\4Sync\VMM\Program
copy RelDir_VMM_Mean_Spatial_Parameters.f90 C:\ESRI\VMM\4Sync\VMM\Program
cd C:\ESRI\VMM\Projects\WetSpa\Model\Program
RelDir_VMM_Mean_Spatial_Parameters.exe
cd C:\MinGW\bin
