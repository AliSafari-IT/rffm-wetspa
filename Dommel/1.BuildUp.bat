cd C:\ESRI\VMM\Projects\WetSpa\ArcView\ASCii 
del *.asc 
cd C:\ESRI\VMM\Projects\WetSpa\ArcView\ASCii\Dommel\30m 
copy *.asc C:\ESRI\VMM\Projects\WetSpa\ArcView\ASCii 
cd C:\ESRI\VMM\Projects\WetSpa\Model\Input 
del *.txt 
cd C:\ESRI\VMM\Projects\WetSpa\Model\Input\Dommel 
copy Q.txt C:\ESRI\VMM\Projects\WetSpa\Model\Input 
copy T.txt C:\ESRI\VMM\Projects\WetSpa\Model\Input 
copy P.txt C:\ESRI\VMM\Projects\WetSpa\Model\Input 
copy PET.txt C:\ESRI\VMM\Projects\WetSpa\Model\Input 
copy Input.txt C:\ESRI\VMM\Projects\WetSpa\Model\Input 

cd C:\ESRI\VMM\Projects\WetSpa\Model\PROGRAM 
VMM_Mean_2018.exe
VMM_IUH_2018.exe
VMM_Subbasins_P_PET_T_2018.exe

cd C:\ESRI\VMM\Projects\WetSpa\Model\Program\Dommel 
Pause