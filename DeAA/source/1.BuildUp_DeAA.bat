C:
cd C:\ESRI\VMM\Projects\WetSpa\ArcView\ASCii
del *.asc
cd C:\ESRI\VMM\Projects\WetSpa\ArcView\ASCii\DeAA\50m
copy *.asc C:\ESRI\VMM\Projects\WetSpa\ArcView\ASCii
cd C:\ESRI\VMM\Projects\WetSpa\Model\Input
del *.txt
cd C:\ESRI\VMM\Projects\WetSpa\Model\Input\DeAA
copy Q.txt C:\ESRI\VMM\Projects\WetSpa\Model\Input
copy T.txt C:\ESRI\VMM\Projects\WetSpa\Model\Input
copy P.txt C:\ESRI\VMM\Projects\WetSpa\Model\Input
copy PET.txt C:\ESRI\VMM\Projects\WetSpa\Model\Input
copy Input.txt C:\ESRI\VMM\Projects\WetSpa\Model\Input

cd C:\ESRI\VMM\Projects\WetSpa\Model\PROGRAM
VMM_Mean_2018.exe
VMM_IUH_2018.exe
VMM_Subbasins_P_PET_T_2018.exe


cd C:\ESRI\VMM\Projects\WetSpa\Model\Program\DeAA
cd C:\ESRI\VMM\Projects\WetSpa\Model\Output
Copy Mean.txt C:\ESRI\VMM\Projects\WetSpa\Model\Output\DeAA\Mean_50m.TXT

cd C:\ESRI\VMM\Projects\WetSpa\Model\PROGRAM

PAUSE