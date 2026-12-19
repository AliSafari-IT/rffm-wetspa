cd C:\ESRI\VMM\Projects\WetSpa\ArcView\ASCii 
del *.asc 
cd C:\ESRI\VMM\Projects\WetSpa\ArcView\ASCii\DeAA\50m
copy *.asc C:\ESRI\VMM\Projects\WetSpa\ArcView\ASCii 
cd C:\ESRI\VMM\Projects\WetSpa\Model\Input 
del *.txt 
cd C:\ESRI\VMM\Projects\WetSpa\Model\Input\DeAA 
copy Q_22052004.txt C:\ESRI\VMM\Projects\WetSpa\Model\Input\Q.txt 
copy P_22052004.txt C:\ESRI\VMM\Projects\WetSpa\Model\Input\P.txt
copy PET_22052004.txt C:\ESRI\VMM\Projects\WetSpa\Model\Input\PET.txt
copy Input.txt C:\ESRI\VMM\Projects\WetSpa\Model\Input 

cd C:\ESRI\VMM\Projects\WetSpa\Model\PROGRAM 
VMM_BuildUp_4_Model1_2018.bat

cd C:\ESRI\VMM\Projects\WetSpa\Model\Program\DeAA 
Pause