cd C:\ESRI\VMM\Projects\WetSpa\ArcView\ASCii 
del *.asc 
cd C:\ESRI\VMM\Projects\WetSpa\ArcView\ASCii\Ransberg\50m 
copy *.asc C:\ESRI\VMM\Projects\WetSpa\ArcView\ASCii 
cd C:\ESRI\VMM\Projects\WetSpa\Model\Input 
del *.txt 
cd C:\ESRI\VMM\Projects\WetSpa\Model\Input\Ransberg 
copy Q_Ransberg.txt C:\ESRI\VMM\Projects\WetSpa\Model\Input\Q.txt 
copy T.txt C:\ESRI\VMM\Projects\WetSpa\Model\Input 
copy P_Ransberg.txt C:\ESRI\VMM\Projects\WetSpa\Model\Input\P.txt
copy PET_Ransberg.txt C:\ESRI\VMM\Projects\WetSpa\Model\Input\PET.txt
copy Input.txt C:\ESRI\VMM\Projects\WetSpa\Model\Input 

cd C:\ESRI\VMM\Projects\WetSpa\Model\PROGRAM 
BuildUp_VMM_4_Model1_2018.bat

cd C:\ESRI\VMM\Projects\WetSpa\Model\Program\Ransberg 
Pause