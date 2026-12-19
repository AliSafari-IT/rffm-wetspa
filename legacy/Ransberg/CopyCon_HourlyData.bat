cd C:\ESRI\VMM\Projects\WetSpa\ArcView\ASCii 
del *.asc 
cd C:\ESRI\VMM\Projects\WetSpa\ArcView\ASCii\Ransberg\50m 
copy *.asc C:\ESRI\VMM\Projects\WetSpa\ArcView\ASCii 
cd C:\ESRI\VMM\Projects\WetSpa\Model\Input 
del *.txt 
cd C:\ESRI\VMM\Projects\WetSpa\Model\Input\Ransberg\Hourly\RawData
copy Q.TXT C:\ESRI\VMM\Projects\WetSpa\Model\Input\Q.txt
copy P_Constructed.txt C:\ESRI\VMM\Projects\WetSpa\Model\Input\P.txt
copy pET_Constructed.txt C:\ESRI\VMM\Projects\WetSpa\Model\Input\pET.txt
copy Input.txt C:\ESRI\VMM\Projects\WetSpa\Model\Input\Input.txt
copy Simulation_Periods.txt C:\ESRI\VMM\Projects\WetSpa\Model\Input\Simulation_Periods.txt

Pause