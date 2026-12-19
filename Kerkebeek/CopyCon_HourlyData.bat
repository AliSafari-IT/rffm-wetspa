cd C:\ESRI\VMM\Projects\WetSpa\ArcView\ASCii 
del *.asc 
cd C:\ESRI\VMM\Projects\WetSpa\ArcView\ASCii\Kerkebeek\30m 
copy *.asc C:\ESRI\VMM\Projects\WetSpa\ArcView\ASCii 
cd C:\ESRI\VMM\Projects\WetSpa\Model\Input 
del *.txt 
cd C:\ESRI\VMM\Projects\WetSpa\Model\Input\Kerkebeek\Hourly\RawData
copy Q_Hourly_Sint-Michiels-Kerkebeek.TXT C:\ESRI\VMM\Projects\WetSpa\Model\Input\Q.txt
copy P_Hourly_Oostkamp-Zarren.TXT C:\ESRI\VMM\Projects\WetSpa\Model\Input\P.txt
copy pET_Hourly_Zarren.TXT C:\ESRI\VMM\Projects\WetSpa\Model\Input\pET.txt
copy Input.txt C:\ESRI\VMM\Projects\WetSpa\Model\Input\Input.txt
copy Simulation_Periods.txt C:\ESRI\VMM\Projects\WetSpa\Model\Input\Simulation_Periods.txt

Pause