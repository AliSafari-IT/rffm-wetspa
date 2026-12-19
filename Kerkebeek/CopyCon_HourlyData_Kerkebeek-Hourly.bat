cd Z:\gebruiker\a.safari\VMM\WetSpaModeling\WetSpa\ArcView\ASCii 
del *.asc 
cd Z:\gebruiker\a.safari\VMM\WetSpaModeling\WetSpa\ArcView\ASCii\Kerkebeek\30m 
copy *.asc Z:\gebruiker\a.safari\VMM\WetSpaModeling\WetSpa\ArcView\ASCii 
cd Z:\gebruiker\a.safari\VMM\WetSpaModeling\WetSpa\Model\Input 
del *.txt 
cd Z:\gebruiker\a.safari\VMM\WetSpaModeling\WetSpa\Model\Input\Kerkebeek\Hourly\RawData
copy Q_Hourly_Sint-Michiels-Kerkebeek.TXT Z:\gebruiker\a.safari\VMM\WetSpaModeling\WetSpa\Model\Input\Q.txt
copy P_Hourly_Oostkamp-Zarren.TXT Z:\gebruiker\a.safari\VMM\WetSpaModeling\WetSpa\Model\Input\P.txt
copy pET_Hourly_Zarren.TXT Z:\gebruiker\a.safari\VMM\WetSpaModeling\WetSpa\Model\Input\pET.txt
copy Input.txt Z:\gebruiker\a.safari\VMM\WetSpaModeling\WetSpa\Model\Input\Input.txt
copy Simulation_Periods.txt Z:\gebruiker\a.safari\VMM\WetSpaModeling\WetSpa\Model\Input\Simulation_Periods.txt

Pause