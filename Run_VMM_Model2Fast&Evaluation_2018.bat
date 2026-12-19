@echo off
@setlocal

set startTime=%time%

CLS

CD C:\ESRI\VMM\Projects\WetSpa\Model\Program > Log_Model2.txt
echo VMM_Metadata_Model2_2018.exe >> type Log_Model2.txt
VMM_Metadata_Model2_2018.exe
echo ......................................... >> Log_Model2.txt
echo VMM_Metadata_Model2_2018.exe started: %startTime% >> Log_Model2.txt
echo VMM_Metadata_Model2_2018.exe ended:   %time% >> Log_Model2.txt
echo ......................................... >> Log_Model2.txt
set Model2Time=%time%
VMM_Model2_2018_Fast.exe
echo ......................................... >> Log_Model2.txt
echo VMM_Model2_2018_Fast.exe started: %Model2Time% >> Log_Model2.txt
echo VMM_Model2_2018_Fast.exe ended:   %time% >> Log_Model2.txt
echo ......................................... >> Log_Model2.txt

echo VMM_Evaluation_2018.exe >> Log_Model2.txt
VMM_Evaluation_2018.exe

CD ..\..\Model\Output
Copy Q_tot.txt C:\ESRI\VMM\4Sync\VMM\Reports\DeAA\Model2
Copy BALANCE.txt C:\ESRI\VMM\4Sync\VMM\Reports\DeAA\Model2
Copy Comprehensive_Model_Evaluation.txt C:\ESRI\VMM\4Sync\VMM\Reports\DeAA\Model2\Comprehensive_Model2_Evaluation.txt


echo ......... Total run-time ........... >> Log_Model2.txt
echo Start Time: %startTime% >> Log_Model2.txt
echo End Time: %time% >> Log_Model2.txt
echo ........................................The End!. >> Log_Model2.txt

pause

