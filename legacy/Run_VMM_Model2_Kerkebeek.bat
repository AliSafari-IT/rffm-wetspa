@echo off
@setlocal

set startTime=%time%
echo ------------------ Model2 for Kerkebeek ------------------
PushD Z:\gebruiker\a.safari\VMM\WetSpaModeling\WetSpa\Model\Program

cd..
cd Output
Del Evalu*.txt
Del BALANCE.txt
Del Q_tot.txt

cd..
cd Program
del Log_Model2.txt

echo VMM_Metadata_Model2_2018.exe > Log_Model2.txt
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

echo VMM_Evaluation_CalVal.exe >> Log_Model2.txt
VMM_Evaluation_CalVal.exe

CD ..\..\Model\Output
Copy Q_tot.txt Kerkebeek\#1\
Copy BALANCE.txt Kerkebeek\#1\
Copy Evalu*.txt Kerkebeek\#1\


echo ......... Total run-time ........... >> Log_Model2.txt
echo Start Time: %startTime% >> Log_Model2.txt
echo End Time: %time% >> Log_Model2.txt
echo ........................................The End!. >> Log_Model2.txt

pause

