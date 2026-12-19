@echo off
@setlocal

set startTime=%time%
set Filename=%time%

echo ------------------ Model2 for Kerkebeek ------------------ > Log_Model2_Kerkebeek_%Filename%.txt

CD ..\..\Model\Output
Del Evalu*.txt
Del BALANCE.txt
Del Q_tot.txt

CD ..\..\Model\Program
del Log_Model2_Kerkebeek_%Filename%.txt

set Model2Time=%time%
Model2_V1.0.exe
echo ......................................... >> Log_Model2_Kerkebeek_%Filename%.txt
echo Model2_V1.0.exe started: %Model2Time% >> Log_Model2_Kerkebeek_%Filename%.txt
echo Model2_V1.0.exe ended:   %time% >> Log_Model2_Kerkebeek_%Filename%.txt
echo ......................................... >> Log_Model2_Kerkebeek_%Filename%.txt

echo Evaluator.exe >> Log_Model2_Kerkebeek_%Filename%.txt
Evaluator.exe

CD ..\..\Model\Output
Copy Q_tot.txt ..\..\PEST14\VMM_Catchments\Kerkebeek\Model2\Final\#01
Copy BALANCE.txt ..\..\PEST14\VMM_Catchments\Kerkebeek\Model2\Final\#01
Copy Evalu*.txt ..\..\PEST14\VMM_Catchments\Kerkebeek\Model2\Final\#01


echo ......... Total run-time ........... >> Log_Model2_Kerkebeek_%Filename%.txt
echo Start Time: %startTime% >> Log_Model2_Kerkebeek_%Filename%.txt
echo End Time: %time% >> Log_Model2_Kerkebeek_%Filename%.txt
echo ........................................The End!. >> Log_Model2_Kerkebeek_%Filename%.txt

pause

