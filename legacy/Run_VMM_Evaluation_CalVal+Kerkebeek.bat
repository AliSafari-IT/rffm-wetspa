CLS

CD C:\ESRI\VMM\Projects\WetSpa\Model\Program
VMM_Model1_2018.exe
VMM_Evaluation_CalVal.exe

CD ..\..\Model\Output
IF NOT EXIST "C:\ESRI\VMM\4Sync\VMM\Reports\Kerkebeek\Model1\Final\" MKDIR C:\ESRI\VMM\4Sync\VMM\Reports\Kerkebeek\Model1\Final\ >nul
Copy Q_tot.txt C:\ESRI\VMM\4Sync\VMM\Reports\Kerkebeek\Model1\Final\
Copy BALANCE.txt C:\ESRI\VMM\4Sync\VMM\Reports\Kerkebeek\Model1\Final\
Copy Evalu*.TXT C:\ESRI\VMM\4Sync\VMM\Reports\Kerkebeek\Model1\Final\

pause

