Program DMIP2

Call System ("CLS")
Print*
Print*
Print*
Print*
Print*
Print*, "--------------------------------------------------------------------"
Print*, "--------------------------------------------------------------------"
Print*, "--------------------------------------------------------------------"
Print*, "      Modeling of the DMIP2 basins and their nested subbasins"
Print*, "--------------------------------------------------------------------"
Print*, "--------------------------------------------------------------------"
Print*, "--------------------------------------------------------------------"
Print*
Print*
Print*
Print*
Print*
Call System ("..\..\PROGRAM\BLUO2\Basin_and_Subbasins.bat")
Call System ("..\..\PROGRAM\ELDO2\Basin_and_Subbasins.bat")
Call System ("..\..\PROGRAM\SLOA4\Basin_and_Subbasins_FromSLOA4.bat")
Call System ("..\..\PROGRAM\SLOA4\Basin_and_Subbasins_FromTALO2.bat")
Call System ("..\..\PROGRAM\TALO2\Basin_and_Subbasins.bat")
Call System ("..\..\PROGRAM\Tifm7\Basin_and_Subbasins.bat")

Pause
End