Program Modeling_Outlet_FromSLOA4

Call System ("CopyData_FromSLOA4.bat")
Call System ("CLS")
Print*
Print*
Print*
Print*
Print*
Print*, "--------------------------------------------------------------------"
Print*, "--------------------------------------------------------------------"
Print*, "--------------------------------------------------------------------"
Print*, "--------------------------------------------------------------------"
Print*, "--------------------------------------------------------------------"
Print*, "--------------------------------------------------------------------"
Print*
Print*
Print*
Print*
Print*
CALL SLEEP(1) 
Call System ("ARIMA_Modelling_All.bat")
Print*
Print*
Print*
Print*
Print*
CALL SLEEP(1) 
Call System ("CopyTo_SLOA4.bat")
End