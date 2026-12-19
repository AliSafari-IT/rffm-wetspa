g:
cd G:\TEMP\Ali\27062018\WetSpaModeling\Parallel#2\WetSpa\Model\Program\
CLS

Del Model_Evaluator.exe

GFortran -ffree-line-length-none Model_Evaluator.f90 -o Model_Evaluator.exe

Model_Evaluator.exe

pause 

