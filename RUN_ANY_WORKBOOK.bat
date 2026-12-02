@echo off
setlocal
title GUIsmores - run any workbook
rem Universal launcher: runs the models and tools set to Yes in ANY input workbook (.xlsx).
rem   - double-click: a window opens so you can choose the workbook
rem   - or drag a .xlsx file onto this file
rem Keep this file in the package folder, beside 2_R_Wrappers. Results go in a Results folder beside the workbook you choose.
set "HERE=%~dp0"
set "RUNNER=%HERE%2_R_Wrappers\RUN_MODEL.bat"
if not exist "%RUNNER%" goto norunner
call "%RUNNER%" "%~1"
if errorlevel 1 pause
exit /b
:norunner
echo.
echo  Could not find the R tools:
echo    %RUNNER%
echo  This file must stay in the package folder, in the same folder as 2_R_Wrappers.
echo.
pause
exit /b 1
