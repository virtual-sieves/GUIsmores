@echo off
setlocal
title GUIsmores - age models: GUI route versus plain R on the packages' example cores
set "HERE=%~dp0"
set "RSCRIPT="
echo.
echo  Age models: GUIsmores route versus plain R, on the example cores that ship with the packages
echo  ---------------------------------------------------------------------
echo  Runs each example core two ways (the R package called directly, and through GUIsmores) with the same seed,
echo  compares the age tables, and writes a summary table and a report file in this folder.
echo  Time: clam about 1 minute, Bacon a few minutes, coffee a few minutes, rplum 15 minutes or more.
echo  Nothing outside this folder is changed.
echo.
echo  Type which tools to run, separated by commas, from: clam,bacon,coffee,plum
echo  (press Enter alone to run all four)
set "WHICH="
set /p WHICH= Tools: 
where Rscript >"%TEMP%\rgui_where.txt" 2>nul
if not errorlevel 1 set /p RSCRIPT=<"%TEMP%\rgui_where.txt"
if defined RSCRIPT goto foundr
for /d %%D in ("%ProgramFiles%\R\R-*") do if exist "%%D\bin\Rscript.exe" set "RSCRIPT=%%D\bin\Rscript.exe"
if defined RSCRIPT goto foundr
for /d %%D in ("%LOCALAPPDATA%\Programs\R\R-*") do if exist "%%D\bin\Rscript.exe" set "RSCRIPT=%%D\bin\Rscript.exe"
if defined RSCRIPT goto foundr
echo  Could not find R (Rscript.exe) on this computer.
pause
exit /b 1
:foundr
"%RSCRIPT%" "%HERE%validate_agemodels.R" "%HERE%." "%HERE%..\2_R_Wrappers" "%WHICH%"
echo.
echo  Finished. Look in this folder for validate_agemodels_summary_ and validate_agemodels_report_ followed by the date and time.
pause
exit /b 0
