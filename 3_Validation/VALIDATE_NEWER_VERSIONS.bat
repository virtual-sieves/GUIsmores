@echo off
setlocal
title GUIsmores - validation with the newer coffee, rice and rintcal
set "HERE=%~dp0"
set "RSCRIPT="
echo.
echo  Validation with the newer coffee, rice and rintcal
echo  --------------------------------------------------
echo  Runs the coffee comparison (GUIsmores versus plain R on coffee's example cores) and the young-date check against rice,
echo  using the newer packages in the separate library made by CHECK_NEWER_VERSIONS.bat. The R packages you normally use are not changed.
echo  Run CHECK_NEWER_VERSIONS.bat first. Takes several minutes. Writes two report files in this folder.
echo.
set "R_LIBS=%LOCALAPPDATA%\GUIsmores_newer_R_library"
if not exist "%R_LIBS%\coffee" (
  echo  The separate library was not found at %R_LIBS%
  echo  Run CHECK_NEWER_VERSIONS.bat first.
  pause
  exit /b 1
)
rem --- find R: (1) the R named in R_PATH.txt (package folder), (2) the newest R in the usual install folders, (3) Rscript on the PATH ---
set "PINNED="
set "BESTKEY=-1"
set "NFOUND=0"
if exist "%HERE%..\R_PATH.txt" set /p PINNED=<"%HERE%..\R_PATH.txt"
if defined PINNED set "PINNED=%PINNED:"=%"
if defined PINNED if exist "%PINNED%\bin\Rscript.exe" set "RSCRIPT=%PINNED%\bin\Rscript.exe"
if defined PINNED if not defined RSCRIPT if exist "%PINNED%" set "RSCRIPT=%PINNED%"
if defined RSCRIPT goto foundr
if defined PINNED echo  R_PATH.txt names "%PINNED%", which was not found. Looking for R automatically instead.
for /d %%D in ("%ProgramFiles%\R\*") do call :consider "%%D"
for /d %%D in ("%LOCALAPPDATA%\Programs\R\*") do call :consider "%%D"
if defined RSCRIPT goto foundr
where Rscript >"%TEMP%\rgui_where.txt" 2>nul
if not errorlevel 1 set /p RSCRIPT=<"%TEMP%\rgui_where.txt"
if defined RSCRIPT goto foundr
echo  Could not find R (Rscript.exe) on this computer.
pause
exit /b 1
:foundr
"%RSCRIPT%" "%HERE%validate_agemodels.R" "%HERE%." "%HERE%..\2_R_Wrappers" coffee
"%RSCRIPT%" "%HERE%validate_cut.R" "%HERE%." "%HERE%..\2_R_Wrappers"
echo.
echo  Finished. Look in this folder for validate_agemodels_report_ and validate_cut_report_ followed by the date and time.
pause
exit /b 0

:consider
rem picks the newest R by major.minor number (R-4.10 beats R-4.9); a tie goes to the later folder name
set "KEY=0"
set "NM=%~nx1.0.0"
for /f "tokens=2,3 delims=-." %%a in ("%NM%") do set /a KEY=%%a*1000+%%b 2>nul
if not exist "%~1\bin\Rscript.exe" goto :eof
set /a NFOUND+=1
if %KEY% geq %BESTKEY% set "BESTKEY=%KEY%" & set "RSCRIPT=%~1\bin\Rscript.exe"
goto :eof
