@echo off
setlocal
title GUIsmores - R check
set "HERE=%~dp0"
set "RSCRIPT="

echo.
echo  GUIsmores - R check
echo  -------------------------
echo  This looks for R, installs any missing packages (no compiling),
echo  runs three short test runs, and writes a report file in this folder.
echo  It can take 5 to 15 minutes the first time. Please leave this window open.
echo.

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
echo  Please install R (see QUICKSTART.txt, step 2) and run this again.
echo  If R is installed in an unusual place, see R_PATH_EXAMPLE.txt in the package folder.
echo.
pause
exit /b 1

:foundr
echo  Using R at: %RSCRIPT%
if %NFOUND% gtr 1 echo  (%NFOUND% versions of R are installed. The newest is used. To use a different one, see R_PATH_EXAMPLE.txt.)
echo.
"%RSCRIPT%" "%HERE%check_r.R" "%HERE%."
echo.
echo  -------------------------
echo  Finished. Look in this folder for a file named check_report_ followed by the date and time.
echo  Please send that file (or paste its contents) to the person who is helping you.
echo.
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
