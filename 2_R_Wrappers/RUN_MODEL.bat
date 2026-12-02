@echo off
setlocal
title GUIsmores - run model
set "HERE=%~dp0"
set "RSCRIPT="
set "WB="

echo.
echo  GUIsmores - run model (version 0.1)
echo  ----------------------------------------------
echo  This runs the models set to Yes in your input workbook.
echo  Results go in a folder named Results beside the workbook.
echo.

rem --- find R ---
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

rem --- which workbook? (1) dropped onto this file, (2) file picker, (3) typed path ---
if not "%~1"=="" set "WB=%~1"
if defined WB goto havewb

if exist "%TEMP%\rgui_pick.txt" del "%TEMP%\rgui_pick.txt"
echo  A window will open so you can choose your input workbook (.xlsx).
echo  If you do not see it, look for it behind this window.
powershell -NoProfile -STA -ExecutionPolicy Bypass -File "%HERE%pick_workbook.ps1" "%TEMP%\rgui_pick.txt" 2>nul
if exist "%TEMP%\rgui_pick.txt" set /p WB=<"%TEMP%\rgui_pick.txt"
if defined WB goto havewb

echo.
echo  No workbook was chosen (or the file picker is blocked on this computer).
echo  You can drag your .xlsx file onto this window and press Enter, or type its full path.
set /p WB=  Workbook path: 
set "WB=%WB:"=%"
if defined WB goto havewb
echo  No workbook given. Nothing was run.
pause
exit /b 1

:havewb
echo  Workbook: %WB%
echo.
"%RSCRIPT%" "%HERE%run_model.R" "%HERE%." "%WB%"
set "RC=%ERRORLEVEL%"
echo.
echo  ----------------------------------------------------
if "%RC%"=="0" (
  echo  Finished. Any results are in the Results folder beside your workbook.
) else (
  echo  Finished, but at least one model did not run. Read the list of problems above.
  echo  Nothing in your workbook was changed; fix it, save it and run again.
)
echo  If anything went wrong, please send the text above (or the run_log.txt file) to the person who is helping you.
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
