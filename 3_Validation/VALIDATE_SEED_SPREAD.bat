@echo off
setlocal
title GUIsmores - chance spread between runs versus GUI versus plain R
set "HERE=%~dp0"
set "RSCRIPT="
echo.
echo  Seed test: how much do runs of the same model differ by chance (random seed) alone,
echo  and does a GUIsmores run at one seed versus plain R at another look the same?
echo  ---------------------------------------------------------------------
echo  Each example core is run at several seeds, in plain R and through GUIsmores. The same-seed pairs should match exactly.
echo  Results are written to this folder: seed_spread_summary_ (.xlsx and .csv), seed_spread_pairs_ (.csv) and seed_spread_report_ (.txt).
echo  Time (5 seeds): clam about 10 minutes, Bacon about 20 minutes, coffee about 20 minutes, rplum an hour or more (3 seeds).
echo  Start with a short test: type clam and 3 seeds. Nothing outside this folder is changed.
echo.
echo  Type which tools to run, separated by commas, from: clam,bacon,coffee,plum
echo  (press Enter alone to run clam, bacon and coffee; rplum only runs when named)
set "WHICH="
set /p WHICH= Tools: 
set "NS="
set /p NS= Number of seeds per case (2 to 10, Enter = 5): 
set "NSP="
echo %WHICH% | findstr /i "plum" >nul
if errorlevel 1 goto skipplum
set /p NSP= Number of seeds for rplum (Enter = 3): 
:skipplum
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
"%RSCRIPT%" "%HERE%validate_seed_spread.R" "%HERE%." "%HERE%..\2_R_Wrappers" "%WHICH%" "%NS%" "%NSP%"
echo.
echo  Finished. Look in this folder for seed_spread_summary_, seed_spread_pairs_ and seed_spread_report_ followed by the date and time.
pause
exit /b 0
