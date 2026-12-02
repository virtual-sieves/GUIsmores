@echo off
setlocal
title GUIsmores - release check
set "HERE=%~dp0"
echo.
echo  GUIsmores release check
echo  -----------------------
echo  Looks at a folder that is about to become the GitHub repository (or at the live package) and reports missing files,
echo  files that should not be there, leftover placeholders, launcher line endings, damaged workbooks and R syntax errors.
echo  It changes nothing and writes one report file next to this launcher. Takes a few seconds.
echo.
set "TARGET=%~1"
if not defined TARGET (
  echo  Which folder should be checked?
  echo  Press Enter to check the repository folder this tool sits in, or type or paste the folder path.
  set /p TARGET= Folder: 
)
if defined TARGET set "TARGET=%TARGET:"=%"
set "PY="
if exist "%ProgramData%\anaconda3\python.exe" set PY="%ProgramData%\anaconda3\python.exe"
if not defined PY if exist "%USERPROFILE%\anaconda3\python.exe" set PY="%USERPROFILE%\anaconda3\python.exe"
if not defined PY if exist "%ProgramData%\miniconda3\python.exe" set PY="%ProgramData%\miniconda3\python.exe"
if not defined PY if exist "%USERPROFILE%\miniconda3\python.exe" set PY="%USERPROFILE%\miniconda3\python.exe"
if not defined PY where py >nul 2>nul && set "PY=py -3"
if not defined PY for /f "delims=" %%P in ('where python 2^>nul') do if not defined PY (echo %%P| find /i "WindowsApps" >nul || set PY="%%P")
if not defined PY (
  echo  Could not find a real Python 3 on this computer ^(the Microsoft Store shortcut named python does not count^).
  echo  This maintainer tool needs Python 3; Anaconda is fine.
  pause
  exit /b 1
)
set "PYTHONUTF8=1"
set "PYTHONIOENCODING=utf-8"
echo  Using Python: %PY%
if defined TARGET (
  %PY% "%HERE%release_check.py" "%TARGET%"
) else (
  %PY% "%HERE%release_check.py"
)
echo.
echo  Finished. The full report ^(with the md5 list of every file^) is in this folder: release_check_report_ followed by the date and time.
pause
exit /b 0
