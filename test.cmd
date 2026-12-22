@echo off
setlocal

echo Running Clojure tests...
clojure -M:test
if errorlevel 1 exit /b %errorlevel%

set "SWIPL=swipl"
where swipl >nul 2>nul
if not errorlevel 1 goto swipl_ready
set "SWIPL=%ProgramFiles%\swipl\bin\swipl.exe"
if exist "%SWIPL%" goto swipl_ready
echo SWI-Prolog was not found. Install SWI-Prolog and add swipl to PATH.
exit /b 1

:swipl_ready
echo Running DCG tests...
"%SWIPL%" -q -s "%~dp0test\bot_dcg_tests.pl" -g run_tests -t halt
if errorlevel 1 exit /b %errorlevel%

echo Running strategy tests...
"%SWIPL%" -q -s "%~dp0test\bot_strategy_tests.pl" -g run_tests -t halt
exit /b %errorlevel%
