@echo off
rem gnc: CNC as a GUI program - the same sources, drawn by Harbour-GUI
rem (SDL3 + Dear ImGui, https://github.com/digikv/Harbour-GUI) instead of in text mode.
rem   build-gui          the Harbour-CUI library (brought up to date), then gnc
rem   build-gui all      the library again, then gnc
rem The result is gnc.exe next to cnc.exe (HB_COMPILER=android: gnc.apk); the objects go
rem to .hbmk\gui\<compiler> (apart from the text mode build's).
rem
rem HB_COMPILER  mingw (default), mingw64, msvc, msvc64, android
rem VCVARS, HBMK2, HBGUI: see ..\gui-env.bat
setlocal
cd /d "%~dp0"
set ARGS=%*
if /i "%1"=="all" set ARGS=%2 %3 %4 %5 %6
call ..\gui-env.bat %1
if errorlevel 1 exit /b 1

echo === gnc ^(%COMP%^)
if /i "%COMP%"=="android" goto android
if not exist .hbmk\gui\%COMP%\gnc mkdir .hbmk\gui\%COMP%\gnc
"%HBMK2%" cnc.hbp "%HBGUI%\hbimgui.hbc" -comp=%COMP% -gtnul -ognc -workdir=.hbmk\gui\%COMP%\gnc %ARGS%
if errorlevel 1 (
   echo gnc was not built - see the messages above.
   exit /b 1
)
echo Done: gnc.exe   ^(run: gnc^)
exit /b 0
:android
"%HBRUN%" "%HBGUI%\tools\hbapk.hb" cnc.hbp -ognc.apk -name=CNC %ARGS%
if errorlevel 1 (
   echo gnc.apk was not built - see the messages above.
   exit /b 1
)
