@echo off
rem gdit: CEdit as a GUI program - the same sources, drawn by Harbour-GUI
rem (SDL3 + Dear ImGui, https://github.com/digikv/Harbour-GUI) instead of in text mode.
rem   build-gui          the Harbour-CUI library (brought up to date), then gdit
rem   build-gui all      the library again, then gdit
rem The result is gdit.exe next to cedit.exe (HB_COMPILER=android: gdit.apk); the objects go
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

echo === gdit ^(%COMP%^)
if /i "%COMP%"=="android" goto android
if not exist .hbmk\gui\%COMP%\gdit mkdir .hbmk\gui\%COMP%\gdit
"%HBMK2%" cedit.hbp "%HBGUI%\hbimgui.hbc" -comp=%COMP% -gtnul -ogdit -workdir=.hbmk\gui\%COMP%\gdit %ARGS%
if errorlevel 1 (
   echo gdit was not built - see the messages above.
   exit /b 1
)
echo Done: gdit.exe   ^(run: gdit^)
exit /b 0
:android
"%HBRUN%" "%HBGUI%\tools\hbapk.hb" cedit.hbp -ogdit.apk -name=CEdit %ARGS%
if errorlevel 1 (
   echo gdit.apk was not built - see the messages above.
   exit /b 1
)
