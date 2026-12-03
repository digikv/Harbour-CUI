@echo off
rem guibuilder: CuiBuilder as a GUI program - the same sources, drawn by Harbour-GUI
rem (SDL3 + Dear ImGui, https://github.com/digikv/Harbour-GUI) instead of in text mode.
rem   build-gui          the Harbour-CUI library (brought up to date), then guibuilder
rem   build-gui all      the library again, then guibuilder
rem The result is guibuilder.exe next to cuibuilder.exe (HB_COMPILER=android: guibuilder.apk); the objects go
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

echo === guibuilder ^(%COMP%^)
if /i "%COMP%"=="android" goto android
if not exist .hbmk\gui\%COMP%\guibuilder mkdir .hbmk\gui\%COMP%\guibuilder
"%HBMK2%" cuibuilder.hbp "%HBGUI%\hbimgui.hbc" -comp=%COMP% -gtnul -oguibuilder -workdir=.hbmk\gui\%COMP%\guibuilder %ARGS%
if errorlevel 1 (
   echo guibuilder was not built - see the messages above.
   exit /b 1
)
echo Done: guibuilder.exe   ^(run: guibuilder^)
exit /b 0
:android
"%HBRUN%" "%HBGUI%\tools\hbapk.hb" cuibuilder.hbp -oguibuilder.apk -name=CuiBuilder %ARGS%
if errorlevel 1 (
   echo guibuilder.apk was not built - see the messages above.
   exit /b 1
)
