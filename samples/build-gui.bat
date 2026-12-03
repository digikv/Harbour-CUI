@echo off
rem The samples as GUI programs (Windows) - the same sources, drawn by Harbour-GUI
rem (SDL3 + Dear ImGui, https://github.com/digikv/Harbour-GUI) instead of in text mode.
rem   build-gui                        every sample
rem   build-gui hello showcase         these samples
rem   build-gui menu\menu_01           a folder with more programs: folder\program
rem The result is g<name>.exe next to the sample (showcase\gshowcase.exe), on Android
rem <name>.apk; the objects go to .hbmk\gui\<compiler> in the sample's folder.
rem The applications (cbro cnc cedit cuibuilder) have a build-gui.bat of their own (gbro gnc gdit guibuilder).
rem
rem HB_COMPILER (mingw mingw64 msvc msvc64 android), VCVARS, HBMK2, HBGUI: see gui-env.bat
setlocal
cd /d "%~dp0"
call "%~dp0gui-env.bat"
if errorlevel 1 exit /b 1

:list
set LIST=%*
if "%LIST%"=="" set LIST=amount browse business charts color\color_01 color\color_02 controls datepicker dialog editor filedialog fonteditor game\nebula get grid_layout hbox_layout hello helpline hexview layout logview menu\menu menu\menu_01 progress searchbox showcase sidebar tasks theme theme_editor toast unicode window\window_01 wizard
set FAILED=
for %%s in (%LIST%) do call :one %%s
if defined FAILED (
   echo Not built:%FAILED% - see the messages above.
   exit /b 1
)
echo Done.
exit /b 0

rem one sample: "dir" (dir\dir.prg) or "dir\program"
:one
set D=%~1
set F=
for /f "tokens=1,2 delims=\/" %%a in ("%~1") do (
   set D=%%a
   set F=%%b
)
if not defined F set F=%D%
if not exist "%D%\%F%.prg" (
   echo No sample %D%\%F%.prg
   set FAILED=%FAILED% %~1
   goto :eof
)
echo === g%F% ^(%COMP%^)
pushd "%D%"
if /i "%COMP%"=="android" (
   "%HBRUN%" "%HBGUI%\tools\hbapk.hb" %F%.prg -o%F%.apk -name=%F% -q0
   if errorlevel 1 set FAILED=%FAILED% %~1
   popd
   goto :eof
)
if not exist .hbmk\gui\%COMP%\g%F% mkdir .hbmk\gui\%COMP%\g%F%
"%HBMK2%" %F%.prg hbmk.hbm "%HBGUI%\hbimgui.hbc" -comp=%COMP% -gtnul -og%F% -workdir=.hbmk\gui\%COMP%\g%F% -q0
if errorlevel 1 set FAILED=%FAILED% %~1
popd
goto :eof
