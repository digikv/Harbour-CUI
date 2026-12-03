@echo off
rem The samples as GUI programs (Windows) - the same sources, drawn by Harbour-GUI
rem (SDL3 + Dear ImGui, https://github.com/digikv/Harbour-GUI) instead of in text mode.
rem   build-gui                        every sample
rem   build-gui hello showcase         these samples
rem   build-gui menu\menu_01           a folder with more programs: folder\program
rem The result is g<name>.exe next to the sample (showcase\gshowcase.exe); the objects
rem go to .hbmk\gui\<compiler> in the sample's folder. The applications (cbro cnc cedit cuibuilder)
rem have a build-gui.bat of their own (gbro gnc gdit guibuilder).
rem
rem HB_COMPILER  the C compiler, as hbmk2 names it: mingw (default), mingw64, msvc, msvc64
rem              (msvc: from a Visual Studio command prompt / after vcvarsall.bat)
rem HBMK2        hbmk2.exe to use (default: D:\tools\harbour-core\bin\win\<compiler>\hbmk2.exe
rem              when there, else the PATH)
rem HBGUI        the Harbour-GUI folder (default: ..\..\Harbour-GUI or Harbour-GUI-main, next to Harbour-CUI)
setlocal
cd /d "%~dp0"
set "COMP=%HB_COMPILER%"
if not defined COMP set COMP=mingw
if /i not "%COMP%"=="mingw" if /i not "%COMP%"=="mingw64" if /i not "%COMP%"=="msvc" if /i not "%COMP%"=="msvc64" (
   echo Unknown compiler HB_COMPILER=%COMP% - one of: mingw mingw64 msvc msvc64
   exit /b 1
)
set LIBFILE=..\lib\win\%COMP%\libhbcui.a
if /i "%COMP:~0,4%"=="msvc" set LIBFILE=..\lib\win\%COMP%\hbcui.lib
if not defined HBMK2 if exist D:\tools\harbour-core\bin\win\%COMP%\hbmk2.exe set HBMK2=D:\tools\harbour-core\bin\win\%COMP%\hbmk2.exe
rem else hbmk2 in the PATH (any hbmk2 builds for every compiler with -comp=)
if not defined HBMK2 for /f "delims=" %%i in ('where hbmk2.exe 2^>nul') do if not defined HBMK2 set "HBMK2=%%i"
if not defined HBMK2 set HBMK2=D:\tools\harbour-core\bin\win\%COMP%\hbmk2.exe
if not defined HBGUI if exist "%~dp0..\..\Harbour-GUI\hbimgui.hbc" set "HBGUI=%~dp0..\..\Harbour-GUI"
rem GitHub's zip unpacks as Harbour-GUI-main
if not defined HBGUI if exist "%~dp0..\..\Harbour-GUI-main\hbimgui.hbc" set "HBGUI=%~dp0..\..\Harbour-GUI-main"
if not defined HBGUI set "HBGUI=%~dp0..\..\Harbour-GUI"
if not exist "%HBMK2%" (
   echo Harbour was not found: %HBMK2%
   echo Tell where it is:   set HBMK2=C:\harbour\bin\win\%COMP%\hbmk2.exe
   exit /b 1
)
if not exist "%HBGUI%\hbimgui.hbc" (
   echo Harbour-GUI was not found: %HBGUI%
   echo git clone https://github.com/digikv/Harbour-GUI next to the Harbour-CUI folder,
   echo or tell where it is:   set HBGUI=X:\your\folder\Harbour-GUI
   exit /b 1
)

rem the C compiler: MinGW of MSYS2 in C:\msys64 (mingw32 / mingw64) first, else from the
rem PATH; MSVC from the PATH (a Visual Studio command prompt)
if /i "%COMP:~0,4%"=="msvc" goto msvc
set MSYS=mingw32
if /i "%COMP%"=="mingw64" set MSYS=mingw64
if exist C:\msys64\%MSYS%\bin\gcc.exe set "PATH=C:\msys64\%MSYS%\bin;%PATH%"
where gcc >nul 2>nul
if errorlevel 1 (
   echo The C compiler gcc.exe was not found ^(MSYS2, MinGW %MSYS%^).
   exit /b 1
)
goto lib
:msvc
where cl >nul 2>nul
if errorlevel 1 (
   echo The C compiler cl.exe was not found: run this from a Visual Studio command prompt
   echo ^(x86 for msvc, x64 for msvc64^) or after vcvarsall.bat.
   exit /b 1
)
:lib

rem the Harbour-CUI library, when it is not built yet
if not exist %LIBFILE% (
   echo === Harbour-CUI library ^(%COMP%^)
   pushd ..
   "%HBMK2%" hbcui.hbp -comp=%COMP%
   popd
   if not exist %LIBFILE% (
      echo The library was not built - see the messages above.
      exit /b 1
   )
)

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
if not exist .hbmk\gui\%COMP%\g%F% mkdir .hbmk\gui\%COMP%\g%F%
"%HBMK2%" %F%.prg hbmk.hbm "%HBGUI%\hbimgui.hbc" -comp=%COMP% -gtnul -og%F% -workdir=.hbmk\gui\%COMP%\g%F% -q0
if errorlevel 1 set FAILED=%FAILED% %~1
popd
goto :eof
