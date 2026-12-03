@echo off
rem The samples as GUI programs (Windows) - the same sources, drawn by Harbour-GUI
rem (SDL3 + Dear ImGui, https://github.com/digikv/Harbour-GUI) instead of in text mode.
rem   build-gui                        every sample
rem   build-gui hello showcase         these samples
rem   build-gui menu\menu_01           a folder with more programs: folder\program
rem The result is g<name>.exe next to the sample (showcase\gshowcase.exe), on Android
rem <name>.apk; the objects go to .hbmk\gui\<compiler> in the sample's folder. The applications (cbro cnc cedit cuibuilder)
rem have a build-gui.bat of their own (gbro gnc gdit guibuilder).
rem
rem HB_COMPILER  mingw (default), mingw64, msvc, msvc64 - or android: <name>.apk next to the
rem              sample, by Harbour-GUI's tools\hbapk.hb (NDK clang, arm64; the Android SDK,
rem              a JDK and Harbour's source tree: see hbapk.hb)
rem VCVARS       msvc: vcvarsall.bat, when cl.exe is not in the PATH (default: found by
rem              vswhere, else D:\tools\msvc\VC\Auxiliary\Build\vcvarsall.bat)
rem HBMK2        hbmk2.exe to use (default: D:\tools\harbour-core\bin\win\<compiler>\hbmk2.exe
rem              when there, else the PATH)
rem HBGUI        the Harbour-GUI folder (default: ..\..\Harbour-GUI or Harbour-GUI-main, next to Harbour-CUI)
setlocal
cd /d "%~dp0"
set "COMP=%HB_COMPILER%"
if not defined COMP set COMP=mingw
if /i "%COMP%"=="clang" set COMP=android
if /i not "%COMP%"=="mingw" if /i not "%COMP%"=="mingw64" if /i not "%COMP%"=="msvc" if /i not "%COMP%"=="msvc64" if /i not "%COMP%"=="android" (
   echo Unknown compiler HB_COMPILER=%COMP% - one of: mingw mingw64 msvc msvc64 android
   exit /b 1
)
set LIBFILE=..\lib\win\%COMP%\libhbcui.a
if /i "%COMP:~0,4%"=="msvc" set LIBFILE=..\lib\win\%COMP%\hbcui.lib
rem android: hbapk runs on the Windows Harbour (its hbrun, the mingw one by default)
set BINCOMP=%COMP%
if /i "%COMP%"=="android" set BINCOMP=mingw
if not defined HBMK2 if exist D:\tools\harbour-core\bin\win\%BINCOMP%\hbmk2.exe set HBMK2=D:\tools\harbour-core\bin\win\%BINCOMP%\hbmk2.exe
rem else hbmk2 in the PATH (any hbmk2 builds for every compiler with -comp=)
if not defined HBMK2 for /f "delims=" %%i in ('where hbmk2.exe 2^>nul') do if not defined HBMK2 set "HBMK2=%%i"
if not defined HBMK2 set HBMK2=D:\tools\harbour-core\bin\win\%BINCOMP%\hbmk2.exe
if not defined HBGUI if exist "%~dp0..\..\Harbour-GUI\hbimgui.hbc" set "HBGUI=%~dp0..\..\Harbour-GUI"
rem GitHub's zip unpacks as Harbour-GUI-main
if not defined HBGUI if exist "%~dp0..\..\Harbour-GUI-main\hbimgui.hbc" set "HBGUI=%~dp0..\..\Harbour-GUI-main"
if not defined HBGUI set "HBGUI=%~dp0..\..\Harbour-GUI"
if not exist "%HBMK2%" (
   echo Harbour was not found: %HBMK2%
   echo Tell where it is:   set HBMK2=C:\harbour\bin\win\%BINCOMP%\hbmk2.exe
   exit /b 1
)
if not exist "%HBGUI%\hbimgui.hbc" (
   echo Harbour-GUI was not found: %HBGUI%
   echo git clone https://github.com/digikv/Harbour-GUI next to the Harbour-CUI folder,
   echo or tell where it is:   set HBGUI=X:\your\folder\Harbour-GUI
   exit /b 1
)

rem the C compiler: MinGW of MSYS2 in C:\msys64 (mingw32 / mingw64) first, else from the
rem PATH; MSVC from the PATH, else vcvarsall.bat; Android: hbapk finds the NDK itself
if /i "%COMP%"=="android" goto android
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
set ARCH=x86
if /i "%COMP%"=="msvc64" set ARCH=x64
where cl >nul 2>nul
if not errorlevel 1 goto lib
set "VSWHERE=%ProgramFiles(x86)%\Microsoft Visual Studio\Installer\vswhere.exe"
if not defined VCVARS if exist "%VSWHERE%" for /f "usebackq delims=" %%i in (`"%VSWHERE%" -latest -products * -property installationPath`) do if exist "%%i\VC\Auxiliary\Build\vcvarsall.bat" set "VCVARS=%%i\VC\Auxiliary\Build\vcvarsall.bat"
if not defined VCVARS if exist D:\tools\msvc\VC\Auxiliary\Build\vcvarsall.bat set VCVARS=D:\tools\msvc\VC\Auxiliary\Build\vcvarsall.bat
if not defined VCVARS (
   echo The C compiler cl.exe was not found: run this from a Visual Studio command prompt
   echo ^(x86 for msvc, x64 for msvc64^), or set VCVARS=...\VC\Auxiliary\Build\vcvarsall.bat
   exit /b 1
)
call "%VCVARS%" %ARCH% >nul
where cl >nul 2>nul
if errorlevel 1 (
   echo vcvarsall.bat %ARCH% did not give cl.exe: %VCVARS%
   exit /b 1
)
goto lib
:android
for %%i in ("%HBMK2%") do set "HBRUN=%%~dpihbrun.exe"
if not exist "%HBRUN%" (
   echo hbrun.exe was not found next to %HBMK2%
   exit /b 1
)
if not exist "%HBGUI%\tools\hbapk.hb" (
   echo Harbour-GUI's tools\hbapk.hb was not found: %HBGUI%
   exit /b 1
)
rem Harbour (from its source tree) and Harbour-CUI for Android, once
if not exist ..\lib\android\clang\libhbcui.a (
   echo === Harbour and Harbour-CUI for Android
   "%HBRUN%" "%HBGUI%\tools\hbapk.hb" -setup
   if not exist ..\lib\android\clang\libhbcui.a (
      echo Harbour-CUI was not built for Android - see the messages above.
      exit /b 1
   )
)
goto list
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
