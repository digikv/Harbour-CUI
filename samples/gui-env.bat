@echo off
rem Shared by the build-gui.bat files (samples, cbro, cedit, cnc, cuibuilder): the
rem compiler, hbmk2, Harbour-GUI, the C compiler and the Harbour-CUI library.
rem   call gui-env.bat          the library brought up to date (only changed sources)
rem   call gui-env.bat all      the library built again from scratch
rem Sets COMP, HBMK2, HBGUI, CUIROOT, LIBFILE (and HBRUN for android); errorlevel 1 when
rem something is missing. Call it after setlocal: it changes PATH and these variables.
rem
rem HB_COMPILER  mingw (default), mingw64, msvc, msvc64 - or android: an .apk by Harbour-GUI's
rem              tools\hbapk.hb (NDK clang, arm64; the Android SDK, a JDK and Harbour's source
rem              tree: see hbapk.hb)
rem VCVARS       msvc: vcvarsall.bat, when cl.exe is not in the PATH (default: found by
rem              vswhere, else D:\tools\msvc\VC\Auxiliary\Build\vcvarsall.bat)
rem HBMK2        hbmk2.exe to use (default: D:\tools\harbour-core\bin\win\<compiler>\hbmk2.exe
rem              when there, else the PATH)
rem HBGUI        the Harbour-GUI folder (default: Harbour-GUI or Harbour-GUI-main next to Harbour-CUI)
for %%i in ("%~dp0..") do set "CUIROOT=%%~fi"
set "COMP=%HB_COMPILER%"
if not defined COMP set COMP=mingw
if /i "%COMP%"=="clang" set COMP=android
if /i not "%COMP%"=="mingw" if /i not "%COMP%"=="mingw64" if /i not "%COMP%"=="msvc" if /i not "%COMP%"=="msvc64" if /i not "%COMP%"=="android" (
   echo Unknown compiler HB_COMPILER=%COMP% - one of: mingw mingw64 msvc msvc64 android
   exit /b 1
)
set "LIBFILE=%CUIROOT%\lib\win\%COMP%\libhbcui.a"
if /i "%COMP:~0,4%"=="msvc" set "LIBFILE=%CUIROOT%\lib\win\%COMP%\hbcui.lib"
if /i "%COMP%"=="android" set "LIBFILE=%CUIROOT%\lib\android\clang\libhbcui.a"
rem android: hbapk runs on the Windows Harbour (its hbrun, the mingw one by default)
set BINCOMP=%COMP%
if /i "%COMP%"=="android" set BINCOMP=mingw
if not defined HBMK2 if exist D:\tools\harbour-core\bin\win\%BINCOMP%\hbmk2.exe set HBMK2=D:\tools\harbour-core\bin\win\%BINCOMP%\hbmk2.exe
rem else hbmk2 in the PATH (any hbmk2 builds for every compiler with -comp=)
if not defined HBMK2 for /f "delims=" %%i in ('where hbmk2.exe 2^>nul') do if not defined HBMK2 set "HBMK2=%%i"
if not defined HBMK2 set HBMK2=D:\tools\harbour-core\bin\win\%BINCOMP%\hbmk2.exe
if not defined HBGUI if exist "%CUIROOT%\..\Harbour-GUI\hbimgui.hbc" set "HBGUI=%CUIROOT%\..\Harbour-GUI"
rem GitHub's zip unpacks as Harbour-GUI-main
if not defined HBGUI if exist "%CUIROOT%\..\Harbour-GUI-main\hbimgui.hbc" set "HBGUI=%CUIROOT%\..\Harbour-GUI-main"
if not defined HBGUI set "HBGUI=%CUIROOT%\..\Harbour-GUI"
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
rem Harbour (from its source tree) and Harbour-CUI for Android, once (all: again)
if /i "%~1"=="all" del "%LIBFILE%" 2>nul
if not exist "%LIBFILE%" (
   echo === Harbour and Harbour-CUI for Android
   "%HBRUN%" "%HBGUI%\tools\hbapk.hb" -setup
   if not exist "%LIBFILE%" (
      echo Harbour-CUI was not built for Android - see the messages above.
      exit /b 1
   )
)
exit /b 0
:lib
rem the Harbour-CUI library: hbcui.hbp is incremental (-inc), so only sources changed since
rem the last build (a git pull) are compiled again; all: everything again
set REBUILD=
if /i "%~1"=="all" set REBUILD=-rebuild
echo === Harbour-CUI library ^(%COMP%^)
pushd "%CUIROOT%"
"%HBMK2%" hbcui.hbp -comp=%COMP% -q0 %REBUILD%
set RC=%ERRORLEVEL%
popd
if not "%RC%"=="0" (
   echo The library was not built - see the messages above.
   exit /b 1
)
exit /b 0
