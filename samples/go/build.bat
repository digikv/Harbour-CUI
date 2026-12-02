@echo off
rem Go sample build (Windows) - README.md in this folder
rem   build          hbgo and hbnn (what changed in them), the Harbour-CUI library when it is
rem                  not built yet, then go.exe
rem   build all      the Harbour-CUI library again too
rem It needs hbgo and hbnn cloned NEXT TO Harbour-CUI (the same parent folder):
rem   git clone https://github.com/digikv/hbgo
rem   git clone https://github.com/digikv/hbnn
rem HBMK2  hbmk2.exe to use (default: D:\tools\harbour-core\bin\win\mingw\hbmk2.exe, else the PATH)
setlocal
cd /d "%~dp0"
if not defined HBMK2 if exist D:\tools\harbour-core\bin\win\mingw\hbmk2.exe set HBMK2=D:\tools\harbour-core\bin\win\mingw\hbmk2.exe
if not defined HBMK2 for /f "delims=" %%i in ('where hbmk2.exe 2^>nul') do if not defined HBMK2 set "HBMK2=%%i"
if not defined HBMK2 set HBMK2=hbmk2.exe
if not exist "%HBMK2%" if not "%HBMK2%"=="hbmk2.exe" (
   echo Harbour was not found: %HBMK2%
   echo Tell where it is:   set HBMK2=C:\harbour\bin\win\mingw\hbmk2.exe
   exit /b 1
)

rem the MinGW C compiler: from the PATH, else from MSYS2 in C:\msys64
where gcc >nul 2>nul
if errorlevel 1 if exist C:\msys64\mingw32\bin\gcc.exe set "PATH=C:\msys64\mingw32\bin;%PATH%"

set ALL=
if /i "%1"=="all" set ALL=1

rem hbgo and hbnn next to Harbour-CUI
set MISSING=
if not exist ..\..\..\hbgo\hbgo.hbp set MISSING=1
if not exist ..\..\..\hbnn\hbnn.hbp set MISSING=1
for %%i in ("%~dp0..\..\..") do set "PARENT=%%~fi"
if defined MISSING (
   echo The Go sample needs two libraries cloned next to Harbour-CUI:
   echo    cd /d "%PARENT%"
   echo    git clone https://github.com/digikv/hbgo
   echo    git clone https://github.com/digikv/hbnn
   echo then run build again.
   exit /b 1
)

call :lib ..\..\..\hbgo hbgo || exit /b 1
call :lib ..\..\..\hbnn hbnn || exit /b 1

if not defined ALL if exist ..\..\lib\win\mingw\libhbtui.a goto go
echo === Harbour-CUI library
pushd ..\..
"%HBMK2%" hbtui.hbp
if errorlevel 1 (
   popd
   echo The Harbour-CUI library was not built - see the messages above.
   exit /b 1
)
popd

:go
echo === go.exe
"%HBMK2%" go.hbp
if errorlevel 1 (
   echo go.exe was not built - see the messages above.
   exit /b 1
)
echo Done: go.exe
exit /b 0

rem :lib <folder> <name> - builds lib<name>.a (-inc in its .hbp: only what changed, e.g. after a git pull)
:lib
echo === %~2
pushd "%~1"
"%HBMK2%" %~2.hbp
if errorlevel 1 (
   popd
   echo %~2 was not built - see the messages above.
   exit /b 1
)
popd
exit /b 0
