@echo off
rem guibuilder: CuiBuilder as a GUI program (Windows) - the same sources, drawn by Harbour-GUI
rem (SDL3 + Dear ImGui, https://github.com/digikv/Harbour-GUI) instead of in text mode.
rem   build-gui          the Harbour-CUI library (when it is not built yet), then guibuilder
rem   build-gui all      the library again, then guibuilder
rem The result is guibuilder.exe next to cuibuilder.exe; the objects go to .hbmk\gui (apart from
rem the text mode build's).
rem
rem HBMK2  hbmk2.exe to use (default: D:\tools\harbour-core\bin\win\mingw\hbmk2.exe when there, else the PATH)
rem HBGUI  the Harbour-GUI folder (default: ..\..\..\Harbour-GUI or Harbour-GUI-main, next to Harbour-CUI)
setlocal
cd /d "%~dp0"
if not defined HBMK2 if exist D:\tools\harbour-core\bin\win\mingw\hbmk2.exe set HBMK2=D:\tools\harbour-core\bin\win\mingw\hbmk2.exe
rem else hbmk2 in the PATH
if not defined HBMK2 for /f "delims=" %%i in ('where hbmk2.exe 2^>nul') do if not defined HBMK2 set "HBMK2=%%i"
if not defined HBMK2 set HBMK2=D:\tools\harbour-core\bin\win\mingw\hbmk2.exe
if not defined HBGUI if exist "..\..\..\Harbour-GUI\hbimgui.hbc" set "HBGUI=..\..\..\Harbour-GUI"
rem GitHub's zip unpacks as Harbour-GUI-main
if not defined HBGUI if exist "..\..\..\Harbour-GUI-main\hbimgui.hbc" set "HBGUI=..\..\..\Harbour-GUI-main"
if not defined HBGUI set "HBGUI=..\..\..\Harbour-GUI"
if not exist "%HBMK2%" (
   echo Harbour was not found: %HBMK2%
   echo Tell where it is:   set HBMK2=C:\harbour\bin\win\mingw\hbmk2.exe
   exit /b 1
)
if not exist "%HBGUI%\hbimgui.hbc" (
   echo Harbour-GUI was not found: %HBGUI%
   echo git clone https://github.com/digikv/Harbour-GUI next to the Harbour-CUI folder,
   echo or tell where it is:   set HBGUI=X:\your\folder\Harbour-GUI
   exit /b 1
)

rem the MinGW C compiler: from the PATH, else from MSYS2 in C:\msys64
where gcc >nul 2>nul
if errorlevel 1 if exist C:\msys64\mingw32\bin\gcc.exe set "PATH=C:\msys64\mingw32\bin;%PATH%"
where gcc >nul 2>nul
if errorlevel 1 (
   echo The C compiler gcc.exe was not found ^(MSYS2 and MinGW 32-bit^).
   exit /b 1
)

set ARGS=%*
set ALL=
if /i "%1"=="all" set ALL=1
if defined ALL set ARGS=%2 %3 %4 %5 %6
if not defined ALL if exist ..\..\lib\win\mingw\libhbcui.a goto app

echo === Harbour-CUI library
pushd ..\..
"%HBMK2%" hbcui.hbp
if errorlevel 1 (
   popd
   echo The library was not built - see the messages above.
   exit /b 1
)
popd

:app
if not exist .hbmk\gui\guibuilder mkdir .hbmk\gui\guibuilder
echo === guibuilder
"%HBMK2%" cuibuilder.hbp "%HBGUI%\hbimgui.hbc" -gtnul -oguibuilder -workdir=.hbmk\gui\guibuilder %ARGS%
if errorlevel 1 (
   echo guibuilder was not built - see the messages above.
   exit /b 1
)
echo Done: guibuilder.exe   ^(run: guibuilder^)
