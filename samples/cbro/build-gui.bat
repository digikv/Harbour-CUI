@echo off
rem gbro: CBro as a GUI program (Windows) - the same sources, drawn by Harbour-GUI
rem (SDL3 + Dear ImGui, https://github.com/digikv/Harbour-GUI) instead of in text mode.
rem   build-gui              LetoDBf client (default)
rem   build-gui letodb       LetoDB client
rem   build-gui commercial   without the Harbour compiler (as build.bat commercial)
rem   build-gui update ...   first update the XLSX and DOCX classes (git pull)
rem The result is gbro.exe next to cbro.exe; the objects go to .hbmk\gui (apart from
rem the text mode build's).
rem
rem HBMK2        hbmk2 to use (default: the newest Harbour, D:\tools\harbour-core, else the PATH)
rem HBGUI        the Harbour-GUI folder (default: ..\..\..\Harbour-GUI or Harbour-GUI-main, next to Harbour-CUI)
rem CBRO_XLSXDIR folder of XLSXClass.prg (default: ..\..\..\xlsx)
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

rem the Harbour-CUI library, when it is not built yet
if not exist ..\..\lib\win\mingw\libhbcui.a (
   echo === Harbour-CUI library
   pushd ..\..
   "%HBMK2%" hbcui.hbp
   popd
   if not exist ..\..\lib\win\mingw\libhbcui.a (
      echo The library was not built - see the messages above.
      exit /b 1
   )
)

set OPT=
if /i "%1"=="update" (
   if exist ..\..\..\xlsx\.git git -C ..\..\..\xlsx pull --ff-only
   if exist ..\..\..\docx\.git git -C ..\..\..\docx pull --ff-only
   shift
)
if defined CBRO_XLSXDIR (
   set OPT=-env:CBRO_XLSXOWN=yes "%CBRO_XLSXDIR%\XLSXClass.prg"
) else if not exist ..\..\..\xlsx\XLSXClass.prg (
   where git >nul 2>nul && git clone https://github.com/digikv/xlsx ..\..\..\xlsx
   if not exist ..\..\..\xlsx\XLSXClass.prg (
      echo Note: ..\..\..\xlsx\XLSXClass.prg not found - gbro is built without Excel ^(.xlsx^).
   )
)
if not exist ..\..\..\docx\DOCXClass.prg (
   where git >nul 2>nul && git clone https://github.com/digikv/docx ..\..\..\docx
   if not exist ..\..\..\docx\DOCXClass.prg (
      echo Note: ..\..\..\docx\DOCXClass.prg not found - gbro is built without Word ^(.docx^).
   )
)
if /i "%1"=="commercial" (
   set OPT=%OPT% -env:CBRO_NOCOMPILER=yes
   shift
)
if /i "%1"=="letodb" (
   set OPT=%OPT% -env:CBRO_LETODB=yes
   shift
)

if not exist .hbmk\gui\gbro mkdir .hbmk\gui\gbro
echo === gbro
"%HBMK2%" cbro.hbp "%HBGUI%\hbimgui.hbc" -gtnul -ogbro -workdir=.hbmk\gui\gbro %OPT% %1 %2 %3 %4
if errorlevel 1 (
   echo gbro was not built - see the messages above.
   exit /b 1
)
echo Done: gbro.exe   ^(run: gbro^)
