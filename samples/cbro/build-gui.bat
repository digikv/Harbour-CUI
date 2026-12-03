@echo off
rem gbro: CBro as a GUI program - the same sources, drawn by Harbour-GUI
rem (SDL3 + Dear ImGui, https://github.com/digikv/Harbour-GUI) instead of in text mode.
rem   build-gui              LetoDBf client (default)
rem   build-gui letodb       LetoDB client
rem   build-gui commercial   without the Harbour compiler (as build.bat commercial)
rem   build-gui update ...   first update the XLSX and DOCX classes (git pull)
rem The result is gbro.exe next to cbro.exe (HB_COMPILER=android: abro.apk); the objects
rem go to .hbmk\gui\<compiler> (apart from the text mode build's).
rem
rem HB_COMPILER  mingw (default), mingw64, msvc, msvc64, android
rem VCVARS, HBMK2, HBGUI: see ..\gui-env.bat
rem CBRO_XLSXDIR folder of XLSXClass.prg (default: ..\..\..\xlsx)
setlocal
cd /d "%~dp0"
call ..\gui-env.bat
if errorlevel 1 exit /b 1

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

echo === gbro ^(%COMP%^)
if /i "%COMP%"=="android" goto android
if not exist .hbmk\gui\%COMP%\gbro mkdir .hbmk\gui\%COMP%\gbro
"%HBMK2%" cbro.hbp "%HBGUI%\hbimgui.hbc" -comp=%COMP% -gtnul -ogbro -workdir=.hbmk\gui\%COMP%\gbro %OPT% %1 %2 %3 %4
if errorlevel 1 (
   echo gbro was not built - see the messages above.
   exit /b 1
)
echo Done: gbro.exe   ^(run: gbro^)
exit /b 0
:android
"%HBRUN%" "%HBGUI%\tools\hbapk.hb" cbro.hbp -oabro.apk -name=ABro %OPT% %1 %2 %3 %4
if errorlevel 1 (
   echo abro.apk was not built - see the messages above.
   exit /b 1
)
