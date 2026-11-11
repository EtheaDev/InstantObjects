@echo off
rem Builds InstantMdrGen.exe (Win32 console) with the command line compiler.
rem Run it from a RAD Studio Command Prompt, or call rsvars.bat first, e.g.:
rem   call "C:\Program Files (x86)\Embarcadero\Studio\37.0\bin\rsvars.bat"

if "%BDS%"=="" (
  echo BDS is not defined: run rsvars.bat of your Delphi version first.
  exit /b 1
)

pushd "%~dp0"
if not exist Dcu mkdir Dcu
dcc32 -Q -B -NSSystem;Winapi;Data -U..\..\Source\Core -I..\..\Source -NUDcu InstantMdrGen.dpr
set RESULT=%ERRORLEVEL%
popd
exit /b %RESULT%
