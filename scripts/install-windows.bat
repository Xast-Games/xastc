@echo off
rem Installs xastc for the current user, or reinstalls it over an existing install.
rem
rem   scripts\install-windows.bat              build and (re)install
rem   scripts\install-windows.bat --uninstall  remove an install
rem
rem Installs (no administrator rights needed):
rem   %LOCALAPPDATA%\Programs\xastc\xastc.exe   the compiler (cabal build -O2)
rem   %LOCALAPPDATA%\Programs\xastc\std\        Std, next to the compiler, where it looks for it
rem   %LOCALAPPDATA%\Programs\xastc\flecs\      Flecs from vendor\flecs, compiled for debug and release builds (xastc flecs),
rem                                             which programs with [app] are linked with
rem   and adds %LOCALAPPDATA%\Programs\xastc to the user's PATH.
rem
rem Building needs cabal and GHC, and compiling Flecs needs gcc. --flecs DIR or XAST_FLECS picks another Flecs.
rem A previous install is removed completely before the new one takes its place.
setlocal EnableExtensions

set "APP_ID=xastc"
set "APP_NAME=xastc"
for %%I in ("%~dp0..") do set "REPO=%%~fI"
set "APP_DIR=%LOCALAPPDATA%\Programs\%APP_ID%"
set "STAGE_DIR=%APP_DIR%.new"

if "%~1"=="" goto install
if /i "%~1"=="--uninstall" goto uninstall
if /i "%~1"=="--help" goto help
if /i "%~1"=="-h" goto help
set "MESSAGE=unknown option '%~1' (use --help)"
goto fail

:help
echo Usage: scripts\install-windows.bat [--uninstall]
echo   (no option)   build and (re)install to %APP_DIR% and add it to PATH
echo   --uninstall   remove an install
exit /b 0

:install
where cabal >nul 2>nul
if errorlevel 1 (set "MESSAGE=cabal is needed to build %APP_NAME%" & goto fail)
call :check_app_dir
if errorlevel 1 goto fail

rem Build before touching the old install, so a failed build leaves it working.
echo ==^> Building
pushd "%REPO%"
call cabal build -v0 -O2 exe:xastc
set "BUILT=%ERRORLEVEL%"
set "BINARY="
for /f "usebackq delims=" %%B in (`cabal list-bin -O2 exe:xastc`) do set "BINARY=%%B"
popd
if not "%BUILT%"=="0" (set "MESSAGE=the build failed" & goto fail)
if not exist "%BINARY%" (set "MESSAGE=build did not produce %BINARY%" & goto fail)

call :check_not_running
if errorlevel 1 goto fail
if exist "%STAGE_DIR%" rmdir /s /q "%STAGE_DIR%"
mkdir "%STAGE_DIR%"
copy /y "%BINARY%" "%STAGE_DIR%\%APP_ID%.exe" >nul
if errorlevel 1 (set "MESSAGE=could not copy the build to %STAGE_DIR%" & goto fail)
xcopy "%REPO%\std" "%STAGE_DIR%\std\" /e /i /q /y >nul
if errorlevel 1 (set "MESSAGE=could not copy Std to %STAGE_DIR%" & goto fail)
xcopy "%REPO%\vendor\flecs" "%STAGE_DIR%\flecs\" /e /i /q /y >nul
if errorlevel 1 (set "MESSAGE=could not copy Flecs to %STAGE_DIR%" & goto fail)

rem Compiles Flecs once, in the install, so that a program does not compile it into its build\.
echo ==^> Compiling Flecs for debug and release builds
"%STAGE_DIR%\%APP_ID%.exe" flecs --flecs "%STAGE_DIR%\flecs"
if errorlevel 1 (>&2 echo warning: could not compile Flecs; a program will compile it into its build\ instead)

if exist "%APP_DIR%" (echo ==^> Replacing the existing install in %APP_DIR%) else (echo ==^> Installing to %APP_DIR%)
call :remove_app_dir
if errorlevel 1 goto fail
move "%STAGE_DIR%" "%APP_DIR%" >nul
if errorlevel 1 (set "MESSAGE=could not move %STAGE_DIR% to %APP_DIR%" & goto fail)

powershell -NoProfile -ExecutionPolicy Bypass -Command "$path = [Environment]::GetEnvironmentVariable('Path', 'User'); $parts = @($path -split ';' | Where-Object { $_ -ne '' }); if ($parts -notcontains $env:APP_DIR) { [Environment]::SetEnvironmentVariable('Path', (($parts + $env:APP_DIR) -join ';'), 'User') }"
if errorlevel 1 (>&2 echo warning: could not add %APP_DIR% to PATH)

echo ==^> Installed. Open a new terminal and run: %APP_ID%
exit /b 0

:uninstall
echo ==^> Removing %APP_NAME%
call :check_not_running
if errorlevel 1 goto fail
call :remove_app_dir
if errorlevel 1 goto fail
if exist "%STAGE_DIR%" rmdir /s /q "%STAGE_DIR%"
powershell -NoProfile -ExecutionPolicy Bypass -Command "$path = [Environment]::GetEnvironmentVariable('Path', 'User'); $parts = @($path -split ';' | Where-Object { $_ -ne '' -and $_ -ne $env:APP_DIR }); [Environment]::SetEnvironmentVariable('Path', ($parts -join ';'), 'User')"
if errorlevel 1 (>&2 echo warning: could not remove %APP_DIR% from PATH)
echo ==^> Removed
exit /b 0

:check_not_running
tasklist /fi "imagename eq %APP_ID%.exe" /nh 2>nul | find "%APP_ID%.exe" >nul
if not errorlevel 1 (
    set "MESSAGE=%APP_NAME% is running; wait for it to finish and try again"
    exit /b 1
)
exit /b 0

rem Only ever delete a folder that holds this app's compiler, never an unrelated one.
:check_app_dir
if not exist "%APP_DIR%" exit /b 0
if not exist "%APP_DIR%\%APP_ID%.exe" (
    set "MESSAGE=%APP_DIR% exists but is not a %APP_NAME% install; not touching it"
    exit /b 1
)
exit /b 0

:remove_app_dir
call :check_app_dir
if errorlevel 1 exit /b 1
if not exist "%APP_DIR%" exit /b 0
rmdir /s /q "%APP_DIR%"
if exist "%APP_DIR%" (
    set "MESSAGE=could not remove %APP_DIR%; is a file in it open?"
    exit /b 1
)
exit /b 0

:fail
>&2 echo error: %MESSAGE%
exit /b 1
