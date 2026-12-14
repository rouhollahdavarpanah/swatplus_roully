@echo off
rem ====================================================================
rem Build swatplus_rel.exe (Release, Intel ifx, static runtime) from this
rem repository. Run from the "Intel oneAPI command prompt for Intel 64 for
rem Visual Studio 2022", inside co2\build_windows:
rem     build_release.bat
rem The repository is only read. The build happens in %TEMP%\swatplus_co2_build.
rem ====================================================================
setlocal
set "HERE=%~dp0"
for %%I in ("%HERE%..\..") do set "SRC=%%~fI"
set "BLD=%TEMP%\swatplus_co2_build"

where ifx >nul 2>nul || (echo ERROR: ifx not found. Open the Intel oneAPI command prompt first. & exit /b 1)
where cmake >nul 2>nul || (echo ERROR: cmake not found. Install the CMake component of Visual Studio. & exit /b 1)

echo [1/5] Copying source to %BLD%\source
if exist "%BLD%" rmdir /s /q "%BLD%"
robocopy "%SRC%" "%BLD%\source" /E /XD build out .vs .git co2 refdata doc jupyter_notebooks /NFL /NDL /NJH /NJS /NP >nul
copy /Y "%HERE%CMakeLists_release.txt" "%BLD%\source\CMakeLists.txt" >nul

set "GEN=NMake Makefiles"
where ninja >nul 2>nul && set "GEN=Ninja"
echo [2/5] Configuring (generator: %GEN%)
cmake -S "%BLD%\source" -B "%BLD%\build" -G "%GEN%" -DCMAKE_Fortran_COMPILER=ifx -DCMAKE_BUILD_TYPE=Release -DTAG=61.0.2.61-co2 > "%HERE%cmake_configure.log" 2>&1
if errorlevel 1 (echo ERROR in configure, see cmake_configure.log & exit /b 1)

echo [3/5] Compiling (a few minutes)
cmake --build "%BLD%\build" --verbose > "%HERE%cmake_build.log" 2>&1
if errorlevel 1 (echo ERROR in build, see cmake_build.log & exit /b 1)

echo [4/5] Copying exe here
copy /Y "%BLD%\build\swatplus_rel.exe" "%HERE%swatplus_rel.exe" >nul || (echo ERROR: exe not found & exit /b 1)

echo [5/5] Checks
dumpbin /dependents "%HERE%swatplus_rel.exe" | findstr /I ".dll"
certutil -hashfile "%HERE%swatplus_rel.exe" MD5 | findstr /V "hash CertUtil"
echo Done: %HERE%swatplus_rel.exe
endlocal
