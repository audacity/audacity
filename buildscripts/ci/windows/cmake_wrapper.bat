@echo off

:: Runs CMake in the Visual Studio environment

ECHO "Setup VS Environment"
SET VSWHERE="C:\Program Files (x86)\Microsoft Visual Studio\Installer\vswhere.exe"
FOR /f "usebackq tokens=*" %%i in (`%VSWHERE% -latest -products * -requires Microsoft.VisualStudio.Component.VC.Tools.x86.x64 -property installationPath`) do (
  SET VS_INSTALL_DIR=%%i
)
ECHO "VS_INSTALL_DIR: %VS_INSTALL_DIR%"
IF "%PROCESSOR_ARCHITECTURE%"=="ARM64" (
  CALL "%VS_INSTALL_DIR%\VC\Auxiliary\Build\vcvarsarm64.bat"
) ELSE (
  CALL "%VS_INSTALL_DIR%\VC\Auxiliary\Build\vcvars64.bat"
)

cmake %*
