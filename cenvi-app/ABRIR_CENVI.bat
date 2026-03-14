@echo off
setlocal enabledelayedexpansion

REM Obtener la ruta del script
set SCRIPT_DIR=%~dp0
cd /d "%SCRIPT_DIR%"

REM Usar R Portable (ruta correcta)
set R_PATH=%SCRIPT_DIR%..\R-Portable\App\R-Portable\bin\Rscript.exe

if not exist "%R_PATH%" (
    echo.
    echo ================================================
    echo ERROR: R Portable no encontrado
    echo ================================================
    pause
    exit /b 1
)

echo.
echo ================================================
echo CENVI - Análisis de Convivencia Escolar
echo ================================================
echo.
echo Iniciando la aplicación...
echo.

REM Ejecutar la app
"%R_PATH%" -e "setwd('%SCRIPT_DIR%'); shiny::runApp('app.R', port=3838, host='127.0.0.1', launch.browser=TRUE)"

pause