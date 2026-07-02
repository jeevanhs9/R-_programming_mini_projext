@echo off
cd /d "%~dp0"
"C:\Program Files\R\R-4.6.0\bin\Rscript.exe" -e "options(shiny.launch.browser=TRUE); shiny::runApp('.')"
