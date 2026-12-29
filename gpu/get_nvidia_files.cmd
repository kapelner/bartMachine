@echo off
rem Starts get_nvidia_files.ps1, which downloads NVIDIA's two files once you have accepted NVIDIA's license. A double click is enough.
"%SystemRoot%\System32\WindowsPowerShell\v1.0\powershell.exe" -NoProfile -ExecutionPolicy Bypass -File "%~dp0get_nvidia_files.ps1" %*
set code=%ERRORLEVEL%
if "%~1"=="" pause
exit /b %code%
