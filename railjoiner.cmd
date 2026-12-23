@echo off
rem Runs Railjoiner from a source tree on Windows, as ./railjoiner does on
rem Linux. Build it first with `make app` in MSYS2's UCRT64 shell; the
rem program is build\railjoiner.exe, which needs nothing else to run.
"%~dp0build\railjoiner.exe" %*
