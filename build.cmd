@echo off
rem  build.cmd <source.pb> <output.exe>   (PureBasic C backend, optimizer on, thread-safe)
rem  Set PBC to the full path of pbcompilerc.exe if yours is somewhere else.
if "%PBC%"=="" if exist "%ProgramFiles%\PureBasic\Compilers\pbcompilerc.exe" set PBC=%ProgramFiles%\PureBasic\Compilers\pbcompilerc.exe
if "%PBC%"=="" if exist "%~dp0..\rust\Merged\purebasic-devel-merged\PureBasic\Compilers\pbcompilerc.exe" set PBC=%~dp0..\rust\Merged\purebasic-devel-merged\PureBasic\Compilers\pbcompilerc.exe
if "%PBC%"=="" echo pbcompilerc.exe not found: set PBC to its full path & exit /b 1
"%PBC%" "%~1" /CONSOLE /OPTIMIZER /THREAD /QUIET /OUTPUT "%~2"
