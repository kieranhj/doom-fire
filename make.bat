@echo off
bin\vasmarm_std_win32.exe -L compile.txt -m250 -Fbin -opt-adr -o build\doomfire.bin doom-fire.asm
if %ERRORLEVEL%==0 copy build\doomfire.bin "..\..\Arculator\hostfs\Builds\doomfire,ff8"
