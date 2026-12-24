@echo off
setlocal
cd /d %~dp0
where xxd >nul 2>&1
if %ERRORLEVEL%==0 (
  xxd -i runtime.c > runtime_embed.h
)
cl /nologo /O2 /std:c11 /Fe:raskellcc.exe lexer.c parser.c codegen.c main.c ws2_32.lib
echo built raskellcc.exe
