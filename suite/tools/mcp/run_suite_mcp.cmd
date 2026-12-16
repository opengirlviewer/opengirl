@echo off
rem run_suite_mcp.cmd - start the OpenSuite MCP server on stdio. PURE ASCII.
rem A .cmd, not a .ps1: cmd hands stdin/stdout straight to Python, PowerShell would re-encode the JSON-RPC stream.
rem It prints NOTHING to stdout. Python: the installer's embedded python\ first, else a developer .venv\.
setlocal
set "ROOT=%~dp0..\.."
if exist "%ROOT%\python\python.exe" (
  "%ROOT%\python\python.exe" -I "%~dp0suite_mcp.py"
  exit /b %ERRORLEVEL%
)
if exist "%ROOT%\.venv\Scripts\python.exe" (
  "%ROOT%\.venv\Scripts\python.exe" -I "%~dp0suite_mcp.py"
  exit /b %ERRORLEVEL%
)
echo OpenSuite MCP: no Python found (reinstall the Suite, or run start.ps1 in a developer checkout) 1>&2
exit /b 3
