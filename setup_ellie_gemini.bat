@echo off
REM [ELLIE-CLOSED] 2026-12-21: Google ended the Gemini CLI's "Login with Google" for personal
REM accounts on June 18, 2026, so there is no sign-in left for this script to open.
echo Google ended this sign-in for personal accounts on June 18, 2026, so it no longer works here.
echo Pick another provider in Ellie Controls.
if not defined ELLIE_NOPAUSE pause
exit /b 1
