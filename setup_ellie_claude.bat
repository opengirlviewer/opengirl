@echo off
REM [ELLIE-CLOSED] 2026-12-21: Claude is not available in OpenGirl yet. Revert this commit to open it again.
echo Claude is not available in OpenGirl yet. Nothing is wrong with your Claude account.
echo Pick another provider in Ellie Controls.
if not defined ELLIE_NOPAUSE pause
exit /b 1
