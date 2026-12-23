@echo off
rem ======================================================================
rem  Support vectors of EACH binary SVM (not of the whole one-vs-one model)
rem  sv_per_svm.py reads every saved results\...\svm_*.model (no retraining)
rem  and writes sv_per_svm_<kernel>.csv next to it.               (~5 min)
rem  Run it from the prompt where "python -c "import libsvm"" works.
rem  Output saved in results\sv_per_svm_console.txt
rem ======================================================================
cd /d "%~dp0.."
set LOG=results\sv_per_svm_console.txt
echo Started %DATE% %TIME% > %LOG%
python sv_per_svm.py >> %LOG% 2>&1
echo Finished %DATE% %TIME% >> %LOG%
echo Done. Output saved in %LOG%
if not defined NOPAUSE pause
