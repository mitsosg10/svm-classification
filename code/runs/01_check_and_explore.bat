@echo off
rem Run from anywhere: switch to the project folder (the parent of this runs folder)
cd /d "%~dp0.."
echo Started %DATE% %TIME%
python -c "import libsvm.svmutil, numpy, sklearn, matplotlib, pandas; print('All packages OK')"
python explore_data.py --tsne
python explore_data.py --classes cat,dog
python explore_data.py --dataset libsvm --train-file data\covtype.scale01.bz2
python main.py --quick --n-grid 3000 --n-final 5000 --run-tag smoke
echo Finished %DATE% %TIME%
python collect_results.py
if not defined NOPAUSE pause
