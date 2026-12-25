@echo off
rem Run from anywhere: switch to the project folder (the parent of this runs folder)
cd /d "%~dp0.."
echo Started %DATE% %TIME%
rem EXTRAS for creativity - CIFAR-10. Needs 02_cifar_main.bat to have finished.
rem 1) Two-class problems: support vectors as images, 2D boundaries, decision values
python main.py --classes cat,dog          --sv-per-group 10 --knn 1,5,15 --run-tag catdog
python main.py --classes automobile,truck --sv-per-group 10 --knn 1,5,15 --run-tag car_truck
python main.py --classes automobile,frog  --sv-per-group 10 --knn 1,5,15 --run-tag car_frog
rem 2) One-vs-one vs one-vs-rest
python main.py --n-final 10000 --n-grid 5000 --kernels linear,rbf --ovr linear,rbf --ovr-balanced --run-tag ovo_vs_ovr
rem 3) Instance selection (train the SVM only on the hard samples)
python select_experiment.py --from-run results\cifar10\main --n-final 20000 --run-tag select
python select_experiment.py --from-run results\cifar10\main --n-final 20000 --no-per-class --run-tag select_global
echo Finished %DATE% %TIME%
python collect_results.py
if not defined NOPAUSE pause
