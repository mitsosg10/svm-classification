@echo off
rem Run from anywhere: switch to the project folder (the parent of this runs folder)
cd /d "%~dp0.."
echo Started %DATE% %TIME%
rem EXTRA STUDIES - CIFAR-10: effect of PCA and of training-set size (linear + RBF)
python main.py --n-final 10000 --n-grid 5000 --kernels linear,rbf --pca-var 0.80 --no-sv-viz --no-2d --run-tag pca80
python main.py --n-final 10000 --n-grid 5000 --kernels linear,rbf --pca-var 0.90 --no-sv-viz --no-2d --run-tag pca90
python main.py --n-final 10000 --n-grid 5000 --kernels linear,rbf --pca-var 0.95 --no-sv-viz --no-2d --run-tag pca95
python main.py --n-final 10000 --n-grid 5000 --kernels linear,rbf --pca-var 0.99 --no-sv-viz --no-2d --run-tag pca99
python main.py --n-final 10000 --n-grid 5000 --kernels linear,rbf --whiten      --no-sv-viz --no-2d --run-tag pca90_whiten
python main.py --n-final 10000 --n-grid 5000 --kernels linear,rbf --no-pca      --no-sv-viz --no-2d --run-tag nopca
python main.py --kernels rbf --n-grid 5000 --n-final 2000  --no-sv-viz --no-2d --run-tag size02k
python main.py --kernels rbf --n-grid 5000 --n-final 5000  --no-sv-viz --no-2d --run-tag size05k
python main.py --kernels rbf --n-grid 5000 --n-final 10000 --no-sv-viz --no-2d --run-tag size10k
python main.py --kernels rbf --n-grid 5000 --n-final 20000 --no-sv-viz --no-2d --run-tag size20k
echo Finished %DATE% %TIME%
python collect_results.py
if not defined NOPAUSE pause
