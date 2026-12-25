@echo off
rem ======================================================================
rem  5-FOLD CROSS-VALIDATION + TRAINING WITHOUT PCA (both datasets)
rem  Every run chooses the SVM parameters by 5-fold stratified CV on the
rem  10,000 grid samples, and k of k-NN by 5-fold CV on the training set.
rem   1. covtype  main_cv        PCA (19 features), wide RBF grid       ~1 h
rem   2. covtype  main_nopca_cv  all 54 features, wide RBF grid         ~1-2 h
rem   3. CIFAR-10 main_cv        PCA (99 features)                      ~1.5-2 h
rem   4. CIFAR-10 main_nopca_cv  all 3,072 pixels, linear + RBF         ~8-12 h
rem  (times are estimates from the earlier runs; 4 needs ~6 GB of free RAM)
rem  Progress of each run: results\<dataset>\<run>\log.txt
rem ======================================================================
cd /d "%~dp0.."
echo Started %DATE% %TIME%
set CT=data\covtype.scale01.bz2
set WIDE=--rbf-C 1,10,100,1000,10000 --rbf-gamma 1,3,10,30,100
python main.py --dataset libsvm --train-file %CT% --cv 5 %WIDE% --n-grid 10000 --n-final 50000 --n-test 20000 --knn 1,3,5,7,9,15,21,51 --jobs 4 --run-tag main_cv
python main.py --dataset libsvm --train-file %CT% --cv 5 %WIDE% --no-pca --n-grid 10000 --n-final 50000 --n-test 20000 --knn 1,3,5,7,9,15,21,51 --jobs 4 --run-tag main_nopca_cv
python main.py --cv 5 --n-grid 10000 --n-final 50000 --knn 1,3,5,7,9,15,21,51 --jobs 4 --run-tag main_cv
python main.py --cv 5 --no-pca --kernels linear,rbf --n-grid 10000 --n-final 50000 --knn 1,3,5,7,9,15,21,51 --jobs 4 --cache-mb 2000 --no-2d --run-tag main_nopca_cv
rem OPTIONAL, many more hours: polynomial and sigmoid kernels on raw pixels
rem python main.py --cv 5 --no-pca --kernels poly,sigmoid --n-grid 10000 --n-final 50000 --knn 1 --jobs 4 --cache-mb 2000 --no-2d --run-tag nopca_poly_sigmoid_cv
echo Finished %DATE% %TIME%
python collect_results.py
if not defined NOPAUSE pause
