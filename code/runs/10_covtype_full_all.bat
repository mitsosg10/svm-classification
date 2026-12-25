@echo off
rem ======================================================================
rem  covtype on the WHOLE dataset, all methods (planned for ~1-2 days)
rem  Training: all 406,708 samples of the 70% split. Test: all 174,304 of the 30% split.
rem  Parameters: 5-fold CV on a stratified 50,000-sample subset (instead of 10,000),
rem  k of k-NN: 5-fold CV on 100,000 training samples.
rem  All four SVM kernels, k-NN (8 values of k) and Nearest Centroid.
rem   1. full_all_raw : all 54 features   (raw was the better version at 50k)
rem   2. full_all_pca : PCA, 90% variance
rem  Each run saves its results when it finishes; if the PC stops during run 2,
rem  run 1 is already complete. Progress: results\covtype.scale01\<run>\log.txt
rem  More CPU cores: raise --jobs (one SVM per core during the grid search).
rem ======================================================================
cd /d "%~dp0.."
echo Started %DATE% %TIME%
set CT=data\covtype.scale01.bz2
set ALL=--n-final 1000000 --cv 5 --n-grid 50000 --cv-knn-max 100000 --rbf-C 1,10,100,1000,10000 --rbf-gamma 1,3,10,30,100 --knn 1,3,5,7,9,15,21,51 --jobs 4 --cache-mb 4000 --no-2d
python main.py --dataset libsvm --train-file %CT% %ALL% --no-pca --run-tag full_all_raw
python main.py --dataset libsvm --train-file %CT% %ALL% --run-tag full_all_pca
echo Finished %DATE% %TIME%
python collect_results.py
if not defined NOPAUSE pause
