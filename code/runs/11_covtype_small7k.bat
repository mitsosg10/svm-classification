@echo off
rem ======================================================================
rem  covtype SMALL dataset: 7,000 samples, class shares kept (stratified)
rem  70/30 split of the 7,000: 4,900 training / 2,100 test samples
rem  (training samples come from the 70% split, test samples from the 30%
rem   split, so they never overlap; same seed as all other runs).
rem  Same protocol as the 50k runs (main_cv / main_nopca_cv):
rem   5-fold stratified CV on all 4,900 training samples for the SVM grid
rem   (wide RBF grid) and for k of k-NN.
rem   1. small7k_cv           PCA (19 features)                     ~3 min
rem   2. small7k_nopca_cv     all 54 features                       ~3 min
rem   3. small7k_ovo_vs_ovr   one-vs-one vs one-vs-rest (+balanced) ~2 min
rem   4. small7k_select       hard-sample selection vs random       <1 min
rem  Results: results\covtype.scale01\small7k_*\  and results\all_runs.md
rem ======================================================================
cd /d "%~dp0.."
echo Started %DATE% %TIME%
set CT=data\covtype.scale01.bz2
set SMALL=--n-final 4900 --n-grid 4900 --n-test 2100 --cv 5 --cv-knn-max 4900 --rbf-C 1,10,100,1000,10000 --rbf-gamma 1,3,10,30,100 --jobs 4
python main.py --dataset libsvm --train-file %CT% %SMALL% --knn 1,3,5,7,9,15,21,51 --run-tag small7k_cv
python main.py --dataset libsvm --train-file %CT% %SMALL% --knn 1,3,5,7,9,15,21,51 --no-pca --run-tag small7k_nopca_cv
python main.py --dataset libsvm --train-file %CT% %SMALL% --knn 1 --kernels linear,rbf --ovr linear,rbf --ovr-balanced --no-sv-viz --no-2d --run-tag small7k_ovo_vs_ovr
python select_experiment.py --dataset libsvm --train-file %CT% --from-run results\covtype.scale01\small7k_cv --n-final 4900 --n-test 2100 --run-tag small7k_select
echo Finished %DATE% %TIME%
python collect_results.py
if not defined NOPAUSE pause
