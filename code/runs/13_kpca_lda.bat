@echo off
rem ======================================================================
rem  Part B: KPCA + LDA (option A: CIFAR-10 on 10,000 training images)
rem   1. covtype 7k, PCA features      kpca_small7k          (~10-20 min)
rem   2. covtype 7k, raw features      kpca_small7k_nopca    (~10-20 min)
rem   3. CIFAR-10 SVM/NN/NCC on the SAME 10,000 images, 5-fold CV
rem      (Part A protocol, for a fair comparison)  svm_10k_cv  (~1-2 h)
rem   4. CIFAR-10 KPCA+LDA, 10,000 training / 10,000 test images
rem                                    kpca_10k              (~2-4 h)
rem  Run it from the prompt where  python -c "import libsvm"  works.
rem  Everything printed is saved in results\kpca_console.txt
rem ======================================================================
cd /d "%~dp0.."
set LOG=results\kpca_console.txt
echo Started %DATE% %TIME% > %LOG%
python -c "import libsvm, numpy, scipy; print('python OK', numpy.__version__, scipy.__version__)" >> %LOG% 2>&1
if errorlevel 1 (
  echo This Python has no libsvm. Run the file from the prompt where your environment is active.
  echo This Python has no libsvm. >> %LOG%
  if not defined NOPAUSE pause
  goto :eof
)
set CT=data\covtype.scale01.bz2
echo Running 1/4 covtype KPCA+LDA (PCA) ...
python main_kpca.py --dataset libsvm --train-file %CT% --n-final 4900 --n-test 2100 --rbf-gamma 1,3,10,30,100 --jobs 2 --run-tag kpca_small7k >> %LOG% 2>&1
echo Running 2/4 covtype KPCA+LDA (raw) ...
python main_kpca.py --dataset libsvm --train-file %CT% --n-final 4900 --n-test 2100 --rbf-gamma 1,3,10,30,100 --no-pca --jobs 2 --run-tag kpca_small7k_nopca >> %LOG% 2>&1
echo Running 3/4 CIFAR-10 SVM on 10,000 images ...
python main.py --dataset cifar10 --n-final 10000 --n-grid 10000 --cv 5 --cv-knn-max 10000 --knn 1,3,5,7,9,15,21,51 --jobs 4 --no-2d --run-tag svm_10k_cv >> %LOG% 2>&1
echo Running 4/4 CIFAR-10 KPCA+LDA on 10,000 images ...
python main_kpca.py --dataset cifar10 --n-final 10000 --jobs 2 --run-tag kpca_10k >> %LOG% 2>&1
echo Finished %DATE% %TIME% >> %LOG%
echo Done. Output saved in %LOG%
if not defined NOPAUSE pause
