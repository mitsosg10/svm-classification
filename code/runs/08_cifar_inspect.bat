@echo off
rem ======================================================================
rem  CIFAR-10 two-class problems again, parameters chosen by 5-fold CV, with the new figures:
rem   - confusion_gallery.png : test images of the most frequent confusions
rem   - sv_<kernel>_pairs.png : support vectors per binary SVM (one-vs-one counting)
rem   - roc_curves.png        : ROC + AUC for the two-class problems
rem  About 1.5 hours in total.
rem ======================================================================
cd /d "%~dp0.."
echo Started %DATE% %TIME%
rem (the 10-class run with the new figures is main_cv in 09_cv_and_nopca.bat)
python main.py --classes cat,dog          --sv-per-group 10 --knn 1,5,15 --cv 5 --run-tag catdog_v2
python main.py --classes automobile,truck --sv-per-group 10 --knn 1,5,15 --cv 5 --run-tag car_truck_v2
python main.py --classes automobile,frog  --sv-per-group 10 --knn 1,5,15 --cv 5 --run-tag car_frog_v2
echo Finished %DATE% %TIME%
python collect_results.py
if not defined NOPAUSE pause
