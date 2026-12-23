# Results – cifar10

* Dataset 'cifar10': 50000 train, 10000 test, 3072 features, 10 classes (train samples/class: min 5000, max 5000)
* Final training set: 10000 samples, grid search: 10000 samples, parameters chosen by 5-fold stratified cross-validation, seed 0
* Features: PCA
* PCA: 3072 -> 97 dimensions, kept variance 90.02% (fit in 3.3s)
* gamma_0 = 0.005822
* Total run time: 144.2 min

## Final comparison (sorted by test accuracy)

| Method | Train acc (%) | Test acc (%) | Precision (%) | Recall (%) | F1 (%) | Training time (s) | Test time (s) | ms / test sample | #SV |
|---|---|---|---|---|---|---|---|---|---|
| SVM poly | 84.16 | 47.32 | 47.53 | 47.32 | 47.15 | 4.32 | 4.63 | 0.463 | 8987 |
| SVM rbf | 100.00 | 46.43 | 46.90 | 46.43 | 46.40 | 6.20 | 5.18 | 0.518 | 9838 |
| SVM linear | 42.76 | 39.69 | 39.60 | 39.69 | 39.37 | 3.84 | 5.02 | 0.502 | 9333 |
| SVM sigmoid | 41.08 | 39.05 | 39.01 | 39.05 | 38.70 | 3.84 | 5.10 | 0.510 | 9355 |
| 5-NN (PCA) | 63.10 | 33.27 | 38.81 | 33.27 | 32.39 | 0.00 | 1.29 | 0.129 |  |
| 3-NN (PCA) | 83.24 | 32.10 | 36.25 | 32.10 | 31.54 | 0.00 | 1.22 | 0.122 |  |
| 1-NN (PCA) | 100.00 | 31.21 | 35.01 | 31.21 | 30.93 | 0.00 | 0.54 | 0.054 |  |
| 1-NN (raw) | 100.00 | 29.09 | 34.48 | 29.09 | 28.09 | 0.01 | 1.81 | 0.181 |  |
| Nearest Centroid (raw) | 26.38 | 27.47 | 28.20 | 27.47 | 24.88 | 0.05 | 0.02 | 0.002 |  |
| Nearest Centroid (PCA) | 26.30 | 27.46 | 28.28 | 27.46 | 24.90 | 0.00 | 0.00 | 0.000 |  |

Precision, recall and F1 are **macro averages** over the classes (every class weighs the same). With a balanced test set, macro recall equals accuracy.

## SVM grid search (all configurations)

| Kernel | C | γ/γ0 | degree | Train (%) | CV mean ± std (%) | Test (%) | Fit (s) | #SV | Converged |
|---|---|---|---|---|---|---|---|---|---|
| linear | 1e-05 |  |  | 24.59 | 24.26 ± 1.25 | 25.22 | 33.58 | 10000 | yes |
| linear | 0.0001 |  |  | 32.12 | 30.43 ± 1.07 | 32.45 | 32.12 | 9926 | yes |
| linear | 0.001 |  |  | 38.71 | 36.13 ± 1.34 | 38.00 | 25.96 | 9661 | yes |
| linear | 0.01 |  |  | 42.99 | 38.32 ± 1.46 | 39.63 | 24.41 | 9332 | yes |
| linear | 0.1 |  |  | 43.63 | 37.36 ± 1.60 | 39.41 | 27.91 | 9119 | yes |
| poly | 0.1 | 1 | 2 | 46.21 | 40.57 ± 1.63 | 43.20 | 31.17 | 9406 | yes |
| poly | 0.1 | 1 | 3 | 56.91 | 43.18 ± 1.87 | 46.05 | 18.14 | 9269 | yes |
| poly | 0.1 | 1 | 4 | 70.85 | 44.58 ± 1.71 | 47.29 | 20.86 | 9204 | yes |
| poly | 1 | 1 | 2 | 62.55 | 44.37 ± 1.17 | 47.11 | 22.55 | 8956 | yes |
| poly | 1 | 1 | 3 | 83.99 | 45.09 ± 0.97 | 47.14 | 99.72 | 8987 | yes |
| poly | 1 | 1 | 4 | 94.55 | 43.82 ± 0.91 | 46.49 | 20.04 | 9010 | yes |
| poly | 10 | 1 | 2 | 86.89 | 43.89 ± 1.27 | 45.92 | 29.91 | 8762 | yes |
| poly | 10 | 1 | 3 | 98.72 | 42.82 ± 0.72 | 44.81 | 75.51 | 8895 | yes |
| poly | 10 | 1 | 4 | 99.86 | 42.16 ± 1.20 | 44.23 | 23.54 | 8930 | yes |
| rbf | 0.1 | 0.1 |  | 32.38 | 30.73 ± 0.79 | 32.49 | 26.62 | 9919 | yes |
| rbf | 0.1 | 0.3 |  | 36.35 | 33.86 ± 0.61 | 36.20 | 26.01 | 9807 | yes |
| rbf | 0.1 | 1 |  | 41.38 | 36.98 ± 0.58 | 39.02 | 19.55 | 9735 | yes |
| rbf | 0.1 | 3 |  | 39.42 | 31.17 ± 1.92 | 33.46 | 30.92 | 9882 | yes |
| rbf | 0.1 | 10 |  | 43.61 | 12.54 ± 0.56 | 12.28 | 40.72 | 10000 | yes |
| rbf | 1 | 0.1 |  | 41.40 | 37.92 ± 1.39 | 40.61 | 24.85 | 9584 | yes |
| rbf | 1 | 0.3 |  | 48.74 | 41.86 ± 1.72 | 43.95 | 22.31 | 9364 | yes |
| rbf | 1 | 1 |  | 65.27 | 45.25 ± 1.86 | 47.33 | 20.43 | 9369 | yes |
| rbf | 1 | 3 |  | 90.24 | 44.75 ± 1.35 | 46.94 | 32.48 | 9708 | yes |
| rbf | 1 | 10 |  | 99.58 | 30.11 ± 1.62 | 31.37 | 32.01 | 9986 | yes |
| rbf | 10 | 0.1 |  | 51.78 | 42.65 ± 0.90 | 44.36 | 21.40 | 9126 | yes |
| rbf | 10 | 0.3 |  | 69.00 | 44.90 ± 1.22 | 47.58 | 20.09 | 8991 | yes |
| rbf | 10 | 1 |  | 96.17 | 45.18 ± 0.84 | 47.61 | 22.97 | 9398 | yes |
| rbf | 10 | 3 |  | 99.98 | 45.31 ± 1.58 | 46.64 | 29.78 | 9838 | yes |
| rbf | 10 | 10 |  | 100.00 | 32.05 ± 1.70 | 33.37 | 37.32 | 9992 | yes |
| rbf | 100 | 0.1 |  | 70.35 | 44.63 ± 1.01 | 46.79 | 54.08 | 8827 | yes |
| rbf | 100 | 0.3 |  | 95.14 | 44.32 ± 0.91 | 46.53 | 23.65 | 8953 | yes |
| rbf | 100 | 1 |  | 99.99 | 44.30 ± 1.02 | 45.65 | 26.98 | 9393 | yes |
| rbf | 100 | 3 |  | 100.00 | 45.25 ± 1.52 | 46.56 | 39.96 | 9837 | yes |
| rbf | 100 | 10 |  | 100.00 | 32.05 ± 1.70 | 33.37 | 49.25 | 9992 | yes |
| sigmoid | 0.01 | 0.03 |  | 24.49 | 24.32 ± 1.27 | 25.09 | 35.78 | 10000 | yes |
| sigmoid | 0.01 | 0.1 |  | 24.46 | 24.36 ± 1.30 | 25.05 | 34.81 | 10000 | yes |
| sigmoid | 0.01 | 1 |  | 28.17 | 26.72 ± 0.85 | 28.85 | 24.28 | 9999 | yes |
| sigmoid | 0.1 | 0.03 |  | 24.86 | 24.49 ± 1.27 | 25.57 | 24.76 | 10000 | yes |
| sigmoid | 0.1 | 0.1 |  | 29.81 | 28.10 ± 1.00 | 30.22 | 23.18 | 9966 | yes |
| sigmoid | 0.1 | 1 |  | 29.38 | 29.77 ± 1.09 | 29.94 | 19.93 | 9769 | yes |
| sigmoid | 1 | 0.03 |  | 34.01 | 32.46 ± 0.57 | 34.16 | 20.42 | 9871 | yes |
| sigmoid | 1 | 0.1 |  | 37.40 | 34.76 ± 1.05 | 36.99 | 19.59 | 9731 | yes |
| sigmoid | 1 | 1 |  | 23.50 | 23.04 ± 1.59 | 23.59 | 11.45 | 9034 | yes |
| sigmoid | 10 | 0.03 |  | 39.86 | 36.90 ± 1.09 | 39.06 | 12.43 | 9579 | yes |
| sigmoid | 10 | 0.1 |  | 41.45 | 37.69 ± 1.64 | 39.08 | 9.44 | 9357 | yes |
| sigmoid | 10 | 1 |  | 21.01 | 20.72 ± 1.24 | 21.44 | 6.55 | 8595 | yes |

## Per-class test accuracy (%)

| Class | SVM poly | 1-NN (PCA) | 3-NN (PCA) | 5-NN (PCA) | Nearest Centroid (PCA) |
|---|---|---|---|---|---|
| airplane | 51.70 | 41.00 | 42.50 | 44.60 | 54.10 |
| automobile | 55.20 | 23.20 | 22.90 | 21.30 | 19.40 |
| bird | 33.50 | 33.60 | 35.40 | 37.10 | 9.20 |
| cat | 27.70 | 17.00 | 14.70 | 13.70 | 4.70 |
| deer | 43.80 | 40.00 | 43.40 | 48.20 | 10.40 |
| dog | 38.20 | 22.60 | 23.00 | 24.80 | 29.40 |
| frog | 58.00 | 33.90 | 34.90 | 36.60 | 53.60 |
| horse | 46.60 | 24.10 | 24.00 | 22.20 | 16.10 |
| ship | 65.40 | 55.60 | 60.00 | 64.40 | 36.40 |
| truck | 53.10 | 21.10 | 20.20 | 19.80 | 41.30 |

## Per-class precision / recall / F1 – SVM poly

| Class | Precision (%) | Recall (%) | F1 (%) | Support |
|---|---|---|---|---|
| airplane | 58.82 | 51.70 | 55.03 | 1000 |
| automobile | 61.68 | 55.20 | 58.26 | 1000 |
| bird | 34.90 | 33.50 | 34.18 | 1000 |
| cat | 32.06 | 27.70 | 29.72 | 1000 |
| deer | 39.53 | 43.80 | 41.56 | 1000 |
| dog | 40.94 | 38.20 | 39.52 | 1000 |
| frog | 44.04 | 58.00 | 50.06 | 1000 |
| horse | 57.04 | 46.60 | 51.29 | 1000 |
| ship | 53.96 | 65.40 | 59.13 | 1000 |
| truck | 52.32 | 53.10 | 52.70 | 1000 |

## Class balance of the samples used

All subsets are drawn *stratified* (separately inside every class), so each class keeps its share of the whole dataset. Last column: largest deviation from the whole dataset.

| Set | Samples | airplane | automobile | bird | cat | deer | dog | frog | horse | ship | truck | max deviation (pp) |
|---|---|---|---|---|---|---|---|---|---|---|---|---|
| whole dataset | 60,000 | 6,000 (10.00%) | 6,000 (10.00%) | 6,000 (10.00%) | 6,000 (10.00%) | 6,000 (10.00%) | 6,000 (10.00%) | 6,000 (10.00%) | 6,000 (10.00%) | 6,000 (10.00%) | 6,000 (10.00%) | 0.000 |
| training split | 50,000 | 5,000 (10.00%) | 5,000 (10.00%) | 5,000 (10.00%) | 5,000 (10.00%) | 5,000 (10.00%) | 5,000 (10.00%) | 5,000 (10.00%) | 5,000 (10.00%) | 5,000 (10.00%) | 5,000 (10.00%) | 0.000 |
| test split | 10,000 | 1,000 (10.00%) | 1,000 (10.00%) | 1,000 (10.00%) | 1,000 (10.00%) | 1,000 (10.00%) | 1,000 (10.00%) | 1,000 (10.00%) | 1,000 (10.00%) | 1,000 (10.00%) | 1,000 (10.00%) | 0.000 |
| training set used | 10,000 | 1,000 (10.00%) | 1,000 (10.00%) | 1,000 (10.00%) | 1,000 (10.00%) | 1,000 (10.00%) | 1,000 (10.00%) | 1,000 (10.00%) | 1,000 (10.00%) | 1,000 (10.00%) | 1,000 (10.00%) | 0.000 |
| grid / CV subset | 10,000 | 1,000 (10.00%) | 1,000 (10.00%) | 1,000 (10.00%) | 1,000 (10.00%) | 1,000 (10.00%) | 1,000 (10.00%) | 1,000 (10.00%) | 1,000 (10.00%) | 1,000 (10.00%) | 1,000 (10.00%) | 0.000 |
| test set used | 10,000 | 1,000 (10.00%) | 1,000 (10.00%) | 1,000 (10.00%) | 1,000 (10.00%) | 1,000 (10.00%) | 1,000 (10.00%) | 1,000 (10.00%) | 1,000 (10.00%) | 1,000 (10.00%) | 1,000 (10.00%) | 0.000 |

## k-NN: k chosen by 5-fold cross-validation

Stratified 5-fold CV on 10,000 training samples (PCA features); the test set is not used. **Chosen k = 5.**

![](knn_cv.png)

| k | CV mean (%) | CV std | Test (%) |
|---|---|---|---|
| 1 | 31.61 | 0.74 | 31.21 |
| 3 | 32.34 | 0.77 | 32.10 |
| 5 ← | 32.96 | 0.53 | 33.27 |

## Support vectors

*free* = 0<α<C, exactly on the margin; *bounded* = α=C, inside the margin or misclassified on the training set (see `sv_<kernel>_images.png`).

### SVM rbf  (-s 0 -t 2 -c 10 -g 0.0174651)

9838 support vectors out of 10000 training images (98.4%).

| Class | train images | free SVs | bounded SVs | SVs (% of class) |
|---|---|---|---|---|
| airplane | 1000 | 967 | 4 | 97.1 |
| automobile | 1000 | 992 | 0 | 99.2 |
| bird | 1000 | 975 | 18 | 99.3 |
| cat | 1000 | 999 | 1 | 100.0 |
| deer | 1000 | 981 | 10 | 99.1 |
| dog | 1000 | 996 | 2 | 99.8 |
| frog | 1000 | 962 | 11 | 97.3 |
| horse | 1000 | 989 | 1 | 99.0 |
| ship | 1000 | 934 | 2 | 93.6 |
| truck | 1000 | 994 | 0 | 99.4 |

**One-vs-one counting (SVM rbf).** An image counts as a support vector if it is one in *any* of its 9 binary SVMs. Per binary SVM, on average 79.9% of the two classes' images are SVs (from 55.6% for frog–ship to 98.8% for cat–dog); each SV is an SV in 7.3 of the 9 binary SVMs on average. Hence 98.4% overall (`sv_rbf_pairs.png`).

### SVM poly  (-s 0 -t 1 -c 1 -g 0.00582168 -r 1 -d 3)

8987 support vectors out of 10000 training images (89.9%).

| Class | train images | free SVs | bounded SVs | SVs (% of class) |
|---|---|---|---|---|
| airplane | 1000 | 408 | 446 | 85.4 |
| automobile | 1000 | 569 | 282 | 85.1 |
| bird | 1000 | 262 | 714 | 97.6 |
| cat | 1000 | 435 | 534 | 96.9 |
| deer | 1000 | 247 | 727 | 97.4 |
| dog | 1000 | 417 | 516 | 93.3 |
| frog | 1000 | 312 | 588 | 90.0 |
| horse | 1000 | 428 | 441 | 86.9 |
| ship | 1000 | 434 | 356 | 79.0 |
| truck | 1000 | 571 | 300 | 87.1 |

**One-vs-one counting (SVM poly).** An image counts as a support vector if it is one in *any* of its 9 binary SVMs. Per binary SVM, on average 47.0% of the two classes' images are SVs (from 23.6% for frog–ship to 80.0% for cat–dog); each SV is an SV in 4.7 of the 9 binary SVMs on average. Hence 89.9% overall (`sv_poly_pairs.png`).

### SVM linear  (-s 0 -t 0 -c 0.01)

9333 support vectors out of 10000 training images (93.3%).

| Class | train images | free SVs | bounded SVs | SVs (% of class) |
|---|---|---|---|---|
| airplane | 1000 | 18 | 898 | 91.6 |
| automobile | 1000 | 22 | 865 | 88.7 |
| bird | 1000 | 4 | 987 | 99.1 |
| cat | 1000 | 4 | 993 | 99.7 |
| deer | 1000 | 3 | 988 | 99.1 |
| dog | 1000 | 20 | 948 | 96.8 |
| frog | 1000 | 19 | 887 | 90.6 |
| horse | 1000 | 16 | 917 | 93.3 |
| ship | 1000 | 19 | 842 | 86.1 |
| truck | 1000 | 39 | 844 | 88.3 |

**One-vs-one counting (SVM linear).** An image counts as a support vector if it is one in *any* of its 9 binary SVMs. Per binary SVM, on average 52.6% of the two classes' images are SVs (from 25.1% for frog–ship to 85.2% for cat–dog); each SV is an SV in 5.1 of the 9 binary SVMs on average. Hence 93.3% overall (`sv_linear_pairs.png`).

### SVM sigmoid  (-s 0 -t 3 -c 10 -g 0.000582168 -r 0)

9355 support vectors out of 10000 training images (93.5%).

| Class | train images | free SVs | bounded SVs | SVs (% of class) |
|---|---|---|---|---|
| airplane | 1000 | 18 | 880 | 89.8 |
| automobile | 1000 | 20 | 875 | 89.5 |
| bird | 1000 | 3 | 992 | 99.5 |
| cat | 1000 | 2 | 995 | 99.7 |
| deer | 1000 | 2 | 990 | 99.2 |
| dog | 1000 | 4 | 962 | 96.6 |
| frog | 1000 | 14 | 901 | 91.5 |
| horse | 1000 | 11 | 934 | 94.5 |
| ship | 1000 | 10 | 857 | 86.7 |
| truck | 1000 | 22 | 863 | 88.5 |

**One-vs-one counting (SVM sigmoid).** An image counts as a support vector if it is one in *any* of its 9 binary SVMs. Per binary SVM, on average 54.2% of the two classes' images are SVs (from 26.6% for frog–ship to 86.2% for cat–dog); each SV is an SV in 5.2 of the 9 binary SVMs on average. Hence 93.5% overall (`sv_sigmoid_pairs.png`).

## Most frequent confusions of SVM poly

* true **cat** → predicted **dog**: 193 times
* true **airplane** → predicted **ship**: 180 times
* true **cat** → predicted **frog**: 169 times
* true **dog** → predicted **cat**: 168 times
* true **automobile** → predicted **truck**: 163 times

## Figures

* `confusion_best_baseline.png`
* `confusion_best_svm.png`
* `confusion_gallery.png`
* `examples_correct.png`
* `examples_wrong.png`
* `knn_cv.png`
* `method_comparison.png`
* `pca_eigenimages.png`
* `pca_reconstruction.png`
* `pca_variance.png`
* `per_class_accuracy.png`
* `sv_linear_images.png`
* `sv_linear_pairs.png`
* `sv_linear_per_class.png`
* `sv_poly_images.png`
* `sv_poly_pairs.png`
* `sv_poly_per_class.png`
* `sv_rbf_images.png`
* `sv_rbf_pairs.png`
* `sv_rbf_per_class.png`
* `sv_sigmoid_images.png`
* `sv_sigmoid_pairs.png`
* `sv_sigmoid_per_class.png`
* `svm_linear_C.png`
* `svm_poly_degree.png`
* `svm_rbf_heatmap.png`
