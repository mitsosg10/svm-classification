# Results – cifar10

* Dataset 'cifar10': 50000 train, 10000 test, 3072 features, 10 classes (train samples/class: min 5000, max 5000)
* Final training set: 50000 samples, grid search: 10000 samples, parameters chosen by 5-fold stratified cross-validation, seed 0
* Features: PCA
* PCA: 3072 -> 99 dimensions, kept variance 90.03% (fit in 4.8s)
* gamma_0 = 0.005834
* Total run time: 42.0 min

## Final comparison (sorted by test accuracy)

| Method | Train acc (%) | Test acc (%) | Precision (%) | Recall (%) | F1 (%) | Training time (s) | Test time (s) | ms / test sample | #SV |
|---|---|---|---|---|---|---|---|---|---|
| SVM rbf | 99.76 | 55.70 | 55.94 | 55.70 | 55.71 | 229.03 | 33.04 | 3.304 | 47422 |
| SVM poly | 77.60 | 55.01 | 55.06 | 55.01 | 54.85 | 149.85 | 28.41 | 2.841 | 41488 |
| SVM linear | 41.68 | 41.29 | 41.07 | 41.29 | 41.00 | 167.89 | 31.55 | 3.155 | 45829 |
| 7-NN (PCA) | 61.46 | 39.84 | 45.84 | 39.84 | 39.37 | 0.00 | 4.72 | 0.472 |  |
| 9-NN (PCA) | 57.52 | 39.73 | 46.18 | 39.73 | 39.06 | 0.00 | 4.65 | 0.465 |  |
| 5-NN (PCA) | 67.78 | 39.50 | 44.87 | 39.50 | 39.13 | 0.00 | 4.56 | 0.456 |  |
| 15-NN (PCA) | 50.34 | 39.32 | 46.69 | 39.32 | 38.41 | 0.00 | 4.69 | 0.469 |  |
| 21-NN (PCA) | 46.56 | 38.95 | 47.29 | 38.95 | 37.93 | 0.00 | 4.75 | 0.475 |  |
| 3-NN (PCA) | 85.16 | 38.84 | 42.91 | 38.84 | 38.66 | 0.00 | 4.47 | 0.447 |  |
| 1-NN (PCA) | 100.00 | 38.58 | 41.90 | 38.58 | 38.51 | 0.00 | 2.49 | 0.249 |  |
| 51-NN (PCA) | 40.64 | 36.98 | 46.79 | 36.98 | 35.38 | 0.00 | 5.04 | 0.504 |  |
| SVM sigmoid | 38.30 | 36.88 | 36.65 | 36.88 | 36.40 | 164.92 | 32.29 | 3.229 | 45734 |
| 1-NN (raw) | 100.00 | 35.39 | 41.12 | 35.39 | 34.95 | 0.04 | 6.85 | 0.685 |  |
| Nearest Centroid (raw) | 26.32 | 27.73 | 28.66 | 27.73 | 25.39 | 0.18 | 0.02 | 0.002 |  |
| Nearest Centroid (PCA) | 26.28 | 27.66 | 28.59 | 27.66 | 25.32 | 0.01 | 0.00 | 0.000 |  |

Precision, recall and F1 are **macro averages** over the classes (every class weighs the same). With a balanced test set, macro recall equals accuracy.

## SVM grid search (all configurations)

| Kernel | C | γ/γ0 | degree | Train (%) | CV mean ± std (%) | Test (%) | Fit (s) | #SV | Converged |
|---|---|---|---|---|---|---|---|---|---|
| linear | 1e-05 |  |  | 24.59 | 24.26 ± 1.25 | 25.24 | 19.73 | 10000 | yes |
| linear | 0.0001 |  |  | 32.07 | 30.45 ± 1.08 | 32.42 | 18.75 | 9925 | yes |
| linear | 0.001 |  |  | 38.72 | 36.07 ± 1.34 | 38.04 | 20.70 | 9660 | yes |
| linear | 0.01 |  |  | 42.89 | 38.23 ± 1.44 | 39.47 | 17.95 | 9333 | yes |
| linear | 0.1 |  |  | 43.66 | 37.33 ± 1.49 | 39.06 | 24.55 | 9115 | yes |
| poly | 0.1 | 1 | 2 | 46.32 | 40.60 ± 1.54 | 43.10 | 13.68 | 9403 | yes |
| poly | 0.1 | 1 | 3 | 56.96 | 43.23 ± 1.99 | 46.12 | 12.15 | 9257 | yes |
| poly | 0.1 | 1 | 4 | 71.19 | 44.53 ± 1.70 | 47.24 | 12.69 | 9203 | yes |
| poly | 1 | 1 | 2 | 62.72 | 44.19 ± 1.09 | 46.88 | 10.10 | 8967 | yes |
| poly | 1 | 1 | 3 | 84.26 | 44.94 ± 1.17 | 47.37 | 12.14 | 8983 | yes |
| poly | 1 | 1 | 4 | 94.65 | 44.09 ± 0.69 | 46.43 | 14.44 | 9003 | yes |
| poly | 10 | 1 | 2 | 87.13 | 43.91 ± 1.07 | 45.55 | 16.65 | 8749 | yes |
| poly | 10 | 1 | 3 | 98.76 | 42.76 ± 0.61 | 44.47 | 12.68 | 8891 | yes |
| poly | 10 | 1 | 4 | 99.88 | 41.97 ± 1.08 | 44.06 | 16.35 | 8934 | yes |
| rbf | 0.1 | 0.1 |  | 32.40 | 30.76 ± 0.75 | 32.55 | 21.69 | 9919 | yes |
| rbf | 0.1 | 0.3 |  | 36.35 | 33.85 ± 0.68 | 36.26 | 19.92 | 9807 | yes |
| rbf | 0.1 | 1 |  | 41.40 | 36.94 ± 0.60 | 38.98 | 19.63 | 9737 | yes |
| rbf | 0.1 | 3 |  | 39.40 | 31.10 ± 1.88 | 33.38 | 23.43 | 9884 | yes |
| rbf | 0.1 | 10 |  | 43.73 | 12.54 ± 0.55 | 12.25 | 17.00 | 10000 | yes |
| rbf | 1 | 0.1 |  | 41.46 | 37.94 ± 1.42 | 40.68 | 18.66 | 9585 | yes |
| rbf | 1 | 0.3 |  | 48.68 | 41.82 ± 1.79 | 44.11 | 17.64 | 9373 | yes |
| rbf | 1 | 1 |  | 65.24 | 45.04 ± 1.84 | 47.40 | 16.79 | 9378 | yes |
| rbf | 1 | 3 |  | 90.31 | 44.98 ± 1.48 | 46.79 | 20.00 | 9714 | yes |
| rbf | 1 | 10 |  | 99.58 | 30.11 ± 1.63 | 31.08 | 19.09 | 9987 | yes |
| rbf | 10 | 0.1 |  | 51.99 | 42.59 ± 1.06 | 44.72 | 14.31 | 9135 | yes |
| rbf | 10 | 0.3 |  | 69.12 | 44.97 ± 1.28 | 47.67 | 15.21 | 8997 | yes |
| rbf | 10 | 1 |  | 96.16 | 45.04 ± 0.81 | 47.11 | 17.19 | 9406 | yes |
| rbf | 10 | 3 |  | 99.98 | 45.34 ± 1.54 | 46.58 | 19.95 | 9844 | yes |
| rbf | 10 | 10 |  | 100.00 | 32.04 ± 1.68 | 33.06 | 21.86 | 9992 | yes |
| rbf | 100 | 0.1 |  | 70.17 | 44.76 ± 0.95 | 46.57 | 15.69 | 8841 | yes |
| rbf | 100 | 0.3 |  | 95.43 | 44.14 ± 0.51 | 46.32 | 17.46 | 8983 | yes |
| rbf | 100 | 1 |  | 99.99 | 44.10 ± 0.77 | 45.83 | 17.19 | 9401 | yes |
| rbf | 100 | 3 |  | 100.00 | 45.25 ± 1.60 | 46.53 | 21.38 | 9843 | yes |
| rbf | 100 | 10 |  | 100.00 | 32.04 ± 1.68 | 33.06 | 23.42 | 9992 | yes |
| sigmoid | 0.01 | 0.03 |  | 24.49 | 24.31 ± 1.25 | 25.11 | 30.24 | 10000 | yes |
| sigmoid | 0.01 | 0.1 |  | 24.45 | 24.35 ± 1.31 | 25.08 | 24.84 | 10000 | yes |
| sigmoid | 0.01 | 1 |  | 28.15 | 26.69 ± 0.81 | 28.95 | 24.92 | 9999 | yes |
| sigmoid | 0.1 | 0.03 |  | 24.84 | 24.47 ± 1.29 | 25.58 | 21.34 | 10000 | yes |
| sigmoid | 0.1 | 0.1 |  | 29.77 | 28.10 ± 0.98 | 30.18 | 25.17 | 9965 | yes |
| sigmoid | 0.1 | 1 |  | 29.43 | 29.64 ± 0.87 | 30.06 | 18.21 | 9768 | yes |
| sigmoid | 1 | 0.03 |  | 34.00 | 32.44 ± 0.55 | 34.18 | 17.70 | 9870 | yes |
| sigmoid | 1 | 0.1 |  | 37.23 | 34.90 ± 1.03 | 37.01 | 16.71 | 9728 | yes |
| sigmoid | 1 | 1 |  | 23.33 | 22.66 ± 1.56 | 23.43 | 7.71 | 9299 | yes |
| sigmoid | 10 | 0.03 |  | 40.08 | 36.89 ± 1.07 | 39.07 | 15.69 | 9585 | yes |
| sigmoid | 10 | 0.1 |  | 41.25 | 37.53 ± 1.46 | 39.13 | 8.63 | 9365 | yes |
| sigmoid | 10 | 1 |  | 21.63 | 20.36 ± 0.80 | 22.02 | 7.30 | 8818 | yes |

## Per-class test accuracy (%)

| Class | SVM rbf | 1-NN (PCA) | 3-NN (PCA) | 5-NN (PCA) | 7-NN (PCA) | 9-NN (PCA) | 15-NN (PCA) | 21-NN (PCA) | 51-NN (PCA) | Nearest Centroid (PCA) |
|---|---|---|---|---|---|---|---|---|---|---|
| airplane | 60.60 | 50.80 | 51.70 | 53.10 | 53.50 | 53.90 | 54.00 | 53.30 | 52.60 | 53.90 |
| automobile | 66.60 | 31.20 | 30.10 | 28.40 | 28.60 | 27.40 | 24.20 | 23.60 | 19.00 | 18.60 |
| bird | 43.10 | 40.00 | 38.60 | 42.40 | 41.30 | 41.10 | 38.80 | 40.30 | 39.50 | 10.70 |
| cat | 39.60 | 23.60 | 21.70 | 18.50 | 18.00 | 16.70 | 15.10 | 13.90 | 10.10 | 5.60 |
| deer | 48.20 | 43.50 | 45.60 | 48.10 | 50.90 | 52.90 | 55.60 | 56.40 | 56.80 | 11.70 |
| dog | 48.60 | 29.70 | 29.00 | 27.90 | 26.90 | 25.30 | 25.50 | 23.20 | 21.50 | 28.60 |
| frog | 61.40 | 45.10 | 45.10 | 47.40 | 48.50 | 50.00 | 50.50 | 50.80 | 50.30 | 53.70 |
| horse | 58.00 | 36.10 | 35.40 | 33.80 | 32.60 | 31.20 | 29.60 | 28.80 | 24.10 | 16.30 |
| ship | 65.80 | 58.00 | 63.20 | 66.80 | 68.50 | 69.90 | 71.80 | 70.80 | 70.30 | 36.80 |
| truck | 65.10 | 27.80 | 28.00 | 28.60 | 29.60 | 28.90 | 28.10 | 28.40 | 25.60 | 40.70 |

## Per-class precision / recall / F1 – SVM rbf

| Class | Precision (%) | Recall (%) | F1 (%) | Support |
|---|---|---|---|---|
| airplane | 66.30 | 60.60 | 63.32 | 1000 |
| automobile | 65.04 | 66.60 | 65.81 | 1000 |
| bird | 48.21 | 43.10 | 45.51 | 1000 |
| cat | 36.46 | 39.60 | 37.97 | 1000 |
| deer | 51.28 | 48.20 | 49.69 | 1000 |
| dog | 49.14 | 48.60 | 48.87 | 1000 |
| frog | 58.64 | 61.40 | 59.99 | 1000 |
| horse | 63.81 | 58.00 | 60.76 | 1000 |
| ship | 66.67 | 65.80 | 66.23 | 1000 |
| truck | 53.80 | 65.10 | 58.91 | 1000 |

## 2D accuracies (first 2 PCs only – for intuition, not comparable with the table above)

| Method | Test acc (%) |
|---|---|
| Nearest Centroid | 21.19 |
| 1-NN | 14.34 |
| 5-NN | 16.24 |
| SVM linear | 21.22 |
| SVM rbf | 21.26 |
| SVM poly | 21.06 |

## k-NN: k chosen by 5-fold cross-validation

Stratified 5-fold CV on 50,000 training samples (PCA features); the test set is not used. **Chosen k = 7.**

![](knn_cv.png)

| k | CV mean (%) | CV std | Test (%) |
|---|---|---|---|
| 1 | 37.41 | 0.29 | 38.58 |
| 3 | 38.04 | 0.16 | 38.84 |
| 5 | 38.77 | 0.32 | 39.50 |
| 7 ← | 38.85 | 0.40 | 39.84 |
| 9 | 38.72 | 0.24 | 39.73 |
| 15 | 38.00 | 0.35 | 39.32 |
| 21 | 37.29 | 0.55 | 38.95 |
| 51 | 35.55 | 0.50 | 36.98 |

## Support vectors

*free* = 0<α<C, exactly on the margin; *bounded* = α=C, inside the margin or misclassified on the training set (see `sv_<kernel>_images.png`).

### SVM rbf  (-s 0 -t 2 -c 10 -g 0.0175007)

47422 support vectors out of 50000 training images (94.8%).

| Class | train images | free SVs | bounded SVs | SVs (% of class) |
|---|---|---|---|---|
| airplane | 5000 | 4460 | 72 | 90.6 |
| automobile | 5000 | 4779 | 0 | 95.6 |
| bird | 5000 | 4585 | 281 | 97.3 |
| cat | 5000 | 4929 | 65 | 99.9 |
| deer | 5000 | 4579 | 230 | 96.2 |
| dog | 5000 | 4860 | 59 | 98.4 |
| frog | 5000 | 4515 | 132 | 92.9 |
| horse | 5000 | 4659 | 27 | 93.7 |
| ship | 5000 | 4251 | 44 | 85.9 |
| truck | 5000 | 4894 | 1 | 97.9 |

**One-vs-one counting (SVM rbf).** An image counts as a support vector if it is one in *any* of its 9 binary SVMs. Per binary SVM, on average 65.2% of the two classes' images are SVs (from 39.0% for frog–ship to 95.3% for cat–dog); each SV is an SV in 6.2 of the 9 binary SVMs on average. Hence 94.8% overall (`sv_rbf_pairs.png`).

### SVM poly  (-s 0 -t 1 -c 1 -g 0.00583357 -r 1 -d 3)

41488 support vectors out of 50000 training images (83.0%).

| Class | train images | free SVs | bounded SVs | SVs (% of class) |
|---|---|---|---|---|
| airplane | 5000 | 1178 | 2647 | 76.5 |
| automobile | 5000 | 1723 | 1979 | 74.0 |
| bird | 5000 | 775 | 3926 | 94.0 |
| cat | 5000 | 1448 | 3271 | 94.4 |
| deer | 5000 | 666 | 3990 | 93.1 |
| dog | 5000 | 1381 | 3103 | 89.7 |
| frog | 5000 | 942 | 3205 | 82.9 |
| horse | 5000 | 1391 | 2441 | 76.6 |
| ship | 5000 | 1189 | 2295 | 69.7 |
| truck | 5000 | 1781 | 2157 | 78.8 |

**One-vs-one counting (SVM poly).** An image counts as a support vector if it is one in *any* of its 9 binary SVMs. Per binary SVM, on average 37.2% of the two classes' images are SVs (from 17.4% for frog–ship to 75.9% for cat–dog); each SV is an SV in 4.0 of the 9 binary SVMs on average. Hence 83.0% overall (`sv_poly_pairs.png`).

### SVM linear  (-s 0 -t 0 -c 0.01)

45829 support vectors out of 50000 training images (91.7%).

| Class | train images | free SVs | bounded SVs | SVs (% of class) |
|---|---|---|---|---|
| airplane | 5000 | 26 | 4494 | 90.4 |
| automobile | 5000 | 34 | 4299 | 86.7 |
| bird | 5000 | 8 | 4931 | 98.8 |
| cat | 5000 | 6 | 4948 | 99.1 |
| deer | 5000 | 8 | 4902 | 98.2 |
| dog | 5000 | 23 | 4786 | 96.2 |
| frog | 5000 | 24 | 4333 | 87.1 |
| horse | 5000 | 29 | 4414 | 88.9 |
| ship | 5000 | 24 | 4181 | 84.1 |
| truck | 5000 | 43 | 4316 | 87.2 |

**One-vs-one counting (SVM linear).** An image counts as a support vector if it is one in *any* of its 9 binary SVMs. Per binary SVM, on average 49.1% of the two classes' images are SVs (from 21.6% for frog–ship to 85.1% for cat–dog); each SV is an SV in 4.8 of the 9 binary SVMs on average. Hence 91.7% overall (`sv_linear_pairs.png`).

### SVM sigmoid  (-s 0 -t 3 -c 10 -g 0.000583357 -r 0)

45734 support vectors out of 50000 training images (91.5%).

| Class | train images | free SVs | bounded SVs | SVs (% of class) |
|---|---|---|---|---|
| airplane | 5000 | 25 | 4525 | 91.0 |
| automobile | 5000 | 37 | 4175 | 84.2 |
| bird | 5000 | 7 | 4929 | 98.7 |
| cat | 5000 | 9 | 4947 | 99.1 |
| deer | 5000 | 6 | 4917 | 98.5 |
| dog | 5000 | 7 | 4819 | 96.5 |
| frog | 5000 | 22 | 4380 | 88.0 |
| horse | 5000 | 27 | 4435 | 89.2 |
| ship | 5000 | 38 | 4057 | 81.9 |
| truck | 5000 | 31 | 4341 | 87.4 |

**One-vs-one counting (SVM sigmoid).** An image counts as a support vector if it is one in *any* of its 9 binary SVMs. Per binary SVM, on average 47.5% of the two classes' images are SVs (from 21.8% for frog–ship to 83.0% for cat–dog); each SV is an SV in 4.7 of the 9 binary SVMs on average. Hence 91.5% overall (`sv_sigmoid_pairs.png`).

## Most frequent confusions of SVM rbf

* true **dog** → predicted **cat**: 214 times
* true **cat** → predicted **dog**: 193 times
* true **automobile** → predicted **truck**: 152 times
* true **truck** → predicted **automobile**: 136 times
* true **deer** → predicted **bird**: 128 times

## Figures

* `confusion_best_baseline.png`
* `confusion_best_svm.png`
* `confusion_gallery.png`
* `decision_regions_2d.png`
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
