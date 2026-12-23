# Results – covtype.scale01

* Dataset 'covtype.scale01': 406708 train, 174304 test, 54 features, 7 classes (train samples/class: min 1923, max 198310)
* Final training set: 4900 samples, grid search: 4900 samples, parameters chosen by 5-fold stratified cross-validation, seed 0
* Features: PCA
* PCA: 54 -> 19 dimensions, kept variance 90.15% (fit in 0.0s)
* gamma_0 = 0.6168
* Total run time: 2.3 min

## Final comparison (sorted by test accuracy)

| Method | Train acc (%) | Test acc (%) | Precision (%) | Recall (%) | F1 (%) | Training time (s) | Test time (s) | ms / test sample | #SV |
|---|---|---|---|---|---|---|---|---|---|
| SVM rbf | 84.57 | 75.52 | 58.62 | 51.19 | 53.56 | 0.69 | 0.12 | 0.059 | 2928 |
| SVM poly | 79.78 | 75.05 | 64.53 | 51.74 | 55.12 | 0.68 | 0.11 | 0.054 | 2872 |
| 1-NN (raw) | 100.00 | 74.33 | 59.47 | 57.74 | 58.56 | 0.00 | 0.05 | 0.024 |  |
| 1-NN (PCA) | 100.00 | 72.33 | 58.87 | 57.64 | 58.11 | 0.00 | 0.05 | 0.026 |  |
| 3-NN (PCA) | 86.78 | 72.33 | 59.38 | 52.39 | 55.26 | 0.00 | 0.14 | 0.067 |  |
| 9-NN (PCA) | 76.80 | 71.52 | 58.41 | 47.59 | 50.30 | 0.00 | 0.15 | 0.074 |  |
| 5-NN (PCA) | 81.61 | 71.00 | 55.23 | 49.82 | 51.69 | 0.00 | 0.15 | 0.074 |  |
| 7-NN (PCA) | 78.35 | 70.67 | 57.95 | 48.59 | 51.17 | 0.00 | 0.14 | 0.069 |  |
| 21-NN (PCA) | 71.20 | 69.52 | 45.47 | 40.35 | 40.52 | 0.00 | 0.18 | 0.085 |  |
| 15-NN (PCA) | 72.92 | 69.43 | 55.53 | 44.02 | 45.86 | 0.00 | 0.15 | 0.073 |  |
| 51-NN (PCA) | 66.76 | 66.86 | 45.40 | 39.15 | 38.77 | 0.00 | 0.16 | 0.078 |  |
| SVM linear | 63.08 | 64.86 | 27.28 | 30.94 | 28.59 | 0.34 | 0.13 | 0.061 | 3759 |
| SVM sigmoid | 62.71 | 64.48 | 35.71 | 36.51 | 35.20 | 0.48 | 0.14 | 0.065 | 3629 |
| Nearest Centroid (raw) | 37.98 | 40.10 | 34.84 | 51.83 | 28.36 | 0.00 | 0.00 | 0.000 |  |
| Nearest Centroid (PCA) | 37.16 | 39.52 | 27.93 | 51.26 | 26.73 | 0.00 | 0.00 | 0.000 |  |

Precision, recall and F1 are **macro averages** over the classes (every class weighs the same). With a balanced test set, macro recall equals accuracy.

## SVM grid search (all configurations)

| Kernel | C | γ/γ0 | degree | Train (%) | CV mean ± std (%) | Test (%) | Fit (s) | #SV | Converged |
|---|---|---|---|---|---|---|---|---|---|
| linear | 1e-05 |  |  | 48.76 | 48.76 ± 0.05 | 48.76 | 0.55 | 4428 | yes |
| linear | 0.0001 |  |  | 48.76 | 48.76 ± 0.05 | 48.76 | 0.56 | 4429 | yes |
| linear | 0.001 |  |  | 48.76 | 48.76 ± 0.05 | 48.76 | 0.59 | 4440 | yes |
| linear | 0.01 |  |  | 61.08 | 60.18 ± 0.91 | 63.05 | 0.58 | 4307 | yes |
| linear | 0.1 |  |  | 63.08 | 62.65 ± 1.14 | 64.86 | 0.51 | 3769 | yes |
| poly | 0.1 | 1 | 2 | 63.88 | 63.27 ± 1.55 | 65.67 | 0.47 | 3725 | yes |
| poly | 0.1 | 1 | 3 | 65.08 | 64.35 ± 1.32 | 66.86 | 0.51 | 3605 | yes |
| poly | 0.1 | 1 | 4 | 68.59 | 66.35 ± 1.73 | 68.38 | 0.47 | 3529 | yes |
| poly | 1 | 1 | 2 | 69.76 | 67.67 ± 1.79 | 69.14 | 0.52 | 3481 | yes |
| poly | 1 | 1 | 3 | 73.47 | 70.80 ± 1.51 | 71.43 | 0.49 | 3335 | yes |
| poly | 1 | 1 | 4 | 75.73 | 72.27 ± 1.55 | 72.81 | 0.53 | 3195 | yes |
| poly | 10 | 1 | 2 | 73.49 | 71.73 ± 1.46 | 72.76 | 0.62 | 3121 | yes |
| poly | 10 | 1 | 3 | 77.88 | 73.27 ± 0.67 | 74.71 | 0.66 | 2990 | yes |
| poly | 10 | 1 | 4 | 79.82 | 73.73 ± 0.55 | 75.10 | 0.93 | 2874 | yes |
| rbf | 1 | 1 |  | 67.08 | 65.49 ± 1.10 | 68.00 | 0.53 | 3564 | yes |
| rbf | 1 | 3 |  | 69.47 | 66.55 ± 0.87 | 68.76 | 0.60 | 3573 | yes |
| rbf | 1 | 10 |  | 74.14 | 68.51 ± 1.61 | 70.86 | 0.73 | 3658 | yes |
| rbf | 1 | 30 |  | 81.43 | 70.65 ± 1.88 | 73.19 | 1.16 | 3867 | yes |
| rbf | 1 | 100 |  | 89.86 | 70.92 ± 1.65 | 72.81 | 1.95 | 4339 | yes |
| rbf | 10 | 1 |  | 74.88 | 71.61 ± 1.64 | 72.71 | 0.56 | 3282 | yes |
| rbf | 10 | 3 |  | 78.27 | 72.33 ± 1.82 | 74.29 | 0.62 | 3258 | yes |
| rbf | 10 | 10 |  | 85.02 | 73.82 ± 1.66 | 75.33 | 0.80 | 3310 | yes |
| rbf | 10 | 30 |  | 92.55 | 73.76 ± 1.37 | 74.71 | 1.12 | 3566 | yes |
| rbf | 10 | 100 |  | 98.84 | 70.86 ± 1.46 | 71.57 | 2.10 | 4251 | yes |
| rbf | 100 | 1 |  | 79.78 | 73.61 ± 0.26 | 75.33 | 0.74 | 2945 | yes |
| rbf | 100 | 3 |  | 84.59 | 74.04 ± 1.97 | 75.52 | 0.88 | 2928 | yes |
| rbf | 100 | 10 |  | 92.67 | 73.76 ± 1.36 | 74.57 | 1.29 | 3028 | yes |
| rbf | 100 | 30 |  | 98.16 | 71.33 ± 0.36 | 73.14 | 1.48 | 3388 | yes |
| rbf | 100 | 100 |  | 99.98 | 70.24 ± 1.43 | 71.48 | 2.04 | 4211 | yes |
| rbf | 1000 | 1 |  | 84.33 | 73.69 ± 1.52 | 75.14 | 1.60 | 2727 | yes |
| rbf | 1000 | 3 |  | 90.57 | 73.06 ± 1.41 | 74.57 | 2.20 | 2683 | yes |
| rbf | 1000 | 10 |  | 96.94 | 71.76 ± 0.46 | 73.14 | 3.36 | 2858 | yes |
| rbf | 1000 | 30 |  | 99.80 | 70.18 ± 0.52 | 72.10 | 2.18 | 3301 | yes |
| rbf | 1000 | 100 |  | 100.00 | 70.18 ± 1.56 | 71.52 | 1.91 | 4210 | yes |
| rbf | 10000 | 1 |  | 89.22 | 72.73 ± 2.06 | 74.48 | 8.92 | 2558 | yes |
| rbf | 10000 | 3 |  | 95.12 | 71.45 ± 1.01 | 72.95 | 14.14 | 2532 | yes |
| rbf | 10000 | 10 |  | 99.16 | 70.10 ± 0.88 | 72.24 | 12.69 | 2746 | yes |
| rbf | 10000 | 30 |  | 100.00 | 70.33 ± 0.39 | 71.95 | 2.61 | 3293 | yes |
| rbf | 10000 | 100 |  | 100.00 | 70.18 ± 1.56 | 71.52 | 1.95 | 4210 | yes |
| sigmoid | 0.01 | 0.03 |  | 48.76 | 48.76 ± 0.05 | 48.76 | 0.64 | 4431 | yes |
| sigmoid | 0.01 | 0.1 |  | 48.76 | 48.76 ± 0.05 | 48.76 | 0.63 | 4439 | yes |
| sigmoid | 0.01 | 1 |  | 54.33 | 50.35 ± 0.65 | 55.95 | 0.72 | 4450 | yes |
| sigmoid | 0.1 | 0.03 |  | 48.76 | 48.76 ± 0.05 | 48.76 | 0.67 | 4443 | yes |
| sigmoid | 0.1 | 0.1 |  | 59.12 | 55.67 ± 1.52 | 60.81 | 0.63 | 4434 | yes |
| sigmoid | 0.1 | 1 |  | 59.00 | 58.37 ± 1.49 | 60.29 | 0.80 | 3727 | yes |
| sigmoid | 1 | 0.03 |  | 61.35 | 61.57 ± 1.25 | 63.43 | 0.61 | 4104 | yes |
| sigmoid | 1 | 0.1 |  | 62.39 | 61.98 ± 1.17 | 64.48 | 0.58 | 3838 | yes |
| sigmoid | 1 | 1 |  | 53.96 | 54.02 ± 1.54 | 54.05 | 0.57 | 2840 | yes |
| sigmoid | 10 | 0.03 |  | 62.80 | 62.55 ± 1.54 | 64.33 | 0.55 | 3715 | yes |
| sigmoid | 10 | 0.1 |  | 62.71 | 62.69 ± 2.07 | 64.48 | 0.66 | 3622 | yes |
| sigmoid | 10 | 1 |  | 54.33 | 53.55 ± 0.82 | 54.71 | 0.48 | 2590 | yes |

## Per-class test accuracy (%)

| Class | SVM rbf | 1-NN (PCA) | 3-NN (PCA) | 5-NN (PCA) | 7-NN (PCA) | 9-NN (PCA) | 15-NN (PCA) | 21-NN (PCA) | 51-NN (PCA) | Nearest Centroid (PCA) |
|---|---|---|---|---|---|---|---|---|---|---|
| Spruce/Fir | 75.85 | 74.02 | 73.24 | 71.15 | 69.84 | 70.89 | 66.84 | 65.01 | 58.62 | 35.90 |
| Lodgepole Pine | 81.45 | 75.98 | 78.03 | 77.54 | 77.05 | 77.83 | 76.76 | 79.39 | 78.71 | 42.68 |
| Ponderosa Pine | 79.84 | 68.99 | 68.99 | 70.54 | 79.84 | 83.72 | 88.37 | 88.37 | 89.15 | 0.00 |
| Cottonwood/Willow | 20.00 | 50.00 | 40.00 | 40.00 | 30.00 | 20.00 | 10.00 | 0.00 | 0.00 | 80.00 |
| Aspen | 11.76 | 35.29 | 20.59 | 11.76 | 8.82 | 8.82 | 2.94 | 0.00 | 0.00 | 82.35 |
| Douglas-fir | 38.10 | 49.21 | 41.27 | 41.27 | 38.10 | 38.10 | 25.40 | 15.87 | 11.11 | 47.62 |
| Krummholz | 51.35 | 50.00 | 44.59 | 36.49 | 36.49 | 33.78 | 37.84 | 33.78 | 36.49 | 70.27 |

## Per-class precision / recall / F1 – SVM rbf

| Class | Precision (%) | Recall (%) | F1 (%) | Support |
|---|---|---|---|---|
| Spruce/Fir | 75.45 | 75.85 | 75.65 | 766 |
| Lodgepole Pine | 79.20 | 81.45 | 80.31 | 1024 |
| Ponderosa Pine | 70.07 | 79.84 | 74.64 | 129 |
| Cottonwood/Willow | 50.00 | 20.00 | 28.57 | 10 |
| Aspen | 19.05 | 11.76 | 14.55 | 34 |
| Douglas-fir | 51.06 | 38.10 | 43.64 | 63 |
| Krummholz | 65.52 | 51.35 | 57.58 | 74 |

## 2D accuracies (first 2 PCs only – for intuition, not comparable with the table above)

| Method | Test acc (%) |
|---|---|
| Nearest Centroid | 26.95 |
| 1-NN | 54.52 |
| 5-NN | 59.24 |
| SVM linear | 51.90 |
| SVM rbf | 60.05 |
| SVM poly | 59.95 |

## Class balance of the samples used

All subsets are drawn *stratified* (separately inside every class), so each class keeps its share of the whole dataset. Last column: largest deviation from the whole dataset.

| Set | Samples | Spruce/Fir | Lodgepole Pine | Ponderosa Pine | Cottonwood/Willow | Aspen | Douglas-fir | Krummholz | max deviation (pp) |
|---|---|---|---|---|---|---|---|---|---|
| whole dataset | 581,012 | 211,840 (36.46%) | 283,301 (48.76%) | 35,754 (6.15%) | 2,747 (0.47%) | 9,493 (1.63%) | 17,367 (2.99%) | 20,510 (3.53%) | 0.000 |
| training split | 406,708 | 148,288 (36.46%) | 198,310 (48.76%) | 25,028 (6.15%) | 1,923 (0.47%) | 6,645 (1.63%) | 12,157 (2.99%) | 14,357 (3.53%) | 0.000 |
| test split | 174,304 | 63,552 (36.46%) | 84,991 (48.76%) | 10,726 (6.15%) | 824 (0.47%) | 2,848 (1.63%) | 5,210 (2.99%) | 6,153 (3.53%) | 0.000 |
| training set used | 4,900 | 1,787 (36.47%) | 2,389 (48.76%) | 302 (6.16%) | 23 (0.47%) | 80 (1.63%) | 146 (2.98%) | 173 (3.53%) | 0.010 |
| grid / CV subset | 4,900 | 1,787 (36.47%) | 2,389 (48.76%) | 302 (6.16%) | 23 (0.47%) | 80 (1.63%) | 146 (2.98%) | 173 (3.53%) | 0.010 |
| test set used | 2,100 | 766 (36.48%) | 1,024 (48.76%) | 129 (6.14%) | 10 (0.48%) | 34 (1.62%) | 63 (3.00%) | 74 (3.52%) | 0.016 |

## k-NN: k chosen by 5-fold cross-validation

Stratified 5-fold CV on 4,900 training samples (PCA features); the test set is not used. **Chosen k = 1.**

![](knn_cv.png)

| k | CV mean (%) | CV std | Test (%) |
|---|---|---|---|
| 1 ← | 70.14 | 1.42 | 72.33 |
| 3 | 69.16 | 0.97 | 72.33 |
| 5 | 68.88 | 1.51 | 71.00 |
| 7 | 68.78 | 1.68 | 70.67 |
| 9 | 67.90 | 1.74 | 71.52 |
| 15 | 67.20 | 2.17 | 69.43 |
| 21 | 66.29 | 1.98 | 69.52 |
| 51 | 64.96 | 1.44 | 66.86 |

## Characteristic correct and wrong classifications – SVM rbf

![](examples_nonimage.png)

Distances are in standardised feature space. Wrong predictions are often samples that lie closer to the mean of the predicted class than to their own, or far from every class mean (atypical samples).

| | test # | true | predicted | dist. to true mean | dist. to predicted mean | Elevation | Aspect | Slope | HDist_Hydrology | VDist_Hydrology | HDist_Roadways | Hillshade_9am | Hillshade_Noon |
|---|---|---|---|---|---|---|---|---|---|---|---|---|---|
| correct | 590 | Lodgepole Pine | Lodgepole Pine | 4.44 | 4.44 | 0.544 | 0.544 | 0.0909 | 0.068 | 0.233 | 0.197 | 0.862 | 0.965 |
| correct | 1096 | Lodgepole Pine | Lodgepole Pine | 7.89 | 7.89 | 0.475 | 0.592 | 0.333 | 0.0301 | 0.245 | 0.459 | 0.768 | 1 |
| correct | 1793 | Lodgepole Pine | Lodgepole Pine | 5.13 | 5.13 | 0.517 | 0.325 | 0.0303 | 0.349 | 0.324 | 0.516 | 0.878 | 0.933 |
| correct | 1360 | Lodgepole Pine | Lodgepole Pine | 7.16 | 7.16 | 0.421 | 0.117 | 0.197 | 0.258 | 0.264 | 0.0568 | 0.874 | 0.835 |
| wrong | 32 | Spruce/Fir | Lodgepole Pine | 5.51 | 5.06 | 0.452 | 0.0889 | 0.0455 | 0.0909 | 0.244 | 0.242 | 0.862 | 0.913 |
| wrong | 1662 | Spruce/Fir | Lodgepole Pine | 4.33 | 4.35 | 0.645 | 0.647 | 0.0303 | 0.251 | 0.272 | 0.213 | 0.846 | 0.949 |
| wrong | 352 | Spruce/Fir | Lodgepole Pine | 3.30 | 3.31 | 0.638 | 0.436 | 0.0758 | 0.144 | 0.224 | 0.554 | 0.89 | 0.949 |
| wrong | 1299 | Lodgepole Pine | Spruce/Fir | 4.74 | 4.73 | 0.536 | 0.889 | 0.0606 | 0 | 0.224 | 0.415 | 0.823 | 0.929 |

## Support vectors

*free* = 0<α<C, exactly on the margin; *bounded* = α=C, inside the margin or misclassified on the training set (see `sv_<kernel>_images.png`).

### SVM rbf  (-s 0 -t 2 -c 100 -g 1.85029)

2928 support vectors out of 4900 training images (59.8%).

| Class | train images | free SVs | bounded SVs | SVs (% of class) |
|---|---|---|---|---|
| Spruce/Fir | 1787 | 404 | 728 | 63.3 |
| Lodgepole Pine | 2389 | 479 | 755 | 51.7 |
| Ponderosa Pine | 302 | 99 | 104 | 67.2 |
| Cottonwood/Willow | 23 | 6 | 14 | 87.0 |
| Aspen | 80 | 11 | 67 | 97.5 |
| Douglas-fir | 146 | 30 | 105 | 92.5 |
| Krummholz | 173 | 74 | 52 | 72.8 |

**One-vs-one counting (SVM rbf).** An image counts as a support vector if it is one in *any* of its 6 binary SVMs. Per binary SVM, on average 19.5% of the two classes' images are SVs (from 0.8% for Lodgepole Pine–Cottonwood/Willow to 50.9% for Ponderosa Pine–Douglas-fir); each SV is an SV in 1.6 of the 6 binary SVMs on average. Hence 59.8% overall (`sv_rbf_pairs.png`).

### SVM poly  (-s 0 -t 1 -c 10 -g 0.616762 -r 1 -d 4)

2872 support vectors out of 4900 training images (58.6%).

| Class | train images | free SVs | bounded SVs | SVs (% of class) |
|---|---|---|---|---|
| Spruce/Fir | 1787 | 217 | 893 | 62.1 |
| Lodgepole Pine | 2389 | 278 | 931 | 50.6 |
| Ponderosa Pine | 302 | 57 | 134 | 63.2 |
| Cottonwood/Willow | 23 | 3 | 18 | 91.3 |
| Aspen | 80 | 1 | 79 | 100.0 |
| Douglas-fir | 146 | 14 | 126 | 95.9 |
| Krummholz | 173 | 29 | 92 | 69.9 |

**One-vs-one counting (SVM poly).** An image counts as a support vector if it is one in *any* of its 6 binary SVMs. Per binary SVM, on average 13.1% of the two classes' images are SVs (from 0.7% for Lodgepole Pine–Cottonwood/Willow to 52.5% for Ponderosa Pine–Douglas-fir); each SV is an SV in 1.3 of the 6 binary SVMs on average. Hence 58.6% overall (`sv_poly_pairs.png`).

### SVM sigmoid  (-s 0 -t 3 -c 10 -g 0.0616762 -r 0)

3629 support vectors out of 4900 training images (74.1%).

| Class | train images | free SVs | bounded SVs | SVs (% of class) |
|---|---|---|---|---|
| Spruce/Fir | 1787 | 9 | 1437 | 80.9 |
| Lodgepole Pine | 2389 | 35 | 1531 | 65.6 |
| Ponderosa Pine | 302 | 8 | 187 | 64.6 |
| Cottonwood/Willow | 23 | 0 | 23 | 100.0 |
| Aspen | 80 | 0 | 80 | 100.0 |
| Douglas-fir | 146 | 0 | 146 | 100.0 |
| Krummholz | 173 | 1 | 172 | 100.0 |

**One-vs-one counting (SVM sigmoid).** An image counts as a support vector if it is one in *any* of its 6 binary SVMs. Per binary SVM, on average 18.1% of the two classes' images are SVs (from 0.4% for Spruce/Fir–Cottonwood/Willow to 65.1% for Spruce/Fir–Lodgepole Pine); each SV is an SV in 1.4 of the 6 binary SVMs on average. Hence 74.1% overall (`sv_sigmoid_pairs.png`).

### SVM linear  (-s 0 -t 0 -c 0.1)

3759 support vectors out of 4900 training images (76.7%).

| Class | train images | free SVs | bounded SVs | SVs (% of class) |
|---|---|---|---|---|
| Spruce/Fir | 1787 | 10 | 1486 | 83.7 |
| Lodgepole Pine | 2389 | 33 | 1583 | 67.6 |
| Ponderosa Pine | 302 | 12 | 213 | 74.5 |
| Cottonwood/Willow | 23 | 0 | 23 | 100.0 |
| Aspen | 80 | 0 | 80 | 100.0 |
| Douglas-fir | 146 | 0 | 146 | 100.0 |
| Krummholz | 173 | 0 | 173 | 100.0 |

**One-vs-one counting (SVM linear).** An image counts as a support vector if it is one in *any* of its 6 binary SVMs. Per binary SVM, on average 24.4% of the two classes' images are SVs (from 1.9% for Spruce/Fir–Cottonwood/Willow to 69.3% for Spruce/Fir–Lodgepole Pine); each SV is an SV in 1.6 of the 6 binary SVMs on average. Hence 76.7% overall (`sv_linear_pairs.png`).

## Most frequent confusions of SVM rbf

* true **Spruce/Fir** → predicted **Lodgepole Pine**: 164 times
* true **Lodgepole Pine** → predicted **Spruce/Fir**: 153 times
* true **Krummholz** → predicted **Spruce/Fir**: 33 times
* true **Aspen** → predicted **Lodgepole Pine**: 26 times
* true **Douglas-fir** → predicted **Ponderosa Pine**: 19 times

## Figures

* `confusion_best_baseline.png`
* `confusion_best_svm.png`
* `decision_regions_2d.png`
* `examples_nonimage.png`
* `knn_cv.png`
* `method_comparison.png`
* `pca_variance.png`
* `per_class_accuracy.png`
* `sv_linear_pairs.png`
* `sv_linear_per_class.png`
* `sv_poly_pairs.png`
* `sv_poly_per_class.png`
* `sv_rbf_pairs.png`
* `sv_rbf_per_class.png`
* `sv_sigmoid_pairs.png`
* `sv_sigmoid_per_class.png`
* `svm_linear_C.png`
* `svm_poly_degree.png`
* `svm_rbf_heatmap.png`
