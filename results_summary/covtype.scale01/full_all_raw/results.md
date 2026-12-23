# Results – covtype.scale01

* Dataset 'covtype.scale01': 406708 train, 174304 test, 54 features, 7 classes (train samples/class: min 1923, max 198310)
* Final training set: 1000000 samples, grid search: 50000 samples, parameters chosen by 5-fold stratified cross-validation, seed 0
* Features: raw (no PCA)
* gamma_0 = 0.2434
* Total run time: 584.9 min

## Final comparison (sorted by test accuracy)

| Method | Train acc (%) | Test acc (%) | Precision (%) | Recall (%) | F1 (%) | Training time (s) | Test time (s) | ms / test sample | #SV |
|---|---|---|---|---|---|---|---|---|---|
| SVM rbf | 95.92 | 94.12 | 92.00 | 90.07 | 91.00 | 3417.68 | 429.66 | 2.465 | 107057 |
| 1-NN (raw) | 100.00 | 94.04 | 90.05 | 89.52 | 89.78 | 0.01 | 372.65 | 2.138 |  |
| 3-NN (raw) | 96.90 | 93.89 | 90.20 | 88.81 | 89.48 | 0.01 | 667.62 | 3.830 |  |
| 5-NN (raw) | 95.92 | 93.42 | 89.68 | 87.64 | 88.60 | 0.01 | 631.97 | 3.626 |  |
| 7-NN (raw) | 94.80 | 92.94 | 89.45 | 86.69 | 87.97 | 0.01 | 627.28 | 3.599 |  |
| 9-NN (raw) | 94.24 | 92.53 | 88.95 | 85.73 | 87.22 | 0.01 | 627.53 | 3.600 |  |
| 15-NN (raw) | 92.54 | 91.40 | 87.55 | 83.61 | 85.40 | 0.01 | 628.93 | 3.608 |  |
| 21-NN (raw) | 91.58 | 90.48 | 86.42 | 81.78 | 83.85 | 0.01 | 632.86 | 3.631 |  |
| 51-NN (raw) | 87.82 | 87.43 | 83.13 | 75.45 | 78.59 | 0.01 | 644.52 | 3.698 |  |
| SVM poly | 81.00 | 81.32 | 81.34 | 69.74 | 73.39 | 2745.11 | 641.30 | 3.679 | 189845 |
| SVM linear | 72.28 | 72.33 | 62.35 | 45.81 | 46.46 | 1899.48 | 835.51 | 4.793 | 256601 |
| SVM sigmoid | 72.22 | 72.14 | 57.86 | 45.40 | 45.65 | 2268.89 | 911.96 | 5.232 | 257045 |
| Nearest Centroid (raw) | 39.80 | 38.91 | 37.56 | 53.01 | 27.78 | 0.05 | 0.02 | 0.000 |  |

Precision, recall and F1 are **macro averages** over the classes (every class weighs the same). With a balanced test set, macro recall equals accuracy.

## SVM grid search (all configurations)

| Kernel | C | γ/γ0 | degree | Train (%) | CV mean ± std (%) | Test (%) | Fit (s) | #SV | Converged |
|---|---|---|---|---|---|---|---|---|---|
| linear | 1e-05 |  |  | 48.76 | 48.76 ± 0.00 | 48.76 | 181.06 | 45394 | yes |
| linear | 0.0001 |  |  | 48.76 | 48.76 ± 0.00 | 48.76 | 182.66 | 45392 | yes |
| linear | 0.001 |  |  | 61.35 | 60.76 ± 0.53 | 61.30 | 173.03 | 43732 | yes |
| linear | 0.01 |  |  | 64.36 | 63.09 ± 0.45 | 64.47 | 148.70 | 37398 | yes |
| linear | 0.1 |  |  | 71.36 | 71.16 ± 0.38 | 71.59 | 119.84 | 33465 | yes |
| poly | 0.1 | 1 | 2 | 72.11 | 71.72 ± 0.56 | 72.30 | 77.19 | 33273 | yes |
| poly | 0.1 | 1 | 3 | 73.70 | 73.14 ± 0.63 | 73.81 | 92.95 | 31319 | yes |
| poly | 0.1 | 1 | 4 | 75.15 | 74.63 ± 0.52 | 75.03 | 120.69 | 29909 | yes |
| poly | 1 | 1 | 2 | 74.31 | 73.97 ± 0.49 | 74.45 | 88.69 | 30336 | yes |
| poly | 1 | 1 | 3 | 76.40 | 75.76 ± 0.53 | 76.14 | 112.06 | 28884 | yes |
| poly | 1 | 1 | 4 | 77.93 | 76.97 ± 0.35 | 77.45 | 120.02 | 27586 | yes |
| poly | 10 | 1 | 2 | 76.46 | 75.80 ± 0.52 | 76.22 | 108.06 | 28511 | yes |
| poly | 10 | 1 | 3 | 78.57 | 77.57 ± 0.35 | 77.84 | 155.21 | 26984 | yes |
| poly | 10 | 1 | 4 | 80.15 | 78.84 ± 0.22 | 78.99 | 172.23 | 25534 | yes |
| rbf | 1 | 1 |  | 74.29 | 73.80 ± 0.62 | 74.32 | 122.16 | 30758 | yes |
| rbf | 1 | 3 |  | 76.85 | 75.93 ± 0.47 | 76.63 | 122.03 | 29363 | yes |
| rbf | 1 | 10 |  | 80.18 | 78.68 ± 0.32 | 79.22 | 127.32 | 28061 | yes |
| rbf | 1 | 30 |  | 84.46 | 81.82 ± 0.32 | 82.60 | 128.49 | 26843 | yes |
| rbf | 1 | 100 |  | 90.28 | 85.13 ± 0.42 | 85.97 | 183.44 | 29023 | yes |
| rbf | 10 | 1 |  | 77.67 | 76.87 ± 0.39 | 77.27 | 124.75 | 27979 | yes |
| rbf | 10 | 3 |  | 80.65 | 79.19 ± 0.36 | 79.54 | 119.42 | 26024 | yes |
| rbf | 10 | 10 |  | 85.06 | 82.54 ± 0.53 | 82.85 | 112.60 | 24049 | yes |
| rbf | 10 | 30 |  | 90.25 | 85.50 ± 0.42 | 86.25 | 109.12 | 22673 | yes |
| rbf | 10 | 100 |  | 96.61 | 87.22 ± 0.19 | 88.31 | 160.42 | 25889 | yes |
| rbf | 100 | 1 |  | 80.35 | 79.09 ± 0.35 | 79.26 | 140.62 | 25606 | yes |
| rbf | 100 | 3 |  | 84.35 | 81.92 ± 0.54 | 82.27 | 148.26 | 23119 | yes |
| rbf | 100 | 10 |  | 89.33 | 84.76 ± 0.43 | 85.42 | 149.25 | 20854 | yes |
| rbf | 100 | 30 |  | 95.06 | 86.43 ± 0.25 | 87.62 | 143.87 | 19761 | yes |
| rbf | 100 | 100 |  | 99.36 | 86.12 ± 0.24 | 87.79 | 174.24 | 24183 | yes |
| rbf | 1000 | 1 |  | 83.53 | 81.33 ± 0.44 | 81.58 | 183.17 | 23275 | yes |
| rbf | 1000 | 3 |  | 87.94 | 83.88 ± 0.41 | 84.36 | 235.76 | 20511 | yes |
| rbf | 1000 | 10 |  | 93.19 | 85.57 ± 0.25 | 86.65 | 320.96 | 18284 | yes |
| rbf | 1000 | 30 |  | 98.05 | 85.56 ± 0.40 | 87.23 | 335.97 | 17649 | yes |
| rbf | 1000 | 100 |  | 99.97 | 85.51 ± 0.19 | 86.99 | 171.75 | 23615 | yes |
| rbf | 10000 | 1 |  | 86.63 | 82.98 ± 0.53 | 83.43 | 516.21 | 20998 | NO (max iter) |
| rbf | 10000 | 3 |  | 91.00 | 84.65 ± 0.47 | 85.53 | 771.24 | 18220 | NO (max iter) |
| rbf | 10000 | 10 |  | 96.04 | 85.10 ± 0.33 | 86.48 | 1016.55 | 16156 | NO (max iter) |
| rbf | 10000 | 30 |  | 99.46 | 84.62 ± 0.34 | 86.21 | 1033.27 | 16564 | NO (max iter) |
| rbf | 10000 | 100 |  | 100.00 | 85.46 ± 0.20 | 86.87 | 154.78 | 23547 | yes |
| sigmoid | 0.01 | 0.03 |  | 48.76 | 48.76 ± 0.00 | 48.76 | 216.59 | 45396 | yes |
| sigmoid | 0.01 | 0.1 |  | 48.76 | 48.76 ± 0.00 | 48.76 | 197.67 | 45391 | yes |
| sigmoid | 0.01 | 1 |  | 61.01 | 60.86 ± 0.49 | 60.92 | 226.82 | 42552 | yes |
| sigmoid | 0.1 | 0.03 |  | 60.57 | 59.72 ± 0.51 | 60.57 | 216.66 | 45057 | yes |
| sigmoid | 0.1 | 0.1 |  | 62.33 | 61.51 ± 0.64 | 62.16 | 183.95 | 40412 | yes |
| sigmoid | 0.1 | 1 |  | 55.79 | 56.31 ± 1.08 | 56.13 | 254.73 | 29564 | yes |
| sigmoid | 1 | 0.03 |  | 62.96 | 62.94 ± 0.50 | 62.92 | 165.07 | 38004 | yes |
| sigmoid | 1 | 0.1 |  | 69.35 | 67.98 ± 0.82 | 69.72 | 162.18 | 36105 | yes |
| sigmoid | 1 | 1 |  | 55.67 | 54.82 ± 0.71 | 56.08 | 151.97 | 26180 | yes |
| sigmoid | 10 | 0.03 |  | 71.20 | 71.03 ± 0.45 | 71.47 | 152.65 | 33962 | yes |
| sigmoid | 10 | 0.1 |  | 68.96 | 70.59 ± 0.28 | 69.15 | 156.88 | 30440 | yes |
| sigmoid | 10 | 1 |  | 54.11 | 54.41 ± 0.82 | 53.61 | 76.95 | 25252 | yes |

## Per-class test accuracy (%)

| Class | SVM rbf | 1-NN (raw) | 3-NN (raw) | 5-NN (raw) | 7-NN (raw) | 9-NN (raw) | 15-NN (raw) | 21-NN (raw) | 51-NN (raw) | Nearest Centroid (raw) |
|---|---|---|---|---|---|---|---|---|---|---|
| Spruce/Fir | 92.93 | 93.98 | 93.55 | 92.89 | 92.26 | 91.67 | 90.21 | 89.03 | 85.26 | 33.69 |
| Lodgepole Pine | 95.86 | 95.11 | 95.26 | 95.09 | 94.82 | 94.69 | 94.09 | 93.59 | 91.93 | 42.45 |
| Ponderosa Pine | 94.12 | 92.90 | 92.62 | 92.13 | 91.95 | 91.55 | 90.45 | 89.66 | 86.98 | 1.81 |
| Cottonwood/Willow | 82.65 | 79.13 | 76.82 | 74.51 | 73.42 | 72.21 | 69.66 | 67.96 | 59.22 | 90.41 |
| Aspen | 82.30 | 83.50 | 82.44 | 79.53 | 77.21 | 74.40 | 70.22 | 65.38 | 50.98 | 78.58 |
| Douglas-fir | 87.75 | 87.93 | 86.95 | 85.51 | 84.05 | 83.01 | 79.42 | 76.95 | 69.12 | 50.50 |
| Krummholz | 94.88 | 94.08 | 94.05 | 93.84 | 93.09 | 92.59 | 91.21 | 89.91 | 84.64 | 73.64 |

## Per-class precision / recall / F1 – SVM rbf

| Class | Precision (%) | Recall (%) | F1 (%) | Support |
|---|---|---|---|---|
| Spruce/Fir | 94.80 | 92.93 | 93.86 | 63552 |
| Lodgepole Pine | 94.12 | 95.86 | 94.98 | 84991 |
| Ponderosa Pine | 93.32 | 94.12 | 93.72 | 10726 |
| Cottonwood/Willow | 88.44 | 82.65 | 85.45 | 824 |
| Aspen | 87.99 | 82.30 | 85.05 | 2848 |
| Douglas-fir | 88.86 | 87.75 | 88.31 | 5210 |
| Krummholz | 96.48 | 94.88 | 95.67 | 6153 |

## Class balance of the samples used

All subsets are drawn *stratified* (separately inside every class), so each class keeps its share of the whole dataset. Last column: largest deviation from the whole dataset.

| Set | Samples | Spruce/Fir | Lodgepole Pine | Ponderosa Pine | Cottonwood/Willow | Aspen | Douglas-fir | Krummholz | max deviation (pp) |
|---|---|---|---|---|---|---|---|---|---|
| whole dataset | 581,012 | 211,840 (36.46%) | 283,301 (48.76%) | 35,754 (6.15%) | 2,747 (0.47%) | 9,493 (1.63%) | 17,367 (2.99%) | 20,510 (3.53%) | 0.000 |
| training split | 406,708 | 148,288 (36.46%) | 198,310 (48.76%) | 25,028 (6.15%) | 1,923 (0.47%) | 6,645 (1.63%) | 12,157 (2.99%) | 14,357 (3.53%) | 0.000 |
| test split | 174,304 | 63,552 (36.46%) | 84,991 (48.76%) | 10,726 (6.15%) | 824 (0.47%) | 2,848 (1.63%) | 5,210 (2.99%) | 6,153 (3.53%) | 0.000 |
| training set used | 406,708 | 148,288 (36.46%) | 198,310 (48.76%) | 25,028 (6.15%) | 1,923 (0.47%) | 6,645 (1.63%) | 12,157 (2.99%) | 14,357 (3.53%) | 0.000 |
| grid / CV subset | 50,000 | 18,230 (36.46%) | 24,380 (48.76%) | 3,077 (6.15%) | 236 (0.47%) | 817 (1.63%) | 1,495 (2.99%) | 1,765 (3.53%) | 0.001 |
| test set used | 174,304 | 63,552 (36.46%) | 84,991 (48.76%) | 10,726 (6.15%) | 824 (0.47%) | 2,848 (1.63%) | 5,210 (2.99%) | 6,153 (3.53%) | 0.000 |

## k-NN: k chosen by 5-fold cross-validation

Stratified 5-fold CV on 100,000 training samples (raw features); the test set is not used. **Chosen k = 1.**

![](knn_cv.png)

| k | CV mean (%) | CV std | Test (%) |
|---|---|---|---|
| 1 ← | 89.31 | 0.06 | 94.04 |
| 3 | 88.38 | 0.12 | 93.89 |
| 5 | 87.65 | 0.10 | 93.42 |
| 7 | 86.78 | 0.17 | 92.94 |
| 9 | 86.11 | 0.19 | 92.53 |
| 15 | 84.47 | 0.28 | 91.40 |
| 21 | 83.31 | 0.31 | 90.48 |
| 51 | 79.50 | 0.26 | 87.43 |

## Characteristic correct and wrong classifications – SVM rbf

![](examples_nonimage.png)

Distances are in standardised feature space. Wrong predictions are often samples that lie closer to the mean of the predicted class than to their own, or far from every class mean (atypical samples).

| | test # | true | predicted | dist. to true mean | dist. to predicted mean | Elevation | Aspect | Slope | HDist_Hydrology | VDist_Hydrology | HDist_Roadways | Hillshade_9am | Hillshade_Noon |
|---|---|---|---|---|---|---|---|---|---|---|---|---|---|
| correct | 47130 | Spruce/Fir | Spruce/Fir | 4.05 | 4.05 | 0.607 | 0.914 | 0.197 | 0.0215 | 0.236 | 0.434 | 0.744 | 0.886 |
| correct | 89250 | Krummholz | Krummholz | 7.10 | 7.10 | 0.684 | 0.211 | 0.424 | 0.24 | 0.299 | 0.186 | 0.949 | 0.697 |
| correct | 148394 | Spruce/Fir | Spruce/Fir | 4.96 | 4.96 | 0.686 | 0.789 | 0.152 | 0.639 | 0.297 | 0.589 | 0.76 | 0.945 |
| correct | 111158 | Spruce/Fir | Spruce/Fir | 4.53 | 4.53 | 0.699 | 0.0389 | 0.197 | 0.516 | 0.291 | 0.483 | 0.815 | 0.839 |
| wrong | 2975 | Lodgepole Pine | Douglas-fir | 13.59 | 13.56 | 0.333 | 0.75 | 0.0152 | 0.0215 | 0.22 | 0.147 | 0.846 | 0.941 |
| wrong | 139667 | Lodgepole Pine | Ponderosa Pine | 5.32 | 5.53 | 0.421 | 0.175 | 0.121 | 0.299 | 0.345 | 0.0707 | 0.898 | 0.878 |
| wrong | 30180 | Ponderosa Pine | Douglas-fir | 13.91 | 13.49 | 0.353 | 0.353 | 0.0758 | 0.0215 | 0.223 | 0.26 | 0.898 | 0.933 |
| wrong | 110947 | Ponderosa Pine | Douglas-fir | 13.94 | 13.49 | 0.337 | 0.694 | 0.197 | 0 | 0.224 | 0.321 | 0.748 | 0.98 |

## Support vectors

*free* = 0<α<C, exactly on the margin; *bounded* = α=C, inside the margin or misclassified on the training set (see `sv_<kernel>_images.png`).

### SVM rbf  (-s 0 -t 2 -c 10 -m 4000 -h 1 -e 0.001 -q -g 24.3415)

107057 support vectors out of 406708 training images (26.3%).

| Class | train images | free SVs | bounded SVs | SVs (% of class) |
|---|---|---|---|---|
| Spruce/Fir | 148288 | 16560 | 22947 | 26.6 |
| Lodgepole Pine | 198310 | 21612 | 24133 | 23.1 |
| Ponderosa Pine | 25028 | 4489 | 3336 | 31.3 |
| Cottonwood/Willow | 1923 | 600 | 352 | 49.5 |
| Aspen | 6645 | 1113 | 2304 | 51.4 |
| Douglas-fir | 12157 | 2638 | 3288 | 48.7 |
| Krummholz | 14357 | 2328 | 1357 | 25.7 |

**One-vs-one counting (SVM rbf).** An image counts as a support vector if it is one in *any* of its 6 binary SVMs. Per binary SVM, on average 9.6% of the two classes' images are SVs (from 3.3% for Lodgepole Pine–Aspen to 22.9% for Ponderosa Pine–Douglas-fir); each SV is an SV in 1.8 of the 6 binary SVMs on average. Hence 26.3% overall (`sv_rbf_pairs.png`).

### SVM poly  (-s 0 -t 1 -c 10 -m 4000 -h 1 -e 0.001 -q -g 0.243415 -r 1 -d 4)

189845 support vectors out of 406708 training images (46.7%).

| Class | train images | free SVs | bounded SVs | SVs (% of class) |
|---|---|---|---|---|
| Spruce/Fir | 148288 | 737 | 74376 | 50.7 |
| Lodgepole Pine | 198310 | 1153 | 79779 | 40.8 |
| Ponderosa Pine | 25028 | 294 | 10390 | 42.7 |
| Cottonwood/Willow | 1923 | 42 | 1285 | 69.0 |
| Aspen | 6645 | 26 | 6083 | 91.9 |
| Douglas-fir | 12157 | 129 | 9601 | 80.0 |
| Krummholz | 14357 | 155 | 5795 | 41.4 |

**One-vs-one counting (SVM poly).** An image counts as a support vector if it is one in *any* of its 6 binary SVMs. Per binary SVM, on average 6.3% of the two classes' images are SVs (from 0.0% for Spruce/Fir–Cottonwood/Willow to 40.3% for Spruce/Fir–Lodgepole Pine); each SV is an SV in 1.1 of the 6 binary SVMs on average. Hence 46.7% overall (`sv_poly_pairs.png`).

### SVM linear  (-s 0 -t 0 -c 0.1 -m 4000 -h 1 -e 0.001 -q)

256601 support vectors out of 406708 training images (63.1%).

| Class | train images | free SVs | bounded SVs | SVs (% of class) |
|---|---|---|---|---|
| Spruce/Fir | 148288 | 389 | 102608 | 69.5 |
| Lodgepole Pine | 198310 | 187 | 107213 | 54.2 |
| Ponderosa Pine | 25028 | 512 | 14836 | 61.3 |
| Cottonwood/Willow | 1923 | 2 | 1843 | 95.9 |
| Aspen | 6645 | 0 | 6645 | 100.0 |
| Douglas-fir | 12157 | 7 | 12019 | 98.9 |
| Krummholz | 14357 | 108 | 10232 | 72.0 |

**One-vs-one counting (SVM linear).** An image counts as a support vector if it is one in *any* of its 6 binary SVMs. Per binary SVM, on average 10.8% of the two classes' images are SVs (from 0.0% for Spruce/Fir–Cottonwood/Willow to 55.1% for Ponderosa Pine–Douglas-fir); each SV is an SV in 1.2 of the 6 binary SVMs on average. Hence 63.1% overall (`sv_linear_pairs.png`).

### SVM sigmoid  (-s 0 -t 3 -c 10 -m 4000 -h 1 -e 0.001 -q -g 0.00730246 -r 0)

257045 support vectors out of 406708 training images (63.2%).

| Class | train images | free SVs | bounded SVs | SVs (% of class) |
|---|---|---|---|---|
| Spruce/Fir | 148288 | 92 | 103192 | 69.7 |
| Lodgepole Pine | 198310 | 137 | 107267 | 54.2 |
| Ponderosa Pine | 25028 | 69 | 15383 | 61.7 |
| Cottonwood/Willow | 1923 | 2 | 1856 | 96.6 |
| Aspen | 6645 | 0 | 6645 | 100.0 |
| Douglas-fir | 12157 | 1 | 12043 | 99.1 |
| Krummholz | 14357 | 14 | 10344 | 72.1 |

**One-vs-one counting (SVM sigmoid).** An image counts as a support vector if it is one in *any* of its 6 binary SVMs. Per binary SVM, on average 11.0% of the two classes' images are SVs (from 0.0% for Spruce/Fir–Cottonwood/Willow to 54.1% for Ponderosa Pine–Douglas-fir); each SV is an SV in 1.2 of the 6 binary SVMs on average. Hence 63.2% overall (`sv_sigmoid_pairs.png`).

## Most frequent confusions of SVM rbf

* true **Spruce/Fir** → predicted **Lodgepole Pine**: 4252 times
* true **Lodgepole Pine** → predicted **Spruce/Fir**: 2923 times
* true **Aspen** → predicted **Lodgepole Pine**: 415 times
* true **Douglas-fir** → predicted **Ponderosa Pine**: 413 times
* true **Ponderosa Pine** → predicted **Douglas-fir**: 363 times

## Figures

* `confusion_best_baseline.png`
* `confusion_best_svm.png`
* `examples_nonimage.png`
* `knn_cv.png`
* `method_comparison.png`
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
