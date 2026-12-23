# Results – covtype.scale01

* Dataset 'covtype.scale01': 406708 train, 174304 test, 54 features, 7 classes (train samples/class: min 1923, max 198310)
* Final training set: 1000000 samples, grid search: 50000 samples, parameters chosen by 5-fold stratified cross-validation, seed 0
* Features: PCA
* PCA: 54 -> 20 dimensions, kept variance 91.05% (fit in 0.2s)
* gamma_0 = 0.6103
* Total run time: 737.7 min

## Final comparison (sorted by test accuracy)

| Method | Train acc (%) | Test acc (%) | Precision (%) | Recall (%) | F1 (%) | Training time (s) | Test time (s) | ms / test sample | #SV |
|---|---|---|---|---|---|---|---|---|---|
| 1-NN (PCA) | 100.00 | 94.28 | 90.66 | 90.14 | 90.39 | 0.00 | 335.46 | 1.925 |  |
| SVM rbf | 95.78 | 94.25 | 92.10 | 90.51 | 91.28 | 4337.67 | 486.12 | 2.789 | 107767 |
| 3-NN (PCA) | 97.30 | 94.05 | 90.68 | 89.47 | 90.06 | 0.00 | 606.49 | 3.480 |  |
| 1-NN (raw) | 100.00 | 94.04 | 90.05 | 89.52 | 89.78 | 0.01 | 339.77 | 1.949 |  |
| 5-NN (PCA) | 96.26 | 93.62 | 90.30 | 88.53 | 89.38 | 0.00 | 608.04 | 3.488 |  |
| 7-NN (PCA) | 95.58 | 93.14 | 89.79 | 87.39 | 88.52 | 0.00 | 607.21 | 3.484 |  |
| 9-NN (PCA) | 94.90 | 92.62 | 89.30 | 86.36 | 87.73 | 0.00 | 606.88 | 3.482 |  |
| 15-NN (PCA) | 92.96 | 91.47 | 88.27 | 84.12 | 86.00 | 0.00 | 606.75 | 3.481 |  |
| 21-NN (PCA) | 91.66 | 90.48 | 87.11 | 82.22 | 84.40 | 0.00 | 606.57 | 3.480 |  |
| 51-NN (PCA) | 87.32 | 87.13 | 83.39 | 75.64 | 78.81 | 0.00 | 606.84 | 3.482 |  |
| SVM poly | 81.54 | 81.23 | 80.79 | 67.78 | 71.70 | 3135.67 | 789.71 | 4.531 | 190713 |
| SVM linear | 70.22 | 69.64 | 42.35 | 38.97 | 37.82 | 2738.78 | 1137.79 | 6.528 | 280002 |
| SVM sigmoid | 60.10 | 60.32 | 39.68 | 35.53 | 36.53 | 4872.52 | 870.87 | 4.996 | 204331 |
| Nearest Centroid (raw) | 39.80 | 38.91 | 37.56 | 53.01 | 27.78 | 0.05 | 0.02 | 0.000 |  |
| Nearest Centroid (PCA) | 39.30 | 38.57 | 42.21 | 52.05 | 26.86 | 0.03 | 0.01 | 0.000 |  |

Precision, recall and F1 are **macro averages** over the classes (every class weighs the same). With a balanced test set, macro recall equals accuracy.

## SVM grid search (all configurations)

| Kernel | C | γ/γ0 | degree | Train (%) | CV mean ± std (%) | Test (%) | Fit (s) | #SV | Converged |
|---|---|---|---|---|---|---|---|---|---|
| linear | 1e-05 |  |  | 48.76 | 48.76 ± 0.00 | 48.76 | 218.55 | 45229 | yes |
| linear | 0.0001 |  |  | 48.76 | 48.76 ± 0.00 | 48.76 | 235.70 | 45301 | yes |
| linear | 0.001 |  |  | 60.67 | 60.44 ± 0.60 | 60.59 | 228.66 | 43759 | yes |
| linear | 0.01 |  |  | 62.39 | 62.27 ± 0.57 | 62.31 | 199.44 | 37887 | yes |
| linear | 0.1 |  |  | 63.56 | 63.37 ± 0.24 | 63.61 | 183.85 | 36371 | yes |
| poly | 0.1 | 1 | 2 | 68.50 | 67.18 ± 0.77 | 68.57 | 88.42 | 34790 | yes |
| poly | 0.1 | 1 | 3 | 72.65 | 71.99 ± 0.65 | 72.68 | 165.07 | 33370 | yes |
| poly | 0.1 | 1 | 4 | 74.56 | 73.96 ± 0.50 | 74.52 | 151.33 | 31587 | yes |
| poly | 1 | 1 | 2 | 73.02 | 72.79 ± 0.54 | 73.14 | 123.08 | 31398 | yes |
| poly | 1 | 1 | 3 | 75.81 | 75.31 ± 0.55 | 75.62 | 159.87 | 29395 | yes |
| poly | 1 | 1 | 4 | 77.25 | 76.55 ± 0.41 | 76.89 | 154.91 | 27917 | yes |
| poly | 10 | 1 | 2 | 75.13 | 74.77 ± 0.62 | 74.99 | 139.07 | 29335 | yes |
| poly | 10 | 1 | 3 | 77.65 | 76.95 ± 0.34 | 77.30 | 178.18 | 27070 | yes |
| poly | 10 | 1 | 4 | 79.78 | 78.64 ± 0.36 | 78.96 | 180.02 | 25696 | yes |
| rbf | 1 | 1 |  | 73.81 | 73.12 ± 0.41 | 73.75 | 155.82 | 32280 | yes |
| rbf | 1 | 3 |  | 76.37 | 75.32 ± 0.26 | 76.02 | 157.05 | 30745 | yes |
| rbf | 1 | 10 |  | 79.84 | 78.24 ± 0.32 | 78.86 | 148.00 | 28794 | yes |
| rbf | 1 | 30 |  | 84.30 | 81.46 ± 0.37 | 82.37 | 158.67 | 27763 | yes |
| rbf | 1 | 100 |  | 90.24 | 84.74 ± 0.28 | 85.80 | 243.66 | 30258 | yes |
| rbf | 10 | 1 |  | 77.23 | 76.48 ± 0.36 | 76.93 | 150.00 | 28261 | yes |
| rbf | 10 | 3 |  | 80.27 | 79.00 ± 0.29 | 79.43 | 145.03 | 26517 | yes |
| rbf | 10 | 10 |  | 85.01 | 82.58 ± 0.41 | 83.14 | 132.46 | 24033 | yes |
| rbf | 10 | 30 |  | 90.53 | 85.56 ± 0.43 | 86.46 | 131.02 | 23070 | yes |
| rbf | 10 | 100 |  | 96.50 | 87.28 ± 0.04 | 88.44 | 207.77 | 26668 | yes |
| rbf | 100 | 1 |  | 80.19 | 79.01 ± 0.32 | 79.36 | 159.00 | 25638 | yes |
| rbf | 100 | 3 |  | 84.19 | 82.03 ± 0.48 | 82.38 | 157.02 | 23203 | yes |
| rbf | 100 | 10 |  | 89.42 | 85.08 ± 0.41 | 85.68 | 144.51 | 20677 | yes |
| rbf | 100 | 30 |  | 94.95 | 86.58 ± 0.19 | 87.92 | 157.11 | 19945 | yes |
| rbf | 100 | 100 |  | 99.34 | 86.33 ± 0.14 | 88.01 | 197.30 | 24918 | yes |
| rbf | 1000 | 1 |  | 83.13 | 81.32 ± 0.43 | 81.59 | 219.49 | 23162 | yes |
| rbf | 1000 | 3 |  | 87.52 | 84.05 ± 0.41 | 84.56 | 266.34 | 20437 | yes |
| rbf | 1000 | 10 |  | 93.19 | 86.02 ± 0.37 | 86.95 | 325.84 | 17933 | yes |
| rbf | 1000 | 30 |  | 97.95 | 86.16 ± 0.09 | 87.50 | 357.49 | 17807 | yes |
| rbf | 1000 | 100 |  | 99.97 | 85.74 ± 0.15 | 87.19 | 213.82 | 24216 | yes |
| rbf | 10000 | 1 |  | 86.20 | 83.22 ± 0.37 | 83.54 | 541.20 | 20893 | NO (max iter) |
| rbf | 10000 | 3 |  | 90.75 | 85.09 ± 0.34 | 85.80 | 778.83 | 18111 | NO (max iter) |
| rbf | 10000 | 10 |  | 95.66 | 85.84 ± 0.27 | 86.91 | 1000.36 | 15804 | NO (max iter) |
| rbf | 10000 | 30 |  | 99.39 | 85.41 ± 0.27 | 86.61 | 1037.27 | 16533 | NO (max iter) |
| rbf | 10000 | 100 |  | 100.00 | 85.69 ± 0.21 | 87.05 | 186.73 | 24116 | yes |
| sigmoid | 0.01 | 0.03 |  | 48.76 | 48.76 ± 0.00 | 48.76 | 248.41 | 45287 | yes |
| sigmoid | 0.01 | 0.1 |  | 60.05 | 56.05 ± 0.51 | 59.96 | 249.89 | 45273 | yes |
| sigmoid | 0.01 | 1 |  | 58.88 | 58.49 ± 0.26 | 58.65 | 263.39 | 38795 | yes |
| sigmoid | 0.1 | 0.03 |  | 61.02 | 61.01 ± 0.68 | 60.87 | 243.32 | 41247 | yes |
| sigmoid | 0.1 | 0.1 |  | 62.19 | 62.03 ± 0.65 | 62.03 | 222.10 | 38513 | yes |
| sigmoid | 0.1 | 1 |  | 53.93 | 53.41 ± 0.79 | 53.88 | 274.45 | 28440 | yes |
| sigmoid | 1 | 0.03 |  | 62.17 | 62.50 ± 0.14 | 62.12 | 222.96 | 37396 | yes |
| sigmoid | 1 | 0.1 |  | 62.87 | 62.84 ± 0.34 | 62.95 | 217.23 | 36754 | yes |
| sigmoid | 1 | 1 |  | 53.82 | 53.40 ± 0.82 | 53.90 | 159.69 | 25642 | yes |
| sigmoid | 10 | 0.03 |  | 65.49 | 64.41 ± 0.50 | 65.66 | 205.59 | 35951 | yes |
| sigmoid | 10 | 0.1 |  | 67.40 | 67.85 ± 0.60 | 67.39 | 200.12 | 34240 | yes |
| sigmoid | 10 | 1 |  | 54.43 | 53.51 ± 0.83 | 54.15 | 133.31 | 24910 | yes |

## Per-class test accuracy (%)

| Class | SVM rbf | 1-NN (PCA) | 3-NN (PCA) | 5-NN (PCA) | 7-NN (PCA) | 9-NN (PCA) | 15-NN (PCA) | 21-NN (PCA) | 51-NN (PCA) | Nearest Centroid (PCA) |
|---|---|---|---|---|---|---|---|---|---|---|
| Spruce/Fir | 93.21 | 94.07 | 93.71 | 93.15 | 92.56 | 91.90 | 90.41 | 89.19 | 85.14 | 34.30 |
| Lodgepole Pine | 95.83 | 95.25 | 95.23 | 95.02 | 94.71 | 94.42 | 93.78 | 93.19 | 91.13 | 41.80 |
| Ponderosa Pine | 94.26 | 93.84 | 93.62 | 93.37 | 92.99 | 92.61 | 91.58 | 90.60 | 88.15 | 0.21 |
| Cottonwood/Willow | 84.83 | 79.73 | 78.76 | 77.67 | 74.76 | 73.06 | 70.15 | 67.48 | 58.74 | 92.60 |
| Aspen | 82.02 | 83.99 | 82.34 | 79.53 | 77.25 | 74.96 | 69.63 | 65.62 | 50.42 | 73.35 |
| Douglas-fir | 88.35 | 89.44 | 88.23 | 87.01 | 86.03 | 84.93 | 82.17 | 79.33 | 70.77 | 50.50 |
| Krummholz | 95.09 | 94.64 | 94.38 | 93.95 | 93.45 | 92.62 | 91.09 | 90.10 | 85.15 | 71.61 |

## Per-class precision / recall / F1 – SVM rbf

| Class | Precision (%) | Recall (%) | F1 (%) | Support |
|---|---|---|---|---|
| Spruce/Fir | 94.86 | 93.21 | 94.03 | 63552 |
| Lodgepole Pine | 94.31 | 95.83 | 95.06 | 84991 |
| Ponderosa Pine | 93.50 | 94.26 | 93.88 | 10726 |
| Cottonwood/Willow | 88.37 | 84.83 | 86.56 | 824 |
| Aspen | 88.18 | 82.02 | 84.99 | 2848 |
| Douglas-fir | 88.86 | 88.35 | 88.60 | 5210 |
| Krummholz | 96.61 | 95.09 | 95.85 | 6153 |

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

Stratified 5-fold CV on 100,000 training samples (PCA features); the test set is not used. **Chosen k = 1.**

![](knn_cv.png)

| k | CV mean (%) | CV std | Test (%) |
|---|---|---|---|
| 1 ← | 89.55 | 0.12 | 94.28 |
| 3 | 88.48 | 0.15 | 94.05 |
| 5 | 87.50 | 0.06 | 93.62 |
| 7 | 86.53 | 0.16 | 93.14 |
| 9 | 85.68 | 0.16 | 92.62 |
| 15 | 83.82 | 0.22 | 91.47 |
| 21 | 82.45 | 0.32 | 90.48 |
| 51 | 78.14 | 0.38 | 87.13 |

## Characteristic correct and wrong classifications – SVM rbf

![](examples_nonimage.png)

Distances are in standardised feature space. Wrong predictions are often samples that lie closer to the mean of the predicted class than to their own, or far from every class mean (atypical samples).

| | test # | true | predicted | dist. to true mean | dist. to predicted mean | Elevation | Aspect | Slope | HDist_Hydrology | VDist_Hydrology | HDist_Roadways | Hillshade_9am | Hillshade_Noon |
|---|---|---|---|---|---|---|---|---|---|---|---|---|---|
| correct | 47054 | Lodgepole Pine | Lodgepole Pine | 5.07 | 5.07 | 0.485 | 0.103 | 0.258 | 0.0859 | 0.308 | 0.254 | 0.854 | 0.791 |
| correct | 89189 | Spruce/Fir | Spruce/Fir | 6.97 | 6.97 | 0.501 | 0.881 | 0.333 | 0.0301 | 0.245 | 0.776 | 0.614 | 0.843 |
| correct | 148362 | Spruce/Fir | Spruce/Fir | 6.94 | 6.94 | 0.656 | 0.158 | 0.348 | 0.155 | 0.251 | 0.225 | 0.902 | 0.728 |
| correct | 111103 | Spruce/Fir | Spruce/Fir | 3.96 | 3.96 | 0.592 | 0.25 | 0.0455 | 0.0773 | 0.24 | 0.4 | 0.882 | 0.921 |
| wrong | 3201 | Spruce/Fir | Lodgepole Pine | 3.26 | 3.12 | 0.585 | 0.239 | 0.182 | 0.213 | 0.273 | 0.582 | 0.937 | 0.862 |
| wrong | 140316 | Spruce/Fir | Lodgepole Pine | 3.98 | 3.79 | 0.575 | 0.222 | 0.152 | 0.243 | 0.356 | 0.617 | 0.921 | 0.878 |
| wrong | 30616 | Spruce/Fir | Lodgepole Pine | 6.12 | 6.39 | 0.691 | 0.856 | 0.0758 | 0.068 | 0.225 | 0.0835 | 0.807 | 0.933 |
| wrong | 111860 | Douglas-fir | Ponderosa Pine | 4.13 | 5.14 | 0.228 | 0.911 | 0.364 | 0.048 | 0.255 | 0.163 | 0.61 | 0.803 |

## Support vectors

*free* = 0<α<C, exactly on the margin; *bounded* = α=C, inside the margin or misclassified on the training set (see `sv_<kernel>_images.png`).

### SVM rbf  (-s 0 -t 2 -c 10 -m 4000 -h 1 -e 0.001 -q -g 61.0285)

107767 support vectors out of 406708 training images (26.5%).

| Class | train images | free SVs | bounded SVs | SVs (% of class) |
|---|---|---|---|---|
| Spruce/Fir | 148288 | 17047 | 23017 | 27.0 |
| Lodgepole Pine | 198310 | 22309 | 24522 | 23.6 |
| Ponderosa Pine | 25028 | 3648 | 3724 | 29.5 |
| Cottonwood/Willow | 1923 | 500 | 407 | 47.2 |
| Aspen | 6645 | 1059 | 2378 | 51.7 |
| Douglas-fir | 12157 | 2005 | 3622 | 46.3 |
| Krummholz | 14357 | 2151 | 1378 | 24.6 |

**One-vs-one counting (SVM rbf).** An image counts as a support vector if it is one in *any* of its 6 binary SVMs. Per binary SVM, on average 9.3% of the two classes' images are SVs (from 3.3% for Lodgepole Pine–Aspen to 21.4% for Ponderosa Pine–Douglas-fir); each SV is an SV in 1.9 of the 6 binary SVMs on average. Hence 26.5% overall (`sv_rbf_pairs.png`).

### SVM poly  (-s 0 -t 1 -c 10 -m 4000 -h 1 -e 0.001 -q -g 0.610285 -r 1 -d 4)

190713 support vectors out of 406708 training images (46.9%).

| Class | train images | free SVs | bounded SVs | SVs (% of class) |
|---|---|---|---|---|
| Spruce/Fir | 148288 | 652 | 73851 | 50.2 |
| Lodgepole Pine | 198310 | 956 | 79713 | 40.7 |
| Ponderosa Pine | 25028 | 188 | 11346 | 46.1 |
| Cottonwood/Willow | 1923 | 16 | 1454 | 76.4 |
| Aspen | 6645 | 13 | 6213 | 93.7 |
| Douglas-fir | 12157 | 66 | 10316 | 85.4 |
| Krummholz | 14357 | 135 | 5794 | 41.3 |

**One-vs-one counting (SVM poly).** An image counts as a support vector if it is one in *any* of its 6 binary SVMs. Per binary SVM, on average 6.9% of the two classes' images are SVs (from 0.0% for Spruce/Fir–Cottonwood/Willow to 42.3% for Ponderosa Pine–Douglas-fir); each SV is an SV in 1.1 of the 6 binary SVMs on average. Hence 46.9% overall (`sv_poly_pairs.png`).

### SVM sigmoid  (-s 0 -t 3 -c 10 -m 4000 -h 1 -e 0.001 -q -g 0.0610285 -r 0)

204331 support vectors out of 406708 training images (50.2%).

| Class | train images | free SVs | bounded SVs | SVs (% of class) |
|---|---|---|---|---|
| Spruce/Fir | 148288 | 43 | 75917 | 51.2 |
| Lodgepole Pine | 198310 | 43 | 82975 | 41.9 |
| Ponderosa Pine | 25028 | 19 | 14445 | 57.8 |
| Cottonwood/Willow | 1923 | 0 | 1923 | 100.0 |
| Aspen | 6645 | 0 | 6645 | 100.0 |
| Douglas-fir | 12157 | 0 | 11945 | 98.3 |
| Krummholz | 14357 | 1 | 10375 | 72.3 |

**One-vs-one counting (SVM sigmoid).** An image counts as a support vector if it is one in *any* of its 6 binary SVMs. Per binary SVM, on average 10.7% of the two classes' images are SVs (from 0.0% for Spruce/Fir–Cottonwood/Willow to 51.3% for Ponderosa Pine–Douglas-fir); each SV is an SV in 1.3 of the 6 binary SVMs on average. Hence 50.2% overall (`sv_sigmoid_pairs.png`).

### SVM linear  (-s 0 -t 0 -c 0.1 -m 4000 -h 1 -e 0.001 -q)

280002 support vectors out of 406708 training images (68.8%).

| Class | train images | free SVs | bounded SVs | SVs (% of class) |
|---|---|---|---|---|
| Spruce/Fir | 148288 | 40 | 112514 | 75.9 |
| Lodgepole Pine | 198310 | 75 | 119019 | 60.1 |
| Ponderosa Pine | 25028 | 31 | 15371 | 61.5 |
| Cottonwood/Willow | 1923 | 0 | 1923 | 100.0 |
| Aspen | 6645 | 0 | 6645 | 100.0 |
| Douglas-fir | 12157 | 0 | 12157 | 100.0 |
| Krummholz | 14357 | 4 | 12223 | 85.2 |

**One-vs-one counting (SVM linear).** An image counts as a support vector if it is one in *any* of its 6 binary SVMs. Per binary SVM, on average 13.5% of the two classes' images are SVs (from 0.0% for Spruce/Fir–Cottonwood/Willow to 60.4% for Ponderosa Pine–Douglas-fir); each SV is an SV in 1.3 of the 6 binary SVMs on average. Hence 68.8% overall (`sv_linear_pairs.png`).

## Most frequent confusions of SVM rbf

* true **Spruce/Fir** → predicted **Lodgepole Pine**: 4083 times
* true **Lodgepole Pine** → predicted **Spruce/Fir**: 2919 times
* true **Aspen** → predicted **Lodgepole Pine**: 427 times
* true **Douglas-fir** → predicted **Ponderosa Pine**: 387 times
* true **Ponderosa Pine** → predicted **Douglas-fir**: 366 times

## Figures

* `confusion_best_baseline.png`
* `confusion_best_svm.png`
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
