# KPCA (rbf) + LDA – cifar10

KPCA: results\cifar10\kpca\rbf_g1 (PCA (3072 -> 97), gamma 0.005822, 2000 components)

Chosen: m = 2000, eps = 0.1, classifier = svm-linear C=10 (CV 47.75 ± 0.45%)

train accuracy 69.67%, test accuracy 48.27%, macro F1 48.27%

fit: KPCA 96.1 s + LDA 12.99 s; predict: 8.0 s

| m | eps | classifier | CV acc (%) |
|---|---|---|---|
| 2000 | 0.1 | svm-linear C=10 | 47.75 ± 0.45 |
| 2000 | 0.1 | svm-rbf C=0.1 g=0.3g0 | 47.71 ± 0.57 |
| 2000 | 0.1 | svm-rbf C=1 g=0.3g0 | 47.67 ± 0.94 |
| 2000 | 0.1 | svm-rbf C=0.1 g=1g0 | 47.64 ± 0.93 |
| 2000 | 0.1 | ncc | 47.56 ± 0.62 |
| 2000 | 0.1 | svm-rbf C=1 g=1g0 | 47.43 ± 1.01 |
| 2000 | 0.1 | svm-rbf C=0.1 g=3g0 | 47.28 ± 1.14 |
| 2000 | 0.1 | 15nn | 47.10 ± 1.01 |
| 2000 | 0.1 | svm-rbf C=10 g=0.3g0 | 47.06 ± 0.88 |
| 2000 | 0.1 | svm-linear C=1 | 46.56 ± 0.99 |
| 2000 | 0.1 | svm-rbf C=1 g=3g0 | 46.53 ± 1.25 |
| 2000 | 0.1 | 7nn | 45.99 ± 1.17 |
| 2000 | 0.1 | svm-rbf C=10 g=1g0 | 45.70 ± 1.28 |
| 2000 | 0.1 | svm-rbf C=10 g=3g0 | 44.18 ± 1.17 |
| 2000 | 0.1 | svm-linear C=0.1 | 43.89 ± 0.69 |
| 2000 | 0.1 | 1nn | 41.50 ± 1.63 |