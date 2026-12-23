# KPCA (rbf) + LDA – covtype.scale01

KPCA: results\covtype.scale01\kpca\rbf_g30 (PCA (54 -> 19), gamma 18.5, 3000 components)

Chosen: m = 3000, eps = 0.1, classifier = svm-rbf C=0.1 g=1g0 (CV 74.51 ± 1.21%)

train accuracy 92.31%, test accuracy 75.67%, macro F1 56.93%

fit: KPCA 10.7 s + LDA 3.98 s; predict: 0.5 s

| m | eps | classifier | CV acc (%) |
|---|---|---|---|
| 3000 | 0.1 | svm-rbf C=0.1 g=1g0 | 74.51 ± 1.21 |
| 3000 | 0.1 | svm-rbf C=0.1 g=0.3g0 | 74.47 ± 1.17 |
| 3000 | 0.1 | svm-linear C=1 | 74.47 ± 1.08 |
| 3000 | 0.1 | svm-linear C=10 | 74.43 ± 1.18 |
| 3000 | 0.1 | svm-rbf C=0.1 g=3g0 | 74.27 ± 1.20 |
| 3000 | 0.1 | svm-rbf C=1 g=0.3g0 | 74.12 ± 1.11 |
| 3000 | 0.1 | svm-rbf C=1 g=1g0 | 74.08 ± 1.35 |
| 3000 | 0.1 | svm-rbf C=1 g=3g0 | 74.02 ± 1.47 |
| 3000 | 0.1 | svm-rbf C=10 g=0.3g0 | 73.94 ± 1.35 |
| 3000 | 0.1 | svm-rbf C=10 g=1g0 | 73.86 ± 1.54 |
| 3000 | 0.1 | 15nn | 73.82 ± 1.31 |
| 3000 | 0.1 | ncc | 73.82 ± 1.17 |
| 3000 | 0.1 | svm-rbf C=10 g=3g0 | 73.71 ± 1.16 |
| 3000 | 0.1 | 5nn | 73.45 ± 1.23 |
| 3000 | 0.1 | 1nn | 72.06 ± 1.78 |
| 3000 | 0.1 | svm-linear C=0.1 | 48.78 ± 0.07 |