# KPCA (rbf) + LDA – cifar10

KPCA: results\cifar10\kpca\rbf_g1_n50000_fit10000 (PCA (3072 -> 99), gamma 0.005834, 2000 components)

Chosen: m = 2000, eps = 0.001, classifier = svm-rbf C=1 g=1g0 (CV 52.44 ± 0.37%)

train accuracy 59.41%, test accuracy 53.39%, macro F1 53.18%

fit: KPCA 104.3 s + LDA 25.09 s; predict: 8.7 s

| m | eps | classifier | CV acc (%) |
|---|---|---|---|
| 2000 | 0.001 | svm-rbf C=1 g=1g0 | 52.44 ± 0.37 |
| 2000 | 0.001 | ncc | 51.86 ± 0.29 |
| 2000 | 0.001 | svm-linear C=1 | 49.87 ± 0.33 |
| 2000 | 0.001 | 5nn | 48.33 ± 0.48 |