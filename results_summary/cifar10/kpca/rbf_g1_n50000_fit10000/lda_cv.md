# KPCA (rbf) + LDA – cifar10

KPCA: results\cifar10\kpca\rbf_g1_n50000_fit10000 (PCA (3072 -> 99), gamma 0.005834, 2000 components)

Chosen: m = 2000, eps = 0.001, classifier = ncc (CV 51.86 ± 0.29%)

train accuracy 57.90%, test accuracy 52.72%, macro F1 52.79%

fit: KPCA 104.3 s + LDA 3.46 s; predict: 3.3 s

| m | eps | classifier | CV acc (%) |
|---|---|---|---|
| 2000 | 0.001 | ncc | 51.86 ± 0.29 |
| 2000 | 0.1 | ncc | 51.35 ± 0.48 |
| 1000 | 0.001 | ncc | 50.18 ± 0.36 |
| 1000 | 0.1 | ncc | 49.48 ± 0.36 |
| 300 | 0.001 | ncc | 45.89 ± 0.47 |
| 300 | 0.1 | ncc | 45.13 ± 0.45 |