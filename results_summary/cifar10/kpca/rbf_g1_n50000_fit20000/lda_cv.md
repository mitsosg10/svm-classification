# KPCA (rbf) + LDA – cifar10

KPCA: results\cifar10\kpca\rbf_g1_n50000_fit20000 (PCA (3072 -> 99), gamma 0.005834, 2000 components)

Chosen: m = 2000, eps = 0.001, classifier = ncc (CV 52.36 ± 0.35%)

train accuracy 58.21%, test accuracy 52.70%, macro F1 52.80%

fit: KPCA 689.3 s + LDA 3.56 s; predict: 6.6 s

| m | eps | classifier | CV acc (%) |
|---|---|---|---|
| 2000 | 0.001 | ncc | 52.36 ± 0.35 |
| 2000 | 0.1 | ncc | 51.68 ± 0.37 |
| 1000 | 0.001 | ncc | 50.39 ± 0.35 |
| 1000 | 0.1 | ncc | 49.62 ± 0.45 |
| 300 | 0.001 | ncc | 45.98 ± 0.59 |
| 300 | 0.1 | ncc | 45.30 ± 0.60 |