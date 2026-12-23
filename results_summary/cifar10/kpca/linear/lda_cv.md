# KPCA (linear) + LDA – cifar10

KPCA: results\cifar10\kpca\linear (PCA (3072 -> 97), gamma 0.005822, 97 components)

Chosen: m = 97, eps = 0.1, classifier = ncc (CV 37.85 ± 1.34%)

train accuracy 40.51%, test accuracy 39.05%, macro F1 38.68%

fit: KPCA 80.1 s + LDA 0.02 s; predict: 0.6 s

| m | eps | classifier | CV acc (%) |
|---|---|---|---|
| 97 | 0.1 | ncc | 37.85 ± 1.34 |
| 97 | 1e-05 | ncc | 37.81 ± 1.64 |
| 97 | 0.001 | ncc | 37.78 ± 1.63 |