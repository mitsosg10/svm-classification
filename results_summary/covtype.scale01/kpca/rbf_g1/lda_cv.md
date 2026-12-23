# KPCA (rbf) + LDA – covtype.scale01

KPCA: results\covtype.scale01\kpca\rbf_g1 (PCA (54 -> 19), gamma 0.6168, 3000 components)

Chosen: m = 3000, eps = 0.001, classifier = ncc (CV 72.65 ± 1.40%)

train accuracy 82.57%, test accuracy 73.71%, macro F1 59.34%

fit: KPCA 12.4 s + LDA 6.39 s; predict: 0.5 s

| m | eps | classifier | CV acc (%) |
|---|---|---|---|
| 3000 | 0.001 | ncc | 72.65 ± 1.40 |
| 3000 | 1e-05 | ncc | 72.39 ± 1.13 |
| 1000 | 0.001 | ncc | 71.51 ± 1.15 |
| 1000 | 1e-05 | ncc | 71.29 ± 1.22 |
| 3000 | 0.1 | ncc | 68.37 ± 1.49 |
| 300 | 1e-05 | ncc | 67.86 ± 0.51 |
| 300 | 0.001 | ncc | 67.80 ± 0.74 |
| 1000 | 0.1 | ncc | 66.65 ± 1.58 |
| 300 | 0.1 | ncc | 64.67 ± 1.65 |
| 100 | 1e-05 | ncc | 60.06 ± 1.69 |
| 100 | 0.001 | ncc | 60.04 ± 1.67 |
| 100 | 0.1 | ncc | 58.29 ± 1.44 |
| 30 | 0.001 | ncc | 51.41 ± 0.64 |
| 30 | 1e-05 | ncc | 51.39 ± 0.63 |
| 30 | 0.1 | ncc | 51.22 ± 0.33 |
| 10 | 1e-05 | ncc | 36.78 ± 2.68 |
| 10 | 0.001 | ncc | 36.78 ± 2.67 |
| 10 | 0.1 | ncc | 35.65 ± 2.35 |