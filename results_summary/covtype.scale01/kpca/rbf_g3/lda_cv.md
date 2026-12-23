# KPCA (rbf) + LDA – covtype.scale01

KPCA: results\covtype.scale01\kpca\rbf_g3 (PCA (54 -> 19), gamma 1.85, 3000 components)

Chosen: m = 3000, eps = 0.001, classifier = ncc (CV 73.41 ± 1.28%)

train accuracy 89.45%, test accuracy 74.95%, macro F1 59.29%

fit: KPCA 10.6 s + LDA 4.37 s; predict: 0.5 s

| m | eps | classifier | CV acc (%) |
|---|---|---|---|
| 3000 | 0.001 | ncc | 73.41 ± 1.28 |
| 1000 | 0.001 | ncc | 71.65 ± 1.16 |
| 1000 | 1e-05 | ncc | 70.92 ± 1.04 |
| 3000 | 0.1 | ncc | 69.84 ± 0.91 |
| 3000 | 1e-05 | ncc | 69.78 ± 1.43 |
| 1000 | 0.1 | ncc | 68.53 ± 0.51 |
| 300 | 1e-05 | ncc | 66.14 ± 0.54 |
| 300 | 0.001 | ncc | 66.08 ± 0.52 |
| 300 | 0.1 | ncc | 64.31 ± 1.02 |
| 100 | 0.001 | ncc | 58.00 ± 1.24 |
| 100 | 1e-05 | ncc | 57.92 ± 1.21 |
| 100 | 0.1 | ncc | 57.43 ± 1.25 |
| 30 | 1e-05 | ncc | 50.00 ± 2.01 |
| 30 | 0.001 | ncc | 49.98 ± 2.04 |
| 30 | 0.1 | ncc | 49.49 ± 1.98 |
| 10 | 1e-05 | ncc | 36.04 ± 2.74 |
| 10 | 0.001 | ncc | 36.04 ± 2.74 |
| 10 | 0.1 | ncc | 35.80 ± 2.80 |