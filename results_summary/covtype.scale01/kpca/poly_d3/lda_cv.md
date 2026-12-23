# KPCA (poly) + LDA – covtype.scale01

KPCA: results\covtype.scale01\kpca\poly_d3 (PCA (54 -> 19), gamma 0.6168, 969 components)

Chosen: m = 969, eps = 1e-05, classifier = ncc (CV 71.18 ± 1.31%)

train accuracy 79.45%, test accuracy 73.14%, macro F1 60.17%

fit: KPCA 10.8 s + LDA 0.29 s; predict: 0.4 s

| m | eps | classifier | CV acc (%) |
|---|---|---|---|
| 969 | 1e-05 | ncc | 71.18 ± 1.31 |
| 969 | 0.001 | ncc | 70.43 ± 1.13 |
| 300 | 1e-05 | ncc | 68.39 ± 1.19 |
| 300 | 0.001 | ncc | 68.12 ± 0.76 |
| 969 | 0.1 | ncc | 65.57 ± 1.65 |
| 300 | 0.1 | ncc | 63.41 ± 2.51 |
| 100 | 1e-05 | ncc | 60.16 ± 1.78 |
| 100 | 0.001 | ncc | 60.16 ± 1.69 |
| 100 | 0.1 | ncc | 57.96 ± 1.61 |
| 30 | 0.001 | ncc | 52.31 ± 1.04 |
| 30 | 1e-05 | ncc | 52.29 ± 1.04 |
| 30 | 0.1 | ncc | 52.02 ± 1.19 |
| 10 | 0.001 | ncc | 35.18 ± 2.17 |
| 10 | 1e-05 | ncc | 35.16 ± 2.19 |
| 10 | 0.1 | ncc | 35.16 ± 2.13 |