# KPCA (rbf) + LDA – covtype.scale01

KPCA: results\covtype.scale01\kpca\rbf_g30 (PCA (54 -> 19), gamma 18.5, 3000 components)

Chosen: m = 3000, eps = 0.1, classifier = ncc (CV 73.82 ± 1.17%)

train accuracy 92.49%, test accuracy 74.95%, macro F1 58.80%

fit: KPCA 10.7 s + LDA 3.76 s; predict: 0.4 s

| m | eps | classifier | CV acc (%) |
|---|---|---|---|
| 3000 | 0.1 | ncc | 73.82 ± 1.17 |
| 1000 | 0.1 | ncc | 69.90 ± 0.87 |
| 1000 | 1e-05 | ncc | 69.29 ± 1.68 |
| 1000 | 0.001 | ncc | 69.22 ± 1.73 |
| 3000 | 0.001 | ncc | 65.61 ± 0.94 |
| 300 | 0.001 | ncc | 62.69 ± 1.89 |
| 300 | 1e-05 | ncc | 62.67 ± 1.92 |
| 300 | 0.1 | ncc | 62.57 ± 2.04 |
| 3000 | 1e-05 | ncc | 58.45 ± 2.12 |
| 100 | 0.001 | ncc | 49.88 ± 1.89 |
| 100 | 1e-05 | ncc | 49.86 ± 1.91 |
| 100 | 0.1 | ncc | 49.67 ± 1.84 |
| 30 | 1e-05 | ncc | 33.22 ± 0.76 |
| 30 | 0.001 | ncc | 33.22 ± 0.76 |
| 30 | 0.1 | ncc | 33.06 ± 0.85 |
| 10 | 1e-05 | ncc | 19.61 ± 2.60 |
| 10 | 0.001 | ncc | 19.61 ± 2.60 |
| 10 | 0.1 | ncc | 19.59 ± 2.46 |