# KPCA (linear) + LDA – covtype.scale01

KPCA: results\covtype.scale01\kpca\linear (PCA (54 -> 19), gamma 0.6168, 19 components)

Chosen: m = 19, eps = 0.001, classifier = ncc (CV 50.96 ± 0.68%)

train accuracy 50.82%, test accuracy 51.38%, macro F1 36.88%

fit: KPCA 9.9 s + LDA 0.00 s; predict: 0.1 s

| m | eps | classifier | CV acc (%) |
|---|---|---|---|
| 19 | 0.001 | ncc | 50.96 ± 0.68 |
| 19 | 1e-05 | ncc | 50.94 ± 0.69 |
| 19 | 0.1 | ncc | 50.80 ± 0.65 |