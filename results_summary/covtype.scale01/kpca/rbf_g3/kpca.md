# KPCA rbf_g3 – covtype.scale01

train 4900, test 2100, input features PCA (54 -> 19), kernel rbf, gamma 1.85 (3 gamma_0), degree 3, coef0 0.0

kernel matrix 0.4 s, eigen-decomposition 10.1 s, test projection 0.4 s, components kept 3000

| m | variance kept (%) | NCC CV (%) | NCC test (%) | 1-NN CV (%) | 1-NN test (%) |
|---|---|---|---|---|---|
| 2 | 15.7 | 15.73 ± 0.70 | 15.62 | 56.12 ± 2.41 | 53.24 |
| 10 | 41.3 | 29.59 ± 2.18 | 30.71 | 60.12 ± 1.49 | 60.48 |
| 30 | 68.5 | 39.96 ± 1.55 | 40.43 | 62.16 ± 1.71 | 64.00 |
| 100 | 90.8 | 48.94 ± 1.10 | 49.81 | 65.22 ± 1.42 | 68.00 |
| 300 | 98.5 | 49.45 ± 1.09 | 49.90 | 68.39 ± 1.68 | 70.76 |
| 1000 | 99.9 | 49.43 ± 1.09 | 49.95 | 70.08 ± 1.47 | 72.24 |
| 3000 | 100.0 | 49.43 ± 1.09 | 49.95 | 70.14 ± 1.42 | 72.33 |

![](spectrum.png)

![](kpca_2d.png)

![](kpca_knn.png)

Next step: python lda_step.py --kpca results\covtype.scale01\kpca\rbf_g3