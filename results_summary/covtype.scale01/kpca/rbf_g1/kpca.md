# KPCA rbf_g1 – covtype.scale01

train 4900, test 2100, input features PCA (54 -> 19), kernel rbf, gamma 0.6168 (1 gamma_0), degree 3, coef0 0.0

kernel matrix 0.4 s, eigen-decomposition 11.9 s, test projection 0.4 s, components kept 3000

| m | variance kept (%) | NCC CV (%) | NCC test (%) | 1-NN CV (%) | 1-NN test (%) |
|---|---|---|---|---|---|
| 2 | 26.4 | 16.35 ± 0.92 | 15.52 | 54.35 ± 2.17 | 55.43 |
| 10 | 58.8 | 31.29 ± 1.44 | 34.14 | 65.41 ± 1.49 | 65.29 |
| 30 | 86.0 | 38.02 ± 1.07 | 39.81 | 66.35 ± 0.83 | 69.33 |
| 100 | 97.9 | 39.92 ± 1.05 | 42.90 | 67.80 ± 1.68 | 70.14 |
| 300 | 99.8 | 40.22 ± 0.98 | 42.90 | 69.78 ± 1.63 | 72.05 |
| 1000 | 100.0 | 40.24 ± 1.00 | 42.90 | 70.14 ± 1.42 | 72.33 |
| 3000 | 100.0 | 40.24 ± 1.00 | 42.90 | 70.14 ± 1.42 | 72.33 |

![](spectrum.png)

![](kpca_2d.png)

![](kpca_knn.png)

Next step: python lda_step.py --kpca results\covtype.scale01\kpca\rbf_g1