# KPCA poly_d3 – covtype.scale01

train 4900, test 2100, input features PCA (54 -> 19), kernel poly, gamma 0.6168 (1 gamma_0), degree 3, coef0 1.0

kernel matrix 0.8 s, eigen-decomposition 9.9 s, test projection 0.4 s, components kept 969

| m | variance kept (%) | NCC CV (%) | NCC test (%) | 1-NN CV (%) | 1-NN test (%) |
|---|---|---|---|---|---|
| 2 | 27.3 | 28.06 ± 0.56 | 28.48 | 57.14 ± 1.69 | 59.86 |
| 10 | 63.8 | 30.67 ± 1.31 | 32.38 | 65.53 ± 0.26 | 67.43 |
| 30 | 90.4 | 37.78 ± 1.18 | 40.00 | 67.24 ± 0.78 | 70.81 |
| 100 | 99.2 | 39.16 ± 1.17 | 41.76 | 68.84 ± 1.41 | 71.10 |
| 300 | 100.0 | 39.27 ± 1.12 | 41.90 | 70.29 ± 1.44 | 72.48 |
| 969 | 100.0 | 39.27 ± 1.12 | 41.95 | 70.31 ± 1.40 | 72.48 |

![](spectrum.png)

![](kpca_2d.png)

![](kpca_knn.png)

Next step: python lda_step.py --kpca results\covtype.scale01\kpca\poly_d3