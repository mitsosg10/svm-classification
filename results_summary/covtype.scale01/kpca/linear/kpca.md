# KPCA linear – covtype.scale01

train 4900, test 2100, input features PCA (54 -> 19), kernel linear, gamma 0.6168 (1 gamma_0), degree 3, coef0 0.0

kernel matrix 0.1 s, eigen-decomposition 9.7 s, test projection 0.1 s, components kept 19

| m | variance kept (%) | NCC CV (%) | NCC test (%) | 1-NN CV (%) | 1-NN test (%) |
|---|---|---|---|---|---|
| 2 | 43.0 | 27.29 ± 0.81 | 28.48 | 55.31 ± 1.16 | 56.86 |
| 10 | 82.9 | 33.29 ± 1.92 | 35.67 | 68.49 ± 0.20 | 70.10 |
| 19 | 100.0 | 36.84 ± 2.56 | 39.52 | 70.14 ± 1.42 | 72.33 |

![](spectrum.png)

![](kpca_2d.png)

![](kpca_knn.png)

Next step: python lda_step.py --kpca results\covtype.scale01\kpca\linear