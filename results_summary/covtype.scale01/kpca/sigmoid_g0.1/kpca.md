# KPCA sigmoid_g0.1 – covtype.scale01

train 4900, test 2100, input features PCA (54 -> 19), kernel sigmoid, gamma 0.06168 (0.1 gamma_0), degree 3, coef0 0.0

kernel matrix 0.4 s, eigen-decomposition 9.8 s, test projection 0.2 s, components kept 281

| m | variance kept (%) | NCC CV (%) | NCC test (%) | 1-NN CV (%) | 1-NN test (%) |
|---|---|---|---|---|---|
| 2 | 43.1 | 27.24 ± 0.91 | 28.43 | 55.49 ± 1.17 | 57.10 |
| 10 | 83.0 | 33.24 ± 1.90 | 35.71 | 68.43 ± 0.19 | 70.19 |
| 30 | 100.1 | 36.86 ± 2.58 | 39.52 | 70.14 ± 1.42 | 72.33 |
| 100 | 100.1 | 36.86 ± 2.58 | 39.52 | 70.14 ± 1.42 | 72.33 |
| 281 | 100.1 | 36.86 ± 2.58 | 39.52 | 70.14 ± 1.42 | 72.33 |

![](spectrum.png)

![](kpca_2d.png)

![](kpca_knn.png)

Next step: python lda_step.py --kpca results\covtype.scale01\kpca\sigmoid_g0.1