# KPCA rbf_g1 – cifar10

train 10000, test 10000, input features PCA (3072 -> 97), kernel rbf, gamma 0.005822 (1 gamma_0), degree 3, coef0 0.0

kernel matrix 1.9 s, eigen-decomposition 94.0 s, test projection 3.2 s, components kept 2000

| m | variance kept (%) | NCC CV (%) | NCC test (%) | 1-NN CV (%) | 1-NN test (%) |
|---|---|---|---|---|---|
| 2 | 14.1 | 17.40 ± 0.45 | 18.01 | 14.46 ± 1.07 | 14.21 |
| 10 | 30.5 | 27.65 ± 0.52 | 27.85 | 25.75 ± 0.29 | 25.43 |
| 30 | 42.2 | 29.42 ± 0.92 | 30.16 | 31.43 ± 1.20 | 31.82 |
| 100 | 55.1 | 30.30 ± 0.55 | 30.94 | 33.95 ± 0.52 | 34.42 |
| 300 | 66.9 | 30.62 ± 0.68 | 31.08 | 34.98 ± 0.55 | 35.01 |
| 1000 | 78.8 | 30.61 ± 0.74 | 31.12 | 35.09 ± 1.05 | 34.83 |
| 2000 | 86.1 | 30.65 ± 0.73 | 31.15 | 34.13 ± 1.04 | 33.86 |

![](spectrum.png)

![](kpca_2d.png)

![](kpca_knn.png)

Next step: python lda_step.py --kpca results\cifar10\kpca\rbf_g1