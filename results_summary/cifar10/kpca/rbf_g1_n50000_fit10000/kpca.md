# KPCA rbf_g1_n50000_fit10000 – cifar10

train 50000, test 10000, input features PCA (3072 -> 99), kernel rbf, gamma 0.005834 (1 gamma_0), degree 3, coef0 0.0

kernel matrix 1.8 s, eigen-decomposition 86.4 s, test projection 3.1 s, components kept 2000

| m | variance kept (%) | NCC CV (%) | NCC test (%) | 1-NN CV (%) | 1-NN test (%) |
|---|---|---|---|---|---|
| 2 | 14.1 | 17.41 ± 0.45 | 17.96 | 14.44 ± 1.19 | 14.31 |
| 10 | 30.5 | 27.62 ± 0.53 | 27.88 | 25.75 ± 0.22 | 25.38 |
| 30 | 42.1 | 29.43 ± 0.87 | 30.27 | 31.32 ± 1.19 | 31.87 |
| 100 | 54.9 | 30.28 ± 0.54 | 30.94 | 33.90 ± 0.50 | 34.28 |
| 300 | 66.7 | 30.59 ± 0.71 | 31.07 | 34.83 ± 0.65 | 35.11 |
| 1000 | 78.6 | 30.61 ± 0.74 | 31.19 | 35.02 ± 0.98 | 34.88 |
| 2000 | 86.0 | 30.60 ± 0.73 | 31.17 | 34.21 ± 1.03 | 33.87 |

![](spectrum.png)

![](kpca_2d.png)

![](kpca_knn.png)

Next step: python lda_step.py --kpca results\cifar10\kpca\rbf_g1_n50000_fit10000