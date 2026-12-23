# KPCA rbf_g1_n50000_fit20000 – cifar10

train 50000, test 10000, input features PCA (3072 -> 99), kernel rbf, gamma 0.005834 (1 gamma_0), degree 3, coef0 0.0

kernel matrix 7.7 s, eigen-decomposition 649.4 s, test projection 6.4 s, components kept 2000

| m | variance kept (%) | NCC CV (%) | NCC test (%) | 1-NN CV (%) | 1-NN test (%) |
|---|---|---|---|---|---|
| 2 | 13.9 | 17.49 ± 0.72 | 17.93 | 13.96 ± 0.25 | 14.72 |
| 10 | 30.4 | 27.63 ± 0.53 | 27.85 | 25.26 ± 0.38 | 25.07 |
| 30 | 41.9 | 29.41 ± 0.93 | 30.16 | 31.31 ± 1.29 | 31.62 |
| 100 | 54.6 | 30.28 ± 0.55 | 30.93 | 33.74 ± 0.30 | 33.89 |
| 300 | 66.0 | 30.51 ± 0.70 | 31.07 | 34.68 ± 0.36 | 35.00 |
| 1000 | 76.7 | 30.60 ± 0.77 | 31.20 | 35.11 ± 1.05 | 35.07 |
| 2000 | 82.7 | 30.62 ± 0.73 | 31.20 | 34.44 ± 1.14 | 34.63 |

![](spectrum.png)

![](kpca_2d.png)

![](kpca_knn.png)

Next step: python lda_step.py --kpca results\cifar10\kpca\rbf_g1_n50000_fit20000