# KPCA rbf_g3 – cifar10

train 10000, test 10000, input features PCA (3072 -> 97), kernel rbf, gamma 0.01747 (3 gamma_0), degree 3, coef0 0.0

kernel matrix 1.7 s, eigen-decomposition 87.0 s, test projection 3.2 s, components kept 2000

| m | variance kept (%) | NCC CV (%) | NCC test (%) | 1-NN CV (%) | 1-NN test (%) |
|---|---|---|---|---|---|
| 2 | 4.2 | 18.55 ± 0.51 | 18.87 | 14.74 ± 1.28 | 14.63 |
| 10 | 9.3 | 26.25 ± 0.40 | 26.90 | 23.23 ± 0.49 | 22.18 |
| 30 | 14.0 | 29.23 ± 0.41 | 29.87 | 27.90 ± 1.02 | 27.22 |
| 100 | 20.4 | 31.16 ± 0.55 | 31.63 | 30.95 ± 0.90 | 30.17 |
| 300 | 28.0 | 32.09 ± 0.71 | 32.38 | 32.63 ± 0.99 | 31.32 |
| 1000 | 40.4 | 32.87 ± 0.64 | 32.88 | 32.61 ± 0.85 | 27.47 |
| 2000 | 51.7 | 33.27 ± 0.56 | 32.98 | 35.36 ± 0.40 | 27.88 |

![](spectrum.png)

![](kpca_2d.png)

![](kpca_knn.png)

Next step: python lda_step.py --kpca results\cifar10\kpca\rbf_g3