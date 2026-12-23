# KPCA poly_d3 – cifar10

train 10000, test 10000, input features PCA (3072 -> 97), kernel poly, gamma 0.005822 (1 gamma_0), degree 3, coef0 1.0

kernel matrix 3.5 s, eigen-decomposition 94.5 s, test projection 5.1 s, components kept 2000

| m | variance kept (%) | NCC CV (%) | NCC test (%) | 1-NN CV (%) | 1-NN test (%) |
|---|---|---|---|---|---|
| 2 | 24.0 | 17.45 ± 0.35 | 17.72 | 14.53 ± 0.93 | 14.14 |
| 10 | 42.1 | 24.08 ± 1.08 | 24.29 | 23.02 ± 0.60 | 22.91 |
| 30 | 55.8 | 25.63 ± 0.74 | 26.49 | 28.10 ± 1.20 | 28.39 |
| 100 | 70.1 | 26.48 ± 0.80 | 27.61 | 30.75 ± 0.93 | 31.54 |
| 300 | 82.3 | 26.72 ± 0.84 | 27.92 | 30.98 ± 1.62 | 30.89 |
| 1000 | 92.5 | 26.78 ± 0.73 | 28.00 | 30.68 ± 1.18 | 30.38 |
| 2000 | 96.5 | 26.76 ± 0.76 | 28.03 | 30.28 ± 1.21 | 29.79 |

![](spectrum.png)

![](kpca_2d.png)

![](kpca_knn.png)

Next step: python lda_step.py --kpca results\cifar10\kpca\poly_d3