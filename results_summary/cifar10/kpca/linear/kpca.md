# KPCA linear – cifar10

train 10000, test 10000, input features PCA (3072 -> 97), kernel linear, gamma 0.005822 (1 gamma_0), degree 3, coef0 0.0

kernel matrix 0.6 s, eigen-decomposition 79.2 s, test projection 0.6 s, components kept 97

| m | variance kept (%) | NCC CV (%) | NCC test (%) | 1-NN CV (%) | 1-NN test (%) |
|---|---|---|---|---|---|
| 2 | 45.0 | 19.90 ± 0.57 | 20.44 | 14.79 ± 0.74 | 13.69 |
| 10 | 72.8 | 25.14 ± 0.71 | 26.01 | 26.53 ± 0.75 | 26.81 |
| 30 | 88.2 | 26.13 ± 1.06 | 27.27 | 31.59 ± 1.15 | 32.54 |
| 97 | 100.0 | 26.36 ± 1.03 | 27.46 | 31.61 ± 0.74 | 31.21 |

![](spectrum.png)

![](kpca_2d.png)

![](kpca_knn.png)

Next step: python lda_step.py --kpca results\cifar10\kpca\linear