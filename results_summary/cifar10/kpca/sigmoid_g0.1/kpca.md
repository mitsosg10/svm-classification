# KPCA sigmoid_g0.1 – cifar10

train 10000, test 10000, input features PCA (3072 -> 97), kernel sigmoid, gamma 0.0005822 (0.1 gamma_0), degree 3, coef0 0.0

kernel matrix 1.9 s, eigen-decomposition 90.6 s, test projection 2.0 s, components kept 154

| m | variance kept (%) | NCC CV (%) | NCC test (%) | 1-NN CV (%) | 1-NN test (%) |
|---|---|---|---|---|---|
| 2 | 45.2 | 19.89 ± 0.59 | 20.44 | 14.77 ± 0.78 | 13.72 |
| 10 | 73.2 | 25.12 ± 0.73 | 25.99 | 26.55 ± 0.66 | 26.81 |
| 30 | 88.6 | 26.12 ± 1.06 | 27.25 | 31.61 ± 1.12 | 32.54 |
| 100 | 100.5 | 26.37 ± 1.05 | 27.46 | 31.60 ± 0.75 | 31.23 |
| 154 | 100.5 | 26.37 ± 1.05 | 27.46 | 31.60 ± 0.75 | 31.22 |

![](spectrum.png)

![](kpca_2d.png)

![](kpca_knn.png)

Next step: python lda_step.py --kpca results\cifar10\kpca\sigmoid_g0.1