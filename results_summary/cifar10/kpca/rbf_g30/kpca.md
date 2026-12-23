# KPCA rbf_g30 – cifar10

train 10000, test 10000, input features PCA (3072 -> 97), kernel rbf, gamma 0.1747 (30 gamma_0), degree 3, coef0 0.0

kernel matrix 1.9 s, eigen-decomposition 82.3 s, test projection 3.0 s, components kept 2000

| m | variance kept (%) | NCC CV (%) | NCC test (%) | 1-NN CV (%) | 1-NN test (%) |
|---|---|---|---|---|---|
| 2 | 0.0 | 12.09 ± 0.27 | 11.81 | 13.09 ± 1.11 | 12.95 |
| 10 | 0.1 | 12.72 ± 0.41 | 11.90 | 14.28 ± 0.63 | 10.30 |
| 30 | 0.4 | 12.74 ± 0.34 | 11.81 | 16.06 ± 1.51 | 10.28 |
| 100 | 1.2 | 15.77 ± 0.28 | 12.28 | 18.78 ± 1.05 | 10.77 |
| 300 | 3.2 | 17.88 ± 0.27 | 12.13 | 21.92 ± 1.03 | 12.62 |
| 1000 | 10.2 | 21.56 ± 0.56 | 11.12 | 24.78 ± 0.52 | 11.91 |
| 2000 | 20.2 | 25.36 ± 0.55 | 10.96 | 27.32 ± 0.93 | 10.22 |

![](spectrum.png)

![](kpca_2d.png)

![](kpca_knn.png)

Next step: python lda_step.py --kpca results\cifar10\kpca\rbf_g30