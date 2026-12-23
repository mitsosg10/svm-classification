# KPCA rbf_g30 – covtype.scale01

train 4900, test 2100, input features PCA (54 -> 19), kernel rbf, gamma 18.5 (30 gamma_0), degree 3, coef0 0.0

kernel matrix 0.4 s, eigen-decomposition 10.2 s, test projection 0.4 s, components kept 3000

| m | variance kept (%) | NCC CV (%) | NCC test (%) | 1-NN CV (%) | 1-NN test (%) |
|---|---|---|---|---|---|
| 2 | 4.0 | 9.59 ± 0.94 | 8.76 | 44.65 ± 1.34 | 46.81 |
| 10 | 12.3 | 17.90 ± 2.36 | 18.14 | 51.00 ± 2.08 | 50.81 |
| 30 | 24.6 | 30.02 ± 2.08 | 29.48 | 55.98 ± 1.18 | 55.90 |
| 100 | 45.2 | 45.82 ± 1.80 | 46.43 | 60.96 ± 0.63 | 63.14 |
| 300 | 68.5 | 57.65 ± 1.50 | 58.62 | 64.61 ± 1.85 | 68.14 |
| 1000 | 91.2 | 59.92 ± 1.48 | 61.29 | 69.10 ± 0.98 | 70.76 |
| 3000 | 99.7 | 60.18 ± 1.54 | 61.71 | 70.12 ± 1.50 | 72.33 |

![](spectrum.png)

![](kpca_2d.png)

![](kpca_knn.png)

Next step: python lda_step.py --kpca results\covtype.scale01\kpca\rbf_g30