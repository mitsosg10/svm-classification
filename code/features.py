"""
features.py - Feature extraction with PCA (implemented from scratch)
=====================================================================

Principal Component Analysis
----------------------------
Given training data X (n samples x d features):

1. Center:          Xc = X - mu,           mu = mean of the training rows
2. Covariance:      S  = Xc^T Xc / (n-1)   (d x d, symmetric, positive semi-definite)
3. Eigen-decompose: S v_i = lambda_i v_i,  lambda_1 >= lambda_2 >= ... >= 0
4. lambda_i is the variance of the data along direction v_i.
   Fraction of "information" (variance) kept by the first k components:
        r(k) = (lambda_1 + ... + lambda_k) / (lambda_1 + ... + lambda_d)
   We choose the smallest k with r(k) >= 0.90  (assignment: keep > 90%).
5. Project:         Z = (X - mu) W,        W = [v_1 ... v_k]  (d x k)
   Reconstruction:  X_hat = Z W^T + mu     (used to *visualise* what is lost)

Why the covariance route and not SVD of X?  For CIFAR-10 n = 50,000 and
d = 3,072: S is only 3072 x 3072 (36 MB), its eigen-decomposition takes a few
seconds, while a full SVD of the 50,000 x 3,072 matrix needs far more memory.
Both give the same components (the right singular vectors of Xc are the
eigenvectors of S, and lambda_i = sigma_i^2 / (n-1)).

IMPORTANT: mu and W are learned on the TRAINING set only and then applied to
the test set; otherwise information from the test set leaks into training.
"""
from __future__ import annotations

import time

import numpy as np


class PCA:
    def __init__(self, variance_to_keep: float | None = 0.90,
                 n_components: int | None = None, whiten: bool = False):
        if variance_to_keep is None and n_components is None:
            raise ValueError("give variance_to_keep or n_components")
        self.variance_to_keep = variance_to_keep
        self.n_components = n_components
        self.whiten = whiten

    def fit(self, X: np.ndarray) -> "PCA":
        t0 = time.perf_counter()
        X = X.astype(np.float64, copy=False)
        n = X.shape[0]
        self.mean_ = X.mean(axis=0)
        Xc = X - self.mean_
        S = (Xc.T @ Xc) / (n - 1)                     # covariance matrix
        eigvals, eigvecs = np.linalg.eigh(S)           # ascending order
        order = np.argsort(eigvals)[::-1]              # -> descending
        eigvals = np.clip(eigvals[order], 0, None)
        eigvecs = eigvecs[:, order]

        self.all_eigenvalues_ = eigvals
        self.explained_variance_ratio_all_ = eigvals / eigvals.sum()
        self.cumulative_ratio_ = np.cumsum(self.explained_variance_ratio_all_)

        if self.n_components is None:
            k = int(np.searchsorted(self.cumulative_ratio_, self.variance_to_keep) + 1)
        else:
            k = int(self.n_components)
        self.k_ = k
        self.components_ = eigvecs[:, :k].astype(np.float32)   # (d, k)
        self.eigenvalues_ = eigvals[:k]
        self.kept_variance_ = float(self.cumulative_ratio_[k - 1])
        self.mean_ = self.mean_.astype(np.float32)
        self.fit_time_ = time.perf_counter() - t0
        return self

    def transform(self, X: np.ndarray) -> np.ndarray:
        Z = (X - self.mean_) @ self.components_
        if self.whiten:                                 # unit variance per component
            Z = Z / np.sqrt(self.eigenvalues_ + 1e-12).astype(np.float32)
        return Z.astype(np.float32)

    def inverse_transform(self, Z: np.ndarray) -> np.ndarray:
        if self.whiten:
            Z = Z * np.sqrt(self.eigenvalues_).astype(np.float32)
        return Z @ self.components_.T + self.mean_

    def fit_transform(self, X):
        return self.fit(X).transform(X)

    def describe(self) -> str:
        d = self.components_.shape[0]
        return (f"PCA: {d} -> {self.k_} dimensions, kept variance "
                f"{100 * self.kept_variance_:.2f}% (fit in {self.fit_time_:.1f}s)")


def gamma_scale(Z: np.ndarray) -> float:
    """
    Reference value for the RBF width:  gamma_0 = 1 / (n_features * Var(Z)).

    With this choice gamma * ||x - y||^2 is ~ 2 on average for two random
    samples, i.e. the kernel exp(-gamma ||x-y||^2) is neither ~1 for every
    pair (gamma too small -> almost linear) nor ~0 (gamma too large -> the
    classifier just memorises the training points).  The grid search then
    explores multiples of gamma_0.  (Same rule as scikit-learn's gamma='scale'.)
    LIBSVM's own default is 1/n_features, which ignores the data scale.
    """
    return float(1.0 / (Z.shape[1] * Z.var()))
