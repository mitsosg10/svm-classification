"""
Kernel PCA + Linear Discriminant Analysis (KPCA+LDA), written from scratch with NumPy.

Pipeline for K classes
  1. KPCA   : kernel matrix K (n x n) of the training samples, centred in feature space,
              eigen-decomposition, projection on the m leading kernel principal components.
  2. LDA    : on the m KPCA features, directions w that maximise
                  J(w) = (w^T S_b w) / (w^T S_w w)
              -> generalised eigenproblem S_b w = lambda (S_w + eps I) w, at most K-1 directions.
  3. Classifier in the (K-1)-dimensional LDA space: nearest class centroid or k-NN.

The linear kernel K(x,z) = x.z gives ordinary PCA + LDA.
"""
from __future__ import annotations

import time
import numpy as np

from classifiers import squared_euclidean, NearestCentroid, NearestNeighbor


# --------------------------------------------------------------------------
# Kernels
# --------------------------------------------------------------------------
def kernel_matrix(A, B, kind="rbf", gamma=1.0, degree=3, coef0=1.0):
    """K[i, j] = k(A_i, B_j).  Same kernels and parameters as LIBSVM (-t 0..3)."""
    if kind == "linear":
        return A @ B.T
    if kind == "rbf":
        D = squared_euclidean(A, B)
        np.multiply(D, -gamma, out=D)
        return np.exp(D, out=D)
    if kind == "poly":
        return (gamma * (A @ B.T) + coef0) ** degree
    if kind == "sigmoid":
        return np.tanh(gamma * (A @ B.T) + coef0)
    raise ValueError(kind)


# --------------------------------------------------------------------------
# Kernel PCA
# --------------------------------------------------------------------------
class KernelPCA:
    """
    Kernel PCA (Schoelkopf, Smola, Mueller 1998).

    phi(x) is never computed. With the centred kernel matrix
        Kc = K - 1_n K - K 1_n + 1_n K 1_n          (1_n: n x n matrix with all entries 1/n)
    the eigenproblem  Kc v = lambda v  gives the principal components in feature space:
    the projection of a sample x on component k is
        z_k(x) = sum_i alpha_ik kc(x_i, x),   alpha_k = v_k / sqrt(lambda_k)
    so that each component has unit length in feature space.
    """

    def __init__(self, kind="rbf", gamma=1.0, degree=3, coef0=1.0, n_components=1000):
        self.kind, self.gamma, self.degree, self.coef0 = kind, gamma, degree, coef0
        self.n_components = n_components

    def _k(self, A, B):
        return kernel_matrix(A, B, self.kind, self.gamma, self.degree, self.coef0)

    def fit(self, X):
        t0 = time.perf_counter()
        self.X_ = np.ascontiguousarray(X, dtype=np.float64)
        n = len(X)
        K = self._k(self.X_, self.X_)
        self.time_kernel_ = time.perf_counter() - t0

        # centring in feature space (in place, no extra n x n matrix)
        self.col_mean_ = K.mean(axis=0)                 # (1/n) sum_i k(x_i, x_j)
        self.all_mean_ = float(self.col_mean_.mean())   # (1/n^2) sum_ij k(x_i, x_j)
        K -= self.col_mean_[None, :]
        K -= self.col_mean_[:, None]
        K += self.all_mean_
        self.total_variance_ = float(np.trace(K)) / n   # variance of phi(x) around its mean

        t1 = time.perf_counter()
        lam, V = np.linalg.eigh(K)                      # ascending eigenvalues
        del K
        lam, V = lam[::-1], V[:, ::-1]
        keep = lam > 1e-10 * lam[0]                     # drop zero / negative (numerical) ones
        m = int(min(self.n_components, keep.sum()))
        self.eigenvalues_ = lam[:m]
        self.alphas_ = V[:, :m] / np.sqrt(lam[:m])      # alpha_k = v_k / sqrt(lambda_k)
        self.train_proj_ = V[:, :m] * np.sqrt(lam[:m])  # z_k(x_i) = sqrt(lambda_k) v_ik
        self.explained_ = self.eigenvalues_ / n / self.total_variance_
        self.time_eig_ = time.perf_counter() - t1
        self.fit_time_ = time.perf_counter() - t0
        return self

    def transform(self, X, m=None, batch=4000):
        """Project new samples: centre their kernel row with the TRAINING means."""
        m = m or self.alphas_.shape[1]
        out = np.empty((len(X), m))
        for s in range(0, len(X), batch):
            Kt = self._k(np.asarray(X[s:s + batch], dtype=np.float64), self.X_)
            Kt -= Kt.mean(axis=1, keepdims=True)
            Kt -= self.col_mean_[None, :]
            Kt += self.all_mean_
            out[s:s + batch] = Kt @ self.alphas_[:, :m]
        return out


# --------------------------------------------------------------------------
# Linear Discriminant Analysis
# --------------------------------------------------------------------------
class LDA:
    """
    Fisher LDA for K classes.
        S_w = sum_c sum_{i in c} (z_i - mu_c)(z_i - mu_c)^T      within-class scatter
        S_b = sum_c n_c (mu_c - mu)(mu_c - mu)^T                 between-class scatter
    Directions: eigenvectors of  S_b w = lambda (S_w + eps * tr(S_w)/d * I) w.
    The regularisation eps keeps S_w invertible when the KPCA dimension is large.
    rank(S_b) <= K-1, so at most K-1 useful directions.
    """

    def __init__(self, reg=1e-3, n_components=None):
        self.reg, self.n_components = reg, n_components

    def fit(self, Z, y):
        from scipy.linalg import eigh
        self.classes_ = np.unique(y)
        d = Z.shape[1]
        mu = Z.mean(axis=0)
        Sw = np.zeros((d, d)); Sb = np.zeros((d, d))
        for c in self.classes_:
            Zc = Z[y == c]
            mc = Zc.mean(axis=0)
            D = Zc - mc
            Sw += D.T @ D
            Sb += len(Zc) * np.outer(mc - mu, mc - mu)
        Sw_reg = Sw + self.reg * np.trace(Sw) / d * np.eye(d)
        lam, W = eigh(Sb, Sw_reg)                        # generalised, ascending
        k = self.n_components or (len(self.classes_) - 1)
        k = min(k, d)
        self.eigenvalues_ = lam[::-1][:k]                # Fisher ratio of each direction
        self.W_ = W[:, ::-1][:, :k]
        return self

    def transform(self, Z):
        return Z @ self.W_


# --------------------------------------------------------------------------
# Full model
# --------------------------------------------------------------------------
def make_classifier(name):
    """'ncc' = nearest class centroid, '<k>nn' = k-nearest neighbour (in LDA space)."""
    if name == "ncc":
        return NearestCentroid()
    return NearestNeighbor(k=int(name[:-2]))


class KPCALDA:
    """KPCA (m components) -> LDA (K-1 directions) -> classifier in the LDA space."""

    def __init__(self, kind="rbf", gamma=1.0, degree=3, coef0=1.0,
                 n_components=300, reg=1e-3, clf="ncc"):
        self.kind, self.gamma, self.degree, self.coef0 = kind, gamma, degree, coef0
        self.n_components, self.reg, self.clf = n_components, reg, clf

    def fit(self, X, y):
        t0 = time.perf_counter()
        self.kpca_ = KernelPCA(self.kind, self.gamma, self.degree, self.coef0,
                               self.n_components).fit(X)
        Z = self.kpca_.train_proj_
        t1 = time.perf_counter()
        self.lda_ = LDA(self.reg).fit(Z, y)
        self.U_train_ = self.lda_.transform(Z)
        self.clf_ = make_classifier(self.clf).fit(self.U_train_, y)
        self.time_lda_ = time.perf_counter() - t1
        self.fit_time_ = time.perf_counter() - t0
        return self

    def embed(self, X):
        """LDA coordinates of new samples (K-1 numbers each)."""
        return self.lda_.transform(self.kpca_.transform(X))

    def predict(self, X):
        return self.clf_.predict(self.embed(X))
