"""
classifiers.py - The classifiers that are compared
===================================================

1. NearestNeighbor  (k-NN, k=1 is the classic Nearest Neighbor)  - from scratch
2. NearestCentroid  (Nearest Class Centroid / Nearest Class Mean) - from scratch
3. LibSVMClassifier (Support Vector Machine)  - wrapper around the official
   LIBSVM library of C.-C. Chang and C.-J. Lin (pip package `libsvm-official`).

All three expose the same interface:   fit(X, y)   predict(X)
so that experiments.py can treat them identically.
"""
from __future__ import annotations

import contextlib
import os
import sys
import tempfile

import numpy as np


@contextlib.contextmanager
def capture_c_stderr():
    """
    Redirect file descriptor 2 (C-level stderr) to a temporary file while the
    block runs, then return what was written in out["text"].  Python's
    sys.stderr cannot catch output of C libraries, so we work at the fd level.
    If redirection is impossible (unusual consoles), it silently does nothing.
    """
    out = {"text": ""}
    try:
        sys.stderr.flush()
        saved = os.dup(2)
    except OSError:
        yield out
        return
    with tempfile.TemporaryFile() as tmp:
        os.dup2(tmp.fileno(), 2)
        try:
            yield out
        finally:
            os.dup2(saved, 2)
            os.close(saved)
            tmp.seek(0)
            out["text"] = tmp.read().decode(errors="replace")


# --------------------------------------------------------------------------
# Distance helper
# --------------------------------------------------------------------------
def squared_euclidean(A: np.ndarray, B: np.ndarray, B_sq: np.ndarray | None = None):
    """
    ||a - b||^2 = ||a||^2 - 2 a.b + ||b||^2  for all pairs, computed with one
    matrix product (BLAS) instead of a python double loop.  Result (len(A), len(B)).
    """
    A_sq = np.einsum("ij,ij->i", A, A)[:, None]
    if B_sq is None:
        B_sq = np.einsum("ij,ij->i", B, B)
    D = A_sq - 2.0 * (A @ B.T) + B_sq[None, :]
    np.maximum(D, 0, out=D)          # remove tiny negative values from round-off
    return D


# --------------------------------------------------------------------------
# k-Nearest Neighbor
# --------------------------------------------------------------------------
class NearestNeighbor:
    """
    "Training" = storing the training set (lazy learner, no model).
    Prediction for x: find the k training samples with smallest Euclidean
    distance and take a majority vote of their labels.  Ties are broken in
    favour of the class whose voters are closest (for k=1 there are no ties).

    Cost: O(n_train * d) per test sample -> the expensive classifier at test time.
    Note: with k=1 the TRAINING accuracy is always 100% (each point is its own
    nearest neighbour), so training accuracy says nothing for 1-NN.
    """

    def __init__(self, k: int = 1, batch_size: int = 512):
        self.k = k
        self.batch_size = batch_size

    def fit(self, X, y):
        self.X_ = np.ascontiguousarray(X, dtype=np.float32)
        self.y_ = np.asarray(y)
        self.X_sq_ = np.einsum("ij,ij->i", self.X_, self.X_)
        self.n_classes_ = int(self.y_.max()) + 1
        return self

    def predict(self, X):
        X = np.asarray(X, dtype=np.float32)
        out = np.empty(len(X), dtype=self.y_.dtype)
        # batches keep memory low: at most ~50M distances (200 MB) per batch, so that
        # even 174k test x 407k training samples (full covtype) fit in memory
        bs = int(max(16, min(self.batch_size, 50_000_000 // max(1, len(self.X_)))))
        for s in range(0, len(X), bs):
            D = squared_euclidean(X[s:s + bs], self.X_, self.X_sq_)
            if self.k == 1:
                out[s:s + len(D)] = self.y_[np.argmin(D, axis=1)]
                continue
            idx = np.argpartition(D, self.k, axis=1)[:, :self.k]       # k nearest (unsorted)
            dist = np.take_along_axis(D, idx, axis=1)
            labels = self.y_[idx]
            for i in range(len(D)):
                votes = np.bincount(labels[i], minlength=self.n_classes_).astype(float)
                # tie-break: subtract a tiny amount proportional to the mean distance
                mean_d = np.array([dist[i][labels[i] == c].mean() if votes[c] else np.inf
                                   for c in range(self.n_classes_)])
                out[s + i] = np.argmax(votes - 1e-9 * mean_d)
        return out


def knn_vote_share(nn: "NearestNeighbor", X, positive=1):
    """2-class score for ROC curves: share of the k nearest neighbours that belong to
    `positive` (0..1). Uses the same distances as NearestNeighbor.predict."""
    X = np.asarray(X, dtype=np.float32)
    out = np.empty(len(X))
    bs = int(max(16, min(nn.batch_size, 50_000_000 // max(1, len(nn.X_)))))
    for s in range(0, len(X), bs):
        D = squared_euclidean(X[s:s + bs], nn.X_, nn.X_sq_)
        k = min(nn.k, D.shape[1])
        idx = np.argpartition(D, k - 1, axis=1)[:, :k]
        out[s:s + len(D)] = (nn.y_[idx] == positive).mean(1)
    return out


# --------------------------------------------------------------------------
# Nearest Class Centroid
# --------------------------------------------------------------------------
class NearestCentroid:
    """
    Training: compute the mean vector (centroid) m_c of every class c.
    Prediction: assign x to the class with the closest centroid,
                y(x) = argmin_c ||x - m_c||^2.
    Equivalent to a LINEAR classifier: ||x-m_c||^2 = ||x||^2 - 2 m_c.x + ||m_c||^2,
    and ||x||^2 is common to all classes, so the decision boundaries between two
    classes are hyperplanes (perpendicular bisectors of the centroids).
    Very fast, but each class is described by one point only -> it fails when a
    class is multi-modal (e.g. "cars" seen from the front and from the side).
    """

    def fit(self, X, y):
        y = np.asarray(y)
        self.classes_ = np.unique(y)
        self.centroids_ = np.stack([X[y == c].mean(axis=0) for c in self.classes_]).astype(np.float32)
        return self

    def predict(self, X):
        D = squared_euclidean(np.asarray(X, dtype=np.float32), self.centroids_)
        return self.classes_[np.argmin(D, axis=1)]


# --------------------------------------------------------------------------
# Support Vector Machine via LIBSVM
# --------------------------------------------------------------------------
KERNEL_CODES = {"linear": 0, "poly": 1, "rbf": 2, "sigmoid": 3}


class LibSVMClassifier:
    """
    C-SVC of LIBSVM (option -s 0).  Kernels (option -t):
        linear  : K(x,z) = x.z
        poly    : K(x,z) = (gamma x.z + coef0)^degree
        rbf     : K(x,z) = exp(-gamma ||x - z||^2)
        sigmoid : K(x,z) = tanh(gamma x.z + coef0)

    Multi-class: LIBSVM uses ONE-VS-ONE internally: it trains K(K-1)/2 binary
    SVMs (45 for 10 classes) and predicts by majority voting.

    Parameters map 1-to-1 to the LIBSVM command-line options:
        C -> -c, gamma -> -g, degree -> -d, coef0 -> -r,
        cache_mb -> -m (kernel cache, bigger = faster), shrinking -> -h,
        tol -> -e (stopping tolerance of the SMO solver).
    """

    def __init__(self, kernel="rbf", C=1.0, gamma=None, degree=3, coef0=0.0,
                 cache_mb=1000, shrinking=True, tol=1e-3, class_weight=None):
        self.class_weight = class_weight      # {label: w} -> LIBSVM -w<label> w  (C_label = w*C)
        self.kernel = kernel
        self.C = C
        self.gamma = gamma
        self.degree = degree
        self.coef0 = coef0
        self.cache_mb = cache_mb
        self.shrinking = shrinking
        self.tol = tol

    def options(self) -> str:
        opts = f"-s 0 -t {KERNEL_CODES[self.kernel]} -c {self.C:g} -m {self.cache_mb} " \
               f"-h {int(self.shrinking)} -e {self.tol:g} -q"
        if self.kernel != "linear":
            if self.gamma is not None:
                opts += f" -g {self.gamma:g}"
        if self.kernel in ("poly", "sigmoid"):
            opts += f" -r {self.coef0:g}"
        if self.kernel == "poly":
            opts += f" -d {self.degree}"
        for lab, w in (self.class_weight or {}).items():
            opts += f" -w{int(lab)} {w:g}"
        return opts

    def fit(self, X, y):
        from libsvm.svmutil import svm_problem, svm_parameter, svm_train
        X = np.ascontiguousarray(X, dtype=np.float64)
        prob = svm_problem(np.asarray(y, dtype=np.float64), X)
        # LIBSVM's C code writes "WARNING: reaching max number of iterations" straight
        # to stderr (the -q flag does not silence it). We capture it to know WHICH
        # model did not converge, instead of an anonymous warning in the console.
        with capture_c_stderr() as err:
            self.model_ = svm_train(prob, svm_parameter(self.options()))
        self.n_max_iter_warnings_ = err["text"].count("reaching max number of iterations")
        self.converged_ = self.n_max_iter_warnings_ == 0
        other = err["text"].replace("WARNING: reaching max number of iterations", "").strip()
        if other:
            print(other, file=sys.stderr)
        return self

    def predict(self, X):
        from libsvm.svmutil import svm_predict
        X = np.ascontiguousarray(X, dtype=np.float64)
        dummy = np.zeros(len(X))
        labels, _, _ = svm_predict(dummy, X, self.model_, "-q")
        return np.asarray(labels, dtype=np.int64)

    def decision_function(self, X):
        """
        Binary problems only: f(x) = sum_i a_i y_i K(x_i, x) + b.
        Oriented so that f(x) > 0 means class 1, f(x) < 0 class 0.
        |f(x)| = 1 is the margin; |f(x)| < 1 means the point lies inside the margin.
        """
        from libsvm.svmutil import svm_predict
        labels = self.model_.get_labels()
        if len(labels) != 2:
            raise ValueError("decision_function is only defined here for 2 classes")
        X = np.ascontiguousarray(X, dtype=np.float64)
        _, _, dec = svm_predict(np.zeros(len(X)), X, self.model_, "-q")
        dec = np.asarray(dec, dtype=np.float64).ravel()
        # LIBSVM: positive value -> labels[0]. Flip so positive -> class 1.
        return dec if int(labels[0]) == 1 else -dec

    @property
    def support_indices(self) -> np.ndarray:
        """Indices (0-based) of the training samples that are support vectors."""
        return np.asarray(self.model_.get_sv_indices(), dtype=np.int64) - 1

    @property
    def n_support_vectors(self) -> int:
        return int(self.model_.get_nr_sv())

    def save(self, path: str):
        from libsvm.svmutil import svm_save_model
        svm_save_model(path, self.model_)

    def __repr__(self):
        return f"LibSVM({self.options()})"


# --------------------------------------------------------------------------
# One-vs-Rest (one-vs-all) built from binary LIBSVM models
# --------------------------------------------------------------------------
class OneVsRestSVM:
    """
    LIBSVM itself always uses ONE-VS-ONE for multi-class problems (K(K-1)/2 = 45 SVMs
    for 10 classes, each trained on the images of only 2 classes, prediction by voting).

    This class implements the alternative, ONE-VS-REST (a.k.a. one-vs-all):
      * K binary SVMs (10 for CIFAR-10). SVM_c is trained on ALL training images,
        label 1 for class c and 0 for every other class.
      * Prediction: compute the decision value f_c(x) of every SVM and choose
            y(x) = argmax_c f_c(x)
        i.e. the class whose SVM puts x furthest on its positive side.
        (Voting would leave ties / "unclassifiable" regions: x may be claimed by
        several SVMs or by none - argmax of the continuous scores resolves that.)

    Differences to one-vs-one worth discussing:
      * Each binary problem is IMBALANCED (1 : K-1, e.g. 5,000 vs 45,000). Without
        correction the SVM tends to say "rest". balanced=True sets
        C_pos = (K-1)*C via LIBSVM's -w1 option so both sides weigh the same.
      * Each SVM sees all n samples (vs ~2n/K in OvO) and SMO costs ~n^2..n^3, so
        OvR training is usually SLOWER although it trains fewer SVMs (10 vs 45).
      * The decision values of different SVMs are not calibrated against each other
        (each SVM has its own scale), which is a known weakness of argmax-OvR.
    The same kernel/C/gamma is used for every binary SVM.
    """

    def __init__(self, balanced=False, **svm_params):
        self.balanced = balanced
        self.svm_params = svm_params
        self.kernel = svm_params.get("kernel", "rbf")
        self.C = svm_params.get("C", 1.0)

    def fit(self, X, y):
        import time
        y = np.asarray(y)
        self.classes_ = np.unique(y)
        K = len(self.classes_)
        self.models_, self.fit_times_ = [], []
        for c in self.classes_:
            yb = (y == c).astype(np.int64)
            w = {1: (K - 1.0)} if self.balanced else None
            t0 = time.perf_counter()
            m = LibSVMClassifier(class_weight=w, **self.svm_params).fit(X, yb)
            self.fit_times_.append(time.perf_counter() - t0)
            self.models_.append(m)
        self.converged_ = all(m.converged_ for m in self.models_)
        return self

    def decision_matrix(self, X):
        """(n_samples, K) matrix of f_c(x); positive = 'looks like class c'."""
        return np.stack([m.decision_function(X) for m in self.models_], axis=1)

    def predict(self, X):
        return self.classes_[np.argmax(self.decision_matrix(X), axis=1)]

    @property
    def n_support_vectors(self) -> int:
        """Distinct training images that are SVs in at least one binary SVM."""
        return len(np.unique(np.concatenate([m.support_indices for m in self.models_])))

    @property
    def n_support_vectors_total(self) -> int:
        """Sum over the K SVMs (an image can be an SV of several SVMs)."""
        return int(sum(m.n_support_vectors for m in self.models_))

    def options(self) -> str:
        o = self.models_[0].options() if hasattr(self, "models_") else \
            LibSVMClassifier(**self.svm_params).options()
        return f"one-vs-rest x{len(getattr(self, 'classes_', []))}: " + \
            o.split(" -w")[0] + (" (balanced -w1 K-1)" if self.balanced else "")
