"""
experiments.py - Training / evaluation loops and the hyper-parameter grid
==========================================================================

Protocol (avoids the classic mistake of tuning on the test set):

    full training set ──► "final" training set (n_final samples, stratified)
                              │
                              └─► "grid" subset (n_grid samples) ─► 80% fit / 20% validation
    test set  (never used for choosing anything; only reported)

* The grid search trains every (kernel, C, gamma, degree) combination on the
  fit part and measures accuracy on the validation part.
* For each kernel the setting with the best VALIDATION accuracy is retrained on
  the whole final training set and evaluated on the test set.
* Test accuracy of every grid point is ALSO recorded, only so that the report
  can show how accuracy varies with the parameters (as the assignment asks).
"""
from __future__ import annotations

import time

import numpy as np
import pandas as pd

from classifiers import LibSVMClassifier, NearestCentroid, NearestNeighbor, OneVsRestSVM


def accuracy(y_true, y_pred) -> float:
    return float(np.mean(np.asarray(y_true) == np.asarray(y_pred)))


def classification_metrics(y_true, y_pred, n_classes=None) -> dict:
    """
    Precision / recall / F1 for every class, plus their macro and weighted averages.

      precision_c = TP_c / (TP_c + FP_c)   "of the samples predicted as c, how many are c"
      recall_c    = TP_c / (TP_c + FN_c)   "of the samples that ARE c, how many we found"
      F1_c        = 2 P_c R_c / (P_c + R_c)  (harmonic mean of the two)
      macro avg   = plain mean over classes (every class counts the same)
      weighted    = mean weighted by the class size (support)
    For a balanced multi-class test set (CIFAR-10: 1000/class) macro recall == accuracy.
    In a binary problem we also report the scores of the positive class (label 1).
    """
    from sklearn.metrics import precision_recall_fscore_support
    labels = np.arange(n_classes if n_classes else int(max(y_true.max(), y_pred.max())) + 1)
    p, r, f, s = precision_recall_fscore_support(y_true, y_pred, labels=labels, zero_division=0)
    out = dict(precision_macro=float(p.mean()), recall_macro=float(r.mean()),
               f1_macro=float(f.mean()),
               precision_weighted=float(np.average(p, weights=s)),
               recall_weighted=float(np.average(r, weights=s)),
               f1_weighted=float(np.average(f, weights=s)),
               _per_class=dict(precision=p, recall=r, f1=f, support=s))
    if len(labels) == 2:
        out.update(precision_pos=float(p[1]), recall_pos=float(r[1]), f1_pos=float(f[1]))
    return out


def evaluate(clf, X_tr, y_tr, X_te, y_te, X_tr_eval=None, y_tr_eval=None,
             X_val=None, y_val=None) -> dict:
    """Fit clf, time it, and return train / (val) / test accuracy."""
    t0 = time.perf_counter()
    clf.fit(X_tr, y_tr)
    fit_time = time.perf_counter() - t0

    if X_tr_eval is None:
        X_tr_eval, y_tr_eval = X_tr, y_tr
    train_acc = accuracy(y_tr_eval, clf.predict(X_tr_eval))

    t0 = time.perf_counter()
    y_pred = clf.predict(X_te)
    pred_time = time.perf_counter() - t0

    res = dict(train_acc=train_acc, test_acc=accuracy(y_te, y_pred),
               fit_time=fit_time, pred_time=pred_time,
               pred_ms_per_sample=1000 * pred_time / len(X_te))
    n_classes = int(max(np.max(y_tr), np.max(y_te))) + 1
    res.update(classification_metrics(np.asarray(y_te), np.asarray(y_pred), n_classes))
    if X_val is not None:
        res["val_acc"] = accuracy(y_val, clf.predict(X_val))
    if isinstance(clf, OneVsRestSVM):
        res["n_sv"] = clf.n_support_vectors
        res["n_sv_total"] = clf.n_support_vectors_total
        res["sv_fraction"] = clf.n_support_vectors / len(y_tr)
        res["converged"] = clf.converged_
        res["n_binary_svms"] = len(clf.models_)
    if isinstance(clf, LibSVMClassifier):
        res["n_sv"] = clf.n_support_vectors
        res["sv_fraction"] = clf.n_support_vectors / len(y_tr)
        # False if the SMO solver stopped at its iteration limit before reaching
        # the KKT tolerance -e (the model is then only approximately optimal)
        res["converged"] = clf.converged_
    res["_y_pred"] = y_pred
    return res


# --------------------------------------------------------------------------
# Baselines
# --------------------------------------------------------------------------
def run_baselines(X_tr, y_tr, X_te, y_te, X_tr_eval, y_tr_eval,
                  ks=(1, 3, 5), tag="PCA", log=print) -> list[dict]:
    rows = []
    models = [(f"{k}-NN", NearestNeighbor(k=k)) for k in ks]
    models.append(("Nearest Centroid", NearestCentroid()))
    for name, clf in models:
        r = evaluate(clf, X_tr, y_tr, X_te, y_te, X_tr_eval, y_tr_eval)
        r.update(method=name, features=tag, n_features=X_tr.shape[1])
        log(f"  {name:18s} [{tag:>4s}, d={X_tr.shape[1]:5d}]  train {100*r['train_acc']:6.2f}%  "
            f"test {100*r['test_acc']:6.2f}%  F1 {100*r['f1_macro']:6.2f}%  "
            f"fit {r['fit_time']:7.2f}s  predict {r['pred_time']:7.2f}s")
        rows.append(r)
    return rows


# --------------------------------------------------------------------------
# SVM hyper-parameter grid
# --------------------------------------------------------------------------
def svm_grid(g0: float, quick: bool = False, kernels=("linear", "rbf", "poly", "sigmoid"),
             rbf_C=None, rbf_gamma=None):
    """
    List of parameter dicts. gamma is expressed as a multiple of g0 = gamma_scale(Z),
    so the same grid makes sense for any dataset / number of PCA components.
    rbf_C / rbf_gamma (lists) replace the default RBF values, e.g. to widen the grid
    when the best setting lies on its edge (main.py --rbf-C ... --rbf-gamma ...).
    """
    if quick:
        Cs_lin, Cs_rbf, g_mult = [0.0001, 0.001, 0.01], [1, 10], [0.3, 1, 3]
        poly = [(d, C) for d in (2, 3) for C in (1, 10)]
        sig = [(C, m) for C in (0.1, 1) for m in (0.1,)]
    else:
        # Linear kernel: CIFAR-10 is far from linearly separable, so for large C
        # almost every alpha hits the bound C and SMO needs a huge number of
        # iterations (it can hit LIBSVM's iteration limit). The useful C range for
        # the linear kernel is therefore much smaller than for RBF.
        Cs_lin = [0.00001, 0.0001, 0.001, 0.01, 0.1]
        Cs_rbf = [0.1, 1, 10, 100]
        g_mult = [0.1, 0.3, 1, 3, 10]
        poly = [(d, C) for d in (2, 3, 4) for C in (0.1, 1, 10)]
        sig = [(C, m) for C in (0.01, 0.1, 1, 10) for m in (0.03, 0.1, 1)]

    if rbf_C:
        Cs_rbf = list(rbf_C)
    if rbf_gamma:
        g_mult = list(rbf_gamma)

    grid = []
    if "linear" in kernels:
        grid += [dict(kernel="linear", C=C) for C in Cs_lin]
    if "rbf" in kernels:
        grid += [dict(kernel="rbf", C=C, gamma=m * g0, gamma_mult=m)
                 for C in Cs_rbf for m in g_mult]
    if "poly" in kernels:
        # coef0 = 1 -> (gamma x.z + 1)^d contains all monomials up to degree d
        grid += [dict(kernel="poly", C=C, degree=d, gamma=g0, gamma_mult=1.0, coef0=1.0)
                 for d, C in poly]
    if "sigmoid" in kernels:
        grid += [dict(kernel="sigmoid", C=C, gamma=m * g0, gamma_mult=m, coef0=0.0)
                 for C, m in sig]
    return grid


def _run_one(params, X_fit, y_fit, X_val, y_val, X_te, y_te, cache_mb, cv=0, seed=0):
    """
    One grid setting.
    cv = 0 : train on the fit part, score on the hold-out validation part (val_acc).
    cv = K : K-fold STRATIFIED cross-validation on fit+val together: K models, each trained
             on (K-1)/K of the grid samples and scored on the remaining 1/K.
             val_acc = mean of the K fold accuracies, cv_std = their standard deviation.
             The same folds (fixed seed) are used for every setting, so settings are
             compared on identical splits. Afterwards the setting is trained once on all
             grid samples to record train/test accuracy and #SV for the plots.
    """
    p = {k: v for k, v in params.items() if k != "gamma_mult"}
    if not cv:
        clf = LibSVMClassifier(cache_mb=cache_mb, **p)
        r = evaluate(clf, X_fit, y_fit, X_te, y_te, X_val=X_val, y_val=y_val)
    else:
        from sklearn.model_selection import StratifiedKFold
        X_all = np.concatenate([X_fit, X_val]); y_all = np.concatenate([y_fit, y_val])
        accs, times, conv = [], [], True
        for tr, va in StratifiedKFold(cv, shuffle=True, random_state=seed).split(X_all, y_all):
            c = LibSVMClassifier(cache_mb=cache_mb, **p)
            t0 = time.perf_counter()
            c.fit(X_all[tr], y_all[tr])
            times.append(time.perf_counter() - t0)
            accs.append(accuracy(y_all[va], c.predict(X_all[va])))
            conv &= c.converged_
        clf = LibSVMClassifier(cache_mb=cache_mb, **p)
        r = evaluate(clf, X_all, y_all, X_te, y_te)
        r["val_acc"] = float(np.mean(accs))
        r["cv_std"] = float(np.std(accs, ddof=1)) if cv > 1 else 0.0
        r["cv_folds"] = " ".join(f"{a:.4f}" for a in accs)
        r["cv_fold_fit_time"] = float(np.mean(times))
        r["converged"] = bool(conv and r["converged"])
    r.pop("_y_pred"); r.pop("_per_class")
    r.update(params)
    r["options"] = clf.options()
    return r


def run_svm_grid(grid, X_fit, y_fit, X_val, y_val, X_te, y_te,
                 jobs: int = 1, cache_mb: int = 1000, log=print, cv: int = 0,
                 seed: int = 0) -> pd.DataFrame:
    if cv:
        log(f"  {len(grid)} SVM configurations, {cv}-fold stratified cross-validation on "
            f"{len(y_fit) + len(y_val)} grid samples, jobs={jobs}")
    else:
        log(f"  {len(grid)} SVM configurations, {len(y_fit)} fit / {len(y_val)} validation samples, "
            f"jobs={jobs}")
    if jobs == 1:
        rows = []
        for i, p in enumerate(grid, 1):
            r = _run_one(p, X_fit, y_fit, X_val, y_val, X_te, y_te, cache_mb, cv, seed)
            rows.append(r)
            v = (f"cv {100*r['val_acc']:6.2f}±{100*r['cv_std']:4.2f}%" if cv
                 else f"val {100*r['val_acc']:6.2f}%")
            log(f"  [{i:3d}/{len(grid)}] {_fmt(p):38s} train {100*r['train_acc']:6.2f}%  "
                f"{v}  test {100*r['test_acc']:6.2f}%  "
                f"fit {r['fit_time']:7.2f}s  #SV {r['n_sv']}"
                + ("" if r["converged"] else "  [MAX ITER - not converged]"))
    else:
        # Parallel over configurations (each LIBSVM run is single-threaded).
        # Faster in wall-clock, but individual timings become slightly noisier.
        from joblib import Parallel, delayed
        rows = Parallel(n_jobs=jobs, verbose=10)(
            delayed(_run_one)(p, X_fit, y_fit, X_val, y_val, X_te, y_te, cache_mb, cv, seed)
            for p in grid)
    return pd.DataFrame(rows)


def best_per_kernel(df: pd.DataFrame) -> pd.DataFrame:
    """Row with highest validation accuracy for every kernel (ties -> fewer SVs)."""
    df = df.sort_values(["val_acc", "n_sv"], ascending=[False, True])
    return df.groupby("kernel", sort=False).head(1).reset_index(drop=True)


def _fmt(p: dict) -> str:
    s = f"{p['kernel']:7s} C={p['C']:<6g}"
    if "gamma_mult" in p:
        s += f" g={p['gamma_mult']:g}*g0"
    if p["kernel"] == "poly":
        s += f" d={p['degree']}"
    return s


def per_class_accuracy(y_true, y_pred, n_classes):
    return np.array([np.mean(y_pred[y_true == c] == c) for c in range(n_classes)])


# --------------------------------------------------------------------------
# k for k-NN by K-fold cross-validation
# --------------------------------------------------------------------------
def cv_knn(X, y, ks, cv=5, seed=0, log=print):
    """
    Choose k of k-NN by stratified K-fold cross-validation on the TRAINING set
    (the test set is never used). For every fold the distances are computed once and
    all k values are scored from the same sorted neighbour list. Ties in the vote are
    broken in favour of the class whose voters are closest (as NearestNeighbor does).
    Returns a DataFrame k, cv_mean, cv_std, folds.
    """
    from sklearn.model_selection import StratifiedKFold
    from classifiers import squared_euclidean
    ks = sorted(set(int(k) for k in ks))
    kmax = max(ks)
    C = int(y.max()) + 1
    acc = {k: [] for k in ks}
    for f, (tr, va) in enumerate(StratifiedKFold(cv, shuffle=True, random_state=seed).split(X, y)):
        Xtr = np.ascontiguousarray(X[tr], dtype=np.float32); ytr = y[tr]
        Xva = np.asarray(X[va], dtype=np.float32); yva = y[va]
        sq = np.einsum("ij,ij->i", Xtr, Xtr)
        bs = int(max(16, min(512, 50_000_000 // len(Xtr))))
        correct = {k: 0 for k in ks}
        for s in range(0, len(Xva), bs):
            D = squared_euclidean(Xva[s:s + bs], Xtr, sq)
            idx = np.argpartition(D, kmax - 1, axis=1)[:, :kmax]
            dd = np.take_along_axis(D, idx, axis=1)
            o = np.argsort(dd, axis=1)
            lab = ytr[np.take_along_axis(idx, o, axis=1)]          # (b, kmax) nearest first
            dist = np.take_along_axis(dd, o, axis=1)
            oh = np.eye(C)[lab]                                     # (b, kmax, C)
            for k in ks:
                cnt = oh[:, :k].sum(1)
                dsum = (oh[:, :k] * dist[:, :k, None]).sum(1)
                mean_d = np.where(cnt > 0, dsum / np.maximum(cnt, 1), np.inf)
                pred = np.argmax(cnt - 1e-9 * np.minimum(mean_d, 1e12), axis=1)
                correct[k] += int(np.sum(pred == yva[s:s + bs]))
        for k in ks:
            acc[k].append(correct[k] / len(va))
        log(f"    fold {f+1}/{cv}: " + "  ".join(f"k={k}: {100*acc[k][-1]:.2f}%" for k in ks))
    return pd.DataFrame([dict(k=k, cv_mean=float(np.mean(acc[k])),
                              cv_std=float(np.std(acc[k], ddof=1)) if cv > 1 else 0.0,
                              folds=" ".join(f"{a:.4f}" for a in acc[k])) for k in ks])
