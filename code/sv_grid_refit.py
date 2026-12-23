"""Support vectors of EACH binary SVM for every setting of a finished grid search.

For every row of <run>/svm_grid.csv the SVM is trained again on the same grid
samples main.py used (same seed, same PCA), and for each of the K(K-1)/2 binary
SVMs inside the one-vs-one model we count
    n_sv      support vectors of that binary SVM
    free      0 < alpha < C  (exactly on the margin)
    bounded   alpha = C      (inside the margin or misclassified)
relative to the training samples of that pair of classes (n_i + n_j).

Example (same data arguments as the run):
  python sv_grid_refit.py --run results\\cifar10\\main_nopca_cv --no-pca --n-final 50000 --n-grid 10000 --jobs 4
Output: <run>/grid_sv_per_svm.csv (one row per grid setting) and
        <run>/grid_sv_per_svm_pairs.csv (one row per setting and binary SVM)
"""
import argparse, os, re, time
import numpy as np, pandas as pd
from joblib import Parallel, delayed
from data import load_dataset, add_data_args, stratified_subset
from features import PCA


def pair_stats(model, y_train, C):
    """Per binary SVM: (class_i, class_j, n_i+n_j, n_sv, free, bounded)."""
    labels = [int(l) for l in model.get_labels()]
    K = len(labels)
    nr_sv = [int(model.nSV[i]) for i in range(K)]                 # SVs per class, label order
    coef = np.asarray(model.get_sv_coef(), dtype=np.float64)        # (n_SV, K-1)
    cls = np.repeat(np.arange(K), nr_sv)
    counts = {lab: int(np.sum(y_train == lab)) for lab in labels}
    tol = 1e-6 * max(1.0, C)
    rows = []
    for a in range(K):
        for b in range(a + 1, K):
            # SVs of class a: column b-1 ; SVs of class b: column a
            ca = coef[cls == a, b - 1]
            cb = coef[cls == b, a]
            c = np.concatenate([ca, cb])
            nz = c != 0
            bounded = int(np.sum(np.abs(np.abs(c[nz]) - C) <= tol))
            n_sv = int(nz.sum())
            rows.append((labels[a], labels[b], counts[labels[a]] + counts[labels[b]],
                         n_sv, n_sv - bounded, bounded))
    return rows


def fit_one(opts, Z, y):
    from libsvm.svmutil import svm_problem, svm_parameter, svm_train, svm_predict
    C = float(re.search(r"-c ([0-9.eE+-]+)", opts).group(1))
    t = time.perf_counter()
    m = svm_train(svm_problem(y.astype(np.float64), np.ascontiguousarray(Z, dtype=np.float64)),
                  svm_parameter(opts))
    fit = time.perf_counter() - t
    pred, _, _ = svm_predict(np.zeros(len(y)), np.ascontiguousarray(Z, dtype=np.float64), m, "-q")
    acc = float(np.mean(np.asarray(pred) == y))
    return pair_stats(m, y, C), acc, fit, m.get_nr_class(), len(m.get_sv_indices())


def main():
    p = argparse.ArgumentParser()
    add_data_args(p)
    p.add_argument("--run", required=True)
    p.add_argument("--n-final", type=int, default=50000)
    p.add_argument("--n-grid", type=int, default=10000)
    p.add_argument("--no-pca", action="store_true")
    p.add_argument("--pca-var", type=float, default=0.90)
    p.add_argument("--kernels", default="linear,rbf,poly,sigmoid")
    p.add_argument("--jobs", type=int, default=1)
    a = p.parse_args()

    ds = load_dataset(a)
    Xf, yf = stratified_subset(ds.X_train, ds.y_train, a.n_final, a.seed)
    Xg, yg = stratified_subset(Xf, yf, a.n_grid, a.seed)
    from sklearn.model_selection import train_test_split
    Xa, Xb, ya, yb = train_test_split(Xg, yg, test_size=0.2, stratify=yg, random_state=a.seed)
    X_all, y_all = np.concatenate([Xa, Xb]), np.concatenate([ya, yb])     # same order as main.py
    if not a.no_pca:
        pca = PCA(variance_to_keep=a.pca_var).fit(Xf)
        X_all = pca.transform(X_all)
    print(f"grid samples {len(y_all)}, features {X_all.shape[1]}", flush=True)

    g = pd.read_csv(os.path.join(a.run, "svm_grid.csv"))
    g = g[g.kernel.isin(a.kernels.split(","))].reset_index(drop=True)
    res = Parallel(n_jobs=a.jobs, verbose=10)(delayed(fit_one)(o, X_all, y_all) for o in g.options)

    rows, pairs = [], []
    for (st, acc, fit, K, nsv_union), (_, r) in zip(res, g.iterrows()):
        frac = np.array([s[3] / s[2] for s in st])
        bshare = np.array([s[5] / s[2] for s in st])
        fshare = np.array([s[4] / s[2] for s in st])
        rows.append({"kernel": r.kernel, "C": r.C, "gamma_mult": r.get("gamma_mult", np.nan),
                     "degree": r.get("degree", np.nan), "options": r.options,
                     "cv_acc": r.val_acc, "cv_std": r.cv_std, "train_acc": acc, "fit_s": fit,
                     "sv_per_svm_mean": frac.mean(), "sv_per_svm_min": frac.min(), "sv_per_svm_max": frac.max(),
                     "free_per_svm_mean": fshare.mean(), "bounded_per_svm_mean": bshare.mean(),
                     "sv_union_fraction": nsv_union / len(y_all)})
        for s in st:
            pairs.append({"options": r.options, "class_i": s[0], "class_j": s[1], "n_pair": s[2],
                          "n_sv": s[3], "free": s[4], "bounded": s[5]})
    pd.DataFrame(rows).to_csv(os.path.join(a.run, "grid_sv_per_svm.csv"), index=False)
    pd.DataFrame(pairs).to_csv(os.path.join(a.run, "grid_sv_per_svm_pairs.csv"), index=False)
    print("written", os.path.join(a.run, "grid_sv_per_svm.csv"))


if __name__ == "__main__":
    main()
