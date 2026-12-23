"""Full eigenvalue spectrum (all n eigenvalues) of a KPCA run from kpca_step.py.

kpca_step.py stores only the first m eigenvalues. This script rebuilds the same
training subset, PCA features and kernel from kpca.json, computes ALL eigenvalues
of the centred kernel matrix (eigenvalues only, faster than eigh) and saves them.

  python eig_full.py --kpca results\\covtype.scale01\\kpca\\rbf_g30
  python eig_full.py --kpca results\\cifar10\\kpca\\rbf_g1

Output in the same folder: eigenvalues_full.npy (descending), eigenvalues_full.md
"""
import argparse, json, os, time
from types import SimpleNamespace
import numpy as np

from data import load_dataset, stratified_subset
from features import PCA
from kpca_lda import kernel_matrix


def main():
    p = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    p.add_argument("--kpca", required=True, help="folder written by kpca_step.py")
    a = p.parse_args()
    cfg = json.load(open(os.path.join(a.kpca, "kpca.json")))
    for k in ("data_dir", "cifar_dir", "train_file", "test_file"):    # Windows / Linux paths
        if cfg.get(k): cfg[k] = cfg[k].replace("\\", os.sep).replace("/", os.sep)
    args = SimpleNamespace(**cfg)
    ds = load_dataset(args)
    X, y = stratified_subset(ds.X_train, ds.y_train, cfg["n_final"], cfg["seed"])
    if cfg.get("n_fit") and cfg["n_fit"] < len(y):
        X, y = stratified_subset(X, y, cfg["n_fit"], cfg["seed"])
    Z = X.astype(np.float64) if cfg["no_pca"] else PCA(variance_to_keep=cfg["pca_var"]).fit(X).transform(X)
    t0 = time.perf_counter()
    K = kernel_matrix(Z, Z, cfg["kernel"], cfg["gamma"], cfg["degree"], cfg["coef0"])
    cm = K.mean(axis=0); am = cm.mean()
    K -= cm[None, :]; K -= cm[:, None]; K += am
    lam = np.linalg.eigvalsh(K)[::-1]                    # all n eigenvalues, descending
    t = time.perf_counter() - t0
    n = len(lam)
    np.save(os.path.join(a.kpca, "eigenvalues_full.npy"), lam)

    saved = np.load(os.path.join(a.kpca, "kpca.npz"))["eigenvalues"]
    rel = np.max(np.abs(lam[:len(saved)] - saved) / saved[0])
    lines = [f"# Full spectrum: {a.kpca}", "", f"n = {n}, time {t:.1f} s, "
             f"max |difference| from the saved eigenvalues: {rel:.1e} of lambda_1", "",
             "| Threshold (fraction of lambda_1) | Eigenvalues below it |", "| --- | --- |"]
    for th in [1e-2, 1e-3, 1e-4, 1e-6, 1e-8, 1e-10]:
        lines.append(f"| {th:g} | {(lam < th * lam[0]).sum()} |")
    lines.append(f"| negative | {(lam < 0).sum()} |")
    open(os.path.join(a.kpca, "eigenvalues_full.md"), "w").write("\n".join(lines) + "\n")
    print("\n".join(lines))


if __name__ == "__main__":
    main()
