"""Smallest eigenvalues of the normalised graph Laplacian of the KPCA kernel (eigengap heuristic).

The RBF kernel matrix W (uncentred) is used as a similarity graph. The normalised
Laplacian L = I - D^-1/2 W D^-1/2 (D = row sums of W) has eigenvalues in [0, 2].
If the data form c well separated groups, L has c eigenvalues close to 0 and then
a gap. The number of eigenvalues before the largest gap estimates the number of groups.

  python laplacian_spectrum.py --kpca results\\covtype.scale01\\kpca\\rbf_g30 --gamma-mult 1
  python laplacian_spectrum.py --kpca results\\cifar10\\kpca\\rbf_g1

--gamma-mult replaces the gamma of the KPCA run by gamma_mult * gamma_0 (the report uses
gamma_0 for both datasets: with 30 gamma_0 the covtype graph splits into isolated samples).

Output in the same folder: laplacian_eigs[_g<mult>].npy (ascending), laplacian_eigs[_g<mult>].md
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
    p.add_argument("--out", default=None, help="output folder (default: the --kpca folder)")
    p.add_argument("--gamma-mult", type=float, default=None, help="use gamma = gamma_mult * gamma_0 (default: the gamma of the KPCA run)")
    a = p.parse_args()
    out = a.out or a.kpca
    cfg = json.load(open(os.path.join(a.kpca, "kpca.json")))
    for k in ("data_dir", "cifar_dir", "train_file", "test_file"):
        if cfg.get(k): cfg[k] = cfg[k].replace("\\", os.sep).replace("/", os.sep)
    suffix = ""
    if a.gamma_mult is not None:
        cfg["gamma"] = a.gamma_mult * cfg["gamma_0"]; suffix = f"_g{a.gamma_mult:g}"
    ds = load_dataset(SimpleNamespace(**cfg))
    X, y = stratified_subset(ds.X_train, ds.y_train, cfg["n_final"], cfg["seed"])
    if cfg.get("n_fit") and cfg["n_fit"] < len(y):
        X, y = stratified_subset(X, y, cfg["n_fit"], cfg["seed"])
    Z = X.astype(np.float64) if cfg["no_pca"] else PCA(variance_to_keep=cfg["pca_var"]).fit(X).transform(X)

    t0 = time.perf_counter()
    W = kernel_matrix(Z, Z, cfg["kernel"], cfg["gamma"], cfg["degree"], cfg["coef0"])
    np.fill_diagonal(W, 0.0)                          # no self loops
    s = 1.0 / np.sqrt(W.sum(axis=1))
    W *= s[:, None]; W *= s[None, :]                  # D^-1/2 W D^-1/2
    nu = np.linalg.eigvalsh(W)                        # ascending
    mu = np.sort(1.0 - nu)                            # Laplacian eigenvalues, ascending
    t = time.perf_counter() - t0
    np.save(os.path.join(out, f"laplacian_eigs{suffix}.npy"), mu)

    g = np.diff(mu[:31])
    k = int(np.argmax(g)) + 1
    lines = [f"# Normalised Laplacian spectrum: {a.kpca}", "", f"n = {len(mu)}, time {t:.1f} s", "",
             f"Largest gap among the 30 smallest: after mu_{k} ({mu[k-1]:.4f} -> {mu[k]:.4f}) "
             f"-> {k} groups", "", "| k | mu_k | mu_k+1 - mu_k |", "| --- | --- | --- |"]
    lines += [f"| {i+1} | {mu[i]:.5f} | {g[i]:.5f} |" for i in range(30)]
    open(os.path.join(out, f"laplacian_eigs{suffix}.md"), "w").write("\n".join(lines) + "\n")
    print("\n".join(lines[:6]))


if __name__ == "__main__":
    main()
