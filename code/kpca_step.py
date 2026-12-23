"""
STEP 1 of Part B: Kernel PCA only.

Fits KPCA with the kernel and parameters you choose on the training samples,
projects the training and test samples, SAVES the projections, and shows what
KPCA did (spectrum, explained variance, first two components, and how well
simple classifiers do on the KPCA features) - before any LDA.

Same data, subsets, seed and PCA as Part A (main.py).

Examples
  python kpca_step.py --dataset libsvm --train-file data\\covtype.scale01.bz2 --n-final 4900 --n-test 2100 --kernel rbf --gamma-mult 3
  python kpca_step.py --dataset cifar10 --n-final 10000 --kernel rbf --gamma-mult 1 --m 2000
  python kpca_step.py --dataset cifar10 --n-final 10000 --kernel poly --degree 3
  python kpca_step.py --dataset cifar10 --n-final 10000 --kernel linear          (= plain PCA)

KPCA learned on a subset, all training samples projected (--n-fit):
  python kpca_step.py --dataset cifar10 --n-final 50000 --n-fit 10000 --kernel rbf --gamma-mult 1 --m 2000
  The kernel matrix and its eigen-decomposition use only the n-fit samples (cost ~ n_fit^3);
  every one of the n-final training samples (and every test sample) is then projected on those
  components, so LDA and the classifier in step 2 are trained on all n-final samples.

Output folder: results\\<dataset>\\kpca\\<tag>\\   (tag = kernel + parameters, or --tag)
  kpca.npz        projections of train/test samples, eigenvalues, labels  -> input of lda_step.py
  kpca.md         summary
  spectrum.png    cumulative variance in feature space vs number of components
  kpca_2d.png     training/test samples on the first two kernel principal components
  kpca_knn.png    NCC / 1-NN accuracy on the first m KPCA components
"""
from __future__ import annotations

import argparse, json, os, sys, time
import numpy as np

from data import load_dataset, add_data_args, stratified_subset
from features import PCA, gamma_scale
from classifiers import NearestNeighbor, NearestCentroid
from experiments import accuracy
from kpca_lda import KernelPCA


def cv_acc(Z, y, clf_factory, cv=5, seed=0):
    """5-fold stratified CV accuracy of a simple classifier on fixed features."""
    from sklearn.model_selection import StratifiedKFold
    accs = []
    for tr, va in StratifiedKFold(cv, shuffle=True, random_state=seed).split(Z, y):
        accs.append(accuracy(y[va], clf_factory().fit(Z[tr], y[tr]).predict(Z[va])))
    return float(np.mean(accs)), float(np.std(accs, ddof=1))


def main():
    p = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    add_data_args(p)
    p.add_argument("--n-final", type=int, default=10000, help="training samples (all are projected and saved)")
    p.add_argument("--n-fit", type=int, default=None,
                   help="samples (subset of the training samples) on which KPCA is learned; default: all")
    p.add_argument("--check-max", type=int, default=10000,
                   help="NCC / 1-NN checks use at most this many training samples (speed)")
    p.add_argument("--n-test", type=int, default=None, help="test samples (default: all)")
    p.add_argument("--no-pca", action="store_true", help="kernel on the raw features (no PCA first)")
    p.add_argument("--pca-var", type=float, default=0.90)
    p.add_argument("--kernel", default="rbf", choices=["linear", "rbf", "poly", "sigmoid"])
    p.add_argument("--gamma-mult", type=float, default=1.0, help="gamma = gamma_mult * gamma_0")
    p.add_argument("--degree", type=int, default=3, help="poly kernel degree")
    p.add_argument("--coef0", type=float, default=None, help="default: 1 for poly, 0 for sigmoid")
    p.add_argument("--m", type=int, default=3000, help="KPCA components to keep and save")
    p.add_argument("--check-m", default="2,10,30,100,300,1000,3000",
                   help="m values at which NCC / 1-NN are evaluated on the KPCA features")
    p.add_argument("--cv", type=int, default=5)
    p.add_argument("--tag", default=None)
    a = p.parse_args()

    ds = load_dataset(a)
    coef0 = a.coef0 if a.coef0 is not None else (1.0 if a.kernel == "poly" else 0.0)
    tag = a.tag or {"linear": "linear",
                    "rbf": f"rbf_g{a.gamma_mult:g}",
                    "poly": f"poly_d{a.degree}",
                    "sigmoid": f"sigmoid_g{a.gamma_mult:g}"}[a.kernel] + ("_raw" if a.no_pca else "") \
        + (f"_n{a.n_final}_fit{a.n_fit}" if a.n_fit and a.n_fit < a.n_final else "")
    out = os.path.join("results", ds.name, "kpca", tag)
    os.makedirs(out, exist_ok=True)
    print("=" * 80); print("python " + " ".join(sys.argv)); print("output:", out)

    X_tr_raw, y_tr = stratified_subset(ds.X_train, ds.y_train, a.n_final, a.seed)
    X_te_raw, y_te = stratified_subset(ds.X_test, ds.y_test, a.n_test, a.seed)
    if a.no_pca:
        Z, Zt = X_tr_raw.astype(np.float64), X_te_raw.astype(np.float64)
        feat = f"raw ({Z.shape[1]})"
    else:
        pca = PCA(variance_to_keep=a.pca_var).fit(X_tr_raw)
        Z, Zt = pca.transform(X_tr_raw), pca.transform(X_te_raw)
        feat = f"PCA ({X_tr_raw.shape[1]} -> {Z.shape[1]})"
    g0 = gamma_scale(Z)
    gamma = a.gamma_mult * g0
    print(f"{ds.name}: train {len(y_tr)}, test {len(y_te)}, features {feat}, gamma_0 = {g0:.4g}")
    print(f"KPCA: kernel={a.kernel} gamma={gamma:.4g} ({a.gamma_mult:g} gamma_0) degree={a.degree} coef0={coef0} m={a.m}")

    subset = bool(a.n_fit) and a.n_fit < len(y_tr)
    if subset:   # learn KPCA on a stratified subset of the training samples
        Zf, yf = stratified_subset(Z, y_tr, a.n_fit, a.seed)
        print(f"KPCA learned on {len(yf)} of the {len(y_tr)} training samples; all {len(y_tr)} are projected")
    else:
        Zf = Z
    kp = KernelPCA(a.kernel, gamma, a.degree, coef0, n_components=a.m).fit(Zf)
    t0 = time.perf_counter(); P_te = kp.transform(Zt); t_proj = time.perf_counter() - t0
    t_proj_train = 0.0
    if subset:
        t0 = time.perf_counter(); P_tr = kp.transform(Z); t_proj_train = time.perf_counter() - t0
    else:
        P_tr = kp.train_proj_
    m = P_tr.shape[1]
    cum = np.cumsum(kp.explained_)
    print(f"  kernel matrix {len(Zf)} x {len(Zf)}: {kp.time_kernel_:.1f} s | eigen-decomposition: "
          f"{kp.time_eig_:.1f} s | projection of the test samples: {t_proj:.1f} s"
          + (f" | projection of all {len(y_tr)} training samples: {t_proj_train:.1f} s" if subset else ""))
    print(f"  components kept: {m} (positive eigenvalues)")
    marks = [c for c in (1, 2, 10, 30, 100, 300, 1000, 3000) if c <= m]
    print("  variance in feature space kept by the first m components: " +
          ", ".join(f"m={c}: {100*cum[c-1]:.1f}%" for c in marks))
    for q in (0.5, 0.8, 0.9, 0.95, 0.99):
        k = int(np.searchsorted(cum, q) + 1)
        print(f"    {int(100*q)}% of the variance needs {k if k <= m else '>' + str(m)} components")

    # simple classifiers on the KPCA features (no LDA yet)
    rows = []
    if len(y_tr) > a.check_max:   # quick checks on a subset (the saved projections keep all samples)
        idx = stratified_subset(np.arange(len(y_tr))[:, None], y_tr, a.check_max, a.seed)[0].ravel()
        Pc, yc = P_tr[idx], y_tr[idx]
        print(f"\n  (checks below use {a.check_max} of the {len(y_tr)} training samples)")
    else:
        Pc, yc = P_tr, y_tr
    print(f"\n  NCC and 1-NN on the first m KPCA components ({a.cv}-fold CV on the training samples | test):")
    for c in sorted({min(int(x), m) for x in a.check_m.split(",")}):
        r = dict(m=c)
        for name, f in [("ncc", NearestCentroid), ("1nn", lambda: NearestNeighbor(1))]:
            mu, sd = cv_acc(Pc[:, :c], yc, f, a.cv, a.seed)
            te = accuracy(y_te, f().fit(Pc[:, :c], yc).predict(P_te[:, :c]))
            r.update({f"{name}_cv": mu, f"{name}_cv_std": sd, f"{name}_test": te})
        rows.append(r)
        print(f"    m={c:5d}  NCC CV {100*r['ncc_cv']:5.2f} ± {100*r['ncc_cv_std']:4.2f} test {100*r['ncc_test']:5.2f}"
              f"   |  1-NN CV {100*r['1nn_cv']:5.2f} ± {100*r['1nn_cv_std']:4.2f} test {100*r['1nn_test']:5.2f}")

    if subset:   # large: store float32 (enough precision for LDA)
        P_tr, P_te = P_tr.astype(np.float32), P_te.astype(np.float32)
    np.savez_compressed(os.path.join(out, "kpca.npz"), P_train=P_tr, P_test=P_te, y_train=y_tr, y_test=y_te,
                        eigenvalues=kp.eigenvalues_, explained=kp.explained_)
    info = dict(vars(a), dataset_name=ds.name, gamma=gamma, gamma_0=g0, coef0=coef0, features=feat,
                m_kept=m, time_kernel=kp.time_kernel_, time_eig=kp.time_eig_, time_project_test=t_proj,
                fit_time=kp.fit_time_ + t_proj_train, n_fit_used=len(Zf), time_project_train=t_proj_train, check=rows, class_names=list(ds.class_names))
    json.dump(info, open(os.path.join(out, "kpca.json"), "w"), indent=1, default=float)

    # figures
    import matplotlib; matplotlib.use("Agg")
    import matplotlib.pyplot as plt
    fig, ax = plt.subplots(figsize=(6, 4))
    ax.plot(np.arange(1, m + 1), 100 * cum); ax.set_xscale("log"); ax.grid(alpha=.3)
    ax.set_xlabel("kernel principal components m"); ax.set_ylabel("cumulative variance in feature space (%)")
    ax.set_title(f"KPCA {tag}: spectrum"); fig.tight_layout(); fig.savefig(os.path.join(out, "spectrum.png"), dpi=130); plt.close(fig)

    fig, axes = plt.subplots(1, 2, figsize=(12, 5))
    for ax, (PP, yy, t) in zip(axes, [(P_tr, y_tr, "training"), (P_te, y_te, "test")]):
        for c in np.unique(y_tr):
            k = yy == c
            ax.scatter(PP[k, 0], PP[k, 1], s=3, alpha=.4, label=ds.class_names[c])
        ax.set_xlabel("kernel PC 1"); ax.set_ylabel("kernel PC 2"); ax.set_title(f"{t} samples")
    axes[1].legend(markerscale=4, fontsize=8)
    fig.suptitle(f"KPCA {tag}: first two kernel principal components"); fig.tight_layout()
    fig.savefig(os.path.join(out, "kpca_2d.png"), dpi=130); plt.close(fig)

    ms_ = [r["m"] for r in rows]
    fig, ax = plt.subplots(figsize=(6, 4))
    for name, lab in [("ncc", "NCC"), ("1nn", "1-NN")]:
        ax.errorbar(ms_, [100 * r[f"{name}_cv"] for r in rows], yerr=[100 * r[f"{name}_cv_std"] for r in rows],
                    marker="o", capsize=3, label=f"{lab} (CV)")
    ax.set_xscale("log"); ax.set_xlabel("KPCA components m"); ax.set_ylabel("CV accuracy (%)"); ax.grid(alpha=.3)
    ax.legend(); ax.set_title(f"KPCA {tag}: classifiers on KPCA features (no LDA)")
    fig.tight_layout(); fig.savefig(os.path.join(out, "kpca_knn.png"), dpi=130); plt.close(fig)

    L = [f"# KPCA {tag} – {ds.name}", "",
         f"train {len(y_tr)}, test {len(y_te)}, input features {feat}, kernel {a.kernel}, gamma {gamma:.4g} "
         f"({a.gamma_mult:g} gamma_0), degree {a.degree}, coef0 {coef0}", "",
         f"kernel matrix {kp.time_kernel_:.1f} s, eigen-decomposition {kp.time_eig_:.1f} s, "
         f"test projection {t_proj:.1f} s, components kept {m}", "",
         "| m | variance kept (%) | NCC CV (%) | NCC test (%) | 1-NN CV (%) | 1-NN test (%) |", "|---|---|---|---|---|---|"]
    for r in rows:
        L.append(f"| {r['m']} | {100*cum[r['m']-1]:.1f} | {100*r['ncc_cv']:.2f} ± {100*r['ncc_cv_std']:.2f} | "
                 f"{100*r['ncc_test']:.2f} | {100*r['1nn_cv']:.2f} ± {100*r['1nn_cv_std']:.2f} | {100*r['1nn_test']:.2f} |")
    L += ["", "![](spectrum.png)", "", "![](kpca_2d.png)", "", "![](kpca_knn.png)", "",
          f"Next step: python lda_step.py --kpca {out}"]
    open(os.path.join(out, "kpca.md"), "w", encoding="utf-8").write("\n".join(L))
    print(f"\nSaved in {out}\nNext step:  python lda_step.py --kpca {out}")


if __name__ == "__main__":
    main()
