"""
Part B: KPCA + LDA, then classification (nearest class centroid / k-NN in the LDA space).

Same data, subsets, seed and protocol as Part A (main.py):
  * training / test subsets with the same class shares and the same seed
  * PCA (>= 90 % variance) fitted on the training set, unless --no-pca
  * every hyper-parameter (kernel parameter, number of KPCA components m,
    LDA regularisation eps, classifier) chosen by 5-fold stratified CV on the
    training set; the test set is used once, for the final models.

Cost: KPCA needs the n x n kernel matrix and its eigen-decomposition (O(n^3)).
One kernel setting and one CV fold = one eigen-decomposition of an
(n * (K-1)/K) x (n * (K-1)/K) matrix; the cheap steps (m, eps, classifier) are
evaluated on that same decomposition.

Example
  python main_kpca.py --dataset libsvm --train-file data\\covtype.scale01.bz2 ^
         --n-final 4900 --n-test 2100 --run-tag kpca_small7k
  python main_kpca.py --dataset cifar10 --n-final 10000 --n-test 10000 --run-tag kpca_10k
"""
from __future__ import annotations

import argparse, json, os, sys, time
import numpy as np
import pandas as pd
from joblib import Parallel, delayed

from data import load_dataset, add_data_args, stratified_subset
from features import PCA, gamma_scale
from classifiers import NearestNeighbor, NearestCentroid
from experiments import accuracy, classification_metrics, cv_knn
from kpca_lda import KernelPCA, LDA, KPCALDA, make_classifier
import plots


class Logger:
    def __init__(self, path):
        self.f = open(path, "a", encoding="utf-8")

    def __call__(self, *a):
        s = " ".join(str(x) for x in a)
        print(s, flush=True)
        self.f.write(s + "\n"); self.f.flush()


def floats(s):
    return [float(x) for x in s.split(",")] if s else []


def kernel_settings(g0, a):
    """Kernel settings; gamma as a multiple of g0 (as in Part A)."""
    S = []
    kinds = a.kernels.split(",")
    if "linear" in kinds:
        S.append(dict(kind="linear", gamma=0.0, gamma_mult=np.nan, degree=np.nan, coef0=0.0))
    if "rbf" in kinds:
        S += [dict(kind="rbf", gamma=m * g0, gamma_mult=m, degree=np.nan, coef0=0.0)
              for m in floats(a.rbf_gamma)]
    if "poly" in kinds:
        S += [dict(kind="poly", gamma=g0, gamma_mult=1.0, degree=int(d), coef0=1.0)
              for d in floats(a.degrees)]
    if "sigmoid" in kinds:
        S += [dict(kind="sigmoid", gamma=m * g0, gamma_mult=m, degree=np.nan, coef0=0.0)
              for m in floats(a.sig_gamma)]
    return S


def setting_label(s):
    if s["kind"] == "linear":
        return "linear"
    if s["kind"] == "poly":
        return f"poly d={int(s['degree'])}"
    return f"{s['kind']} g={s['gamma_mult']:g}g0"


def cv_task(s, fold, tr, va, Z, y, ms, regs, clfs):
    """One kernel setting x one CV fold: one KPCA, then every (m, eps, classifier)."""
    kp = KernelPCA(s["kind"], s["gamma"], s["degree"] if s["kind"] == "poly" else 3,
                   s["coef0"], n_components=max(ms)).fit(Z[tr])
    m_av = kp.alphas_.shape[1]
    Pv = kp.transform(Z[va])
    rows, cache = [], {}
    for m in sorted(ms):
        m_eff = min(m, m_av)            # a fold may have fewer non-zero eigenvalues than m
        Ptr, Pva = kp.train_proj_[:, :m_eff], Pv[:, :m_eff]
        for eps in regs:
            if (m_eff, eps) not in cache:
                lda = LDA(eps).fit(Ptr, y[tr])
                cache[(m_eff, eps)] = (lda.transform(Ptr), lda.transform(Pva))
            Utr, Uva = cache[(m_eff, eps)]
            for c in clfs:
                key = (m_eff, eps, c)
                if key not in cache:
                    cache[key] = accuracy(y[va], make_classifier(c).fit(Utr, y[tr]).predict(Uva))
                # m = requested number of components (same key in every fold)
                rows.append(dict(setting=setting_label(s), **s, fold=fold, m=m, m_used=m_eff,
                                 m_available=m_av, reg=eps, clf=c, acc=cache[key]))
    t = dict(setting=setting_label(s), fold=fold, time_kernel=kp.time_kernel_,
             time_eig=kp.time_eig_, n=len(tr))
    return rows, t


def main():
    p = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    add_data_args(p)
    p.add_argument("--n-final", type=int, default=10000, help="training samples")
    p.add_argument("--n-test", type=int, default=None, help="test samples (default: all)")
    p.add_argument("--no-pca", action="store_true", help="kernel on the raw features")
    p.add_argument("--pca-var", type=float, default=0.90)
    p.add_argument("--cv", type=int, default=5)
    p.add_argument("--kernels", default="linear,rbf,poly,sigmoid")
    p.add_argument("--rbf-gamma", default="0.1,0.3,1,3,10", help="multiples of g0")
    p.add_argument("--degrees", default="2,3,4")
    p.add_argument("--sig-gamma", default="0.01,0.03,0.1", help="multiples of g0")
    p.add_argument("--ms", default="10,30,100,300,1000,3000", help="numbers of KPCA components")
    p.add_argument("--regs", default="1e-5,1e-3,1e-1", help="LDA regularisation eps")
    p.add_argument("--clfs", default="ncc,1nn,5nn,15nn", help="classifier in LDA space")
    p.add_argument("--knn", default="1,3,5,7,9,15,21,51", help="k values for the plain k-NN baseline")
    p.add_argument("--jobs", type=int, default=1,
                   help="parallel CV tasks; each needs ~3 x n^2 x 8 bytes of memory")
    p.add_argument("--run-tag", default="kpca")
    p.add_argument("--out", default=None)
    a = p.parse_args()

    ds = load_dataset(a)
    out = a.out or os.path.join("results", ds.name, a.run_tag)
    os.makedirs(out, exist_ok=True)
    log = Logger(os.path.join(out, "log.txt"))
    log("=" * 90); log("Command: python " + " ".join(sys.argv))
    json.dump(vars(a), open(os.path.join(out, "config.json"), "w"), indent=1)

    X_final_raw, y_final = stratified_subset(ds.X_train, ds.y_train, a.n_final, a.seed)
    X_test_raw, y_test = stratified_subset(ds.X_test, ds.y_test, a.n_test, a.seed)
    K = len(np.unique(y_final))
    log(f"Dataset '{ds.name}': train {len(y_final)}, test {len(y_test)}, "
        f"{ds.X_train.shape[1]} features, {K} classes")

    if a.no_pca:
        Z, Zt = X_final_raw.astype(np.float64), X_test_raw.astype(np.float64)
        log("PCA disabled: kernels on the raw features")
    else:
        pca = PCA(variance_to_keep=a.pca_var).fit(X_final_raw)
        Z, Zt = pca.transform(X_final_raw), pca.transform(X_test_raw)
        log(f"PCA: {X_final_raw.shape[1]} -> {Z.shape[1]} dimensions "
            f"({100*pca.cumulative_ratio_[Z.shape[1]-1]:.2f}% variance)")
    g0 = gamma_scale(Z)
    log(f"gamma_0 = 1/(d*Var) = {g0:.4g}")

    # ---------------- baselines on the same samples ----------------
    log("\n--- Baselines (same training / test samples) ---")
    ks = [int(k) for k in a.knn.split(",")]
    cvk = cv_knn(Z, y_final, ks, a.cv, a.seed, log=log)
    k_best = int(cvk.loc[cvk.cv_mean.idxmax(), "k"])
    base_rows, preds = [], {}
    for label, clf in [(f"{k_best}-NN", NearestNeighbor(k_best)), ("Nearest Centroid", NearestCentroid())]:
        t0 = time.perf_counter(); clf.fit(Z, y_final); ft = time.perf_counter() - t0
        tr_acc = accuracy(y_final, clf.predict(Z))
        t0 = time.perf_counter(); yp = clf.predict(Zt); pt = time.perf_counter() - t0
        m = classification_metrics(y_test, yp, K)
        base_rows.append(dict(label=label, train_acc=tr_acc, test_acc=accuracy(y_test, yp),
                              f1_macro=m["f1_macro"], precision_macro=m["precision_macro"],
                              recall_macro=m["recall_macro"], fit_time=ft, pred_time=pt))
        preds[label] = yp
        log(f"  {label:18s} train {100*tr_acc:6.2f}%  test {100*accuracy(y_test, yp):6.2f}%  "
            f"F1 {100*m['f1_macro']:6.2f}%")

    # ---------------- cross-validation of KPCA+LDA ----------------
    from sklearn.model_selection import StratifiedKFold
    S = kernel_settings(g0, a)
    ms, regs, clfs = [int(x) for x in a.ms.split(",")], floats(a.regs), a.clfs.split(",")
    folds = list(StratifiedKFold(a.cv, shuffle=True, random_state=a.seed).split(Z, y_final))
    log(f"\n--- KPCA+LDA: {len(S)} kernel settings x {a.cv} folds = {len(S)*a.cv} eigen-decompositions "
        f"of {len(folds[0][0])} x {len(folds[0][0])} kernel matrices; "
        f"m = {ms}, eps = {regs}, classifiers = {clfs} ---")
    t0 = time.perf_counter()
    res = Parallel(n_jobs=a.jobs, verbose=10)(
        delayed(cv_task)(s, f, tr, va, Z, y_final, ms, regs, clfs)
        for s in S for f, (tr, va) in enumerate(folds))
    log(f"CV finished in {time.perf_counter()-t0:.0f} s")
    rows = [r for rr, _ in res for r in rr]
    times = pd.DataFrame([t for _, t in res])
    cvdf = pd.DataFrame(rows)
    keys = ["setting", "kind", "gamma", "gamma_mult", "degree", "coef0", "m", "reg", "clf"]
    g = (cvdf.groupby(keys, dropna=False)
         .agg(cv_mean=("acc", "mean"), cv_std=("acc", "std"), folds=("acc", "count"),
              m_available=("m_available", "min")).reset_index())
    # requested m larger than the components available in every fold repeat the same
    # result: keep only the first such m (= "all components") for each setting
    first_all = g[g.m >= g.m_available].groupby("setting").m.min()
    g = g[(g.m < g.m_available) | (g.m == g.setting.map(first_all))].reset_index(drop=True)
    tm = times.groupby("setting")[["time_kernel", "time_eig"]].mean().reset_index()
    g = g.merge(tm, on="setting", how="left")
    g.to_csv(os.path.join(out, "kpca_grid.csv"), index=False)
    cvdf.to_csv(os.path.join(out, "kpca_grid_folds.csv"), index=False)

    # best per kernel setting and per kernel type
    best_setting = g.loc[g.groupby("setting").cv_mean.idxmax()].sort_values("cv_mean", ascending=False)
    best_kind = g.loc[g.groupby("kind").cv_mean.idxmax()].sort_values("cv_mean", ascending=False)
    log("\nBest (m, eps, classifier) for every kernel setting (CV accuracy):")
    for _, r in best_setting.iterrows():
        n_within = int((g[g.setting == r.setting].cv_mean >= r.cv_mean - r.cv_std).sum())
        log(f"  {r.setting:18s} m={int(r.m):5d} eps={r.reg:g} {r.clf:5s} "
            f"CV {100*r.cv_mean:6.2f} +- {100*r.cv_std:4.2f}  ({n_within} within 1 std)  "
            f"eig {r.time_eig:6.1f}s")

    # ---------------- final models (best per kernel type), tested once ----------------
    log("\n--- Final KPCA+LDA models: retrained on all training samples, tested once ---")
    final_rows, models = [], {}
    for _, r in best_kind.iterrows():
        mdl = KPCALDA(r.kind, r.gamma, int(r.degree) if r.kind == "poly" else 3, r.coef0,
                      int(r.m), r.reg, r.clf).fit(Z, y_final)
        tr_acc = accuracy(y_final, mdl.clf_.predict(mdl.U_train_))
        t0 = time.perf_counter(); yp = mdl.predict(Zt); pt = time.perf_counter() - t0
        met = classification_metrics(y_test, yp, K)
        label = f"KPCA+LDA {r.kind}"
        final_rows.append(dict(label=label, setting=r.setting, m=int(r.m),
                               m_used=mdl.kpca_.alphas_.shape[1], reg=r.reg, clf=r.clf,
                               cv_mean=r.cv_mean, cv_std=r.cv_std,
                               train_acc=tr_acc, test_acc=accuracy(y_test, yp),
                               f1_macro=met["f1_macro"], precision_macro=met["precision_macro"],
                               recall_macro=met["recall_macro"],
                               fit_time=mdl.fit_time_, time_kernel=mdl.kpca_.time_kernel_,
                               time_eig=mdl.kpca_.time_eig_, time_lda=mdl.time_lda_, pred_time=pt,
                               explained_m=float(mdl.kpca_.explained_[:int(r.m)].sum()),
                               fisher_ratios=";".join(f"{v:.3g}" for v in mdl.lda_.eigenvalues_)))
        models[label] = mdl; preds[label] = yp
        log(f"  {label:20s} [{r.setting}, m={int(r.m)}, eps={r.reg:g}, {r.clf}]  "
            f"train {100*tr_acc:6.2f}%  test {100*accuracy(y_test, yp):6.2f}%  "
            f"F1 {100*met['f1_macro']:6.2f}%  fit {mdl.fit_time_:7.1f}s "
            f"(kernel {mdl.kpca_.time_kernel_:.1f}s, eig {mdl.kpca_.time_eig_:.1f}s, LDA {mdl.time_lda_:.1f}s)  "
            f"predict {pt:6.1f}s")
    fin = pd.DataFrame(final_rows)
    fin.to_csv(os.path.join(out, "final_comparison.csv"), index=False)
    pd.DataFrame(base_rows).to_csv(os.path.join(out, "baselines.csv"), index=False)
    np.savez_compressed(os.path.join(out, "predictions.npz"), y_test=y_test,
                        **{k.replace(" ", "_"): v for k, v in preds.items()})

    # ---------------- figures ----------------
    import matplotlib; matplotlib.use("Agg")
    import matplotlib.pyplot as plt
    best_label = fin.sort_values("cv_mean", ascending=False).iloc[0]["label"]   # chosen by CV
    best = models[best_label]; yp = preds[best_label]

    # CV accuracy vs number of KPCA components (best eps / classifier at each m)
    fig, ax = plt.subplots(figsize=(7, 4.2))
    for kind in best_kind.kind:
        sub = g[(g.kind == kind) & (g.setting == best_kind[best_kind.kind == kind].setting.iloc[0])]
        cur = sub.loc[sub.groupby("m").cv_mean.idxmax()].sort_values("m")
        ax.errorbar(cur.m, 100 * cur.cv_mean, yerr=100 * cur.cv_std, marker="o", capsize=3,
                    label=cur.setting.iloc[0])
    ax.set_xscale("log"); ax.set_xlabel("KPCA components m"); ax.set_ylabel("CV accuracy (%)")
    ax.set_title("KPCA+LDA: CV accuracy vs number of KPCA components"); ax.legend(); ax.grid(alpha=.3)
    plots._save(fig, out, "kpca_cv_vs_m.png")

    # CV accuracy vs RBF gamma
    sub = g[g.kind == "rbf"]
    if len(sub):
        cur = sub.loc[sub.groupby("gamma_mult").cv_mean.idxmax()].sort_values("gamma_mult")
        fig, ax = plt.subplots(figsize=(6, 4))
        ax.errorbar(cur.gamma_mult, 100 * cur.cv_mean, yerr=100 * cur.cv_std, marker="o", capsize=3)
        ax.set_xscale("log"); ax.set_xlabel("gamma / gamma_0"); ax.set_ylabel("CV accuracy (%)")
        ax.set_title("KPCA+LDA, RBF kernel: CV accuracy vs gamma"); ax.grid(alpha=.3)
        plots._save(fig, out, "kpca_cv_vs_gamma.png")

    # eigenvalue spectrum of the best model
    ev = best.kpca_.explained_
    fig, ax = plt.subplots(figsize=(6, 4))
    ax.plot(np.arange(1, len(ev) + 1), 100 * np.cumsum(ev))
    ax.axvline(best.n_components, ls="--", c="gray")
    ax.set_xscale("log"); ax.set_xlabel("kernel principal components"); ax.set_ylabel("cumulative variance in feature space (%)")
    ax.set_title(f"{best_label}: KPCA spectrum"); ax.grid(alpha=.3)
    plots._save(fig, out, "kpca_spectrum.png")

    # test samples in the first two LDA directions
    U = best.embed(Zt)
    fig, axes = plt.subplots(1, 2, figsize=(12, 5))
    for ax, (UU, yy, ttl) in zip(axes, [(best.U_train_, y_final, "training"), (U, y_test, "test")]):
        for c in range(K):
            mk = yy == c
            ax.scatter(UU[mk, 0], UU[mk, 1], s=3, alpha=.4, label=ds.class_names[c])
        ax.set_xlabel("LDA direction 1"); ax.set_ylabel("LDA direction 2"); ax.set_title(f"{ttl} samples")
    axes[1].legend(markerscale=4, fontsize=8, loc="best")
    fig.suptitle(f"{best_label}: samples in the first two LDA directions")
    plots._save(fig, out, "lda_space.png")

    plots.confusion(y_test, yp, ds.class_names, out,
                    f"{best_label} - test acc {100*accuracy(y_test, yp):.2f}%", "confusion_kpca.png")
    if ds.image_shape is not None:
        plots.examples(ds, X_test_raw, y_test, yp, out, correct=True, fname="examples_correct_kpca.png")
        plots.examples(ds, X_test_raw, y_test, yp, out, correct=False, fname="examples_wrong_kpca.png")
    else:
        plots.examples_nonimage(X_test_raw, y_test, yp, X_final_raw, y_final, ds.class_names, out,
                                seed=a.seed, feature_names=ds.feature_names)

    # ---------------- results.md ----------------
    L = [f"# KPCA+LDA – {ds.name}", "",
         f"train {len(y_final)}, test {len(y_test)}, features: {'raw' if a.no_pca else 'PCA'} ({Z.shape[1]}), "
         f"gamma_0 = {g0:.4g}", "",
         "## Final models (best CV setting per kernel), tested once", "",
         "| Method | setting | m | eps | classifier | CV acc (%) | train acc (%) | test acc (%) | macro F1 (%) | fit (s) | kernel (s) | eig (s) | LDA (s) | predict (s) |",
         "|---|---|---|---|---|---|---|---|---|---|---|---|---|---|"]
    for r in final_rows:
        L.append(f"| {r['label']} | {r['setting']} | {r['m_used']} | {r['reg']:g} | {r['clf']} | "
                 f"{100*r['cv_mean']:.2f} ± {100*r['cv_std']:.2f} | {100*r['train_acc']:.2f} | "
                 f"{100*r['test_acc']:.2f} | {100*r['f1_macro']:.2f} | {r['fit_time']:.1f} | "
                 f"{r['time_kernel']:.1f} | {r['time_eig']:.1f} | {r['time_lda']:.2f} | {r['pred_time']:.1f} |")
    for r in base_rows:
        L.append(f"| {r['label']} | – | – | – | – | – | {100*r['train_acc']:.2f} | {100*r['test_acc']:.2f} | "
                 f"{100*r['f1_macro']:.2f} | {r['fit_time']:.1f} | – | – | – | {r['pred_time']:.1f} |")
    L += ["", "## Best (m, eps, classifier) per kernel setting (5-fold CV)", "",
          "| setting | m | eps | classifier | CV acc (%) | settings within 1 std | eigen-decomposition per fold (s) |",
          "|---|---|---|---|---|---|---|"]
    for _, r in best_setting.iterrows():
        n_within = int((g[g.setting == r.setting].cv_mean >= r.cv_mean - r.cv_std).sum())
        L.append(f"| {r.setting} | {int(r.m)} | {r.reg:g} | {r.clf} | {100*r.cv_mean:.2f} ± {100*r.cv_std:.2f} | "
                 f"{n_within} of {int((g.setting == r.setting).sum())} | {r.time_eig:.1f} |")
    L += ["", "![](kpca_cv_vs_m.png)", "", "![](kpca_cv_vs_gamma.png)", "", "![](lda_space.png)", "",
          "![](confusion_kpca.png)", ""]
    open(os.path.join(out, "results.md"), "w", encoding="utf-8").write("\n".join(L))
    log(f"\nResults written to {out}")


if __name__ == "__main__":
    main()
