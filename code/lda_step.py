"""
STEP 2 of Part B: LDA on a saved KPCA result (from kpca_step.py), then classification.

Reads results\\<dataset>\\kpca\\<tag>\\kpca.npz and
  * either evaluates ONE setting you give (--m 300 --reg 1e-3 --clf ncc), or
  * chooses m, LDA regularisation and classifier by 5-fold CV on the training
    samples when you give lists (--m 10,100,1000 --reg 1e-5,1e-3,1e-1 --clf ncc,1nn,15nn),
then trains on all training samples and tests ONCE.

Note: the KPCA of step 1 was fitted on all training samples, so the CV folds here
share that KPCA (the same caveat as PCA in Part A). main_kpca.py repeats the KPCA
inside every fold if you need the strict version.

Examples
  python lda_step.py --kpca results\\covtype.scale01\\kpca\\rbf_g3
  python lda_step.py --kpca results\\cifar10\\kpca\\rbf_g1 --m 1000 --reg 1e-3 --clf ncc
  python lda_step.py --kpca results\\cifar10\\kpca\\rbf_g1 --m 100,300,1000,2000 --reg 1e-4,1e-2 --clf ncc,15nn
  python lda_step.py --kpca results\\cifar10\\kpca\\rbf_g1 --m 1000 --reg 1e-3 --clf ncc,1nn,7nn,svm-linear,svm-rbf --svm-C 0.1,1,10 --svm-gamma 0.3,1,3

Output (same folder): lda_<tag>.md, lda_cv_<tag>.csv, lda_space_<tag>.png, confusion_<tag>.png,
                      examples (CIFAR: images; covtype: feature profiles)
"""
from __future__ import annotations

import argparse, json, os, sys, time
import numpy as np
import pandas as pd

from experiments import accuracy, classification_metrics
from kpca_lda import LDA
from classifiers import NearestNeighbor, NearestCentroid, LibSVMClassifier
from features import gamma_scale


def candidates(spec, Cs, gms, degree):
    """
    Classifiers of Part A, applied to the LDA features.
      ncc            nearest class centroid
      <k>nn          k-nearest neighbour, e.g. 1nn, 7nn
      svm-linear     LIBSVM, linear kernel, every C in --svm-C
      svm-rbf        LIBSVM, RBF kernel, every C in --svm-C x gamma in --svm-gamma (multiples of gamma_0
                     of the LDA features)
      svm-poly       LIBSVM, polynomial kernel (degree --svm-degree, coef0 = 1), every C
      svm-sigmoid    LIBSVM, sigmoid kernel, every C x gamma
    Returns a list of (label, factory(U_train) -> unfitted classifier).
    """
    out = []
    for name in spec.split(","):
        name = name.strip()
        if name == "ncc":
            out.append(("ncc", lambda U: NearestCentroid()))
        elif name.endswith("nn"):
            k = int(name[:-2]); out.append((f"{k}nn", lambda U, k=k: NearestNeighbor(k)))
        elif name == "svm-linear":
            out += [(f"svm-linear C={C:g}", lambda U, C=C: LibSVMClassifier("linear", C=C)) for C in Cs]
        elif name == "svm-rbf":
            out += [(f"svm-rbf C={C:g} g={g:g}g0",
                     lambda U, C=C, g=g: LibSVMClassifier("rbf", C=C, gamma=g * gamma_scale(U))) for C in Cs for g in gms]
        elif name == "svm-poly":
            out += [(f"svm-poly C={C:g} d={degree}",
                     lambda U, C=C: LibSVMClassifier("poly", C=C, gamma=gamma_scale(U), degree=degree, coef0=1.0))
                    for C in Cs]
        elif name == "svm-sigmoid":
            out += [(f"svm-sigmoid C={C:g} g={g:g}g0",
                     lambda U, C=C, g=g: LibSVMClassifier("sigmoid", C=C, gamma=g * gamma_scale(U), coef0=0.0))
                    for C in Cs for g in gms]
        else:
            raise ValueError(f"unknown classifier {name}")
    return out


def main():
    p = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    p.add_argument("--kpca", required=True, help="folder written by kpca_step.py")
    p.add_argument("--m", default="10,30,100,300,1000,3000", help="KPCA components given to LDA (one value or a list)")
    p.add_argument("--reg", default="1e-5,1e-3,1e-1", help="LDA regularisation eps (one value or a list)")
    p.add_argument("--clf", default="ncc,1nn,5nn,15nn",
                   help="Part A classifiers on the LDA features: ncc, <k>nn, svm-linear, svm-rbf, svm-poly, svm-sigmoid")
    p.add_argument("--svm-C", default="1", help="C values for the SVM classifiers (list -> chosen by CV)")
    p.add_argument("--svm-gamma", default="1", help="gamma / gamma_0 (of the LDA features) for svm-rbf / svm-sigmoid")
    p.add_argument("--svm-degree", type=int, default=3, help="degree for svm-poly")
    p.add_argument("--cv", type=int, default=5)
    p.add_argument("--seed", type=int, default=0)
    p.add_argument("--tag", default=None, help="name for the output files (default: cv, or the setting)")
    p.add_argument("--no-examples", action="store_true", help="skip the example figures (no data reload)")
    a = p.parse_args()

    D = np.load(os.path.join(a.kpca, "kpca.npz"))
    info = json.load(open(os.path.join(a.kpca, "kpca.json")))
    P_tr, P_te = D["P_train"].astype(np.float64), D["P_test"].astype(np.float64)
    y_tr, y_te = D["y_train"], D["y_test"]
    names = info["class_names"]; K = len(np.unique(y_tr))
    m_av = P_tr.shape[1]
    ms = sorted({min(int(x), m_av) for x in a.m.split(",")})
    regs = [float(x) for x in a.reg.split(",")]
    cands = candidates(a.clf, [float(x) for x in a.svm_C.split(",")],
                       [float(x) for x in a.svm_gamma.split(",")], a.svm_degree)
    cfac = dict(cands)
    clfs = [c for c, _ in cands]
    multi = len(ms) * len(regs) * len(clfs) > 1
    tag = a.tag or ("cv" if multi else f"m{ms[0]}_eps{regs[0]:g}_{clfs[0]}".replace(" ", "_").replace("=", ""))
    print("=" * 80); print("python " + " ".join(sys.argv))
    print(f"KPCA input: {a.kpca}  ({info['kernel']}, {m_av} components, train {len(y_tr)}, test {len(y_te)})")

    # ---------- choose (m, eps, classifier) by CV, if more than one candidate ----------
    if len(ms) * len(regs) * len(clfs) > 1:
        from sklearn.model_selection import StratifiedKFold
        rows = []
        for f, (tr, va) in enumerate(StratifiedKFold(a.cv, shuffle=True, random_state=a.seed).split(P_tr, y_tr)):
            for m in ms:
                for eps in regs:
                    lda = LDA(eps).fit(P_tr[tr, :m], y_tr[tr])
                    Utr, Uva = lda.transform(P_tr[tr, :m]), lda.transform(P_tr[va, :m])
                    for c in clfs:
                        acc = accuracy(y_tr[va], cfac[c](Utr).fit(Utr, y_tr[tr]).predict(Uva))
                        rows.append(dict(fold=f, m=m, reg=eps, clf=c, acc=acc))
        cv = (pd.DataFrame(rows).groupby(["m", "reg", "clf"]).acc
              .agg(cv_mean="mean", cv_std="std").reset_index().sort_values("cv_mean", ascending=False))
        cv.to_csv(os.path.join(a.kpca, f"lda_cv_{tag}.csv"), index=False)
        print(f"\n{a.cv}-fold CV on the training samples (best 10 of {len(cv)}):")
        for _, r in cv.head(10).iterrows():
            print(f"   m={int(r.m):5d}  eps={r.reg:<7g} {r.clf:24s}  CV {100*r.cv_mean:6.2f} ± {100*r.cv_std:4.2f}")
        b = cv.iloc[0]
        m, eps, c = int(b.m), float(b.reg), b.clf
        n_within = int((cv.cv_mean >= b.cv_mean - b.cv_std).sum())
        print(f"chosen: m={m}, eps={eps:g}, {c}  ({n_within} settings within 1 std of the best)")
    else:
        cv, (m, eps, c) = None, (ms[0], regs[0], clfs[0])

    # ---------- final model: all training samples, test once ----------
    t0 = time.perf_counter()
    lda = LDA(eps).fit(P_tr[:, :m], y_tr)
    U_tr = lda.transform(P_tr[:, :m])
    clf = cfac[c](U_tr).fit(U_tr, y_tr)
    t_fit = time.perf_counter() - t0
    t0 = time.perf_counter(); U_te = lda.transform(P_te[:, :m]); yp = clf.predict(U_te); t_pred = time.perf_counter() - t0
    tr_acc = accuracy(y_tr, clf.predict(U_tr)); te_acc = accuracy(y_te, yp)
    met = classification_metrics(y_te, yp, K)
    total_fit = info["fit_time"] + t_fit
    print(f"\nKPCA+LDA [{info['kernel']}, m={m}, eps={eps:g}, {c}]: train {100*tr_acc:.2f}%  test {100*te_acc:.2f}%  "
          f"macro F1 {100*met['f1_macro']:.2f}%")
    print(f"  time: KPCA fit {info['fit_time']:.1f} s + LDA/classifier {t_fit:.2f} s = {total_fit:.1f} s; "
          f"prediction: KPCA projection {info['time_project_test']:.1f} s + LDA {t_pred:.2f} s")
    print("  Fisher ratio of the LDA directions: " + ", ".join(f"{v:.3g}" for v in lda.eigenvalues_))

    res = dict(kpca=a.kpca, kernel=info["kernel"], gamma_mult=info["gamma_mult"], degree=info["degree"],
               m=m, reg=eps, clf=c, train_acc=tr_acc, test_acc=te_acc, f1_macro=met["f1_macro"],
               precision_macro=met["precision_macro"], recall_macro=met["recall_macro"],
               fit_time_total=total_fit, kpca_fit_time=info["fit_time"], lda_fit_time=t_fit,
               pred_time=info["time_project_test"] + t_pred,
               cv_mean=None if cv is None else float(cv.iloc[0].cv_mean),
               cv_std=None if cv is None else float(cv.iloc[0].cv_std))
    pd.DataFrame([res]).to_csv(os.path.join(a.kpca, f"lda_result_{tag}.csv"), index=False)

    # ---------- figures ----------
    import matplotlib; matplotlib.use("Agg")
    import matplotlib.pyplot as plt
    import plots
    if U_tr.shape[1] >= 2:
        fig, axes = plt.subplots(1, 2, figsize=(12, 5))
        for ax, (UU, yy, t) in zip(axes, [(U_tr, y_tr, "training"), (U_te, y_te, "test")]):
            for k in range(K):
                s = yy == k
                ax.scatter(UU[s, 0], UU[s, 1], s=3, alpha=.4, label=names[k])
            ax.set_xlabel("LDA direction 1"); ax.set_ylabel("LDA direction 2"); ax.set_title(f"{t} samples")
        axes[1].legend(markerscale=4, fontsize=8)
        fig.suptitle(f"KPCA ({info['kernel']}) + LDA, m={m}: first two LDA directions"); fig.tight_layout()
        fig.savefig(os.path.join(a.kpca, f"lda_space_{tag}.png"), dpi=130); plt.close(fig)
    plots.confusion(y_te, yp, names, a.kpca, f"KPCA+LDA {info['kernel']} - test acc {100*te_acc:.2f}%",
                    f"confusion_{tag}.png")

    if not a.no_examples:     # reload the raw test samples for the example figures
        from data import load_dataset, stratified_subset
        ns = argparse.Namespace(**{k: info[k] for k in info})
        ds = load_dataset(ns)
        X_te_raw, y_chk = stratified_subset(ds.X_test, ds.y_test, info["n_test"], info["seed"])
        assert np.array_equal(y_chk, y_te), "test subset mismatch"
        if ds.image_shape is not None:
            plots.examples(ds, X_te_raw, y_te, yp, a.kpca, correct=True, fname=f"examples_correct_{tag}.png")
            plots.examples(ds, X_te_raw, y_te, yp, a.kpca, correct=False, fname=f"examples_wrong_{tag}.png")
        else:
            X_tr_raw, _ = stratified_subset(ds.X_train, ds.y_train, info["n_final"], info["seed"])
            fp, _ = plots.examples_nonimage(X_te_raw, y_te, yp, X_tr_raw, y_tr, names, a.kpca,
                                            seed=info["seed"], feature_names=ds.feature_names)
            os.replace(fp, os.path.join(a.kpca, f"examples_nonimage_{tag}.png"))

    L = [f"# KPCA ({info['kernel']}) + LDA – {info['dataset_name']}", "",
         f"KPCA: {a.kpca} ({info['features']}, gamma {info['gamma']:.4g}, {m_av} components)", "",
         f"Chosen: m = {m}, eps = {eps:g}, classifier = {c}"
         + ("" if cv is None else f" (CV {100*cv.iloc[0].cv_mean:.2f} ± {100*cv.iloc[0].cv_std:.2f}%)"), "",
         f"train accuracy {100*tr_acc:.2f}%, test accuracy {100*te_acc:.2f}%, macro F1 {100*met['f1_macro']:.2f}%", "",
         f"fit: KPCA {info['fit_time']:.1f} s + LDA {t_fit:.2f} s; predict: {info['time_project_test'] + t_pred:.1f} s", ""]
    if cv is not None:
        L += ["| m | eps | classifier | CV acc (%) |", "|---|---|---|---|"]
        L += [f"| {int(r.m)} | {r.reg:g} | {r.clf} | {100*r.cv_mean:.2f} ± {100*r.cv_std:.2f} |" for _, r in cv.iterrows()]
    open(os.path.join(a.kpca, f"lda_{tag}.md"), "w", encoding="utf-8").write("\n".join(L))
    print(f"\nSaved in {a.kpca}  (lda_{tag}.md, lda_space_{tag}.png, confusion_{tag}.png)")


if __name__ == "__main__":
    main()
