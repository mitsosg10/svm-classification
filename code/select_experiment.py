"""
select_experiment.py - Extra study: train the SVM only on the "hard" training samples
======================================================================================

Idea
----
An SVM's solution depends only on its support vectors (points on/inside the margin
or misclassified). Every point with alpha = 0 could be deleted without changing the
model. SMO training costs ~n^2..n^3, so if a CHEAP model could tell us in advance
which points are likely to become support vectors, the expensive RBF SVM could be
trained on far fewer points.

Procedure (instance selection by the margin of a cheap model)
  1. Train a cheap "selector" on the full training set:
        ncc    - Nearest Class Centroid (practically free)
        linear - linear SVM, LIBLINEAR solver (fast, from the LIBSVM authors)
  2. For every training sample compute its margin under the selector
        m(x) = score(true class) - max score(other classes)
     m < 0: misclassified, m small: barely correct, m large: easy.
  3. For a budget of f*n samples (f = --fracs), keep the (1-e)*f*n samples with the
     SMALLEST margin ("hard") + e*f*n random samples of the rest (e = --easy-share),
     so every class keeps some typical points.
  4. Train the RBF SVM (same C, gamma for every run) on
        (a) the full training set              - reference
        (b) the hard subset of each selector   - the idea
        (c) a RANDOM subset of the same size   - control: is it the selection or just less data?
     NCC and 1-NN are trained on the same subsets to show how the selection affects them.
  5. Report validation / test accuracy, macro F1, training time, #SV, class mix of
     each subset, and "SV recall" = fraction of the full model's support vectors
     that the subset contains (how well the cheap model predicts the SVs).

Choose the fraction on the VALIDATION accuracy; test accuracy is only reported.

Usage
  python select_experiment.py --from-run results/cifar10/main --run-tag select
  python select_experiment.py --n-final 20000 --fracs 0.2,0.4,0.6,0.8 --C 10 --gamma-mult 1
  python select_experiment.py --dataset libsvm --train-file data/covtype.scale --run-tag select
"""
from __future__ import annotations

import argparse
import json
import os
import time

import numpy as np
import pandas as pd

from classifiers import LibSVMClassifier, NearestCentroid, NearestNeighbor, squared_euclidean
from data import add_data_args, load_dataset, stratified_subset
from experiments import accuracy, classification_metrics
from features import PCA, gamma_scale
from plots import _save, plt

SEL_COLORS = {"random": "#8C8C8C", "ncc": "#4C72B0", "linear": "#DD8452", "full": "#000000"}


# ----------------------------------------------------------------- selectors
def margins_ncc(Z, y):
    """score_c(x) = -||x - m_c||^2  (larger = closer to class c)."""
    ncc = NearestCentroid().fit(Z, y)
    S = -squared_euclidean(Z, ncc.centroids_)
    return _margin(S, y), ncc


def margins_linear(Z, y, C=0.01):
    """One-vs-rest linear SVM (LIBLINEAR) decision values w_c.x + b_c."""
    from sklearn.svm import LinearSVC
    clf = LinearSVC(C=C, dual=False, max_iter=2000).fit(Z, y)
    S = clf.decision_function(Z)
    if S.ndim == 1:                                   # binary: one column
        S = np.stack([-S, S], 1)
    return _margin(S, y), clf


def _margin(S, y):
    n = len(y)
    true = S[np.arange(n), y]
    S2 = S.copy(); S2[np.arange(n), y] = -np.inf
    return true - S2.max(1)


def select_hard(margin, frac, easy_share, rng, y=None):
    """
    Keep frac*n samples: the (1-easy_share) share with the smallest margins + random others.
    If y is given (per-class selection, the default) this is done INSIDE every class with a
    budget proportional to the class size, so the class mix of the subset stays the same as
    in the full set (plain selection over-represents hard classes and can drop easy ones).
    """
    if y is not None:
        parts = []
        for c in np.unique(y):
            ic = np.where(y == c)[0]
            parts.append(ic[select_hard(margin[ic], frac, easy_share, rng)])
        return np.sort(np.concatenate(parts))
    n = len(margin)
    m = int(round(frac * n))
    n_hard = int(round((1 - easy_share) * m))
    order = np.argsort(margin)                        # hardest first
    hard = order[:n_hard]
    rest = order[n_hard:]
    easy = rng.choice(rest, m - n_hard, replace=False) if m > n_hard else np.array([], int)
    return np.sort(np.concatenate([hard, easy]))


# ----------------------------------------------------------------- main
def main():
    p = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    add_data_args(p)
    p.add_argument("--n-final", type=int, default=20000, help="size of the full training set")
    p.add_argument("--n-val", type=int, default=2000, help="validation samples (taken from training)")
    p.add_argument("--n-test", type=int, default=None)
    p.add_argument("--pca-var", type=float, default=0.90)
    p.add_argument("--fracs", default="0.1,0.2,0.4,0.6,0.8", help="fractions of the training set to keep")
    p.add_argument("--easy-share", type=float, default=0.1,
                   help="share of the kept budget filled with random EASY samples")
    p.add_argument("--selectors", default="ncc,linear")
    p.add_argument("--no-per-class", action="store_true",
                   help="select the hardest samples globally instead of within each class "
                        "(changes the class mix of the subset - compare both)")
    p.add_argument("--kernel", default="rbf")
    p.add_argument("--C", type=float, default=10.0)
    p.add_argument("--gamma-mult", type=float, default=1.0, help="gamma = gamma_mult * gamma_0")
    p.add_argument("--from-run", default=None,
                   help="take kernel/C/gamma_mult of the best model of this kernel from a main.py run "
                        "folder (its svm_grid.csv), e.g. results/cifar10/main")
    p.add_argument("--cache-mb", type=int, default=1000)
    p.add_argument("--run-tag", default=None)
    p.add_argument("--out", default=None)
    args = p.parse_args()

    if args.from_run:
        g = pd.read_csv(os.path.join(args.from_run, "svm_grid.csv"))
        g = g[g.kernel == args.kernel].sort_values(["val_acc", "n_sv"], ascending=[False, True])
        if g.empty:
            raise SystemExit(f"no {args.kernel} rows in {args.from_run}/svm_grid.csv")
        args.C = float(g.iloc[0].C)
        if "gamma_mult" in g and pd.notna(g.iloc[0].gamma_mult):
            args.gamma_mult = float(g.iloc[0].gamma_mult)
        print(f"Using best {args.kernel} parameters of {args.from_run}: C={args.C:g}, "
              f"gamma={args.gamma_mult:g}*gamma_0")

    rng = np.random.default_rng(args.seed)
    t_start = time.perf_counter()
    ds = load_dataset(args)
    tag = args.run_tag or time.strftime("select_%Y%m%d_%H%M%S")
    out = args.out or os.path.join("results", ds.name, tag)
    if os.path.exists(os.path.join(out, "selection.md")):
        raise SystemExit(f"{out} already contains results - choose another --run-tag")
    os.makedirs(out, exist_ok=True)
    logf = open(os.path.join(out, "log.txt"), "w", encoding="utf-8")

    def log(*a):
        s = " ".join(str(x) for x in a); print(s, flush=True); logf.write(s + "\n"); logf.flush()

    log(ds.summary())
    X_all, y_all = stratified_subset(ds.X_train, ds.y_train, args.n_final + args.n_val, args.seed)
    from sklearn.model_selection import train_test_split
    X_tr, X_val, y_tr, y_val = train_test_split(X_all, y_all, test_size=args.n_val,
                                                stratify=y_all, random_state=args.seed)
    X_te, y_te = stratified_subset(ds.X_test, ds.y_test, args.n_test, args.seed)
    pca = PCA(variance_to_keep=args.pca_var).fit(X_tr)
    Z_tr, Z_val, Z_te = pca.transform(X_tr), pca.transform(X_val), pca.transform(X_te)
    g0 = gamma_scale(Z_tr)
    K = len(ds.class_names)
    n = len(y_tr)
    log(f"train {n} / val {len(y_val)} / test {len(y_te)}; {pca.describe()}")
    svm_params = dict(kernel=args.kernel, C=args.C, gamma=args.gamma_mult * g0, cache_mb=args.cache_mb)
    log(f"SVM for every run: {LibSVMClassifier(**svm_params).options()}")

    rows = []

    def run(name, frac, idx, sv_full=None):
        Xs, ys = Z_tr[idx], y_tr[idx]
        r = dict(subset=name, frac=frac, n_train=len(idx))
        t0 = time.perf_counter()
        svm = LibSVMClassifier(**svm_params).fit(Xs, ys)
        r["svm_fit_time"] = time.perf_counter() - t0
        t0 = time.perf_counter()
        yp = svm.predict(Z_te)
        r["svm_pred_time"] = time.perf_counter() - t0
        r["svm_val_acc"] = accuracy(y_val, svm.predict(Z_val))
        r["svm_test_acc"] = accuracy(y_te, yp)
        r["svm_f1"] = classification_metrics(y_te, yp, K)["f1_macro"]
        r["n_sv"] = svm.n_support_vectors
        r["converged"] = svm.converged_
        if sv_full is not None:
            r["sv_recall"] = float(np.isin(sv_full, idx).mean())
        r["ncc_test_acc"] = accuracy(y_te, NearestCentroid().fit(Xs, ys).predict(Z_te))
        r["nn1_test_acc"] = accuracy(y_te, NearestNeighbor(1).fit(Xs, ys).predict(Z_te))
        cls = np.bincount(ys, minlength=K) / len(ys)
        for c in range(K):
            r[f"share_{ds.class_names[c]}"] = cls[c]
        rows.append(r)
        log(f"  {name:7s} keep {100*frac:5.1f}% ({len(idx):6d})  SVM val {100*r['svm_val_acc']:6.2f}% "
            f"test {100*r['svm_test_acc']:6.2f}%  F1 {100*r['svm_f1']:6.2f}%  fit {r['svm_fit_time']:7.1f}s  "
            f"#SV {r['n_sv']:6d}" + (f"  SV-recall {100*r['sv_recall']:5.1f}%" if "sv_recall" in r else "")
            + f"  | NCC {100*r['ncc_test_acc']:5.2f}%  1-NN {100*r['nn1_test_acc']:5.2f}%"
            + ("" if r["converged"] else "  [MAX ITER]"))
        return svm

    # ---- (a) full reference
    log("\n--- Full training set (reference) ---")
    full = run("full", 1.0, np.arange(n))
    sv_full = full.support_indices
    full_svm_test = rows[-1]["svm_test_acc"]

    # ---- selectors' margins
    margins, sel_info = {}, {}
    for s in args.selectors.split(","):
        t0 = time.perf_counter()
        if s == "ncc":
            m, model = margins_ncc(Z_tr, y_tr)
            te_acc = accuracy(y_te, model.predict(Z_te))
        elif s == "linear":
            m, model = margins_linear(Z_tr, y_tr)
            te_acc = accuracy(y_te, model.predict(Z_te))
        else:
            raise SystemExit(f"unknown selector {s}")
        sel_info[s] = dict(time=time.perf_counter() - t0, train_err=float(np.mean(m < 0)), test_acc=te_acc)
        margins[s] = m
        # how well does the margin rank the real SVs?  (AUC: SV vs non-SV by -margin)
        is_sv = np.zeros(n, bool); is_sv[sv_full] = True
        from sklearn.metrics import roc_auc_score
        sel_info[s]["sv_auc"] = float(roc_auc_score(is_sv, -m)) if 0 < is_sv.sum() < n else np.nan
        log(f"selector {s}: {sel_info[s]['time']:.1f}s, misclassifies {100*sel_info[s]['train_err']:.1f}% "
            f"of training samples, test acc {100*te_acc:.2f}%, AUC(margin -> is SV) {sel_info[s]['sv_auc']:.3f}")

    # ---- (b) hard subsets and (c) random control, for every fraction
    fracs = [float(f) for f in args.fracs.split(",")]
    for f in fracs:
        log(f"\n--- keep {100*f:.0f}% of the training set ---")
        run("random", f, np.sort(rng.choice(n, int(round(f * n)), replace=False)), sv_full)
        for s, m in margins.items():
            run(s, f, select_hard(m, f, args.easy_share, rng,
                                  None if args.no_per_class else y_tr), sv_full)

    df = pd.DataFrame(rows)
    df.to_csv(os.path.join(out, "selection.csv"), index=False)

    # ---------------------------------------------------------- figures
    fig, ax = plt.subplots(1, 3, figsize=(17, 4.4))
    for name in ["random"] + list(margins):
        d = df[df.subset == name].sort_values("frac")
        ax[0].plot(100 * d.frac, 100 * d.svm_test_acc, "o-", color=SEL_COLORS.get(name), label=name)
        ax[1].plot(100 * d.frac, d.svm_fit_time, "o-", color=SEL_COLORS.get(name), label=name)
        ax[2].plot(100 * d.frac, 100 * d.sv_recall, "o-", color=SEL_COLORS.get(name), label=name)
    fr = df[df.subset == "full"].iloc[0]
    ax[0].axhline(100 * fr.svm_test_acc, color="k", ls="--", lw=1, label="full set")
    ax[1].axhline(fr.svm_fit_time, color="k", ls="--", lw=1, label="full set")
    ax[2].plot([0, 100], [0, 100], color="k", ls=":", lw=1, label="random expectation")
    ax[0].set(xlabel="% of training set kept", ylabel="SVM test accuracy (%)", title="Accuracy")
    ax[1].set(xlabel="% of training set kept", ylabel="SVM training time (s)", title="Training time")
    ax[2].set(xlabel="% of training set kept", ylabel="% of full-model SVs kept",
              title="SV recall: does the subset contain the real SVs?")
    for a in ax:
        a.legend(fontsize=8)
    _save(fig, out, "selection_curves.png")

    fig, ax = plt.subplots(1, len(margins), figsize=(6.5 * len(margins), 3.8), squeeze=False)
    is_sv = np.zeros(n, bool); is_sv[sv_full] = True
    for a, (s, m) in zip(ax[0], margins.items()):
        bins = np.linspace(np.percentile(m, 0.5), np.percentile(m, 99.5), 60)
        a.hist(m[is_sv], bins=bins, alpha=0.6, label="SV of the full RBF SVM", color="#C44E52")
        a.hist(m[~is_sv], bins=bins, alpha=0.6, label="not an SV", color="#4C72B0")
        a.axvline(0, color="k", lw=1)
        a.set(xlabel=f"{s} margin  (<0 = misclassified by {s})", ylabel="training samples",
              title=f"{s}: margin vs. becoming a support vector (AUC {sel_info[s]['sv_auc']:.2f})")
        a.legend(fontsize=8)
    _save(fig, out, "selection_margins.png")

    mid = min(fracs, key=lambda f: abs(f - 0.4))
    sub = df[(df.frac == mid) | (df.subset == "full")]
    share_cols = [c for c in df.columns if c.startswith("share_")]
    fig, a = plt.subplots(figsize=(10, 3.8))
    bottom = np.zeros(len(sub))
    cmap = plt.get_cmap("tab10")
    for c, col in enumerate(share_cols):
        a.bar(sub.subset, 100 * sub[col], bottom=bottom, color=cmap(c % 10), label=col[6:])
        bottom += 100 * sub[col].values
    a.set(ylabel="% of subset", title=f"Class mix of the subsets (keep {100*mid:.0f}%)")
    a.legend(fontsize=7, bbox_to_anchor=(1.01, 1), loc="upper left")
    _save(fig, out, "selection_class_mix.png")

    # hardest / easiest training images per selector
    if ds.image_shape is not None:
        for s, m in margins.items():
            order = np.argsort(m)
            picks = [("hardest (most negative margin)", order[:10]),
                     ("easiest (largest margin)", order[::-1][:10])]
            fig, ax = plt.subplots(2, 10, figsize=(16, 4.2))
            for r_, (ttl, idx) in enumerate(picks):
                im = ds.to_images(X_tr[idx])
                for j, i in enumerate(idx):
                    ax[r_, j].imshow(im[j]); ax[r_, j].axis("off")
                    ax[r_, j].set_title(f"{ds.class_names[y_tr[i]]}\nm={m[i]:.2g}", fontsize=7)
                ax[r_, 0].text(-0.1, 0.5, ttl, transform=ax[r_, 0].transAxes, rotation=90,
                               ha="right", va="center", fontsize=8)
            fig.suptitle(f"Training images ranked by the {s} selector", y=1.0)
            _save(fig, out, f"selection_examples_{s}.png")

    # ---------------------------------------------------------- report
    pct = lambda v: f"{100*v:.2f}"
    L = [f"# Instance selection experiment – {ds.name}", "",
         f"* Training {n}, validation {len(y_val)}, test {len(y_te)}; {pca.describe()}",
         f"* SVM in every run: `{LibSVMClassifier(**svm_params).options()}`",
         f"* Hard subset = smallest margins + {100*args.easy_share:.0f}% of the budget random easy samples, "
         f"selected {'globally' if args.no_per_class else 'within each class (class mix preserved)'}",
         f"* Total time {(time.perf_counter()-t_start)/60:.1f} min", "",
         "## Selectors", "",
         "| selector | time (s) | training samples misclassified (%) | its own test acc (%) | "
         "AUC margin→SV |", "|---|---|---|---|---|"]
    for s, i in sel_info.items():
        L.append(f"| {s} | {i['time']:.1f} | {pct(i['train_err'])} | {pct(i['test_acc'])} | {i['sv_auc']:.3f} |")
    L += ["", "AUC = probability that a random support vector of the full RBF SVM has a smaller "
          "selector margin than a random non-SV (0.5 = no better than chance, 1 = perfect).", "",
          "## Results", "", "![](selection_curves.png)", "",
          "| subset | kept (%) | n | SVM val (%) | SVM test (%) | Δ vs full | F1 (%) | fit (s) | speed-up | "
          "#SV | SV recall (%) | NCC test (%) | 1-NN test (%) |",
          "|---|---|---|---|---|---|---|---|---|---|---|---|---|"]
    for _, r in df.iterrows():
        rec = "" if pd.isna(r.get("sv_recall", np.nan)) else pct(r.sv_recall)
        L.append(f"| {r.subset} | {100*r.frac:.0f} | {r.n_train} | {pct(r.svm_val_acc)} | {pct(r.svm_test_acc)} | "
                 f"{100*(r.svm_test_acc-full_svm_test):+.2f} | {pct(r.svm_f1)} | {r.svm_fit_time:.1f} | "
                 f"{fr.svm_fit_time / max(r.svm_fit_time, 1e-9):.1f}× | {r.n_sv} | {rec} | "
                 f"{pct(r.ncc_test_acc)} | {pct(r.nn1_test_acc)} |")
    L += ["", "## Margins and support vectors", "", "![](selection_margins.png)", "",
          "## Class mix", "", "![](selection_class_mix.png)", ""]
    if ds.image_shape is not None:
        L += [f"![](selection_examples_{s}.png)" for s in margins]
    L += ["", "## How to read it", "",
          "* **hard vs random** at the same size: if hard ≫ random, the *selection* helps, not just less data.",
          "* **hard vs full**: the accuracy cost of the speed-up.",
          "* **SV recall** above the diagonal: the cheap model finds the SVM's important points.",
          "* **NCC / 1-NN** usually get *worse* on hard subsets: they need typical (easy) samples; "
          "the selection is tailored to SVMs.",
          "* Choose the fraction by **validation** accuracy, not test."]
    with open(os.path.join(out, "selection.md"), "w", encoding="utf-8") as f:
        f.write("\n".join(L) + "\n")
    with open(os.path.join(out, "config.json"), "w") as f:
        json.dump(vars(args), f, indent=2)
    log(f"\nDone in {(time.perf_counter()-t_start)/60:.1f} min. Results in {out}/selection.md")


if __name__ == "__main__":
    main()
