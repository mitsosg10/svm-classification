"""
plots.py - All figures used in the report / presentation
=========================================================
Every function saves a PNG in the output folder and returns its path.
"""
from __future__ import annotations

import os

import matplotlib
matplotlib.use("Agg")                    # no screen needed
import matplotlib.pyplot as plt
import numpy as np

plt.rcParams.update({"figure.dpi": 120, "savefig.bbox": "tight", "font.size": 10,
                     "axes.grid": True, "grid.alpha": 0.3})
KERNEL_COLORS = {"linear": "#1f77b4", "rbf": "#d62728", "poly": "#2ca02c", "sigmoid": "#9467bd"}


def _save(fig, out, name):
    path = os.path.join(out, name)
    fig.savefig(path)
    plt.close(fig)
    return path


def pca_variance(pca, out, target=0.90):
    fig, ax = plt.subplots(1, 2, figsize=(11, 3.8))
    n = min(len(pca.cumulative_ratio_), max(4 * pca.k_, 50))
    ax[0].plot(np.arange(1, n + 1), 100 * pca.cumulative_ratio_[:n], lw=2)
    ax[0].axhline(100 * target, color="r", ls="--", lw=1, label=f"{100*target:.0f}% target")
    ax[0].axvline(pca.k_, color="k", ls=":", lw=1, label=f"k = {pca.k_}")
    ax[0].set(xlabel="number of principal components", ylabel="cumulative variance kept (%)",
              title="PCA: cumulative explained variance")
    ax[0].legend()
    m = min(60, len(pca.explained_variance_ratio_all_))
    ax[1].bar(np.arange(1, m + 1), 100 * pca.explained_variance_ratio_all_[:m])
    ax[1].set(xlabel="component", ylabel="variance (%)", title=f"Variance of the first {m} components")
    return _save(fig, out, "pca_variance.png")


def pca_reconstruction(ds, pca, X_raw, out, n=8):
    imgs = ds.to_images(X_raw[:n])
    if imgs is None:
        return None
    rec = ds.to_images(np.clip(pca.inverse_transform(pca.transform(X_raw[:n])), 0, 1))
    fig, ax = plt.subplots(2, n, figsize=(1.4 * n, 3.2))
    for i in range(n):
        ax[0, i].imshow(imgs[i]); ax[1, i].imshow(rec[i])
        ax[0, i].axis("off"); ax[1, i].axis("off")
    ax[0, 0].set_title("original", loc="left", fontsize=9)
    ax[1, 0].set_title(f"PCA k={pca.k_} ({100*pca.kept_variance_:.1f}%)", loc="left", fontsize=9)
    return _save(fig, out, "pca_reconstruction.png")


def eigenimages(ds, pca, out, n=10):
    if ds.image_shape is None:
        return None
    comps = pca.components_[:, :n].T
    imgs = ds.to_images(comps)
    fig, ax = plt.subplots(1, n, figsize=(1.4 * n, 1.8))
    for i in range(n):
        im = imgs[i]
        ax[i].imshow((im - im.min()) / (im.max() - im.min() + 1e-12))
        ax[i].set_title(f"PC{i+1}", fontsize=8); ax[i].axis("off")
    return _save(fig, out, "pca_eigenimages.png")


def linear_vs_C(df, out, val_label="validation"):
    d = df[df.kernel == "linear"].sort_values("C")
    if d.empty:
        return None
    fig, ax = plt.subplots(1, 2, figsize=(11, 3.8))
    for col, lab in [("train_acc", "train"), ("val_acc", val_label), ("test_acc", "test")]:
        ax[0].semilogx(d.C, 100 * d[col], "o-", label=lab)
    ax[0].set(xlabel="C", ylabel="accuracy (%)", title="Linear SVM: accuracy vs C")
    ax[0].legend()
    ax[1].semilogx(d.C, d.fit_time, "o-", color="k", label="training time")
    ax2 = ax[1].twinx(); ax2.grid(False)
    ax2.semilogx(d.C, d.n_sv, "s--", color="tab:orange", label="#support vectors")
    ax[1].set(xlabel="C", ylabel="training time (s)", title="Linear SVM: cost vs C")
    ax2.set_ylabel("#support vectors", color="tab:orange")
    return _save(fig, out, "svm_linear_C.png")


def rbf_heatmaps(df, out, val_label="validation"):
    d = df[df.kernel == "rbf"]
    if d.empty:
        return None
    fig, ax = plt.subplots(1, 4, figsize=(19, 3.9))
    for a, (col, title, fmt) in zip(ax, [("train_acc", "train acc (%)", "{:.1f}"),
                                         ("val_acc", f"{val_label} acc (%)", "{:.1f}"),
                                         ("test_acc", "test acc (%)", "{:.1f}"),
                                         ("fit_time", "training time (s)", "{:.1f}")]):
        piv = d.pivot_table(index="C", columns="gamma_mult", values=col)
        vals = piv.values * (100 if "acc" in col else 1)
        im = a.imshow(vals, cmap="viridis" if "acc" in col else "magma", aspect="auto", origin="lower")
        a.set_xticks(range(len(piv.columns)), [f"{g:g}" for g in piv.columns])
        a.set_yticks(range(len(piv.index)), [f"{c:g}" for c in piv.index])
        a.set(xlabel=r"$\gamma$ / $\gamma_0$", ylabel="C", title=f"RBF: {title}")
        a.grid(False)
        for i in range(vals.shape[0]):
            for j in range(vals.shape[1]):
                a.text(j, i, fmt.format(vals[i, j]), ha="center", va="center", color="w", fontsize=8)
        fig.colorbar(im, ax=a, fraction=0.046)
    return _save(fig, out, "svm_rbf_heatmap.png")


def poly_degree(df, out, val_label="validation"):
    d = df[df.kernel == "poly"]
    if d.empty:
        return None
    fig, ax = plt.subplots(1, 2, figsize=(11, 3.8))
    for C, g in d.groupby("C"):
        g = g.sort_values("degree")
        ax[0].plot(g.degree, 100 * g.val_acc, "o-", label=f"C={C:g}")
        ax[1].plot(g.degree, g.fit_time, "o-", label=f"C={C:g}")
    ax[0].set(xlabel="degree", ylabel=f"{val_label} accuracy (%)", title="Polynomial SVM")
    ax[1].set(xlabel="degree", ylabel="training time (s)", title="Polynomial SVM: training time")
    ax[0].legend(); ax[1].legend()
    return _save(fig, out, "svm_poly_degree.png")


def method_comparison(final_rows, out):
    names = [r["label"] for r in final_rows]
    tr = [100 * r["train_acc"] for r in final_rows]
    te = [100 * r["test_acc"] for r in final_rows]
    ft = [r["fit_time"] for r in final_rows]
    pt = [r["pred_time"] for r in final_rows]
    x = np.arange(len(names))
    fig, ax = plt.subplots(1, 2, figsize=(14, 4.4))
    ax[0].bar(x - 0.2, tr, 0.4, label="train")
    ax[0].bar(x + 0.2, te, 0.4, label="test")
    for i, v in enumerate(te):
        ax[0].text(i + 0.2, v + 0.5, f"{v:.1f}", ha="center", fontsize=8)
    ax[0].set_xticks(x, names, rotation=35, ha="right")
    ax[0].set(ylabel="accuracy (%)", title="Accuracy of all methods", ylim=(0, 110)); ax[0].legend(loc="upper right", ncol=2)
    ax[1].bar(x - 0.2, ft, 0.4, label="training")
    ax[1].bar(x + 0.2, pt, 0.4, label="testing (whole test set)")
    ax[1].set_yscale("log")
    ax[1].set_xticks(x, names, rotation=35, ha="right")
    ax[1].set(ylabel="seconds (log scale)", title="Computational cost"); ax[1].legend()
    return _save(fig, out, "method_comparison.png")


def confusion(y_true, y_pred, class_names, out, title, fname):
    K = len(class_names)
    M = np.zeros((K, K), dtype=int)
    np.add.at(M, (y_true, y_pred), 1)
    Mn = M / M.sum(1, keepdims=True)
    fig, ax = plt.subplots(figsize=(7.5, 6.5))
    im = ax.imshow(Mn, cmap="Blues")
    for i in range(K):
        for j in range(K):
            ax.text(j, i, M[i, j], ha="center", va="center", fontsize=7,
                    color="w" if Mn[i, j] > 0.5 else "k")
    ax.set_xticks(range(K), class_names, rotation=45, ha="right")
    ax.set_yticks(range(K), class_names)
    ax.set(xlabel="predicted", ylabel="true", title=title); ax.grid(False)
    fig.colorbar(im, fraction=0.046)
    return _save(fig, out, fname), M


def examples(ds, X_raw, y_true, y_pred, out, correct=True, n=20, seed=0, fname=None):
    imgs = ds.to_images(X_raw) if ds.image_shape else None
    if imgs is None:
        return None
    idx = np.where((y_true == y_pred) == correct)[0]
    if len(idx) == 0:
        return None
    rng = np.random.default_rng(seed)
    idx = rng.choice(idx, size=min(n, len(idx)), replace=False)
    cols = 10
    rows = int(np.ceil(len(idx) / cols))
    fig, ax = plt.subplots(rows, cols, figsize=(1.6 * cols, 1.95 * rows), squeeze=False)
    for a in ax.ravel():
        a.axis("off")
    for a, i in zip(ax.ravel(), idx):
        a.imshow(imgs[i])
        t = ds.class_names[y_true[i]]
        p = ds.class_names[y_pred[i]]
        a.set_title(f"T:{t}\nP:{p}", fontsize=7, color="green" if correct else "red")
    fig.suptitle("Correct classifications" if correct else "Wrong classifications", y=1.0)
    return _save(fig, out, fname or ("examples_correct.png" if correct else "examples_wrong.png"))


def per_class(acc_by_method: dict, class_names, out):
    K = len(class_names)
    m = len(acc_by_method)
    w = 0.8 / m
    fig, ax = plt.subplots(figsize=(12, 4))
    for i, (name, acc) in enumerate(acc_by_method.items()):
        ax.bar(np.arange(K) + (i - (m - 1) / 2) * w, 100 * acc, w, label=name)
    ax.set_xticks(range(K), class_names, rotation=30, ha="right")
    ax.set(ylabel="test accuracy (%)", title="Per-class test accuracy"); ax.legend(fontsize=8)
    return _save(fig, out, "per_class_accuracy.png")


def ovo_vs_ovr(rows, per_class_acc, class_names, out):
    """
    rows: list of dicts with label, kernel, scheme ('OvO'/'OvR'/'OvR-bal'), test_acc,
          f1_macro, fit_time, pred_time, n_sv.   per_class_acc: {label: array}
    """
    import pandas as pd
    df = pd.DataFrame(rows)
    kernels = list(dict.fromkeys(df.kernel))
    schemes = list(dict.fromkeys(df.scheme))
    colors = {"OvO": "#4C72B0", "OvR": "#DD8452", "OvR-bal": "#55A868"}
    fig, ax = plt.subplots(2, 2, figsize=(13, 8))
    w = 0.8 / len(schemes)
    x = np.arange(len(kernels))
    for (a, col, ttl, scale) in [(ax[0, 0], "test_acc", "test accuracy (%)", 100),
                                 (ax[0, 1], "fit_time", "training time (s)", 1),
                                 (ax[1, 0], "pred_time", "test time, whole test set (s)", 1)]:
        for i, s in enumerate(schemes):
            v = [scale * df[(df.kernel == k) & (df.scheme == s)][col].max() for k in kernels]
            bars = a.bar(x + (i - (len(schemes) - 1) / 2) * w, v, w, label=s, color=colors.get(s))
            for b_, val in zip(bars, v):
                if np.isfinite(val):
                    a.text(b_.get_x() + b_.get_width() / 2, val, f"{val:.1f}", ha="center",
                           va="bottom", fontsize=7)
        a.set_xticks(x, [f"SVM {k}" for k in kernels]); a.set_title(ttl); a.legend(fontsize=8)
    a = ax[1, 1]
    K = len(class_names)
    w2 = 0.8 / max(1, len(per_class_acc))
    for i, (lab, acc) in enumerate(per_class_acc.items()):
        a.bar(np.arange(K) + (i - (len(per_class_acc) - 1) / 2) * w2, 100 * acc, w2, label=lab)
    a.set_xticks(range(K), class_names, rotation=30, ha="right")
    a.set(title="per-class test accuracy (%)", ylim=(0, 105))
    a.legend(fontsize=7, loc="upper center", bbox_to_anchor=(0.5, -0.22), ncol=3, frameon=False)
    fig.suptitle("One-vs-one (LIBSVM built-in, K(K-1)/2 SVMs) vs one-vs-rest (K SVMs)")
    fig.tight_layout()
    return _save(fig, out, "ovo_vs_ovr.png")


def examples_nonimage(X_raw, y_true, y_pred, X_train, y_train, class_names, out,
                      n=4, seed=0, feature_names=None):
    """
    Correct / wrong classification examples for data that are NOT images (e.g. covtype).
    Every panel shows one test sample as a feature profile (standardised features):
        black = the sample, green = mean of its TRUE class, red = mean of the PREDICTED class.
    For a wrong prediction the black line usually follows the red one: the sample looks
    like a typical member of the class it was assigned to.
    Returns the figure path and a markdown table with the same samples.
    """
    rng = np.random.default_rng(seed)
    mu, sd = X_train.mean(0), X_train.std(0)
    sd = np.where(sd > 1e-6, sd, 1.0)          # constant features (e.g. unused one-hot) -> no scaling
    Zs = lambda A: (A - mu) / sd
    K = len(class_names)
    means = np.stack([X_train[y_train == c].mean(0) for c in range(K)])
    ok = np.where(y_true == y_pred)[0]
    bad = np.where(y_true != y_pred)[0]
    sel = [("correct", i) for i in rng.choice(ok, min(n, len(ok)), replace=False)] + \
          [("wrong", i) for i in rng.choice(bad, min(n, len(bad)), replace=False)]
    d = X_raw.shape[1]
    show = np.arange(d) if d <= 60 else np.argsort(-X_train.var(0))[:60]
    fig, ax = plt.subplots(2, n, figsize=(4.2 * n, 6.5), sharey=True, squeeze=False)
    for k, (kind, i) in enumerate(sel):
        a = ax[0 if kind == "correct" else 1, k % n]
        t, p = y_true[i], y_pred[i]
        a.plot(Zs(means[t])[show], color="green", lw=1.5, label=f"mean of true '{class_names[t]}'")
        if p != t:
            a.plot(Zs(means[p])[show], color="red", lw=1.5, label=f"mean of predicted '{class_names[p]}'")
        a.plot(Zs(X_raw[i])[show], color="black", lw=1, marker=".", ms=3, label="this sample")
        a.set_title(f"{kind.upper()}  test #{i}\ntrue {class_names[t]} → pred {class_names[p]}",
                    color="green" if kind == "correct" else "red", fontsize=9)
        a.legend(fontsize=6, loc="upper right")
        a.set_xlabel("feature index" if d <= 60 else "feature (60 highest-variance)")
    ax[0, 0].set_ylabel("standardised value"); ax[1, 0].set_ylabel("standardised value")
    fig.suptitle("Characteristic correct (top) and wrong (bottom) classifications", y=1.0)
    fig.tight_layout()
    path = _save(fig, out, "examples_nonimage.png")

    nf = min(8, d)
    names = feature_names[:nf] if feature_names else [f"f{j}" for j in range(nf)]
    L = ["| | test # | true | predicted | dist. to true mean | dist. to predicted mean | " +
         " | ".join(names) + " |", "|---" * (6 + nf) + "|"]
    for kind, i in sel:
        t, p = y_true[i], y_pred[i]
        dt = np.linalg.norm(Zs(X_raw[i]) - Zs(means[t]))
        dp = np.linalg.norm(Zs(X_raw[i]) - Zs(means[p]))
        L.append(f"| {kind} | {i} | {class_names[t]} | {class_names[p]} | {dt:.2f} | {dp:.2f} | " +
                 " | ".join(f"{v:.3g}" for v in X_raw[i, :nf]) + " |")
    return path, L


def confusion_gallery(ds, X_raw, y_true, y_pred, M, out, n_pairs=5, n=8, seed=0,
                      fname="confusion_gallery.png"):
    """
    One row per most-frequent confusion (true A -> predicted B, from the confusion matrix M):
    n random test images of that kind. Shows WHAT the classifier confuses, e.g. which cats
    are called dogs.
    """
    if ds.image_shape is None:
        return None
    off = M.copy()
    np.fill_diagonal(off, 0)
    flat = np.argsort(off.ravel())[::-1][:n_pairs]
    pairs = [divmod(int(f), M.shape[1]) for f in flat if off.ravel()[f] > 0]
    if not pairs:
        return None
    rng = np.random.default_rng(seed)
    fig, ax = plt.subplots(len(pairs), n, figsize=(1.5 * n + 1.6, 1.6 * len(pairs) + 0.4), squeeze=False)
    for r, (t, p) in enumerate(pairs):
        idx = np.where((y_true == t) & (y_pred == p))[0]
        sel = rng.choice(idx, min(n, len(idx)), replace=False)
        imgs = ds.to_images(X_raw[sel])
        for j in range(n):
            a = ax[r, j]
            a.axis("off")
            if j < len(sel):
                a.imshow(imgs[j])
        ax[r, 0].text(-0.12, 0.5, f"true {ds.class_names[t]}\n→ {ds.class_names[p]}\n({M[t, p]}×)",
                      transform=ax[r, 0].transAxes, ha="right", va="center", fontsize=9, color="red")
    fig.suptitle("Most frequent confusions: random test images of each kind", y=1.0)
    return _save(fig, out, fname)


def knn_cv(cvk, test_by_k, out, cv, tag):
    """k-NN: cross-validation accuracy (mean ± std over the folds) vs k, test accuracy for reference."""
    fig, ax = plt.subplots(figsize=(8, 4))
    ax.errorbar(cvk.k, 100 * cvk.cv_mean, yerr=100 * cvk.cv_std, fmt="o-", capsize=4,
                label=f"{cv}-fold CV on the training set (mean ± std)")
    if test_by_k:
        ks = sorted(test_by_k)
        ax.plot(ks, [100 * test_by_k[k] for k in ks], "s--", color="grey", label="test (reported only)")
    b = cvk.loc[cvk.cv_mean.idxmax()]
    ax.axvline(b.k, color="red", ls=":", lw=1)
    ax.annotate(f"chosen k = {int(b.k)}", (b.k, 100 * b.cv_mean), textcoords="offset points",
                xytext=(8, 8), color="red")
    ax.set_xscale("log")
    ax.set_xticks(list(cvk.k), [str(int(k)) for k in cvk.k])
    ax.set(xlabel="k (log scale)", ylabel="accuracy (%)", title=f"Choosing k for k-NN ({tag} features)")
    ax.legend(fontsize=8)
    return _save(fig, out, "knn_cv.png")
