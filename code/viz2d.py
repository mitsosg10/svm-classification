"""
viz2d.py - Seeing what the classifiers do, in 2 dimensions
===========================================================

The real models work in ~100-dimensional PCA space, which cannot be drawn.
To build intuition we project the data onto the first 2 principal components
and train the SAME kinds of classifiers there:

    Nearest Centroid | k-NN | SVM linear | SVM RBF | SVM polynomial

and colour the plane by the predicted class (decision regions).
For SVMs we also draw:
    * the support vectors (black circles),
    * for 2-class problems the decision boundary f(x)=0 (solid) and the margins
      f(x)=+-1 (dashed).

IMPORTANT for the presentation: the 2D accuracies are much lower than the real
ones, because two components keep only a small part of the variance. The plots
show the *shape* of the boundaries each method can produce (straight lines,
smooth curves, jagged NN cells), not the final performance.

For 2-class problems (e.g. --classes cat,dog) we additionally plot the histogram
of the high-dimensional SVM decision values f(x) on the test set: how far each
test image is from the boundary, and how much the two classes overlap.
"""
from __future__ import annotations

import numpy as np

from classifiers import LibSVMClassifier, NearestCentroid, NearestNeighbor
from data import stratified_subset
from experiments import accuracy
from features import PCA, gamma_scale
from plots import _save, plt

CMAP_COLORS = ["#4C72B0", "#DD8452", "#55A868", "#C44E52", "#8172B3",
               "#937860", "#DA8BC3", "#8C8C8C", "#CCB974", "#64B5CD"]


def _pick_svm_2d(kernel, Z_fit, y_fit, Z_val, y_val):
    """Tiny validation grid in 2D (parameters chosen in 100-D do not transfer to 2D)."""
    g0 = gamma_scale(Z_fit)
    if kernel == "linear":
        cands = [dict(kernel="linear", C=C) for C in (0.01, 0.1, 1)]
    elif kernel == "rbf":
        cands = [dict(kernel="rbf", C=C, gamma=m * g0) for C in (0.1, 1, 10) for m in (0.3, 1, 3)]
    else:
        cands = [dict(kernel="poly", C=C, gamma=g0, degree=d, coef0=1.0) for C in (0.1, 1) for d in (2, 3)]
    best, best_acc = None, -1
    for p in cands:
        acc = accuracy(y_val, LibSVMClassifier(**p).fit(Z_fit, y_fit).predict(Z_val))
        if acc > best_acc:
            best, best_acc = p, acc
    return best


def decision_regions_2d(ds, X_train_raw, y_train, X_test_raw, y_test, out,
                        n_points=2000, k=5, seed=0, log=print):
    K = len(ds.class_names)
    Xs, ys = stratified_subset(X_train_raw, y_train, n_points, seed)
    pca2 = PCA(n_components=2).fit(Xs)
    Z, Zt = pca2.transform(Xs), pca2.transform(X_test_raw)
    # standardise the 2 axes so that distances / gamma are not dominated by PC1
    mu, sd = Z.mean(0), Z.std(0)
    Z, Zt = (Z - mu) / sd, (Zt - mu) / sd
    nfit = int(0.75 * len(ys))
    Z_fit, y_fit, Z_val, y_val = Z[:nfit], ys[:nfit], Z[nfit:], ys[nfit:]

    models = [("Nearest Centroid", NearestCentroid()), ("1-NN", NearestNeighbor(1)),
              (f"{k}-NN", NearestNeighbor(k))]
    for kern in ("linear", "rbf", "poly"):
        p = _pick_svm_2d(kern, Z_fit, y_fit, Z_val, y_val)
        models.append((f"SVM {kern}", LibSVMClassifier(**p)))

    lo, hi = np.percentile(Z, 1, 0) - 0.5, np.percentile(Z, 99, 0) + 0.5
    gx, gy = np.meshgrid(np.linspace(lo[0], hi[0], 250), np.linspace(lo[1], hi[1], 250))
    grid = np.c_[gx.ravel(), gy.ravel()].astype(np.float32)

    from matplotlib.colors import ListedColormap
    cmap = ListedColormap(CMAP_COLORS[:K])
    fig, axes = plt.subplots(2, 3, figsize=(16, 10))
    rng = np.random.default_rng(seed)
    show = rng.choice(len(ys), min(600, len(ys)), replace=False)
    rows = []
    for ax, (name, clf) in zip(axes.ravel(), models):
        clf.fit(Z, ys)
        acc = accuracy(y_test, clf.predict(Zt))
        ax.pcolormesh(gx, gy, clf.predict(grid).reshape(gx.shape), cmap=cmap, alpha=0.25,
                      vmin=-0.5, vmax=K - 0.5, shading="auto")
        ax.scatter(Z[show, 0], Z[show, 1], c=ys[show], cmap=cmap, vmin=-0.5, vmax=K - 0.5,
                   s=9, edgecolors="none")
        title = f"{name}\n2D test acc {100*acc:.1f}%"
        if isinstance(clf, LibSVMClassifier):
            sv = clf.support_indices
            ax.scatter(Z[sv, 0], Z[sv, 1], s=22, facecolors="none", edgecolors="k", linewidths=0.4)
            title += f", #SV {len(sv)} ({100*len(sv)/len(ys):.0f}%)"
            title += f"\n{clf.options().replace(' -m 1000 -h 1 -e 0.001 -q', '')}"
            if K == 2:
                f = clf.decision_function(grid).reshape(gx.shape)
                ax.contour(gx, gy, f, levels=[-1, 0, 1], colors="k",
                           linestyles=["--", "-", "--"], linewidths=[0.8, 1.6, 0.8])
        elif isinstance(clf, NearestCentroid):
            ax.scatter(clf.centroids_[:, 0], clf.centroids_[:, 1], c=range(K), cmap=cmap,
                       vmin=-0.5, vmax=K - 0.5, marker="X", s=180, edgecolors="k")
        ax.set_title(title, fontsize=9)
        ax.set(xlabel="PC1 (standardised)", ylabel="PC2 (standardised)",
               xlim=(lo[0], hi[0]), ylim=(lo[1], hi[1]))
        rows.append((name, acc))
        log(f"  2D  {name:18s} test acc {100*acc:6.2f}%")
    handles = [plt.Line2D([], [], marker="o", ls="", color=CMAP_COLORS[c], label=ds.class_names[c])
               for c in range(K)]
    fig.legend(handles=handles, loc="lower center", ncol=min(K, 10), frameon=False)
    fig.suptitle(f"Decision regions on the first 2 principal components "
                 f"({100*pca2.kept_variance_:.1f}% of the variance)", y=1.0)
    fig.tight_layout(rect=(0, 0.04, 1, 1))
    return _save(fig, out, "decision_regions_2d.png"), rows


def decision_value_histogram(clf, Z_test, y_test, class_names, out, label):
    """2-class problems: distribution of f(x) of the real (high-dimensional) SVM."""
    f = clf.decision_function(Z_test)
    fig, ax = plt.subplots(figsize=(9, 4))
    bins = np.linspace(np.percentile(f, 0.5), np.percentile(f, 99.5), 60)
    for c in (0, 1):
        ax.hist(f[y_test == c], bins=bins, alpha=0.55, color=CMAP_COLORS[c],
                label=f"true {class_names[c]}")
    for v, ls in ((0, "-"), (-1, "--"), (1, "--")):
        ax.axvline(v, color="k", ls=ls, lw=1.2 if v == 0 else 0.8)
    inside = np.mean(np.abs(f) < 1)
    ax.set(xlabel=f"SVM decision value f(x)   (<0 → {class_names[0]},  >0 → {class_names[1]})",
           ylabel="test images",
           title=f"{label}: decision values on the test set "
                 f"({100*inside:.0f}% of test images fall inside the margin |f|<1)")
    ax.legend()
    return _save(fig, out, "decision_values_hist.png"), f


def extreme_examples(ds, X_test_raw, y_test, f, out, n=10):
    """
    2-class problems: the images the SVM is most sure about (largest |f|, per class)
    and the ones right on the boundary (smallest |f|).  Good presentation material:
    what does the SVM consider a 'typical cat' vs a 'typical dog'?
    """
    imgs = ds.to_images(X_test_raw)
    if imgs is None:
        return None
    sets = [(f"most confident '{ds.class_names[0]}' (most negative f)", np.argsort(f)[:n]),
            (f"most confident '{ds.class_names[1]}' (most positive f)", np.argsort(f)[::-1][:n]),
            ("on the boundary (|f| ≈ 0)", np.argsort(np.abs(f))[:n])]
    fig, ax = plt.subplots(3, n, figsize=(1.6 * n, 6.4))
    for r, (title, idx) in enumerate(sets):
        for j, i in enumerate(idx):
            a = ax[r, j]
            a.imshow(imgs[i]); a.axis("off")
            pred = int(f[i] > 0)
            a.set_title(f"T:{ds.class_names[y_test[i]]}\nf={f[i]:+.2f}", fontsize=7,
                        color="green" if pred == y_test[i] else "red")
        ax[r, 0].text(-0.1, 0.5, title, transform=ax[r, 0].transAxes, rotation=90,
                      ha="right", va="center", fontsize=8)
    return _save(fig, out, "svm_extreme_examples.png")


def roc_curves(score_sets, y_test, class_names, out, fname="roc_curves.png"):
    """
    2-class problems. score_sets: list of (label, scores, y_pred) with scores larger =
    more likely class 1 (the second name in --classes). Draws ROC curves (TPR vs FPR over
    all thresholds), the AUC of each method, and a dot at the classifier's own decision
    (SVM: f(x)=0; k-NN: majority vote; NCC: nearer centroid).
    AUC = probability that a random class-1 image gets a higher score than a random class-0
    image; 0.5 = chance, 1 = perfect ranking. It does not depend on the threshold.
    """
    from sklearn.metrics import roc_auc_score, roc_curve
    fig, ax = plt.subplots(figsize=(7.2, 6.4))
    rows = []
    colors = ["#4C72B0", "#DD8452", "#55A868", "#C44E52", "#8172B3", "#937860", "#8C8C8C"]
    for k, (lab, s, yp) in enumerate(score_sets):
        fpr, tpr, _ = roc_curve(y_test, s)
        auc = roc_auc_score(y_test, s)
        c = colors[k % len(colors)]
        ax.plot(fpr, tpr, color=c, lw=1.8, label=f"{lab}  (AUC {auc:.3f})")
        tp = np.mean(yp[y_test == 1] == 1)
        fp = np.mean(yp[y_test == 0] == 1)
        ax.plot(fp, tp, "o", color=c, ms=6, mec="k", mew=0.6)
        rows.append((lab, auc, tp, fp))
    ax.plot([0, 1], [0, 1], ls="--", color="grey", lw=1, label="chance (AUC 0.5)")
    ax.set(xlabel=f"false positive rate ({class_names[0]} called {class_names[1]})",
           ylabel=f"true positive rate ({class_names[1]} found)",
           title=f"ROC curves: {class_names[0]} vs {class_names[1]} (dots = default threshold)",
           xlim=(0, 1), ylim=(0, 1.01))
    ax.legend(loc="lower right", fontsize=8)
    ax.set_aspect("equal")
    path = _save(fig, out, fname)
    L = ["", f"## ROC curves – {class_names[0]} vs {class_names[1]}", "", "![](roc_curves.png)", "",
         f"Positive class = **{class_names[1]}**. AUC = probability that a random {class_names[1]} "
         f"image gets a higher score than a random {class_names[0]} image (0.5 = chance). "
         "TPR / FPR = at the classifier's own decision threshold.", "",
         "| Method | AUC | TPR (%) | FPR (%) |", "|---|---|---|---|"]
    L += [f"| {lab} | {auc:.3f} | {100*tp:.1f} | {100*fp:.1f} |"
          for lab, auc, tp, fp in sorted(rows, key=lambda r: -r[1])]
    return path, L
