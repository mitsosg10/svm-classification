"""
sv_viz.py - Looking at the support vectors as images
=====================================================

Which training images did the SVM keep?

After training, LIBSVM stores for every support vector (SV)
    * its index in the training set           model.get_sv_indices()  (1-based)
    * its coefficients alpha_i * y_i          model.get_sv_coef()
      one value per binary sub-problem it takes part in (K-1 values with one-vs-one)

From the dual problem (0 <= alpha_i <= C) there are three kinds of training points:

  alpha_i = 0        NOT a support vector. Correctly classified, outside the margin.
                     Removing it would not change the classifier at all.
  0 < alpha_i < C    FREE / margin SV. Lies exactly on the margin (y f(x) = 1).
                     These define where the boundary is.
  alpha_i = C        BOUNDED SV. Inside the margin (y f(x) < 1) or even on the wrong
                     side (misclassified on the training set). The "hard" or
                     ambiguous images, possibly label noise.

With one-vs-one an image takes part in K-1 binary SVMs; we call it bounded if
alpha = C in at least one of them, and rank it by in how many it is bounded.

Figures (per kernel):
  sv_<kernel>_per_class.png  fraction of each class's training images that are SVs
                             (free vs bounded) -> which classes are hard
  sv_<kernel>_images.png     for every class: bounded SVs | free SVs | non-SVs
                             (red title = misclassified on the training set)
  sv_<kernel>_indices.npy    the SV indices into the final training set, to reuse
"""
from __future__ import annotations

import os

import numpy as np

from plots import _save, plt


def sv_breakdown(clf, y_train):
    """Returns sv_idx, kind ('free'/'bounded'), n_bound_pairs, coef matrix."""
    m = clf.model_
    idx = clf.support_indices
    coef = np.abs(np.asarray(m.get_sv_coef(), dtype=np.float64))     # (nSV, K-1)
    at_bound = coef >= clf.C * (1 - 1e-6)
    n_bound = at_bound.sum(1)
    bounded = n_bound > 0
    return idx, bounded, n_bound, coef


def support_vector_analysis(ds, clf, X_train_raw, y_train, Z_train, out, label,
                            n_per_group=6, seed=0, log=print):
    kernel = clf.kernel
    K = len(ds.class_names)
    idx, bounded, n_bound, coef = sv_breakdown(clf, y_train)
    np.save(os.path.join(out, f"sv_{kernel}_indices.npy"), idx)

    # ---------------------------------------------------------- statistics
    n_cls = np.bincount(y_train, minlength=K)
    sv_cls = y_train[idx]
    free_c = np.bincount(sv_cls[~bounded], minlength=K)
    bnd_c = np.bincount(sv_cls[bounded], minlength=K)
    rows = []
    for c in range(K):
        rows.append(dict(cls=ds.class_names[c], n=int(n_cls[c]), free=int(free_c[c]),
                         bounded=int(bnd_c[c]), frac=(free_c[c] + bnd_c[c]) / n_cls[c]))
    log(f"  {label}: {len(idx)} SVs = {(~bounded).sum()} free (on the margin) + "
        f"{bounded.sum()} bounded (alpha=C, inside margin / misclassified)")

    fig, ax = plt.subplots(figsize=(11, 4))
    x = np.arange(K)
    ax.bar(x, 100 * free_c / n_cls, label="free SV (0<α<C, on the margin)", color="#4C72B0")
    ax.bar(x, 100 * bnd_c / n_cls, bottom=100 * free_c / n_cls,
           label="bounded SV (α=C, inside margin / misclassified)", color="#C44E52")
    for c in range(K):
        ax.text(c, 100 * (free_c[c] + bnd_c[c]) / n_cls[c] + 1,
                f"{100*(free_c[c]+bnd_c[c])/n_cls[c]:.0f}%", ha="center", fontsize=8)
    ax.set_xticks(x, ds.class_names, rotation=30, ha="right")
    ax.set(ylabel="% of the class's training images", ylim=(0, 110),
           title=f"{label}: support vectors per class ({len(idx)} of {len(y_train)} "
                 f"training images = {100*len(idx)/len(y_train):.1f}%)")
    ax.legend(loc="upper left", fontsize=8)
    _save(fig, out, f"sv_{kernel}_per_class.png")

    # ---------------------------------------------------------- images
    if ds.image_shape is None:
        return rows
    rng = np.random.default_rng(seed)
    is_sv = np.zeros(len(y_train), bool); is_sv[idx] = True
    groups = []          # per class: (bounded idx, free idx, non-sv idx)
    for c in range(K):
        mc = sv_cls == c
        b = idx[mc & bounded]; nb = n_bound[mc & bounded]
        # Most "difficult" first. Take up to 200 bounded candidates (bounded in the most
        # binary problems), predict them, and show the MISCLASSIFIED ones first
        # (predicting only 200 per class keeps this cheap even for 50k training images).
        order = np.lexsort((rng.random(len(b)), -nb))
        cand = b[order][:200]
        if len(cand):
            wrong = clf.predict(Z_train[cand]) != y_train[cand]
            cand = np.concatenate([cand[wrong], cand[~wrong]])
        b_sel = cand[:n_per_group]
        f = idx[mc & ~bounded]
        f_sel = rng.choice(f, min(n_per_group, len(f)), replace=False) if len(f) else f
        nsv = np.where((y_train == c) & ~is_sv)[0]
        n_sel = rng.choice(nsv, min(n_per_group, len(nsv)), replace=False) if len(nsv) else nsv
        groups.append((b_sel, f_sel, n_sel))

    # training-set prediction only for the displayed images (cheap)
    shown = np.unique(np.concatenate([np.concatenate(g) for g in groups]).astype(int))
    pred = dict(zip(shown, clf.predict(Z_train[shown]))) if len(shown) else {}
    pos = {i: k for k, i in enumerate(idx)}

    G = n_per_group
    H = 1.35 * K + 1.0                                     # figure height (inches)
    fig, axes = plt.subplots(K, 3 * G + 2, figsize=(1.15 * (3 * G + 2), H),
                             gridspec_kw=dict(width_ratios=[1] * G + [0.25] + [1] * G + [0.25] + [1] * G))
    fig.subplots_adjust(top=1 - 0.9 / H, bottom=0.01, hspace=0.45, wspace=0.08)
    axes = np.atleast_2d(axes)
    for a in axes.ravel():
        a.axis("off")
    heads = ["bounded SVs (α = C): hardest / ambiguous", "free SVs (0 < α < C): on the margin",
             "NOT support vectors (α = 0): easy"]
    for c in range(K):
        for gi, sel in enumerate(groups[c]):
            col0 = gi * (G + 1)
            imgs = ds.to_images(X_train_raw[sel]) if len(sel) else []
            for j, i in enumerate(sel):
                a = axes[c, col0 + j]
                a.imshow(imgs[j])
                p = int(pred[i])
                wrong = p != y_train[i]
                t = f"→{ds.class_names[p]}" if wrong else "ok"
                if gi < 2:
                    t += f"\nα={coef[pos[i]].max():.3g}"
                a.set_title(t, fontsize=6, color="red" if wrong else "black")
            if c == 0:
                axes[0, col0].text(0, 1.45, heads[gi], transform=axes[0, col0].transAxes,
                                   fontsize=9, fontweight="bold")
        axes[c, 0].text(-0.15, 0.5, ds.class_names[c], transform=axes[c, 0].transAxes,
                        ha="right", va="center", fontsize=9)
    fig.suptitle(f"{label}: which training images became support vectors? "
                 f"(red '→x' = misclassified as x on the training set)", y=1 - 0.15 / H)
    _save(fig, out, f"sv_{kernel}_images.png")
    return rows


def sv_markdown(label, rows, clf):
    tot = sum(r["free"] + r["bounded"] for r in rows)
    n = sum(r["n"] for r in rows)
    L = ["", f"### {label}  ({clf.options().replace(' -m 1000 -h 1 -e 0.001 -q', '')})", "",
         f"{tot} support vectors out of {n} training images ({100*tot/n:.1f}%).", "",
         "| Class | train images | free SVs | bounded SVs | SVs (% of class) |",
         "|---|---|---|---|---|"]
    L += [f"| {r['cls']} | {r['n']} | {r['free']} | {r['bounded']} | {100*r['frac']:.1f} |" for r in rows]
    return L


def sv_pair_analysis(ds, clf, y_train, out, label):
    """
    Why are so many images support vectors?  LIBSVM's one-vs-one model consists of
    K(K-1)/2 binary SVMs. An image of class i takes part in the K-1 binary SVMs (i, j),
    and LIBSVM lists it as a support vector if it is an SV in AT LEAST ONE of them.
    get_sv_coef() gives, for every listed SV, its K-1 coefficients alpha*y, one per binary
    SVM it takes part in (0 = not an SV there). Layout for an SV of class i (label order):
        column k < i  -> binary SVM (k, i)        column k >= i -> binary SVM (i, k+1)
    (verified against separately trained binary SVMs: identical SV counts.)

    Produces sv_<kernel>_pairs.png:
      left : % of the two classes' training images that are SVs of each binary SVM
      right: in how many of the K-1 binary SVMs each training image is an SV
    """
    m = clf.model_
    K = len(ds.class_names)
    labels = [int(l) for l in m.get_labels()]
    pos = {c: i for i, c in enumerate(labels)}
    idx = clf.support_indices
    coef = np.asarray(m.get_sv_coef(), dtype=np.float64)          # (nSV, K-1)
    n_cls = np.bincount(y_train, minlength=K)
    pair_sv = np.zeros((K, K))
    per_image = np.zeros(len(y_train), dtype=int)                 # #binary SVMs it is an SV of
    for r, i_tr in enumerate(idx):
        ci = int(y_train[i_tr]); li = pos[ci]
        nz = np.nonzero(coef[r])[0]
        per_image[i_tr] = len(nz)
        for k in nz:
            cj = labels[k if k < li else k + 1]
            pair_sv[ci, cj] += 1
            pair_sv[cj, ci] += 1
    share = np.full((K, K), np.nan)
    for i in range(K):
        for j in range(K):
            if i != j:
                share[i, j] = 100 * pair_sv[i, j] / (n_cls[i] + n_cls[j])

    fig, ax = plt.subplots(1, 2, figsize=(15, 5.6), gridspec_kw=dict(width_ratios=[1.15, 1]))
    im = ax[0].imshow(share, cmap="viridis", vmin=0, vmax=100)
    for i in range(K):
        for j in range(K):
            if i != j:
                ax[0].text(j, i, f"{share[i, j]:.0f}", ha="center", va="center", fontsize=7,
                           color="w" if share[i, j] < 60 else "k")
    ax[0].set_xticks(range(K), ds.class_names, rotation=45, ha="right")
    ax[0].set_yticks(range(K), ds.class_names)
    ax[0].grid(False)
    ax[0].set_title("% of the pair's training images that are SVs\nof that binary SVM")
    fig.colorbar(im, ax=ax[0], fraction=0.046)
    counts = np.bincount(per_image, minlength=K)
    ax[1].bar(range(K), 100 * counts / len(y_train), color="#4C72B0")
    for k, c in enumerate(counts):
        ax[1].text(k, 100 * c / len(y_train) + 0.5, f"{100*c/len(y_train):.1f}", ha="center", fontsize=8)
    ax[1].set(xlabel=f"number of binary SVMs (out of {K-1}) in which the image is a support vector",
              ylabel="% of training images", xticks=range(K))
    ax[1].set_title(f"{100*np.mean(per_image > 0):.1f}% are an SV somewhere, "
                    f"but on average in only {per_image[per_image > 0].mean():.1f} of {K-1} binary SVMs")
    fig.suptitle(f"{label}: why so many support vectors? (one-vs-one counting)", y=1.01)
    fig.tight_layout()
    _save(fig, out, f"sv_{clf.kernel}_pairs.png")

    off = share[~np.isnan(share)]
    iu = np.triu_indices(K, 1)
    order = np.argsort(share[iu])
    lo, hi = order[0], order[-1]
    name = lambda t: f"{ds.class_names[iu[0][t]]}–{ds.class_names[iu[1][t]]}"
    return ["", f"**One-vs-one counting ({label}).** An image counts as a support vector if it is one in "
            f"*any* of its {K-1} binary SVMs. Per binary SVM, on average {off.mean():.1f}% of the two "
            f"classes' images are SVs (from {share[iu][lo]:.1f}% for {name(lo)} to {share[iu][hi]:.1f}% "
            f"for {name(hi)}); each SV is an SV in {per_image[per_image > 0].mean():.1f} of the {K-1} "
            f"binary SVMs on average. Hence {100*np.mean(per_image > 0):.1f}% overall "
            f"(`sv_{clf.kernel}_pairs.png`)."]
