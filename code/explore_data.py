"""
explore_data.py - Understanding the dataset BEFORE training anything
=====================================================================

Writes  results/<dataset>/dataset_overview/dataset_overview.md  plus figures:

 1. Basic facts: sizes, shapes, memory, file format, value range
 2. Class balance in train and test                      -> class_balance.png
 3. Example images of every class                        -> samples_per_class.png
 4. Mean image of every class + overall mean / std image -> mean_images.png
 5. Pixel / colour statistics per channel and per class  -> channel_histograms.png
 6. Correlation of neighbouring pixels                   -> pixel_correlation.png
    (why PCA can compress 3072 numbers so much)
 7. PCA spectrum: how many components for 80/90/95/99%   -> pca_spectrum.png
 8. 2D PCA scatter (and optional t-SNE) coloured by class -> scatter_pca2d.png (scatter_tsne.png)
 9. Distances between class centroids                    -> centroid_distances.png
    + nearest-neighbour "agreement": how often the closest training image of a
      test image has the same class (a preview of 1-NN accuracy)
10. Duplicates between train and test

Usage
    python explore_data.py                       # CIFAR-10, all classes
    python explore_data.py --classes cat,dog     # only two classes
    python explore_data.py --tsne                # also a t-SNE map (~1 min)
"""
from __future__ import annotations

import argparse
import os
import time

import numpy as np

from classifiers import squared_euclidean
from data import add_data_args, load_dataset, stratified_subset
from features import PCA
from plots import _save, plt
from viz2d import CMAP_COLORS

COLORS = CMAP_COLORS


def main():
    p = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    add_data_args(p)
    p.add_argument("--n-sample", type=int, default=10000,
                   help="training images used for the heavier statistics (PCA, distances)")
    p.add_argument("--tsne", action="store_true", help="also compute a t-SNE map (slow)")
    p.add_argument("--out", default=None)
    args = p.parse_args()

    t0 = time.perf_counter()
    ds = load_dataset(args)
    out = args.out or os.path.join("results", ds.name, "dataset_overview")
    os.makedirs(out, exist_ok=True)
    K, names = len(ds.class_names), ds.class_names
    Xtr, ytr, Xte, yte = ds.X_train, ds.y_train, ds.X_test, ds.y_test
    is_img = ds.image_shape is not None
    L = [f"# Understanding the dataset – {ds.name}", ""]
    pct = lambda v: f"{100*v:.2f}"

    # ------------------------------------------------------------------ 1
    L += ["## 1. Basic facts", "",
          "| | train | test |", "|---|---|---|",
          f"| samples | {len(ytr):,} | {len(yte):,} |",
          f"| features per sample | {Xtr.shape[1]:,} | {Xte.shape[1]:,} |",
          f"| classes | {K} | {len(np.unique(yte))} |",
          f"| memory as float32 | {Xtr.nbytes/2**20:.0f} MB | {Xte.nbytes/2**20:.0f} MB |",
          f"| value range (after /255) | [{Xtr.min():.2f}, {Xtr.max():.2f}] | [{Xte.min():.2f}, {Xte.max():.2f}] |",
          f"| mean / std of all values | {Xtr.mean():.3f} / {Xtr.std():.3f} | {Xte.mean():.3f} / {Xte.std():.3f} |",
          ""]
    if ds.name.startswith("cifar10"):
        L += ["**Source.** CIFAR-10 (Krizhevsky, 2009), a labelled subset of the *80 million tiny "
              "images* collection. 60,000 colour images of 32×32 pixels in 10 mutually exclusive "
              "classes (automobile = cars/SUVs, truck = big trucks only; no pick-ups). "
              "Official split: 50,000 train (5 batches) / 10,000 test.",
              "",
              "**File format (binary version).** Each `.bin` file holds 10,000 records of "
              "3,073 bytes: `<1 byte label 0-9><1024 R><1024 G><1024 B>`, each channel row-major "
              "(32 rows of 32 pixels). 10,000 × 3,073 = 30,730,000 bytes per file. "
              "`batches.meta.txt` has one class name per line (line *i* = label *i*).",
              "",
              "**Feature vector.** Each image becomes a vector of 3·32·32 = **3,072** numbers "
              "(pixel intensities scaled to [0, 1]). The classifiers see only these numbers – no "
              "notion of neighbouring pixels, edges or shapes.", ""]

    # ------------------------------------------------------------------ 2
    ctr, cte = np.bincount(ytr, minlength=K), np.bincount(yte, minlength=K)
    fig, ax = plt.subplots(figsize=(10, 3.6))
    x = np.arange(K)
    ax.bar(x - 0.2, ctr, 0.4, label="train"); ax.bar(x + 0.2, cte, 0.4, label="test")
    ax.set_xticks(x, names, rotation=30, ha="right"); ax.set(ylabel="images", title="Class balance")
    ax.legend()
    _save(fig, out, "class_balance.png")
    L += ["## 2. Class balance", "", "![](class_balance.png)", "",
          "| class | train | % | test | % |", "|---|---|---|---|---|"]
    L += [f"| {names[c]} | {ctr[c]:,} | {pct(ctr[c]/ctr.sum())} | {cte[c]:,} | {pct(cte[c]/cte.sum())} |"
          for c in range(K)]
    balanced = ctr.max() / ctr.min() < 1.1
    L += ["", f"Imbalance ratio (largest / smallest class): **{ctr.max()/ctr.min():.2f}**. " +
          ("The classes are balanced, so accuracy is a fair metric and macro-recall = accuracy; "
           "a classifier guessing at random would score "
           f"{100/K:.0f}%." if balanced else
           "The classes are NOT balanced: report precision/recall/F1, not only accuracy."), ""]

    if is_img:
        # -------------------------------------------------------------- 3
        n = 10
        rng = np.random.default_rng(args.seed)
        fig, ax = plt.subplots(K, n, figsize=(1.2 * n, 1.25 * K))
        ax = np.atleast_2d(ax)
        for c in range(K):
            idx = rng.choice(np.where(ytr == c)[0], n, replace=False)
            im = ds.to_images(Xtr[idx])
            for j in range(n):
                ax[c, j].imshow(im[j]); ax[c, j].axis("off")
            ax[c, 0].text(-0.15, 0.5, names[c], transform=ax[c, 0].transAxes,
                          ha="right", va="center", fontsize=9)
        _save(fig, out, "samples_per_class.png")
        L += ["## 3. Example images", "", "![](samples_per_class.png)", "",
              "Things to point out: objects appear at different positions, sizes, poses and "
              "colours; backgrounds vary (sky for airplanes, water for ships, grass for deer/horses); "
              "at 32×32 even humans find some images ambiguous (cat vs dog, deer vs horse).", ""]

        # -------------------------------------------------------------- 4
        means = np.stack([Xtr[ytr == c].mean(0) for c in range(K)])
        mi = ds.to_images(means)
        fig, ax = plt.subplots(1, K + 2, figsize=(1.5 * (K + 2), 2))
        for c in range(K):
            ax[c].imshow(np.clip(mi[c], 0, 1)); ax[c].set_title(names[c], fontsize=8); ax[c].axis("off")
        ax[K].imshow(ds.to_images(Xtr.mean(0, keepdims=True))[0]); ax[K].set_title("all: mean", fontsize=8)
        sd = ds.to_images(Xtr.std(0, keepdims=True))[0]
        ax[K + 1].imshow(sd / sd.max()); ax[K + 1].set_title("all: std", fontsize=8)
        for a in ax[K:]:
            a.axis("off")
        _save(fig, out, "mean_images.png")
        L += ["## 4. Mean image per class", "", "![](mean_images.png)", "",
              "The class means are what the **Nearest Centroid** classifier uses as prototypes. "
              "They are blurry colour blobs: averaging thousands of images at different positions "
              "removes the object and keeps mostly the typical *background colour* (blue for "
              "airplane/ship, green-brown for deer/frog/horse). This already explains why NCC is weak "
              "and why classes with similar backgrounds get confused.", ""]

        # -------------------------------------------------------------- 5
        H, W, C = ds.image_shape
        imgs_all = ds.to_images(Xtr)
        chn = ["red", "green", "blue"][:C]
        fig, ax = plt.subplots(1, 2, figsize=(13, 3.8))
        bins = np.linspace(0, 1, 52)
        sub = imgs_all[rng.choice(len(imgs_all), min(5000, len(imgs_all)), replace=False)]
        for k in range(C):
            ax[0].hist(sub[..., k].ravel(), bins=bins, histtype="step", lw=1.5, color=chn[k], label=chn[k])
        ax[0].set(xlabel="pixel value", ylabel="count", title="Pixel value distribution per channel")
        ax[0].legend()
        cm = np.stack([imgs_all[ytr == c].mean((0, 1, 2)) for c in range(K)])
        for k in range(C):
            ax[1].bar(np.arange(K) + (k - 1) * 0.27, cm[:, k], 0.27, color=chn[k], label=chn[k])
        ax[1].set_xticks(range(K), names, rotation=30, ha="right")
        ax[1].set(ylabel="mean value", title="Mean colour per class")
        _save(fig, out, "channel_histograms.png")
        L += ["## 5. Colour statistics", "", "![](channel_histograms.png)", "",
              "| channel | mean | std |", "|---|---|---|"]
        L += [f"| {chn[k]} | {imgs_all[..., k].mean():.3f} | {imgs_all[..., k].std():.3f} |" for k in range(C)]
        L += ["", "| class | mean R | mean G | mean B | brightness |", "|---|---|---|---|---|"]
        L += [f"| {names[c]} | {cm[c,0]:.3f} | {cm[c,1]:.3f} | {cm[c,2]:.3f} | {cm[c].mean():.3f} |"
              for c in range(K)]
        L += ["", "Colour alone carries some class information (e.g. bluer ships/airplanes, greener "
              "frogs/deer) – part of what pixel-based classifiers actually learn.", ""]

        # -------------------------------------------------------------- 6
        g = sub.mean(-1)                                            # grayscale
        ds_ = range(1, 16)
        corr = [np.corrcoef(g[:, :, :-d].ravel(), g[:, :, d:].ravel())[0, 1] for d in ds_]
        rand_corr = np.corrcoef(g[:, 0, 0], g[:, H - 1, W - 1])[0, 1]
        fig, ax = plt.subplots(figsize=(7, 3.6))
        ax.plot(list(ds_), corr, "o-")
        ax.set(xlabel="horizontal distance between pixels", ylabel="correlation",
               title="Correlation of pixel intensities vs distance", ylim=(0, 1))
        _save(fig, out, "pixel_correlation.png")
        L += ["## 6. Neighbouring pixels are strongly correlated", "", "![](pixel_correlation.png)", "",
              f"Two horizontally adjacent pixels have correlation **{corr[0]:.2f}**, pixels 5 apart "
              f"**{corr[4]:.2f}**, opposite corners **{rand_corr:.2f}**. The 3,072 features are highly "
              "redundant – this is why PCA can describe the images with far fewer numbers.", ""]

    # ------------------------------------------------------------------ 7
    Xs, ys = stratified_subset(Xtr, ytr, args.n_sample, args.seed)
    pca = PCA(n_components=min(Xs.shape)).fit(Xs)
    cr = pca.cumulative_ratio_
    ks = {t: int(np.searchsorted(cr, t) + 1) for t in (0.5, 0.8, 0.9, 0.95, 0.99)}
    fig, ax = plt.subplots(figsize=(8, 3.8))
    ax.semilogx(np.arange(1, len(cr) + 1), 100 * cr)
    for t, k in ks.items():
        ax.plot(k, 100 * t, "o"); ax.annotate(f"{100*t:.0f}%: k={k}", (k, 100 * t),
                                              textcoords="offset points", xytext=(6, -10), fontsize=8)
    ax.set(xlabel="number of components (log)", ylabel="cumulative variance (%)",
           title="PCA spectrum")
    _save(fig, out, "pca_spectrum.png")
    L += ["## 7. Intrinsic dimensionality (PCA)", "", "![](pca_spectrum.png)", "",
          "| variance kept | components | % of original features |", "|---|---|---|"]
    L += [f"| {100*t:.0f}% | {k} | {100*k/Xtr.shape[1]:.1f}% |" for t, k in ks.items()]
    L += ["", f"(computed on {len(ys):,} training images)", ""]

    # ------------------------------------------------------------------ 8
    Z = pca.transform(Xs)[:, :2]
    rng = np.random.default_rng(args.seed)
    show = rng.choice(len(ys), min(3000, len(ys)), replace=False)
    fig, ax = plt.subplots(figsize=(8, 6.5))
    for c in range(K):
        m = ys[show] == c
        ax.scatter(Z[show][m, 0], Z[show][m, 1], s=6, color=COLORS[c % 10], label=names[c], alpha=0.7)
    ax.set(xlabel="PC1", ylabel="PC2",
           title=f"First two principal components ({100*cr[1]:.1f}% of variance)")
    ax.legend(markerscale=3, fontsize=8)
    _save(fig, out, "scatter_pca2d.png")
    L += ["## 8. The data in 2D", "", "![](scatter_pca2d.png)", "",
          ("The classes overlap almost completely in the first two components: the directions of "
           "largest variance are mostly *overall brightness* and *colour/lighting gradients*, not "
           "the object category. Remember: PCA is unsupervised." if is_img else
           "How much do the classes overlap in the first two components? PCA is unsupervised: "
           "the directions of largest variance are not necessarily the ones that separate the classes."),
          ""]
    if args.tsne:
        from sklearn.manifold import TSNE
        n = min(3000, len(ys))
        T = TSNE(2, init="pca", random_state=args.seed, perplexity=30).fit_transform(
            pca.transform(Xs[:n])[:, :50])
        fig, ax = plt.subplots(figsize=(8, 6.5))
        for c in range(K):
            m = ys[:n] == c
            ax.scatter(T[m, 0], T[m, 1], s=6, color=COLORS[c % 10], label=names[c], alpha=0.7)
        ax.set(title="t-SNE of 50 PCA components"); ax.legend(markerscale=3, fontsize=8)
        _save(fig, out, "scatter_tsne.png")
        L += ["![](scatter_tsne.png)", "",
              "t-SNE keeps local neighbourhoods. Even so the classes form no clean clusters in pixel "
              "space – a sign that pixel distances do not reflect semantic similarity.", ""]

    # ------------------------------------------------------------------ 9
    cent = np.stack([Xs[ys == c].mean(0) for c in range(K)])
    Dc = np.sqrt(squared_euclidean(cent, cent))
    within = np.array([np.sqrt(((Xs[ys == c] - cent[c]) ** 2).sum(1)).mean() for c in range(K)])
    fig, ax = plt.subplots(figsize=(7, 6))
    im = ax.imshow(Dc, cmap="viridis_r")
    for i in range(K):
        for j in range(K):
            ax.text(j, i, f"{Dc[i,j]:.1f}", ha="center", va="center", fontsize=7, color="w")
    ax.set_xticks(range(K), names, rotation=45, ha="right"); ax.set_yticks(range(K), names)
    ax.set_title("Euclidean distance between class centroids"); ax.grid(False)
    fig.colorbar(im, fraction=0.046)
    _save(fig, out, "centroid_distances.png")
    off = Dc + np.eye(K) * 1e9
    pairs = sorted({tuple(sorted((i, int(np.argmin(off[i]))))) for i in range(K)},
                   key=lambda p: Dc[p])

    # nearest neighbour agreement on a test sample
    Xq, yq = stratified_subset(Xte, yte, min(2000, len(yte)), args.seed)
    D = squared_euclidean(Xq, Xs)
    nn = ys[np.argmin(D, 1)]
    nn_acc = np.mean(nn == yq)
    nn_cls = np.array([np.mean(nn[yq == c] == c) for c in range(K)])
    L += ["## 9. How separable are the classes?", "", "![](centroid_distances.png)", "",
          f"* Average distance of an image to **its own** class centroid: {within.mean():.2f}",
          f"* Average distance **between** class centroids: {Dc[np.triu_indices(K, 1)].mean():.2f}",
          "",
          ("The spread inside a class is much larger than the distance between classes – the "
           "classes are heavily overlapping clouds. This is why the problem is hard for any "
           "method that compares raw pixels." if within.mean() > Dc[np.triu_indices(K, 1)].mean() else
           "The class centroids are further apart than the typical spread inside a class, so "
           "the classes are at least partly separable."), "",
          "Closest pairs of classes (most likely confusions):", ""]
    L += [f"* {names[i]} ↔ {names[j]}: {Dc[i, j]:.2f}" for i, j in pairs[:5]]
    L += ["", f"**Nearest-neighbour agreement**: for {len(yq):,} test images, the closest of "
          f"{len(ys):,} training images (Euclidean, raw pixels) has the same label "
          f"**{pct(nn_acc)}%** of the time (chance = {100/K:.0f}%). Per class:", "",
          "| class | NN agreement (%) |", "|---|---|"]
    L += [f"| {names[c]} | {pct(nn_cls[c])} |" for c in range(K)]
    L += [""]

    # ----------------------------------------------------------------- 10
    def _hash(X):
        q = (X * 255).round().astype(np.uint8)
        return {hash(r.tobytes()) for r in q}
    htr = _hash(Xtr)
    hte = [hash(r.tobytes()) for r in (Xte * 255).round().astype(np.uint8)]
    dup_test = sum(h in htr for h in hte)
    dup_train = len(Xtr) - len(htr)
    L += ["## 10. Duplicates", "",
          f"* Exact duplicate images inside the training set: {dup_train}",
          f"* Test images that also appear (exactly) in the training set: {dup_test}", "",
          "Exact duplicates between train and test would inflate test accuracy; "
          "(near-duplicates are not detected by this exact check).", ""]

    L += ["## Take-away for the classifiers", "",
          ("* Balanced classes → accuracy is meaningful; also report macro precision/recall/F1."
           if balanced else
           "* Imbalanced classes → accuracy is dominated by the large classes; macro "
           "precision/recall/F1 and per-class results are essential."),
          f"* PCA keeps 90% of the variance with ~{ks[0.9]} of {Xtr.shape[1]} features.",
          ("* Large within-class spread and overlapping classes → linear methods (NCC, linear SVM) "
           "will be weak; non-linear kernels (RBF) should help; nothing based on raw pixels will "
           "come close to CNNs (> 90%)." if is_img else
           "* Compare linear (NCC, linear SVM) and non-linear (RBF SVM, k-NN) methods: the gap "
           "shows how non-linear the class boundaries are."),
          f"* Run time of this analysis: {time.perf_counter() - t0:.0f} s"]
    with open(os.path.join(out, "dataset_overview.md"), "w", encoding="utf-8") as f:
        f.write("\n".join(L) + "\n")
    print(f"Wrote {out}/dataset_overview.md")


if __name__ == "__main__":
    main()
