"""
main.py - Part A: Support Vector Machines vs Nearest Neighbor vs Nearest Centroid
==================================================================================

Pipeline
    1. load the dataset                                   (data.py)
    2. choose the training subsets (grid / final)         (data.stratified_subset)
    3. PCA keeping >= 90% of the variance                 (features.py)
    4. baselines: k-NN (k=1,3,5) and Nearest Centroid     (classifiers.py)
       - on raw features AND on PCA features
    5. SVM grid search over kernels and parameters        (experiments.py)
    6. best setting of every kernel retrained on the full training set,
       evaluated on the test set
    7. figures + results.md + CSV files                   (plots.py)

Examples
    python main.py --dataset cifar10 --quick                      # ~10 min sanity run
    python main.py --dataset cifar10 --n-grid 10000 --n-final 50000 --jobs 4
    python main.py --dataset libsvm --train-file data/covtype.scale --n-grid 10000 --n-final 100000
    python main.py --classes cat,dog --run-tag catdog            # 2-class sub-problem
    python main.py --quick --run-tag test1                       # results/cifar10/test1/
"""
from __future__ import annotations

import argparse
import json
import os
import sys
import time

import numpy as np
import pandas as pd

import plots
from classifiers import LibSVMClassifier, OneVsRestSVM
from data import add_data_args, load_dataset, stratified_subset
from experiments import (best_per_kernel, cv_knn, evaluate, per_class_accuracy, run_baselines,
                         run_svm_grid, svm_grid)
from features import PCA, gamma_scale


class Logger:
    """print() to the screen and to <out>/log.txt at the same time."""
    def __init__(self, path):
        self.f = open(path, "w", encoding="utf-8")

    def __call__(self, *a):
        s = " ".join(str(x) for x in a)
        print(s, flush=True)
        self.f.write(s + "\n"); self.f.flush()


def parse_args():
    p = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    add_data_args(p)            # --dataset --data-dir --cifar-dir --train-file --test-file
                                # --svhn-extra --classes --seed   (see data.py)
    p.add_argument("--n-grid", type=int, default=10000,
                   help="samples used for the grid search (80%% fit / 20%% validation)")
    p.add_argument("--n-final", type=int, default=50000,
                   help="training samples for the final models (default: all of CIFAR-10)")
    p.add_argument("--n-test", type=int, default=None, help="limit test samples (default: all)")
    p.add_argument("--n-train-eval", type=int, default=5000,
                   help="training samples on which training accuracy of final models is measured")
    p.add_argument("--pca-var", type=float, default=0.90, help="fraction of variance PCA keeps")
    p.add_argument("--no-pca", action="store_true", help="feed raw features to the SVM")
    p.add_argument("--whiten", action="store_true", help="scale PCA components to unit variance")
    p.add_argument("--kernels", default="linear,rbf,poly,sigmoid")
    p.add_argument("--cv", type=int, default=0,
                   help="K-fold stratified cross-validation (e.g. 5) for choosing the SVM parameters "
                        "on the --n-grid samples and k of k-NN on the training set. 0 = single "
                        "80/20 hold-out validation split (previous behaviour)")
    p.add_argument("--cv-knn-max", type=int, default=50000,
                   help="at most this many training samples are used to choose k by CV")
    p.add_argument("--rbf-C", default=None,
                   help="RBF grid values of C, e.g. 1,10,100,1000,10000 (default 0.1,1,10,100)")
    p.add_argument("--rbf-gamma", default=None,
                   help="RBF grid values of gamma as multiples of gamma_0, e.g. 1,3,10,30,100 "
                        "(default 0.1,0.3,1,3,10)")
    p.add_argument("--knn", default="1,3,5",
                   help="comma-separated k values for k-NN, any odd/even ints, e.g. 1,3,5,7,11,21")
    p.add_argument("--no-raw-baselines", action="store_true", help="skip NN/NCC on raw features")
    p.add_argument("--quick", action="store_true", help="small grid (for testing the code)")
    p.add_argument("--jobs", type=int, default=1,
                   help="how many SVM grid configurations are trained at the same time "
                        "(separate processes, one CPU core each). -1 = all cores")
    p.add_argument("--cache-mb", type=int, default=1000, help="LIBSVM kernel cache (-m)")
    p.add_argument("--no-2d", action="store_true", help="skip the 2D decision-region plots")
    p.add_argument("--ovr", default="none",
                   help="also train ONE-VS-REST SVMs (K binary SVMs, argmax of decision values) for "
                        "these kernels with the best one-vs-one parameters, e.g. --ovr linear,rbf "
                        "or --ovr all. Expensive: every binary SVM uses all training images")
    p.add_argument("--ovr-balanced", action="store_true",
                   help="also run a one-vs-rest variant with C_positive = (K-1)*C (-w1) "
                        "to compensate the 1:(K-1) class imbalance of each binary SVM")
    p.add_argument("--no-sv-viz", action="store_true", help="skip the support-vector figures")
    p.add_argument("--sv-per-group", type=int, default=6,
                   help="images per class in each group of the support-vector figure")
    p.add_argument("--run-tag", default=None,
                   help="name of this run: results go to results/<dataset>/<run-tag>/. "
                        "Default: date_time, so earlier runs are never overwritten")
    p.add_argument("--out", default=None, help="explicit output folder (overrides --run-tag)")
    return p.parse_args()


def main():
    args = parse_args()
    np.random.seed(args.seed)
    t_start = time.perf_counter()

    # ---------------------------------------------------------------- 1. data
    ds = load_dataset(args)
    tag = args.run_tag or time.strftime("%Y%m%d_%H%M%S")
    out = args.out or os.path.join("results", ds.name, tag)
    if os.path.exists(os.path.join(out, "results.md")):
        raise SystemExit(f"{out} already contains results - choose another --run-tag")
    os.makedirs(out, exist_ok=True)
    log = Logger(os.path.join(out, "log.txt"))
    log("=" * 90); log("Command:", " ".join(sys.argv)); log(ds.summary())

    # ------------------------------------------------------------ 2. subsets
    X_final_raw, y_final = stratified_subset(ds.X_train, ds.y_train, args.n_final, args.seed)
    X_grid_raw, y_grid = stratified_subset(X_final_raw, y_final, args.n_grid, args.seed)
    from sklearn.model_selection import train_test_split
    X_fit_raw, X_val_raw, y_fit, y_val = train_test_split(
        X_grid_raw, y_grid, test_size=0.2, stratify=y_grid, random_state=args.seed)
    X_test_raw, y_test = stratified_subset(ds.X_test, ds.y_test, args.n_test, args.seed)
    n_eval = min(args.n_train_eval, len(y_final))
    eval_idx = np.random.default_rng(args.seed).choice(len(y_final), n_eval, replace=False)
    # ---- class balance of every sample set actually used (stratified sampling check)
    K_ = len(ds.class_names)
    full_y = np.concatenate([ds.y_train, ds.y_test])
    ref = np.bincount(full_y, minlength=K_) / len(full_y)
    sets_ = [("whole dataset", full_y), ("training split", ds.y_train), ("test split", ds.y_test),
             ("training set used", y_final), ("grid / CV subset", y_grid), ("test set used", y_test)]
    balance_md = ["", "## Class balance of the samples used", "",
                  "All subsets are drawn *stratified* (separately inside every class), so each class keeps "
                  "its share of the whole dataset. Last column: largest deviation from the whole dataset.", "",
                  "| Set | Samples | " + " | ".join(ds.class_names) + " | max deviation (pp) |",
                  "|---" * (K_ + 3) + "|"]
    for nm, yy in sets_:
        c = np.bincount(yy, minlength=K_); p = c / len(yy)
        balance_md.append(f"| {nm} | {len(yy):,} | " +
                          " | ".join(f"{c[k]:,} ({100*p[k]:.2f}%)" for k in range(K_)) +
                          f" | {100*np.abs(p - ref).max():.3f} |")
    log(f"class balance: max deviation of any used subset from the whole dataset "
        f"{100*max(np.abs(np.bincount(yy, minlength=K_)/len(yy) - ref).max() for _, yy in sets_):.3f} pp")
    log(f"final train {len(y_final)} | grid fit {len(y_fit)} / val {len(y_val)} | "
        f"test {len(y_test)} | train-acc measured on {n_eval}")

    # ---------------------------------------------------------------- 3. PCA
    if args.no_pca:
        transform = lambda X: X
        pca = None
        log("PCA disabled: raw features")
    else:
        pca = PCA(variance_to_keep=args.pca_var, whiten=args.whiten).fit(X_final_raw)
        transform = pca.transform
        log(pca.describe())
        plots.pca_variance(pca, out, args.pca_var)
        plots.pca_reconstruction(ds, pca, X_test_raw, out)
        plots.eigenimages(ds, pca, out)

    Z_final, Z_fit, Z_val, Z_test = map(transform, (X_final_raw, X_fit_raw, X_val_raw, X_test_raw))
    Z_eval, y_eval = Z_final[eval_idx], y_final[eval_idx]
    g0 = gamma_scale(Z_final)
    log(f"gamma_0 = 1/(d*Var) = {g0:.4g}")

    # ----------------------------------------------------------- 4. baselines
    ks = [int(k) for k in args.knn.split(",")]
    log("\n--- Baselines (trained on the final training set) ---")
    base_rows = []
    if not args.no_raw_baselines and not args.no_pca:
        base_rows += run_baselines(X_final_raw, y_final, X_test_raw, y_test,
                                   X_final_raw[eval_idx], y_eval, ks=[1], tag="raw", log=log)
    base_rows += run_baselines(Z_final, y_final, Z_test, y_test, Z_eval, y_eval,
                               ks=ks, tag="raw" if args.no_pca else "PCA", log=log)

    # k of k-NN chosen by K-fold CV on the training set (never by the test set)
    knn_md, chosen_k = [], None
    if args.cv and len(ks) > 1:
        ftag = "raw" if args.no_pca else "PCA"
        Zc, yc = stratified_subset(Z_final, y_final, args.cv_knn_max, args.seed)
        log(f"\n--- k-NN: choosing k by {args.cv}-fold CV on {len(yc)} training samples ({ftag}) ---")
        cvk = cv_knn(Zc, yc, ks, args.cv, args.seed, log=log)
        cvk.to_csv(os.path.join(out, "knn_cv.csv"), index=False)
        chosen_k = int(cvk.loc[cvk.cv_mean.idxmax()].k)
        test_by_k = {int(r["method"].split("-")[0]): r["test_acc"] for r in base_rows
                     if r["features"] == ftag and r["method"].endswith("-NN")}
        plots.knn_cv(cvk, test_by_k, out, args.cv, ftag)
        log(f"  chosen k = {chosen_k} (CV {100*cvk.cv_mean.max():.2f}%), "
            f"its test accuracy {100*test_by_k.get(chosen_k, float('nan')):.2f}%")
        knn_md = ["", f"## k-NN: k chosen by {args.cv}-fold cross-validation", "",
                  f"Stratified {args.cv}-fold CV on {len(yc):,} training samples ({ftag} features); "
                  f"the test set is not used. **Chosen k = {chosen_k}.**", "", "![](knn_cv.png)", "",
                  "| k | CV mean (%) | CV std | Test (%) |", "|---|---|---|---|"]
        knn_md += [f"| {int(r.k)}{' ←' if int(r.k) == chosen_k else ''} | {100*r.cv_mean:.2f} | "
                   f"{100*r.cv_std:.2f} | {100*test_by_k.get(int(r.k), float('nan')):.2f} |"
                   for _, r in cvk.iterrows()]

    # ----------------------------------------------------------- 5. SVM grid
    log("\n--- SVM grid search (LIBSVM, one-vs-one) ---")
    fl = lambda s: [float(v) for v in s.split(",")] if s else None
    grid = svm_grid(g0, quick=args.quick, kernels=args.kernels.split(","),
                    rbf_C=fl(args.rbf_C), rbf_gamma=fl(args.rbf_gamma))
    df = run_svm_grid(grid, Z_fit, y_fit, Z_val, y_val, Z_test, y_test, cv=args.cv, seed=args.seed,
                      jobs=args.jobs, cache_mb=args.cache_mb, log=log)
    df.to_csv(os.path.join(out, "svm_grid.csv"), index=False)
    vl = f"{args.cv}-fold CV" if args.cv else "validation"
    plots.linear_vs_C(df, out, vl); plots.rbf_heatmaps(df, out, vl); plots.poly_degree(df, out, vl)

    # ------------------------------------------- 6. final models per kernel
    log("\n--- Best setting per kernel (by validation acc), retrained on the final training set ---")
    best = best_per_kernel(df)
    final_rows, preds, per_class, models = [], {}, {}, {}
    for _, b in best.iterrows():
        params = dict(kernel=b.kernel, C=b.C)
        if b.kernel != "linear":
            params["gamma"] = b.gamma
        if b.kernel in ("poly", "sigmoid"):
            params["coef0"] = b.coef0
        if b.kernel == "poly":
            params["degree"] = int(b.degree)
        clf = LibSVMClassifier(cache_mb=args.cache_mb, **params)
        r = evaluate(clf, Z_final, y_final, Z_test, y_test, Z_eval, y_eval)
        label = f"SVM {b.kernel}"
        preds[label] = r.pop("_y_pred")
        per_class[label] = r.pop("_per_class")
        models[label] = clf
        r.update(label=label, method=label, options=clf.options(), val_acc_grid=b.val_acc)
        final_rows.append(r)
        clf.save(os.path.join(out, f"svm_{b.kernel}.model"))
        log(f"  {label:12s} {clf.options():60s} train {100*r['train_acc']:6.2f}%  "
            f"test {100*r['test_acc']:6.2f}%  F1 {100*r['f1_macro']:6.2f}%  fit {r['fit_time']:8.1f}s  #SV {r['n_sv']} "
            f"({100*r['sv_fraction']:.1f}%)" + ("" if r["converged"] else "  [MAX ITER - not converged]"))

    # ------------------------------------------- 6b. one-vs-rest comparison
    ovr_rows, ovo_ovr_cmp = [], []
    ovr_k = [] if args.ovr == "none" else (list(best.kernel) if args.ovr == "all"
                                           else [k for k in args.ovr.split(",") if k in set(best.kernel)])
    if ovr_k and len(ds.class_names) > 2:
        log("\n--- One-vs-rest SVMs (same kernel/C/gamma as the best one-vs-one model) ---")
        for r in final_rows:
            kern = r["label"].split()[1]
            if kern not in ovr_k:
                continue
            ovo = models[r["label"]]
            params = dict(kernel=ovo.kernel, C=ovo.C, gamma=ovo.gamma, degree=ovo.degree,
                          coef0=ovo.coef0, cache_mb=args.cache_mb)
            ovo_ovr_cmp.append(dict(r, kernel=kern, scheme="OvO", n_binary_svms=len(ds.class_names) *
                                    (len(ds.class_names) - 1) // 2))
            for bal in ([False, True] if args.ovr_balanced else [False]):
                clf = OneVsRestSVM(balanced=bal, **params)
                rr = evaluate(clf, Z_final, y_final, Z_test, y_test, Z_eval, y_eval)
                scheme = "OvR-bal" if bal else "OvR"
                label = f"SVM {kern} {scheme}"
                preds[label] = rr.pop("_y_pred")
                per_class[label] = rr.pop("_per_class")
                rr.update(label=label, method=label, options=clf.options())
                ovr_rows.append(rr)
                ovo_ovr_cmp.append(dict(rr, kernel=kern, scheme=scheme))
                log(f"  {label:20s} train {100*rr['train_acc']:6.2f}%  test {100*rr['test_acc']:6.2f}%  "
                    f"F1 {100*rr['f1_macro']:6.2f}%  fit {rr['fit_time']:8.1f}s  predict {rr['pred_time']:7.1f}s  "
                    f"#SV {rr['n_sv']} distinct / {rr['n_sv_total']} total"
                    + ("" if rr["converged"] else "  [MAX ITER in some binary SVM]"))
                log("      per binary SVM fit time (s): " +
                    ", ".join(f"{ds.class_names[c]} {t:.1f}" for c, t in enumerate(clf.fit_times_)))
    elif ovr_k:
        log("\n(one-vs-rest skipped: with 2 classes OvO and OvR are the same single SVM)")

    for r in base_rows:
        r["label"] = f"{r['method']} ({r['features']})"
        preds[r["label"]] = r.pop("_y_pred")
        per_class[r["label"]] = r.pop("_per_class")
    all_rows = sorted(final_rows + ovr_rows + base_rows, key=lambda r: -r["test_acc"])
    final_df = pd.DataFrame(all_rows)
    final_df.to_csv(os.path.join(out, "final_comparison.csv"), index=False)
    plots.method_comparison(all_rows, out)
    if ovo_ovr_cmp:
        K_ = len(ds.class_names)
        pca_ = {c["label"]: np.array([np.mean(preds[c["label"]][y_test == k] == k) for k in range(K_)])
                for c in ovo_ovr_cmp}
        plots.ovo_vs_ovr(ovo_ovr_cmp, pca_, ds.class_names, out)
        pd.DataFrame(ovo_ovr_cmp).to_csv(os.path.join(out, "ovo_vs_ovr.csv"), index=False)

    # ------------------------------------------------ 7. analysis of the best
    best_svm = max(final_rows, key=lambda r: r["test_acc"])
    yp = preds[best_svm["label"]]
    _, M = plots.confusion(y_test, yp, ds.class_names, out,
                           f"{best_svm['label']} - test acc {100*best_svm['test_acc']:.2f}%",
                           "confusion_best_svm.png")
    best_base = max(base_rows, key=lambda r: r["test_acc"])
    plots.confusion(y_test, preds[best_base["label"]], ds.class_names, out,
                    f"{best_base['label']} - test acc {100*best_base['test_acc']:.2f}%",
                    "confusion_best_baseline.png")
    plots.examples(ds, X_test_raw, y_test, yp, out, correct=True)
    plots.examples(ds, X_test_raw, y_test, yp, out, correct=False)
    plots.confusion_gallery(ds, X_test_raw, y_test, yp, M, out, seed=args.seed)
    nonimg_md = []
    if ds.image_shape is None:          # e.g. covtype: feature profiles + table instead of images
        _, nonimg_md = plots.examples_nonimage(X_test_raw, y_test, yp, X_final_raw, y_final,
                                               ds.class_names, out, seed=args.seed,
                                               feature_names=ds.feature_names)

    K = len(ds.class_names)
    pc = {lab: per_class_accuracy(y_test, preds[lab], K)
          for lab in [best_svm["label"]] + [r["label"] for r in base_rows if r["features"] != "raw"
                                             or args.no_pca]}
    plots.per_class(pc, ds.class_names, out)

    # Most frequent confusions
    off = M.copy(); np.fill_diagonal(off, 0)
    top = np.dstack(np.unravel_index(np.argsort(off.ravel())[::-1][:5], off.shape))[0]

    # ------------------------------------------- 7b. support vectors as images
    sv_md = []
    if not args.no_sv_viz:
        log("\n--- Support vectors ---")
        import sv_viz
        for r in final_rows:
            clf = models[r["label"]]
            rows_sv = sv_viz.support_vector_analysis(ds, clf, X_final_raw, y_final, Z_final, out,
                                                     r["label"], n_per_group=args.sv_per_group,
                                                     seed=args.seed, log=log)
            sv_md += sv_viz.sv_markdown(r["label"], rows_sv, clf)
            if K > 2:      # one-vs-one: support vectors per binary SVM
                sv_md += sv_viz.sv_pair_analysis(ds, clf, y_final, out, r["label"])

    # ------------------------------------------- 8. 2D views / binary analysis
    extra = []
    roc_md = []
    if not args.no_2d:
        log("\n--- 2D decision regions (first 2 principal components) ---")
        import viz2d
        _, rows2d = viz2d.decision_regions_2d(ds, X_final_raw, y_final, X_test_raw, y_test, out,
                                              seed=args.seed, log=log)
        extra.append(("2D accuracies (first 2 PCs only – for intuition, not comparable "
                      "with the table above)", rows2d))
    if K == 2:
        import viz2d
        clf = models[best_svm["label"]]
        _, f = viz2d.decision_value_histogram(clf, Z_test, y_test, ds.class_names, out,
                                              best_svm["label"])
        viz2d.extreme_examples(ds, X_test_raw, y_test, f, out)

        # ROC curves: every final SVM + Nearest Centroid + the best k-NN (same features)
        from classifiers import NearestCentroid, NearestNeighbor, knn_vote_share, squared_euclidean
        ftag = "raw" if args.no_pca else "PCA"
        sets = [(r["label"], models[r["label"]].decision_function(Z_test), preds[r["label"]])
                for r in sorted(final_rows, key=lambda r: -r["test_acc"])]
        knn = [r for r in base_rows if r["features"] == ftag and r["method"].endswith("-NN")]
        if knn:
            bk = next((r for r in knn if chosen_k and r["method"] == f"{chosen_k}-NN"),
                      max(knn, key=lambda r: r["test_acc"]))
            nn = NearestNeighbor(int(bk["method"].split("-")[0])).fit(Z_final, y_final)
            sets.append((f"{bk['method']} ({ftag})", knn_vote_share(nn, Z_test), preds[bk["label"]]))
        ncc = NearestCentroid().fit(Z_final, y_final)
        D = squared_euclidean(Z_test, ncc.centroids_)
        sets.append((f"Nearest Centroid ({ftag})", D[:, 0] - D[:, 1],
                     preds[f"Nearest Centroid ({ftag})"]))
        _, roc_md = viz2d.roc_curves(sets, y_test, ds.class_names, out)
        log("\n--- ROC (2 classes) ---")
        for line in roc_md[-len(sets):]:
            log("  " + line)

    write_markdown(out, ds, args, pca, g0, df, final_df, best_svm, pc, top, M,
                   time.perf_counter() - t_start, per_class, extra, sv_md, ovo_ovr_cmp, nonimg_md,
                   roc_md, knn_md, balance_md)
    log(f"\nDone in {(time.perf_counter() - t_start)/60:.1f} min. Results in {out}/")


def write_markdown(out, ds, args, pca, g0, df, final_df, best_svm, pc, top, M, total,
                   per_class, extra, sv_md=(), ovo_ovr_cmp=(), nonimg_md=(), roc_md=(),
                   knn_md=(), balance_md=()):
    pct = lambda v: f"{100*v:.2f}"
    L = [f"# Results – {ds.name}", "",
         f"* {ds.summary()}",
         f"* Final training set: {args.n_final} samples, grid search: {args.n_grid} "
         + (f"samples, parameters chosen by {args.cv}-fold stratified cross-validation"
            if args.cv else "(80% fit / 20% validation)") + f", seed {args.seed}",
         "* Features: " + ("raw (no PCA)" if args.no_pca else "PCA")]
    if pca is not None:
        L.append(f"* {pca.describe()}")
    L += [f"* gamma_0 = {g0:.4g}", f"* Total run time: {total/60:.1f} min", "",
          "## Final comparison (sorted by test accuracy)", "",
          "| Method | Train acc (%) | Test acc (%) | Precision (%) | Recall (%) | F1 (%) | "
          "Training time (s) | Test time (s) | ms / test sample | #SV |",
          "|---|---|---|---|---|---|---|---|---|---|"]
    for _, r in final_df.iterrows():
        nsv = "" if pd.isna(r.get("n_sv", np.nan)) else f"{int(r['n_sv'])}"
        L.append(f"| {r['label']} | {pct(r['train_acc'])} | {pct(r['test_acc'])} | "
                 f"{pct(r['precision_macro'])} | {pct(r['recall_macro'])} | {pct(r['f1_macro'])} | "
                 f"{r['fit_time']:.2f} | {r['pred_time']:.2f} | {r['pred_ms_per_sample']:.3f} | {nsv} |")
    L += ["", "Precision, recall and F1 are **macro averages** over the classes (every class "
          "weighs the same). With a balanced test set, macro recall equals accuracy."]
    if len(ds.class_names) == 2:
        L += ["", f"Binary problem – scores of the positive class **{ds.class_names[1]}**:", ""]
        L += [f"* {r['label']}: precision {pct(r['precision_pos'])}%, recall {pct(r['recall_pos'])}%, "
              f"F1 {pct(r['f1_pos'])}%" for _, r in final_df.iterrows()]

    L += ["", "## SVM grid search (all configurations)", "",
          f"| Kernel | C | γ/γ0 | degree | Train (%) | {'CV mean ± std' if 'cv_std' in df else 'Val'} (%) | "
          "Test (%) | Fit (s) | #SV | Converged |",
          "|---|---|---|---|---|---|---|---|---|---|"]
    for _, r in df.sort_values(["kernel", "C"]).iterrows():
        gm = "" if pd.isna(r.get("gamma_mult", np.nan)) else f"{r['gamma_mult']:g}"
        dg = f"{int(r['degree'])}" if r["kernel"] == "poly" else ""
        L.append(f"| {r['kernel']} | {r['C']:g} | {gm} | {dg} | {pct(r['train_acc'])} | "
                 f"{pct(r['val_acc'])}{(' ± ' + pct(r['cv_std'])) if 'cv_std' in df else ''} | "
                 f"{pct(r['test_acc'])} | {r['fit_time']:.2f} | {int(r['n_sv'])} | "
                 f"{'yes' if r['converged'] else 'NO (max iter)'} |")

    L += ["", "## Per-class test accuracy (%)", "",
          "| Class | " + " | ".join(pc.keys()) + " |", "|---" * (len(pc) + 1) + "|"]
    for c, name in enumerate(ds.class_names):
        L.append(f"| {name} | " + " | ".join(pct(a[c]) for a in pc.values()) + " |")

    lab = best_svm["label"]
    m = per_class[lab]
    L += ["", f"## Per-class precision / recall / F1 – {lab}", "",
          "| Class | Precision (%) | Recall (%) | F1 (%) | Support |", "|---|---|---|---|---|"]
    for c, name in enumerate(ds.class_names):
        L.append(f"| {name} | {pct(m['precision'][c])} | {pct(m['recall'][c])} | "
                 f"{pct(m['f1'][c])} | {int(m['support'][c])} |")

    for title, rows in extra:
        L += ["", f"## {title}", "", "| Method | Test acc (%) |", "|---|---|"]
        L += [f"| {n} | {pct(a)} |" for n, a in rows]

    L += list(balance_md)
    L += list(knn_md)
    L += list(roc_md)

    if nonimg_md:
        L += ["", f"## Characteristic correct and wrong classifications – {best_svm['label']}", "",
              "![](examples_nonimage.png)", "",
              "Distances are in standardised feature space. Wrong predictions are often samples "
              "that lie closer to the mean of the predicted class than to their own, or far from "
              "every class mean (atypical samples).", ""]
        L += list(nonimg_md)

    if ovo_ovr_cmp:
        L += ["", "## One-vs-one vs one-vs-rest", "",
              "*OvO* = LIBSVM built-in, K(K-1)/2 SVMs each trained on 2 classes, majority vote. "
              "*OvR* = K SVMs each trained on all images (class c vs the rest), argmax of the "
              "decision values. *OvR-bal* = OvR with C_pos = (K-1)·C. Same kernel, C and γ for all.", "",
              "| Kernel | Scheme | #binary SVMs | Train (%) | Test (%) | F1 (%) | Fit (s) | Test time (s) | "
              "#SV distinct | #SV total | Converged |",
              "|---|---|---|---|---|---|---|---|---|---|---|"]
        for c in ovo_ovr_cmp:
            tot = c.get("n_sv_total", c["n_sv"])
            tot = c["n_sv"] if pd.isna(tot) else tot
            L.append(f"| {c['kernel']} | {c['scheme']} | {int(c['n_binary_svms'])} | {pct(c['train_acc'])} | "
                     f"{pct(c['test_acc'])} | {pct(c['f1_macro'])} | {c['fit_time']:.1f} | "
                     f"{c['pred_time']:.1f} | {int(c['n_sv'])} | {int(tot)} | "
                     f"{'yes' if c['converged'] else 'NO'} |")
        L += ["", "![](ovo_vs_ovr.png)"]

    if sv_md:
        L += ["", "## Support vectors", "",
              "*free* = 0<α<C, exactly on the margin; *bounded* = α=C, inside the margin or "
              "misclassified on the training set (see `sv_<kernel>_images.png`)."] + list(sv_md)

    L += ["", f"## Most frequent confusions of {best_svm['label']}", ""]
    for i, j in top:
        if M[i, j] == 0:
            continue
        L.append(f"* true **{ds.class_names[i]}** → predicted **{ds.class_names[j]}**: {M[i, j]} times")

    L += ["", "## Figures", ""] + [f"* `{f}`" for f in sorted(os.listdir(out)) if f.endswith(".png")]
    with open(os.path.join(out, "results.md"), "w", encoding="utf-8") as f:
        f.write("\n".join(L) + "\n")
    with open(os.path.join(out, "config.json"), "w") as f:
        json.dump(vars(args), f, indent=2)


if __name__ == "__main__":
    main()
