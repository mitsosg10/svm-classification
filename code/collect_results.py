"""
collect_results.py - One table with ALL your runs
==================================================

Scans results/<dataset>/<run-tag>/ for finished runs (final_comparison.csv +
config.json) and writes

    results/all_runs.md    - summary table (one row per run) + every method of every run
    results/all_runs.csv   - the same in long format, for Excel

Usage
    python collect_results.py
    python collect_results.py --results results --sort test_acc
"""
from __future__ import annotations

import argparse
import glob
import json
import os
import re

import pandas as pd


def pca_info(run_dir):
    """Read 'PCA: 3072 -> 99 dimensions, kept variance 90.01%' from log.txt."""
    try:
        txt = open(os.path.join(run_dir, "log.txt"), encoding="utf-8").read()
    except OSError:
        return ""
    m = re.search(r"PCA: (\d+) -> (\d+) dimensions, kept variance ([\d.]+)%", txt)
    if m:
        return f"{m.group(2)} ({m.group(3)}%)"
    return "none (raw)" if "PCA disabled" in txt else ""


def run_sizes(run_dir):
    """Real numbers of training / test samples, read from log.txt
    (config.json only has the requested --n-final, which can exceed what exists)."""
    try:
        txt = open(os.path.join(run_dir, "log.txt"), encoding="utf-8").read()
    except OSError:
        return None, None
    m = re.search(r"final train (\d+) \|.*?\| test (\d+)", txt)
    return (int(m.group(1)), int(m.group(2))) if m else (None, None)


def main():
    p = argparse.ArgumentParser()
    p.add_argument("--results", default="results")
    args = p.parse_args()

    runs, long_rows = [], []
    for csv in sorted(glob.glob(os.path.join(args.results, "*", "*", "final_comparison.csv"))):
        run_dir = os.path.dirname(csv)
        dataset_dir, tag = os.path.split(run_dir)
        cfg = json.load(open(os.path.join(run_dir, "config.json")))
        df = pd.read_csv(csv)
        svm = df[df.label.str.startswith("SVM")]
        base = df[~df.label.str.startswith("SVM")]
        bs = svm.loc[svm.test_acc.idxmax()] if len(svm) else None
        bb = base.loc[base.test_acc.idxmax()] if len(base) else None
        ncc = base[base.method == "Nearest Centroid"]
        n_tr, n_te = run_sizes(run_dir)
        runs.append({
            "run": tag,
            "data": os.path.basename(dataset_dir),
            "n_train": n_tr if n_tr is not None else cfg.get("n_final"),
            "n_test": n_te if n_te is not None else "",
            "n_grid": cfg.get("n_grid"),
            "PCA comps": pca_info(run_dir),
            "quick grid": "yes" if cfg.get("quick") else "",
            "best SVM": bs.label if bs is not None else "",
            "SVM test %": f"{100*bs.test_acc:.2f}" if bs is not None else "",
            "SVM F1 %": f"{100*bs.f1_macro:.2f}" if bs is not None else "",
            "SVM train %": f"{100*bs.train_acc:.2f}" if bs is not None else "",
            "SVM fit s": f"{bs.fit_time:.0f}" if bs is not None else "",
            "#SV": f"{int(bs.n_sv)}" if bs is not None and pd.notna(bs.n_sv) else "",
            "best baseline": bb.label if bb is not None else "",
            "baseline test %": f"{100*bb.test_acc:.2f}" if bb is not None else "",
            "NCC test %": f"{100*ncc.test_acc.max():.2f}" if len(ncc) else "",
        })
        for _, r in df.iterrows():
            long_rows.append(dict(run=tag, data=os.path.basename(dataset_dir),
                                  key=f"{os.path.basename(dataset_dir)}/{tag}", method=r.label,
                                  train_acc=r.train_acc, test_acc=r.test_acc,
                                  precision=r.precision_macro, recall=r.recall_macro, f1=r.f1_macro,
                                  fit_time=r.fit_time, pred_time=r.pred_time,
                                  n_sv=r.get("n_sv"), options=r.get("options")))
    if not runs:
        raise SystemExit(f"No finished runs found under {args.results}/")

    S = pd.DataFrame(runs)
    Lg = pd.DataFrame(long_rows)
    Lg.to_csv(os.path.join(args.results, "all_runs.csv"), index=False)

    def md(df):
        cols = list(df.columns)
        out = ["| " + " | ".join(cols) + " |", "|" + "---|" * len(cols)]
        out += ["| " + " | ".join("" if pd.isna(v) else str(v) for v in row) + " |"
                for row in df.itertuples(index=False)]
        return out

    L = ["# All runs", "", "## Summary (one row per run)", ""] + md(S)
    # one table per dataset; columns = runs (several datasets can reuse a run tag such as "main")
    for data, g in Lg.groupby("data", sort=True):
        piv = g.pivot_table(index="method", columns="run", values="test_acc", aggfunc="first") * 100
        piv = piv.round(2).reset_index()
        L += ["", f"## Test accuracy (%) of every method in every run – {data}", ""] + md(piv)

    # instance-selection runs (select_experiment.py) have their own format
    sel = sorted(glob.glob(os.path.join(args.results, "*", "*", "selection.csv")))
    if sel:
        L += ["", "## Instance-selection runs (SVM test accuracy %, by share of training set kept)", ""]
        for csv in sel:
            run_dir = os.path.dirname(csv)
            dataset_dir, tag = os.path.split(run_dir)
            d = pd.read_csv(csv)
            piv = d.pivot_table(index="subset", columns="frac", values="svm_test_acc", aggfunc="first") * 100
            piv.columns = [f"{100*c:.0f}%" for c in piv.columns]
            L += [f"### {os.path.basename(dataset_dir)}/{tag}", ""] + md(piv.round(2).reset_index()) + [""]
    with open(os.path.join(args.results, "all_runs.md"), "w", encoding="utf-8") as f:
        f.write("\n".join(L) + "\n")
    print(S.to_string(index=False))
    print(f"\nWrote {args.results}/all_runs.md and all_runs.csv ({len(S)} runs)")


if __name__ == "__main__":
    main()
