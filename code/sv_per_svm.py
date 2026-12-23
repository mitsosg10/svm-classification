"""Support vectors of EACH binary SVM inside a LIBSVM one-vs-one model.

A LIBSVM model with K classes contains K(K-1)/2 binary SVMs. Every support
vector (SV) line holds K-1 coefficients alpha_i*y_i; for an SV of class i,
column t < i belongs to the pair (t, i) and column t >= i to the pair (i, t+1).
A non-zero coefficient means: this sample is an SV of that binary SVM.
|coefficient| == C  -> bounded SV (alpha = C: inside the margin or misclassified)
0 < |coef| < C      -> free SV   (exactly on the margin)

Usage:
  python sv_per_svm.py                       # every svm_*.model under results\\
  python sv_per_svm.py path\\to\\svm_rbf.model  # one model
Output: sv_per_svm.csv next to each model (one row per binary SVM).
"""
import os, re, sys, glob, csv


def read_C(model_path):
    """C of the model, from final_comparison.csv in the same run folder."""
    run = os.path.dirname(model_path)
    kernel = os.path.basename(model_path)[4:-6]          # svm_rbf.model -> rbf
    fc = os.path.join(run, "final_comparison.csv")
    if os.path.exists(fc):
        with open(fc, newline="") as f:
            for row in csv.DictReader(f):
                if row.get("label") == f"SVM {kernel}":
                    m = re.search(r"-c ([0-9.eE+-]+)", row.get("options", ""))
                    if m:
                        return float(m.group(1))
    return None


def per_pair(model_path, C=None):
    with open(model_path, "r") as f:
        header = {}
        for line in f:
            line = line.strip()
            if line == "SV":
                break
            key, *vals = line.split()
            header[key] = vals
        labels = [int(float(v)) for v in header["label"]]
        nr_sv = [int(v) for v in header["nr_sv"]]
        K = len(labels)
        pairs = {(i, j): {"sv_i": 0, "sv_j": 0, "free": 0, "bounded": 0}
                 for i in range(K) for j in range(i + 1, K)}
        coefs_seen_max = 0.0
        rows = []
        cls = 0; left = nr_sv[0]
        for line in f:
            while left == 0:
                cls += 1; left = nr_sv[cls]
            tok = line.split(None, K - 1)[:K - 1]
            rows.append((cls, [float(t) for t in tok]))
            left -= 1
    for _, c in rows:
        for v in c:
            coefs_seen_max = max(coefs_seen_max, abs(v))
    if C is None:
        C = coefs_seen_max
    tol = 1e-6 * max(1.0, C)
    for i, coefs in rows:
        for t, v in enumerate(coefs):
            if v == 0.0:
                continue
            a, b = (t, i) if t < i else (i, t + 1)
            p = pairs[(a, b)]
            if i == a: p["sv_i"] += 1
            else:      p["sv_j"] += 1
            if abs(abs(v) - C) <= tol: p["bounded"] += 1
            else:                      p["free"] += 1
    out = []
    for (a, b), p in pairs.items():
        out.append({"class_i": labels[a], "class_j": labels[b], **p,
                    "n_sv": p["sv_i"] + p["sv_j"], "C": C})
    return out


def write(model_path):
    C = read_C(model_path)
    rows = per_pair(model_path, C)
    out = os.path.join(os.path.dirname(model_path),
                       "sv_per_svm_" + os.path.basename(model_path)[4:-6] + ".csv")
    with open(out, "w", newline="") as f:
        w = csv.DictWriter(f, fieldnames=list(rows[0].keys()))
        w.writeheader(); w.writerows(rows)
    print(f"{model_path}: {len(rows)} binary SVMs, C={rows[0]['C']:g} -> {out}")


if __name__ == "__main__":
    paths = sys.argv[1:] or sorted(glob.glob(os.path.join("results", "**", "svm_*.model"), recursive=True))
    for p in paths:
        try:
            write(p)
        except Exception as e:
            print("FAILED", p, e)
