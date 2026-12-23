"""
data.py - Loading of datasets
==============================

Every loader returns a `Dataset` object with the same fields, so the rest of
the program (PCA, classifiers, plots) never needs to know which dataset it is
working on.

Supported datasets
------------------
* cifar10  : 60,000 colour images 32x32x3 (3072 features), 10 classes.
             50,000 train / 10,000 test (official split).
             https://www.cs.toronto.edu/~kriz/cifar.html  (python version)
* svhn     : Street View House Numbers, cropped digits 32x32x3 (3072 features),
             10 classes, 73,257 train / 26,032 test (+531,131 "extra").
             http://ufldl.stanford.edu/housenumbers/  (train_32x32.mat, ...)
* libsvm   : any file in LIBSVM / svmlight format, e.g. the multi-class sets of
             https://www.csie.ntu.edu.tw/~cjlin/libsvmtools/datasets/multiclass.html
             If no test file is given, the data are split randomly 70% / 30%
             (stratified), exactly as the assignment requires.
"""
from __future__ import annotations

import os
import pickle
import tarfile
import urllib.request
from dataclasses import dataclass, field

import numpy as np

CIFAR10_URL = "https://www.cs.toronto.edu/~kriz/cifar-10-python.tar.gz"
CIFAR10_CLASSES = ["airplane", "automobile", "bird", "cat", "deer",
                   "dog", "frog", "horse", "ship", "truck"]


@dataclass
class Dataset:
    name: str
    X_train: np.ndarray            # (n_train, n_features) float32
    y_train: np.ndarray            # (n_train,) int
    X_test: np.ndarray             # (n_test, n_features) float32
    y_test: np.ndarray             # (n_test,) int
    class_names: list = field(default_factory=list)
    image_shape: tuple | None = None   # (H, W, C) if the samples are images
    layout: str = "HWC"                # memory order of a flattened image
    feature_names: list | None = None  # for non-image data (used in the examples table)

    def to_images(self, X: np.ndarray) -> np.ndarray | None:
        """Turn flattened rows back to (N, H, W, C) images for plotting."""
        if self.image_shape is None:
            return None
        H, W, C = self.image_shape
        if self.layout == "CHW":      # CIFAR stores R-plane, G-plane, B-plane
            return X.reshape(-1, C, H, W).transpose(0, 2, 3, 1)
        return X.reshape(-1, H, W, C)

    def summary(self) -> str:
        counts = np.bincount(self.y_train)
        return (f"Dataset '{self.name}': {self.X_train.shape[0]} train, "
                f"{self.X_test.shape[0]} test, {self.X_train.shape[1]} features, "
                f"{len(self.class_names)} classes "
                f"(train samples/class: min {counts.min()}, max {counts.max()})")


# --------------------------------------------------------------------------
# CIFAR-10
# --------------------------------------------------------------------------
def _download_cifar10(root: str) -> None:
    os.makedirs(root, exist_ok=True)
    archive = os.path.join(root, "cifar-10-python.tar.gz")
    if not os.path.exists(archive):
        print(f"Downloading CIFAR-10 (~163 MB) to {archive} ...")
        urllib.request.urlretrieve(CIFAR10_URL, archive)
    print("Extracting ...")
    with tarfile.open(archive, "r:gz") as tar:
        tar.extractall(root)


def _load_cifar_batch(path: str):
    with open(path, "rb") as f:
        d = pickle.load(f, encoding="bytes")
    # data: (10000, 3072) uint8, first 1024 = red, next 1024 = green, last = blue
    return d[b"data"], np.array(d[b"labels"], dtype=np.int64)


CIFAR_BIN_RECORD = 1 + 3072              # <1 x label><3072 x pixel>
CIFAR_BIN_FILE_SIZE = 10000 * CIFAR_BIN_RECORD   # = 30,730,000 bytes


def _load_cifar_bin_batch(path: str):
    """
    Binary version: the file is 10000 records of 3073 bytes with no separators.
    byte 0 = label (0..9), bytes 1..1024 = red, 1025..2048 = green, 2049..3072 = blue,
    each channel stored row by row (row-major).  This is exactly the same pixel order
    as the python version, so layout="CHW" handles both.
    """
    size = os.path.getsize(path)
    if size % CIFAR_BIN_RECORD != 0:
        raise ValueError(f"{path}: size {size} is not a multiple of {CIFAR_BIN_RECORD} bytes "
                         f"(expected {CIFAR_BIN_FILE_SIZE}). Corrupted download?")
    raw = np.fromfile(path, dtype=np.uint8).reshape(-1, CIFAR_BIN_RECORD)
    return raw[:, 1:], raw[:, 0].astype(np.int64)


def _find_cifar_folder(roots) -> tuple[str, str] | None:
    """
    Look for the binary (data_batch_1.bin) or python (data_batch_1) version in each
    root and up to two sub-folder levels below it, e.g.
        <project>/cifar-10-batches-bin/data_batch_1.bin
        <project>/cifar-10-binary/cifar-10-batches-bin/data_batch_1.bin
        <project>/data/cifar-10-batches-py/data_batch_1
    Returns (folder, "bin" | "py") or None.
    """
    for root in roots:
        if not root or not os.path.isdir(root):
            continue
        levels = [root]
        for _ in range(2):
            nxt = []
            for d in levels:
                if os.path.exists(os.path.join(d, "data_batch_1.bin")):
                    return d, "bin"
                if os.path.exists(os.path.join(d, "data_batch_1")):
                    return d, "py"
                try:
                    nxt += [e.path for e in os.scandir(d) if e.is_dir() and not e.name.startswith(".")]
                except PermissionError:
                    pass
            levels = nxt
        for d in levels:                                    # deepest level
            if os.path.exists(os.path.join(d, "data_batch_1.bin")):
                return d, "bin"
            if os.path.exists(os.path.join(d, "data_batch_1")):
                return d, "py"
    return None


def load_cifar10(root: str = "data", folder: str | None = None) -> Dataset:
    project_dir = os.path.dirname(os.path.abspath(__file__))
    found = _find_cifar_folder([folder, root, project_dir, os.getcwd()])
    if found is None:
        print("CIFAR-10 not found locally (looked for data_batch_1.bin / data_batch_1).")
        _download_cifar10(root)
        found = (os.path.join(root, "cifar-10-batches-py"), "py")
    folder, fmt = found
    print(f"Loading CIFAR-10 ({fmt} version) from {folder}")

    if fmt == "bin":
        load, ext = _load_cifar_bin_batch, ".bin"
    else:
        load, ext = _load_cifar_batch, ""
    Xs, ys = [], []
    for i in range(1, 6):
        X, y = load(os.path.join(folder, f"data_batch_{i}{ext}"))
        Xs.append(X)
        ys.append(y)
    X_test, y_test = load(os.path.join(folder, f"test_batch{ext}"))

    # Class names: batches.meta.txt (binary) -> one name per line, line i = label i
    class_names = CIFAR10_CLASSES
    meta = os.path.join(folder, "batches.meta.txt")
    if os.path.exists(meta):
        with open(meta, encoding="ascii") as f:
            names = [line.strip() for line in f if line.strip()]
        if len(names) == 10:
            class_names = names

    # Pixel values 0..255 -> 0..1  (LIBSVM strongly recommends scaled inputs)
    X_train = np.concatenate(Xs).astype(np.float32) / 255.0
    X_test = X_test.astype(np.float32) / 255.0
    y_train = np.concatenate(ys)
    assert X_train.shape[1] == 3072 and X_test.shape[1] == 3072, \
        f"unexpected shapes {X_train.shape}, {X_test.shape}"
    assert y_train.max() <= 9 and y_test.max() <= 9, "labels must be 0..9"
    return Dataset("cifar10", X_train, y_train, X_test, y_test,
                   class_names, image_shape=(32, 32, 3), layout="CHW")


# --------------------------------------------------------------------------
# SVHN  (cropped digits, .mat files)
# --------------------------------------------------------------------------
def load_svhn(root: str = "data", use_extra: bool = False) -> Dataset:
    from scipy.io import loadmat

    def _load(fname):
        path = os.path.join(root, fname)
        if not os.path.exists(path):
            raise FileNotFoundError(
                f"{path} not found. Download it from http://ufldl.stanford.edu/housenumbers/")
        m = loadmat(path)
        X = m["X"].transpose(3, 0, 1, 2).reshape(len(m["y"]), -1)  # (N, 32*32*3) HWC
        y = m["y"].ravel().astype(np.int64)
        y[y == 10] = 0                                               # label 10 means digit 0
        return X.astype(np.float32) / 255.0, y

    X_train, y_train = _load("train_32x32.mat")
    if use_extra:
        Xe, ye = _load("extra_32x32.mat")
        X_train, y_train = np.concatenate([X_train, Xe]), np.concatenate([y_train, ye])
    X_test, y_test = _load("test_32x32.mat")
    return Dataset("svhn", X_train, y_train, X_test, y_test,
                   [str(d) for d in range(10)], image_shape=(32, 32, 3), layout="HWC")


# --------------------------------------------------------------------------
# Generic LIBSVM-format file (e.g. covtype, letter, usps, mnist, news20 ...)
# --------------------------------------------------------------------------
def load_libsvm_format(train_path: str, test_path: str | None = None,
                       test_size: float = 0.3, seed: int = 0,
                       scale: bool = True) -> Dataset:
    from sklearn.datasets import load_svmlight_file
    from sklearn.model_selection import train_test_split

    X, y = load_svmlight_file(train_path)
    n_features = X.shape[1]
    if test_path:
        X_te, y_te = load_svmlight_file(test_path, n_features=n_features)
        X_tr, y_tr = X, y
    else:
        # No official test set -> random stratified 70% / 30% split
        X_tr, X_te, y_tr, y_te = train_test_split(
            X, y, test_size=test_size, stratify=y, random_state=seed)

    X_tr = np.asarray(X_tr.todense(), dtype=np.float32)
    X_te = np.asarray(X_te.todense(), dtype=np.float32)

    # Map arbitrary labels (e.g. 1..7, or -1/+1) to 0..K-1
    classes = np.unique(np.concatenate([y_tr, y_te]))
    lut = {c: i for i, c in enumerate(classes)}
    y_tr = np.array([lut[c] for c in y_tr], dtype=np.int64)
    y_te = np.array([lut[c] for c in y_te], dtype=np.int64)

    if scale:
        # Min-max scaling to [0, 1], fitted ONLY on the training set
        lo, hi = X_tr.min(0), X_tr.max(0)
        rng = np.where(hi - lo > 0, hi - lo, 1.0)
        X_tr = (X_tr - lo) / rng
        X_te = np.clip((X_te - lo) / rng, 0, 1)

    name = os.path.basename(train_path)
    for ext in (".bz2", ".gz", ".xz"):          # sklearn reads compressed files directly
        name = name[:-len(ext)] if name.endswith(ext) else name
    class_names = [f"class {c:g}" for c in classes]
    feature_names = None
    if name.startswith("covtype") and len(classes) == 7:
        # UCI Covertype: forest cover type of 30x30 m cells, Roosevelt National Forest (Colorado)
        class_names = ["Spruce/Fir", "Lodgepole Pine", "Ponderosa Pine", "Cottonwood/Willow",
                       "Aspen", "Douglas-fir", "Krummholz"]
        feature_names = (["Elevation", "Aspect", "Slope", "HDist_Hydrology", "VDist_Hydrology",
                          "HDist_Roadways", "Hillshade_9am", "Hillshade_Noon", "Hillshade_3pm",
                          "HDist_FirePoints"] + [f"Wilderness_{i}" for i in range(1, 5)]
                         + [f"Soil_{i}" for i in range(1, 41)])[:n_features]
    return Dataset(name, X_tr, y_tr, X_te, y_te, class_names, feature_names=feature_names)


# --------------------------------------------------------------------------
# Helpers
# --------------------------------------------------------------------------
def stratified_subset(X: np.ndarray, y: np.ndarray, n: int | None, seed: int = 0):
    """Random subset of n samples keeping the class proportions."""
    if n is None or n >= len(y):
        return X, y
    from sklearn.model_selection import train_test_split
    Xs, _, ys, _ = train_test_split(X, y, train_size=n, stratify=y, random_state=seed)
    return Xs, ys


def select_classes(ds: Dataset, classes: str | None) -> Dataset:
    """
    Keep only some classes, e.g. classes="cat,dog" -> a 2-class problem.
    Names (as in ds.class_names) or numeric labels are accepted.
    Labels are re-numbered 0..K'-1 in the order given, so "cat,dog" gives cat=0, dog=1.
    """
    if not classes:
        return ds
    wanted = []
    for tok in [t.strip() for t in classes.split(",") if t.strip()]:
        if tok in ds.class_names:
            wanted.append(ds.class_names.index(tok))
        elif tok.isdigit() and int(tok) < len(ds.class_names):
            wanted.append(int(tok))
        else:
            raise SystemExit(f"Unknown class '{tok}'. Available: {', '.join(ds.class_names)}")
    lut = -np.ones(len(ds.class_names), dtype=np.int64)
    lut[wanted] = np.arange(len(wanted))
    mtr, mte = np.isin(ds.y_train, wanted), np.isin(ds.y_test, wanted)
    names = [ds.class_names[c] for c in wanted]
    return Dataset(f"{ds.name}_{'-'.join(names)}",
                   ds.X_train[mtr], lut[ds.y_train[mtr]], ds.X_test[mte], lut[ds.y_test[mte]],
                   names, ds.image_shape, ds.layout, ds.feature_names)


def add_data_args(p):
    """Command-line options shared by main.py and explore_data.py."""
    p.add_argument("--dataset", default="cifar10", choices=["cifar10", "svhn", "libsvm"])
    p.add_argument("--data-dir", default="data")
    p.add_argument("--cifar-dir", default=None,
                   help="folder with data_batch_1.bin ... test_batch.bin (binary CIFAR-10). "
                        "If omitted, the project folder, --data-dir and the current folder are searched")
    p.add_argument("--train-file", help="LIBSVM-format training file (--dataset libsvm)")
    p.add_argument("--test-file", help="LIBSVM-format test file; if absent a 70/30 split is made")
    p.add_argument("--svhn-extra", action="store_true", help="add the 531k 'extra' SVHN images")
    p.add_argument("--classes", default=None,
                   help="use only these classes, e.g. --classes cat,dog  (names or label numbers)")
    p.add_argument("--seed", type=int, default=0)


def load_dataset(args) -> Dataset:
    if args.dataset == "cifar10":
        ds = load_cifar10(args.data_dir, getattr(args, "cifar_dir", None))
    elif args.dataset == "svhn":
        ds = load_svhn(args.data_dir, use_extra=args.svhn_extra)
    elif args.dataset == "libsvm":
        if not args.train_file:
            raise SystemExit("--train-file is required for --dataset libsvm")
        ds = load_libsvm_format(args.train_file, args.test_file, seed=args.seed)
    else:
        raise SystemExit(f"Unknown dataset {args.dataset}")
    return select_classes(ds, getattr(args, "classes", None))
