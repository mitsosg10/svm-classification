# SMCI – SVM (Μέρος Α) και KPCA + LDA (Μέρος Β)

Υποχρεωτική εργασία στο μάθημα «Υπολογιστική Νοημοσύνη – Στατιστική Μάθηση» (ΑΠΘ).
Σύνολα δεδομένων: **CIFAR-10** (μεγάλο) και **covtype, 7.000 δείγματα** (μικρό: 4.900 για εκπαίδευση, 2.100 για έλεγχο, seed 0).

Οι παρακάτω εντολές είναι **ακριβώς** αυτές που εκτελέστηκαν για τις δύο εκθέσεις. Οι εντολές του Μέρους Α είναι αντιγραμμένες από τη γραμμή `Command:` του `log.txt` κάθε εκτέλεσης. Οι εντολές του Μέρους Β προκύπτουν από τα `kpca.json` και `lda_*.md` κάθε εκτέλεσης.

## Περιεχόμενα

| Φάκελος | Τι περιέχει |
| --- | --- |
| `code/` | Όλος ο κώδικας Python (Μέρος Α και Β) και το `requirements.txt` |
| `code/runs/` | Τα αρχεία `.bat` με τα οποία εκτελέστηκαν οι εντολές στο PC |
| `report/partA/` | Έκθεση Μέρους Α: `MerosA.md` (διαβάζεται στο GitHub), `SVM_ekthesi_MerosA.docx`, σχήματα |
| `report/partB/` | Έκθεση Μέρους Β: `MerosB.md` (διαβάζεται στο GitHub), `SVM_ekthesi_MerosB_v19.docx` (τελευταία έκδοση), πηγή `report_gr_B.md`, `build_B.js`, `to_github_md.py`, σχήματα (`figs/`), εξισώσεις (`img/`) |
| `results_summary/` | Τα μικρά αρχεία αποτελεσμάτων κάθε εκτέλεσης (`*.md`, `*.csv`, `*.json`). Τα μεγάλα (`kpca.npz`, `*.model`, εικόνες) δεν περιλαμβάνονται. |
| `results_summary/laplacian/` | Οι ιδιοτιμές της Laplacian του πυρήνα RBF (ενότητα 3.1 του Μέρους Β) |

## 1. Εγκατάσταση (μία φορά)

Όλα εκτελέστηκαν σε Windows, στο Anaconda Prompt, σε περιβάλλον conda με όνομα `svm`.

```bat
conda create -n svm python=3.11 -y
conda activate svm
cd <φάκελος του repo>\code
pip install -r requirements.txt
python -c "import libsvm.svmutil, numpy, scipy, sklearn, matplotlib, pandas; print('All packages OK')"
```

Σε κάθε νέο παράθυρο αρκούν τα `conda activate svm` και `cd <φάκελος του repo>\code`. **Όλες οι εντολές εκτελούνται από τον φάκελο `code\`.** Τα αποτελέσματα γράφονται στον φάκελο `code\results\`.

## 2. Δεδομένα (δεν περιλαμβάνονται στο repo)

| Σύνολο | Πού μπαίνει | Από πού |
| --- | --- | --- |
| CIFAR-10 (Python version) | `code\data\cifar-10-batches-py\` (αν λείπει, κατεβαίνει αυτόματα την πρώτη φορά) | https://www.cs.toronto.edu/~kriz/cifar.html |
| covtype, LIBSVM, scale01 | `code\data\covtype.scale01.bz2` (χωρίς αποσυμπίεση) | https://www.csie.ntu.edu.tw/~cjlin/libsvmtools/datasets/multiclass.html |

Το covtype δεν έχει σύνολο ελέγχου: ο κώδικας το χωρίζει στρωματοποιημένα 70% / 30% και μετά παίρνει τα υποσύνολα 4.900 / 2.100 με seed 0.

## 3. Μέρος Α: SVM, k-NN, NCC (PCA 90%)

### 3.1 Έλεγχος και περιγραφή δεδομένων

```bat
python explore_data.py --tsne
python explore_data.py --classes cat,dog
python explore_data.py --dataset libsvm --train-file data\covtype.scale01.bz2
```

### 3.2 Κύρια αποτελέσματα CIFAR-10 (50.000 εικόνες, 5-fold CV)

```bat
python main.py --cv 5 --n-grid 10000 --n-final 50000 --knn 1,3,5,7,9,15,21,51 --jobs 4 --run-tag main_cv
python main.py --cv 5 --no-pca --kernels linear,rbf --n-grid 10000 --n-final 50000 --knn 1,3,5,7,9,15,21,51 --jobs 4 --cache-mb 2000 --no-2d --run-tag main_nopca_cv
```

Χρόνος: περίπου 42 λεπτά η πρώτη. Η δεύτερη (χωρίς PCA, 3.072 διαστάσεις) είναι πολύ πιο αργή. Έξοδος: `results\cifar10\main_cv\`, `results\cifar10\main_nopca_cv\`.

### 3.3 Κύρια αποτελέσματα covtype 7k (5-fold CV)

```bat
set CT=data\covtype.scale01.bz2
set SMALL=--n-final 4900 --n-grid 4900 --n-test 2100 --cv 5 --cv-knn-max 4900 --rbf-C 1,10,100,1000,10000 --rbf-gamma 1,3,10,30,100 --jobs 4
python main.py --dataset libsvm --train-file %CT% %SMALL% --knn 1,3,5,7,9,15,21,51 --run-tag small7k_cv
python main.py --dataset libsvm --train-file %CT% %SMALL% --knn 1,3,5,7,9,15,21,51 --no-pca --run-tag small7k_nopca_cv
python main.py --dataset libsvm --train-file %CT% %SMALL% --knn 1 --kernels linear,rbf --ovr linear,rbf --ovr-balanced --no-sv-viz --no-2d --run-tag small7k_ovo_vs_ovr
python select_experiment.py --dataset libsvm --train-file %CT% --from-run results\covtype.scale01\small7k_cv --n-final 4900 --n-test 2100 --run-tag small7k_select
```

Χρόνος: λίγα λεπτά η καθεμία. Έξοδος: `results\covtype.scale01\small7k_*\`.

### 3.4 Επιπλέον μελέτες του Μέρους Α

CIFAR-10, δύο κλάσεις (support vectors, ROC, ακραία παραδείγματα):

```bat
python main.py --classes cat,dog --sv-per-group 10 --knn 1,5,15 --cv 5 --run-tag catdog_v2
```

CIFAR-10, ποσοστό διασποράς της PCA, whitening, χωρίς PCA:

```bat
python main.py --n-final 10000 --n-grid 5000 --kernels linear,rbf --pca-var 0.80 --no-sv-viz --no-2d --run-tag pca80
python main.py --n-final 10000 --n-grid 5000 --kernels linear,rbf --pca-var 0.90 --no-sv-viz --no-2d --run-tag pca90
python main.py --n-final 10000 --n-grid 5000 --kernels linear,rbf --pca-var 0.95 --no-sv-viz --no-2d --run-tag pca95
python main.py --n-final 10000 --n-grid 5000 --kernels linear,rbf --pca-var 0.99 --no-sv-viz --no-2d --run-tag pca99
python main.py --n-final 10000 --n-grid 5000 --kernels linear,rbf --whiten --no-sv-viz --no-2d --run-tag pca90_whiten
```

covtype, όλα τα δεδομένα (με και χωρίς PCA, πολλές ώρες):

```bat
set CT=data\covtype.scale01.bz2
set ALL=--n-final 1000000 --cv 5 --n-grid 50000 --cv-knn-max 100000 --rbf-C 1,10,100,1000,10000 --rbf-gamma 1,3,10,30,100 --knn 1,3,5,7,9,15,21,51 --jobs 4 --cache-mb 4000 --no-2d
python main.py --dataset libsvm --train-file %CT% %ALL% --no-pca --run-tag full_all_raw
python main.py --dataset libsvm --train-file %CT% %ALL% --run-tag full_all_pca
```

Support vectors **ανά δυαδικό SVM** (διαβάζει τα αποθηκευμένα `svm_*.model`, χωρίς νέα εκπαίδευση):

```bat
python sv_per_svm.py
```

Συγκεντρωτικός πίνακας όλων των εκτελέσεων (`results\all_runs.md`):

```bat
python collect_results.py
```

## 4. Μέρος Β: KPCA + LDA

Η διαδικασία έχει δύο βήματα. Το **βήμα 1** (`kpca_step.py`) υπολογίζει την KPCA και αποθηκεύει τις προβολές στο `results\<σύνολο>\kpca\<πυρήνας>\kpca.npz`. Το **βήμα 2** (`lda_step.py`) διαβάζει αυτό το αρχείο, εφαρμόζει την LDA και τον ταξινομητή, και επιλέγει τις παραμέτρους με 5-fold CV:

* **βήμα 2α**: m (συνιστώσες KPCA που δίνονται στην LDA) και ε (κανονικοποίηση της LDA), με NCC,
* **βήμα 2β**: ταξινομητής του Μέρους Α, με τα m και ε του βήματος 2α.

Τιμές του m μεγαλύτερες από τις διαθέσιμες συνιστώσες αγνοούνται αυτόματα (π.χ. ο γραμμικός πυρήνας έχει μόνο 19 και 97 συνιστώσες).

### 4.1 Βήμα 1: KPCA για κάθε πυρήνα

covtype (4.900 δείγματα εκπαίδευσης, 2.100 ελέγχου):

```bat
set CT=data\covtype.scale01.bz2
python kpca_step.py --dataset libsvm --train-file %CT% --n-final 4900 --n-test 2100 --kernel linear --m 3000
python kpca_step.py --dataset libsvm --train-file %CT% --n-final 4900 --n-test 2100 --kernel rbf --gamma-mult 1 --m 3000
python kpca_step.py --dataset libsvm --train-file %CT% --n-final 4900 --n-test 2100 --kernel rbf --gamma-mult 3 --m 3000
python kpca_step.py --dataset libsvm --train-file %CT% --n-final 4900 --n-test 2100 --kernel rbf --gamma-mult 30 --m 3000
python kpca_step.py --dataset libsvm --train-file %CT% --n-final 4900 --n-test 2100 --kernel poly --degree 3 --m 3000
python kpca_step.py --dataset libsvm --train-file %CT% --n-final 4900 --n-test 2100 --kernel sigmoid --gamma-mult 0.1 --m 3000
```

CIFAR-10 (10.000 εικόνες εκπαίδευσης, όλες οι 10.000 ελέγχου):

```bat
python kpca_step.py --dataset cifar10 --n-final 10000 --kernel linear
python kpca_step.py --dataset cifar10 --n-final 10000 --kernel rbf --gamma-mult 1 --m 2000
python kpca_step.py --dataset cifar10 --n-final 10000 --kernel rbf --gamma-mult 3 --m 2000
python kpca_step.py --dataset cifar10 --n-final 10000 --kernel rbf --gamma-mult 30 --m 2000
python kpca_step.py --dataset cifar10 --n-final 10000 --kernel poly --degree 3 --m 2000
python kpca_step.py --dataset cifar10 --n-final 10000 --kernel sigmoid --gamma-mult 0.1 --m 2000
```

Χρόνος: 10–15 s ανά πυρήνα στο covtype, περίπου 1,5–2 λεπτά ανά πυρήνα στο CIFAR-10. Έξοδος: `results\covtype.scale01\kpca\linear\`, `...\rbf_g1\`, `...\rbf_g3\`, `...\rbf_g30\`, `...\poly_d3\`, `...\sigmoid_g0.1\` (και αντίστοιχα για το `cifar10`).

### 4.2 Βήμα 2α: m και ε (LDA + NCC)

covtype (οι πυρήνες που δεν απορρίφθηκαν στο βήμα 1):

```bat
for %K in (linear rbf_g1 rbf_g3 rbf_g30 poly_d3) do python lda_step.py --kpca results\covtype.scale01\kpca\%K --m 10,30,100,300,1000,3000 --reg 1e-5,1e-3,1e-1 --clf ncc
```

CIFAR-10:

```bat
for %K in (linear rbf_g1 poly_d3) do python lda_step.py --kpca results\cifar10\kpca\%K --m 10,30,100,300,1000,2000 --reg 1e-5,1e-3,1e-1 --clf ncc
```

Μέσα σε αρχείο `.bat` γράψτε `%%K` αντί για `%K`. Έξοδος σε κάθε φάκελο: `lda_cv.md` (πίνακας CV, επιλεγμένα m και ε, train/test accuracy), `lda_cv_cv.csv`, πίνακας σύγχυσης. Η cross-validation επέλεξε **RBF 30γ₀, m = 3.000, ε = 0,1** στο covtype και **RBF 1γ₀, m = 2.000, ε = 0,1** στο CIFAR-10.

### 4.3 Βήμα 2β: ταξινομητές μετά την LDA

```bat
python lda_step.py --kpca results\covtype.scale01\kpca\rbf_g30 --m 3000 --reg 0.1 --clf ncc,1nn,5nn,15nn,svm-linear,svm-rbf --svm-C 0.1,1,10 --svm-gamma 0.3,1,3 --tag classifiers
python lda_step.py --kpca results\cifar10\kpca\rbf_g1 --m 2000 --reg 0.1 --clf ncc,1nn,7nn,15nn,svm-linear,svm-rbf --svm-C 0.1,1,10 --svm-gamma 0.3,1,3 --tag classifiers
```

Έξοδος: `lda_classifiers.md`, `lda_cv_classifiers.csv`, `lda_result_classifiers.csv`, πίνακας σύγχυσης και παραδείγματα λαθών. Στο covtype η αρχική εκτέλεση έγινε χωρίς `--tag` και έγραψε πάνω στο `lda_cv.md` του βήματος 2α, γι' αυτό στο `results_summary` το αρχείο του βήματος 2α λέγεται `lda_cv_2a.md`. Με `--tag classifiers` τα δύο αρχεία μένουν χωριστά.

### 4.4 Τρόπος 2 της σύγκρισης: KPCA από 10.000 εικόνες, LDA και ταξινομητής σε 50.000

```bat
python kpca_step.py --dataset cifar10 --n-final 50000 --n-fit 10000 --kernel rbf --gamma-mult 1 --m 2000
python lda_step.py --kpca results\cifar10\kpca\rbf_g1_n50000_fit10000 --m 300,1000,2000 --reg 1e-3,1e-1 --clf ncc
python lda_step.py --kpca results\cifar10\kpca\rbf_g1_n50000_fit10000 --m 2000 --reg 1e-3 --clf ncc,5nn,svm-linear,svm-rbf --tag classifiers
```

Το `--n-fit 10000` σημαίνει ότι ο πίνακας πυρήνα και η ιδιοανάλυση χρησιμοποιούν μόνο 10.000 στρωματοποιημένα επιλεγμένες εικόνες. Και οι 50.000 εικόνες εκπαίδευσης (και οι 10.000 ελέγχου) προβάλλονται σε αυτές τις συνιστώσες. Το SVM του βήματος 2β χρησιμοποιεί τις προεπιλογές C = 1 και γ = γ₀. Χρόνος: περίπου 2 λεπτά η KPCA και η προβολή των 50.000 εικόνων. Το βήμα 2β είναι το πιο αργό, επειδή η 5-fold CV εκπαιδεύει SVM σε 40.000 δείγματα ανά fold.

Έλεγχος με KPCA από 20.000 εικόνες (περίπου 11 λεπτά η KPCA):

```bat
python kpca_step.py --dataset cifar10 --n-final 50000 --n-fit 20000 --kernel rbf --gamma-mult 1 --m 2000
python lda_step.py --kpca results\cifar10\kpca\rbf_g1_n50000_fit20000 --m 300,1000,2000 --reg 1e-3,1e-1 --clf ncc
```

### 4.5 SVM, k-NN και NCC του Μέρους Α στις ίδιες 10.000 εικόνες (τρόπος 1)

```bat
python main.py --dataset cifar10 --n-final 10000 --n-grid 10000 --cv 5 --cv-knn-max 10000 --jobs 4 --no-2d --run-tag svm_10k_cv
```

Χρόνος: περίπου 2,5 ώρες. Έξοδος: `results\cifar10\svm_10k_cv\`.

### 4.6 Eigengap: φάσμα της Laplacian του πυρήνα (ενότητα 3.1, Σχήμα 2)

Χρειάζεται μόνο το `kpca.json` του βήματος 1. Ο πυρήνας RBF υπολογίζεται με γ = γ₀ και στα δύο σύνολα:

```bat
python laplacian_spectrum.py --kpca results\covtype.scale01\kpca\rbf_g30 --gamma-mult 1
python laplacian_spectrum.py --kpca results\cifar10\kpca\rbf_g1
```

Έξοδος: `laplacian_eigs_g1.npy` / `laplacian_eigs.npy` (όλες οι ιδιοτιμές σε αύξουσα σειρά) και ένα `.md` με τις 30 μικρότερες και το μεγαλύτερο κενό. Χρόνος: περίπου 15 s (covtype) και 2 λεπτά (CIFAR-10).

Όλες οι ιδιοτιμές της KPCA μιας εκτέλεσης του βήματος 1 (το βήμα 1 αποθηκεύει μόνο τις m μεγαλύτερες):

```bat
python eig_full.py --kpca results\cifar10\kpca\rbf_g1
```

## 5. Δημιουργία της έκθεσης Β

```bash
cd report/partB
npm install docx                                        # μία φορά
node build_B.js report_gr_B.md SVM_ekthesi_MerosB.docx  # το .docx
python to_github_md.py report_gr_B.md MerosB.md         # η έκδοση για το GitHub
```

Ο πίνακας περιεχομένων ενημερώνεται στο Word: δεξί κλικ, Update Field.

## 6. Linux / macOS

Οι εντολές είναι ίδιες. Αλλάζουν μόνο τα εξής: `/` αντί για `\` στις διαδρομές, `export CT=data/covtype.scale01.bz2` και `$CT` αντί για `set CT=...` και `%CT%`, και `for K in linear rbf_g1; do python lda_step.py --kpca results/cifar10/kpca/$K ...; done` αντί για τον βρόχο `for %K in (...) do`.
