# SMCI – SVM (Μέρος Α) και KPCA + LDA (Μέρος Β)

Υποχρεωτική εργασία, Υπολογιστική Νοημοσύνη – Στατιστική Μάθηση (ΑΠΘ).
Σύνολα δεδομένων: **CIFAR-10** (μεγάλο) και **covtype, 7.000 δείγματα** (μικρό, 4.900 εκπαίδευση / 2.100 έλεγχος).

## Περιεχόμενα

| Φάκελος | Τι περιέχει |
| --- | --- |
| `code/` | Όλος ο κώδικας Python (Μέρος Α και Β). Τα δεδομένα δεν περιλαμβάνονται (βλ. παρακάτω). |
| `code/runs/` | Βοηθητικά .bat του PC |
| `report/partA/` | Έκθεση Μέρους Α: **`MerosA.md`** (κείμενο σε Markdown, από το `SVM_ekthesi_MerosA.docx` του PC, με τις εικόνες στο `media/`), το ίδιο το .docx, η αρχική πηγή `report_gr.md` (παλαιότερη, πριν από τις διορθώσεις στο Word), `build.js`, σχήματα |
| `report/partB/` | Έκθεση Μέρους Β: **`MerosB.md`** (κείμενο σε Markdown, διαβάζεται απευθείας στο GitHub), `SVM_ekthesi_MerosB_v11.docx` (τελευταία έκδοση), πηγή για το Word `report_gr_B.md` (με τις ειδικές σημάνσεις του `build_B.js`), `build_B.js`, σχήματα (`figs/`), εξισώσεις (`img/`), δεδομένα σχημάτων (`eigs.json`, `lda_tables.json`) |
| `results_summary/` | Όλα τα μικρά αρχεία αποτελεσμάτων από το PC (`*.md`, `*.csv`, `*.json`). Τα μεγάλα (`kpca.npz`, `*.model`, εικόνες) δεν περιλαμβάνονται. |
| `results_summary/eigenvalues_full/` | Όλες οι ιδιοτιμές της KPCA (RBF 30γ₀ covtype, RBF 1γ₀ CIFAR-10), από `eig_full.py` |

## Δημιουργία της έκθεσης Β (.docx)

```bash
cd report/partB
npm install docx          # μία φορά
node build_B.js report_gr_B.md SVM_ekthesi_MerosB.docx
```

Ο πίνακας περιεχομένων ενημερώνεται στο Word: δεξί κλικ → Update Field.

## Βήματα του Μέρους Β (από τη γραμμή εντολών, περιβάλλον conda "svm" με libsvm)

```text
:: Βήμα 1: KPCA
python kpca_step.py --dataset cifar10 --n-final 10000 --kernel rbf --gamma-mult 1 --m 2000
:: Βήμα 2α: m και ε (LDA + NCC, 5-fold CV)
python lda_step.py --kpca results\cifar10\kpca\rbf_g1 --m 10,30,100,300,1000,2000 --reg 1e-5,1e-3,1e-1 --clf ncc
:: Βήμα 2β: ταξινομητές του Μέρους Α μετά την LDA
python lda_step.py --kpca results\cifar10\kpca\rbf_g1 --m 2000 --reg 0.1 --clf ncc,1nn,7nn,15nn,svm-linear,svm-rbf --tag classifiers
:: Τρόπος 2: KPCA από 10.000 εικόνες, LDA σε όλες τις 50.000
python kpca_step.py --dataset cifar10 --n-final 50000 --n-fit 10000 --kernel rbf --gamma-mult 1 --m 2000
:: Όλες οι ιδιοτιμές μιας εκτέλεσης
python eig_full.py --kpca results\cifar10\kpca\rbf_g1
```

## Δεδομένα (δεν περιλαμβάνονται)

- CIFAR-10, Python version: `data/cifar-10-batches-py/` (https://www.cs.toronto.edu/~kriz/cifar.html)
- covtype (LIBSVM, scale01): `data/covtype.scale01.bz2` (https://www.csie.ntu.edu.tw/~cjlin/libsvmtools/datasets/)

## Κατάσταση (23/12/2026)

- Μέρος Α: ολοκληρωμένο (Word, ελληνικά).
- Μέρος Β: έκθεση v11. Τελευταίες αλλαγές: ενότητα 3.1 (ιδιοτιμές RBF σε αύξουσα σειρά με τις πραγματικές τιμές, και διαφορές διαδοχικών ιδιοτιμών), ενότητες 6–7 ενωμένες (τρόπος 1: όλα σε 10.000, τρόπος 2: KPCA από 10.000 και εκπαίδευση σε 50.000).
- Κανόνες γραφής: χωρίς άνω τελεία, χωρίς «επίπεδο τύχης», χωρίς «επιλογέας», «λάθη κατηγοριοποίησης» αντί για «συγχύσεις», «ποσοστιαίες μονάδες στο test accuracy».
- Προαιρετικό, δεν έχει εκτελεστεί: LDA (βήμα 2) για CIFAR-10 RBF 3γ₀.
