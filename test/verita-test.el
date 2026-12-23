;;; verita-test.el --- That the test of a law can pass if and only if the law is true  -*- lexical-binding: t; -*-

;;; Commentary:
;; A law is taken apart: some names are drawn, some are given, and what is left is compared.  Here
;; that is held against what the law says.  In a world of two values everything can be counted:
;; whether a law is true, and whether there is something to give with which each of its parts holds
;; of every case.  They have to be the same, for laws made at random, in worlds made at random.
;;
;; It is about what the reader gives.  That the translators say the same is for tools/prova.sh.

;;; Code:

(require 'ert)
(require 'seq)
(require 'capitolato)

(defconst verita-test-claims
  "(claim Nome Type) (claim p (→ Nome Bool)) (claim q (→ Nome Nome Bool))"
  "What the laws made here are about.")

;;;; Laws, at random

(defun verita-test-comparison (scope)
  "A comparison of names in SCOPE, or ⊤ or ⊥ if there are none."
  (if (null scope) (seq-random-elt '(⊤ ⊥))
    (let ((one (seq-random-elt scope)) (other (seq-random-elt scope)))
      (seq-random-elt `((≡ (p ,one) true) (≡ (q ,one ,other) true) (≡ ,one ,other))))))

(defun verita-test-law (depth scope place)
  "A law with at most DEPTH words one inside the other, that can name SCOPE.
PLACE, a text, is where it is, so that no two names are the same."
  (let ((inside (lambda (scope which) (verita-test-law (1- depth) scope (concat place which))))
        (name (intern (concat "n" place))))
    (if (or (= depth 0) (and scope (= (random 8) 0))) (verita-test-comparison scope)
      (pcase (random 8)
        ((or 0 1) `(Π ((,name Nome)) ,(funcall inside (cons name scope) "a")))
        ((or 2 3) `(Σ Nome (λ (,name) ,(funcall inside (cons name scope) "a"))))
        (4 `(→ ,(funcall inside scope "a") ,(funcall inside scope "b")))
        (5 `(¬ ,(funcall inside scope "a")))
        (6 `(× ,(funcall inside scope "a") ,(funcall inside scope "b")))
        (_ `(Either ,(funcall inside scope "a") ,(funcall inside scope "b")))))))

;;;; What is true

;; A world is (P Q): the values, 0 or 1, of which p is true, and the pairs of which q is.

(defun verita-test-world ()
  "A world, at random."
  (let ((some (lambda (all) (seq-filter (lambda (_) (= (random 2) 0)) all))))
    (list (funcall some '(0 1)) (funcall some '((0 0) (0 1) (1 0) (1 1))))))

(defun verita-test-true-p (world env law)
  "Whether LAW is true in WORLD, where the names have the values in ENV."
  (let ((value (lambda (name) (alist-get name env)))
        (inside (lambda (env law) (verita-test-true-p world env law))))
    (pcase law
      ('⊤ t)
      ('⊥ nil)
      (`(≡ (p ,one) true) (and (member (funcall value one) (car world)) t))
      (`(≡ (q ,one ,other) true)
       (and (member (list (funcall value one) (funcall value other)) (cadr world)) t))
      (`(≡ ,one ,other) (equal (funcall value one) (funcall value other)))
      (`(Π ((,name ,_)) ,law) (seq-every-p (lambda (it) (funcall inside (cons (cons name it) env) law)) '(0 1)))
      (`(Σ ,_ (λ (,name) ,law)) (seq-some (lambda (it) (funcall inside (cons (cons name it) env) law)) '(0 1)))
      (`(→ ,if ,then) (or (not (funcall inside env if)) (funcall inside env then)))
      (`(¬ ,law) (not (funcall inside env law)))
      (`(× ,one ,other) (and (funcall inside env one) (funcall inside env other)))
      (`(Either ,one ,other) (or (funcall inside env one) (funcall inside env other))))))

;;;; What the test says

(defun verita-test-term (world env term)
  "The value of TERM, data, in WORLD, where the names have the values in ENV."
  (pcase term
    (`((nome . ,name)) (alist-get (intern name) env))
    (`((valore . ,value)) (eq value t))
    (`((op . ,op) (di . ,of))
     (let ((of (seq-map (lambda (it) (verita-test-term world env it)) of)))
       (and (if (equal op "p") (member (car of) (car world)) (member of (cadr world))) t)))))

(defun verita-test-holds-p (world env formula)
  "Whether FORMULA, data, holds in WORLD, where the names have the values in ENV."
  (let ((inside (lambda (it) (verita-test-holds-p world env it)))
        (same (lambda (sides)
                (equal (verita-test-term world env (seq-elt sides 0)) (verita-test-term world env (seq-elt sides 1))))))
    (pcase formula
      (`((uguali . ,sides)) (funcall same sides))
      (`((diversi . ,sides)) (not (funcall same sides)))
      (`((non . ,it)) (not (funcall inside it)))
      (`((se . ,if) (allora . ,then)) (or (not (seq-every-p inside if)) (funcall inside then)))
      (`((e . ,both)) (seq-every-p inside both))
      (`((o . ,both)) (seq-some inside both))
      (`((vero . ,it)) (eq it t)))))

(defun verita-test-number (bits)
  "BITS, each 0 or 1, as a number."
  (seq-reduce (lambda (number bit) (+ (* 2 number) bit)) bits 0))

(defun verita-test-case-holds-p (world env tables law)
  "Whether LAW, data, holds of the case ENV in WORLD.
What is given is in TABLES: for each name, a number whose bits are what is
given for each value of the names from which it is."
  (let* ((conditions (append (alist-get 'se law) nil))
         (steps (append (seq-map (lambda (it) (list (alist-get 'dopo it) it)) (alist-get 'dati law))
                        (list (list (length conditions) nil))))
         (end (seq-filter (lambda (it) (memq (car it) '(uguali diversi non e o vero))) law)))
    ;; ENV is a number of conditions already tried, the names, and whether one did not hold.
    (pcase-let ((`(,_ ,env ,out)
                 (seq-reduce
                  (pcase-lambda (`(,tried ,env ,out) `(,after ,given))
                    (cond (out (list after env out))
                          ((seq-some (lambda (it) (not (verita-test-holds-p world env it)))
                                     (seq-subseq conditions tried after))
                           (list after env t))
                          ((null given) (list after env nil))
                          (t (let* ((name (intern (alist-get 'dato given)))
                                    (from (seq-map (lambda (it) (alist-get (intern it) env)) (alist-get 'da given)))
                                    (value (logand 1 (ash (alist-get name tables) (- (verita-test-number from))))))
                               (list after (cons (cons name value) env) nil)))))
                  steps
                  (list 0 env nil))))
      (or out (verita-test-holds-p world env end)))))

(defun verita-test-choices (names sizes)
  "Every alist that gives to each of NAMES a number under its size, in SIZES."
  (seq-reduce (pcase-lambda (all `(,name ,size))
                (seq-mapcat (lambda (it) (seq-map (lambda (n) (cons (cons name n) it)) (number-sequence 0 (1- size)))) all))
              (seq-mapn #'list names sizes)
              (list nil)))

(defun verita-test-given (laws)
  "What the project gives for LAWS, the parts of one: each (NAME BITS)."
  (seq-uniq (seq-mapcat (lambda (law)
                          (seq-map (lambda (it) (list (intern (alist-get 'dato it)) (ash 1 (length (alist-get 'da it)))))
                                   (alist-get 'dati law)))
                        laws)))

(defun verita-test-can-pass-p (world laws)
  "Whether there is something to give with which all LAWS hold of every case."
  (let ((given (verita-test-given laws)))
    (seq-some
     (lambda (tables)
       (seq-every-p
        (lambda (law)
          (let ((names (seq-map (lambda (it) (intern (seq-elt it 0))) (alist-get 'per-ogni law))))
            (seq-every-p (lambda (env) (verita-test-case-holds-p world env tables law))
                         (verita-test-choices names (seq-map (lambda (_) 2) names)))))
        laws))
     (verita-test-choices (seq-map #'car given) (seq-map (lambda (it) (ash 1 (cadr it))) given)))))

(ert-deftest verita-a-test-can-pass-if-and-only-if-the-law-is-true ()
  "What is drawn, what is given and what is compared say what the law says."
  (random "capitolato")
  (let* ((laws (seq-map (lambda (_) (verita-test-law (+ 2 (random 4)) nil "")) (number-sequence 1 400)))
         (text (string-join (cons verita-test-claims
                                  (seq-map-indexed (lambda (law index) (format "(claim l%d %S)" index law)) laws))
                            "\n"))
         (parts (seq-group-by (lambda (law) (alist-get 'legge law))
                              (alist-get 'leggi (capitolato-read text "a caso"))))
         ;; What is given can be too many things to try them all.
         (tried (seq-filter (pcase-lambda (`(,_ ,parts))
                              (<= (apply #'+ (seq-map #'cadr (verita-test-given parts))) 8))
                            (seq-map-indexed (lambda (law index) (list law (cdr (assoc (format "l%d" index) parts)))) laws)))
         (said (seq-map (pcase-lambda (`(,law ,parts))
                          (let* ((world (verita-test-world)) (true (verita-test-true-p world nil law)))
                            (ert-info ((format "%S, in %S" law world) :prefix "Of: ")
                              (should (eq (and true t) (and (verita-test-can-pass-p world parts) t))))
                            (and true t)))
                        tried)))
    ;; They are not all of one kind.
    (should (> (length tried) 350))
    (should (> (seq-count #'identity said) 100))
    (should (> (seq-count #'not said) 100))
    (should (> (seq-count (lambda (it) (verita-test-given (cadr it))) tried) 100))))

;;;; That the comparison can fail

;; A comparison that cannot fail says nothing.  So here the data are read wrongly on purpose, and
;; what the test says is no longer what is true.

(defun verita-test-seeing (parts see)
  "PARTS, those of a law, where what is given is from what SEE says.
SEE is given the names that one is from, and the cases of its part."
  (seq-map (lambda (part)
             (let ((cases (seq-map (lambda (it) (seq-elt it 0)) (alist-get 'per-ogni part))))
               (seq-map (pcase-lambda (`(,key . ,value))
                          (cons key
                                (if (eq key 'dati)
                                    (seq-map (lambda (given)
                                               (cons (cons 'da (funcall see (alist-get 'da given) cases))
                                                     given))
                                             value)
                                  value)))
                        part)))
           parts))

(ert-deftest verita-a-wrong-reading-is-seen ()
  "Read wrongly, a law is not what is true: the comparison sees it.
«There is one that goes with every other» and «every one has one that goes
with it» are two laws.  Where each goes only with itself, the first is false
and the second is true."
  (let* ((world '(nil ((0 0) (1 1))))
         (one-for-all '(Σ Nome (λ (one) (Π ((other Nome)) (≡ (q one other) true)))))
         (one-for-each '(Π ((other Nome)) (Σ Nome (λ (one) (≡ (q other one) true)))))
         (parts (lambda (law)
                  (alist-get 'leggi (capitolato-read (format "%s (claim l %S)" verita-test-claims law)
                                                     "letta male"))))
         (can-pass-p (lambda (law see)
                       (and (verita-test-can-pass-p world (verita-test-seeing (funcall parts law) see)) t))))
    ;; Read as it is, each is what it says.
    (should-not (verita-test-true-p world nil one-for-all))
    (should-not (funcall can-pass-p one-for-all (lambda (from _cases) from)))
    (should (verita-test-true-p world nil one-for-each))
    (should (funcall can-pass-p one-for-each (lambda (from _cases) from)))
    ;; Who gives sees also the case that is bound after it: a false law passes.
    (should (funcall can-pass-p one-for-all (lambda (from cases) (seq-uniq (append from cases nil)))))
    ;; Who gives sees nothing: a true law cannot pass.
    (should-not (funcall can-pass-p one-for-each (lambda (_from _cases) nil)))))

(provide 'verita-test)
;;; verita-test.el ends here
