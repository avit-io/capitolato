;;; capitolato-test.el --- What a specification can say, and what it is told when it cannot  -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'seq)
(require 'capitolato)

(defconst capitolato-test-claims
  "(claim Scorta Type) (claim Nome Type)
(claim metti (→ Scorta Nome Nat Scorta))
(claim quanto (→ Scorta Nome Nat))
"
  "What the laws of these tests are about.")

(defun capitolato-test-says (text)
  "What is said of the specification TEXT after the claims: its data, or the error."
  (condition-case problem
      (capitolato-read (concat capitolato-test-claims text) "prova")
    (capitolato-error (nth 2 problem))
    (bottega-error (nth 1 problem))))

(defconst capitolato-test-wrong
  '(("(claim l (Π ((s Scorta) (n Nome)) (≡ (quanto s k) 0)))"
     . "unknown name: k")
    ("(claim l (Π ((s Scorta) (n Nome)) (≡ (quanto s n n) 0)))"
     . "too many arguments in (quanto s n n)")
    ("(claim l (Π ((s Scorta) (n Nome)) (≡ (quanto n s) 0)))"
     . "expected Scorta, found Nome")
    ("(claim l (Π ((s Scorta)) (≡ (quanto s) (quanto s))))"
     . "`quanto' is not given all it takes: cases cannot compare functions")
    ("(claim l (Π ((s Scorta) (n Nome)) (≡ (* (quanto s n) 0) 0)))"
     . "`*' is not claimed here, and not every language has it")
    ("(claim l (Π ((s Scorta)) Scorta))"
     . "cases cannot say that this is false")
    ("(claim l (Π ((quanto Nat)) (≡ quanto quanto)))"
     . "`quanto' is claimed already")
    ("(capita l (Π ((s Scorta) (n Nome)) (≡ (quanto s n) 1)))"
     . "it is (claim NAME TYPE)")
    ("(claim f (→ (→ Nat Nat) Nat))"
     . "an operation takes and gives types with a name")
    ("(define x 1)"
     . "it is (claim NAME TYPE)")
    ("(claim l (Π ((s Scorta) (s Scorta)) (≡ 0 0)))"
     . "`s' is bound already")
    ("(claim l (Π ((s Scorta) (n Nome)) (Σ Nome (λ (n) (≡ (quanto s n) 0)))))"
     . "`n' is bound already")
    ("(claim l (Π ((s Scorta)) (Σ Nome (λ (quanto) (≡ 0 0)))))"
     . "`quanto' is claimed already")
    ("(claim l (Π ((s Scorta)) (Σ Nome (λ (n) (≡ (quanto s n) true)))))"
     . "expected Nat, found Bool")
    ("(claim c-è (→ Nome Type)) (claim l (Π ((s Scorta)) (Σ Nome c-è)))"
     . "what there is, is (Σ TYPE (λ (NAME) ...))"))
  "Specifications with a mistake, and a part of what is said of it.")

(ert-deftest capitolato-says-what-is-wrong ()
  (seq-do (pcase-lambda (`(,text . ,said))
            (let ((answer (capitolato-test-says text)))
              (ert-info (text :prefix "Of: ")
                (should (stringp answer))
                (should (string-search said answer)))))
          capitolato-test-wrong))

(ert-deftest capitolato-says-where-it-is-wrong ()
  "The place is that of the specification, not of the module that Bottega is given."
  (should (string-prefix-p
           "prova:4:21: l: unknown name: m"
           (condition-case problem
               (capitolato-read "(claim Nome Type)\n\n(claim l\n  (Π ((n Nome)) (≡ n m)))" "prova")
             (bottega-error (nth 1 problem))))))

(ert-deftest capitolato-gives-a-law-as-data ()
  (should (equal (capitolato-json
                  (capitolato-read "(claim N Type) (claim q (→ N Nat)) (claim l (Π ((n N) (m N)) (→ (¬ (≡ n m)) (≡ (q n) (+ (q m) 1)))))" "prova"))
                 (concat "{\"capitolato\":1,\"specifica\":\"prova\",\"tipi\":[\"N\"],"
                         "\"operazioni\":[{\"op\":\"q\",\"prende\":[\"N\"],\"dà\":\"Nat\"}],"
                         "\"leggi\":[{\"legge\":\"l\",\"per-ogni\":[[\"n\",\"N\"],[\"m\",\"N\"]],"
                         "\"se\":[{\"diversi\":[{\"nome\":\"n\"},{\"nome\":\"m\"}]}],"
                         "\"uguali\":[{\"op\":\"q\",\"di\":[{\"nome\":\"n\"}]},"
                         "{\"op\":\"+\",\"di\":[{\"op\":\"q\",\"di\":[{\"nome\":\"m\"}]},{\"valore\":1}]}]}]}"))))

(defun capitolato-test-laws (text)
  "The laws of the specification TEXT after the claims, as data."
  (alist-get 'leggi (capitolato-test-says text)))

(defun capitolato-test-end (text)
  "What the law TEXT says at its end, after its cases and its conditions, as data."
  (seq-remove (lambda (it) (memq (car it) '(legge per-ogni se)))
              (seq-elt (capitolato-test-laws text) 0)))

(defconst capitolato-test-zero '((uguali . [((valore . 0)) ((valore . 0))]))
  "That zero is zero, as data.")

(ert-deftest capitolato-reads-every-word ()
  "A law is said with Π, Σ, →, ¬, ×, Either and ≡, one inside the other as one wants."
  (seq-do (pcase-lambda (`(,text ,data))
            (ert-info (text :prefix "Of: ")
              (should (equal (capitolato-test-end (format "(claim l %s)" text)) data))))
          `(("(≡ 0 0)" ,capitolato-test-zero)
            ("(¬ (≡ 0 1))" ((diversi . [((valore . 0)) ((valore . 1))])))
            ("(Σ Nome (λ (n) (≡ 0 0)))" ((esiste . [["n" "Nome"]]) (vale . ,capitolato-test-zero)))
            ("(Σ Nome (λ (n) (Π ((s Scorta)) (≡ 0 0))))"
             ((esiste . [["n" "Nome"]])
              (vale . ((per-ogni . [["s" "Scorta"]]) (vale . ,capitolato-test-zero)))))
            ("(× (≡ 0 0) (≡ 0 0))" ((e . [,capitolato-test-zero ,capitolato-test-zero])))
            ("(Either (≡ 0 0) (¬ (→ (≡ 0 0) (≡ 0 0))))"
             ((o . [,capitolato-test-zero
                    ((non . ((se . [,capitolato-test-zero]) (allora . ,capitolato-test-zero))))])))
            ("(¬ (Π ((s Scorta)) (≡ 0 0)))"
             ((non . ((per-ogni . [["s" "Scorta"]]) (vale . ,capitolato-test-zero))))))))

(ert-deftest capitolato-takes-apart-the-beginning-of-a-law ()
  "What a law says of every case, and under which conditions, however it says it.
So the cases are drawn one by one, and a law said in two ways is one law."
  (seq-do (pcase-lambda (`(,one ,other))
            (ert-info (one :prefix "Of: ")
              (should (equal (capitolato-test-laws one) (capitolato-test-laws other)))))
          ;; If there is one, in a condition, it is a case.
          '(("(claim l (Π ((s Scorta)) (→ (Σ Nome (λ (n) (≡ (quanto s n) 1))) (≡ s s))))"
             "(claim l (Π ((s Scorta) (n Nome)) (→ (≡ (quanto s n) 1) (≡ s s))))")
            ;; That there is none is said of every case.
            ("(claim l (Π ((s Scorta)) (¬ (Σ Nome (λ (n) (≡ (quanto s n) 1))))))"
             "(claim l (Π ((s Scorta) (n Nome)) (¬ (≡ (quanto s n) 1))))")
            ("(claim l (¬ (Σ Scorta (λ (s) (Σ Nome (λ (n) (¬ (≡ (quanto s n) 1))))))))"
             "(claim l (Π ((s Scorta) (n Nome)) (≡ (quanto s n) 1)))")
            ;; Two conditions are one that is both; a Π after a condition is a Π before it.
            ("(claim l (Π ((s Scorta) (n Nome)) (→ (× (≡ s s) (≡ n n)) (≡ 0 0))))"
             "(claim l (Π ((s Scorta) (n Nome)) (→ (≡ s s) (≡ n n) (≡ 0 0))))")
            ("(claim l (Π ((s Scorta)) (→ (≡ s s) (Π ((n Nome)) (→ (≡ n n) (≡ 0 0))))))"
             "(claim l (Π ((s Scorta) (n Nome)) (→ (≡ s s) (≡ n n) (≡ 0 0))))"))))

(ert-deftest capitolato-keeps-what-comes-after-something-that-there-is ()
  "After a Σ, a Π is not of every case of the law: what there is, is the same for all."
  (let ((law (seq-elt (capitolato-test-laws
                       "(claim l (Π ((s Scorta)) (Σ Nome (λ (n) (Π ((q Nat)) (≡ (quanto (metti s n q) n) q))))))")
                      0)))
    (should (equal (alist-get 'per-ogni law) [["s" "Scorta"]]))
    (should (equal (alist-get 'esiste law) [["n" "Nome"]]))
    (should (equal (alist-get 'per-ogni (alist-get 'vale law)) [["q" "Nat"]]))))

(ert-deftest capitolato-gives-the-first-version-that-can-say-the-laws ()
  "Who reads only the laws said as they were at first, reads what it always read."
  (let ((version (lambda (text) (alist-get 'capitolato (capitolato-test-says text)))))
    (should (equal (funcall version "(claim l (Π ((s Scorta) (n Nome)) (→ (¬ (≡ s s)) (≡ (quanto s n) 0))))") 1))
    (seq-do (lambda (text)
              (ert-info (text :prefix "Of: ")
                (should (equal (funcall version text) 2))))
            '("(claim l (Π ((s Scorta)) (Σ Nome (λ (n) (≡ (quanto s n) 0)))))"
              "(claim l (Π ((s Scorta) (n Nome)) (¬ (≡ (quanto s n) 0))))"
              "(claim l (Π ((s Scorta)) (→ (Π ((n Nome)) (≡ (quanto s n) 0)) (≡ s s))))"
              "(claim l (≡ 0 0))"))))

(defconst capitolato-test-design
  "* Le parole
Un nome, =(claim no Type)=, fuori da un blocco non conta.
#+begin_src capitolato
(claim N Type)
(claim q (→ N Nat))
#+end_src
** =uno=
Una frase.
#+BEGIN_SRC capitolato
(claim l (Π ((n N)) (≡ (q n) (q n))))
#+END_SRC
#+begin_src elisp
(claim nemmeno questo)
#+end_src
"
  "A design with a specification in it.")

(ert-deftest capitolato-reads-a-design-in-org ()
  "Only the blocks of capitolato, each law with its heading, and an error at its line."
  (let ((data (capitolato-read capitolato-test-design "design.org")))
    (should (equal (alist-get 'tipi data) ["N"]))
    (should (equal (seq-map (lambda (law) (list (alist-get 'sezione law) (alist-get 'legge law)))
                            (alist-get 'leggi data))
                   '(("uno" "l")))))
  (should (string-prefix-p
           "design.org:10:32: l: unknown name: m"
           (condition-case problem
               (capitolato-read (string-replace "(q n))))" "(q m))))" capitolato-test-design) "design.org")
             (bottega-error (nth 1 problem))))))

;;; capitolato-test.el ends here
