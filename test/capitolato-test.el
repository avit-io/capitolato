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
    ("(claim f (→ (Maybe Nome) Nat))"
     . "an operation takes and gives types with a name, or lists of them")
    ("(claim length (→ Scorta Nat))"
     . "`length' is a word of Bottega")
    ("(claim metti (→ Scorta Nat))"
     . "`metti' is claimed already")
    ("(claim l (≡ 0 0)) (claim l (≡ 1 1))"
     . "`l' is claimed already")
    ("(claim nil Scorta)"
     . "`nil' is a word of Bottega")
    ("(claim l (Π ((n Nome) (altri (List Nome))) (≡ (:: altri n) altri)))"
     . "expected (List (List Nome)), found Nome")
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
    ;; What the project gives has the name of the law and its own: there cannot be two.
    ("(claim l (Either (Σ Nome (λ (n) (≡ n n))) (Σ Nome (λ (n) (≡ n n)))))"
     . "in a law a name has one origin")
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
  (seq-remove (lambda (it) (memq (car it) '(legge parte per-ogni se dati)))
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
            ("(¬ (¬ (≡ 0 0)))" ,capitolato-test-zero)
            ("(→ (≡ 0 0) (→ (≡ 0 0) ⊥))" ((vero . :false)))
            ("(Σ Nome (λ (n) (≡ 0 0)))" ,capitolato-test-zero)
            ("(Either (≡ 0 0) (¬ (→ (≡ 0 0) (≡ 0 0))))"
             ((o . [,capitolato-test-zero
                    ((non . ((se . [,capitolato-test-zero]) (allora . ,capitolato-test-zero))))])))
            ("(¬ (× (≡ 0 0) (≡ 0 0)))" ((non . ((e . [,capitolato-test-zero ,capitolato-test-zero]))))))))

(defun capitolato-test-who (text)
  "Of the law TEXT, each thing to try: (DRAWN GIVEN).
DRAWN are the names of its cases, and GIVEN what the project gives: each
\(NAME FROM AFTER AGAINST)."
  (seq-map (lambda (law)
             (list (seq-map (lambda (it) (seq-elt it 0)) (alist-get 'per-ogni law))
                   (seq-map (lambda (it)
                              (list (alist-get 'dato it) (append (alist-get 'da it) nil)
                                    (alist-get 'dopo it) (eq (alist-get 'smentisce it) t)))
                            (alist-get 'dati law))))
           (capitolato-test-laws text)))

(ert-deftest capitolato-says-who-chooses-a-name ()
  "`For every one' that is promised is drawn, and `there is one' is given.
Of what is supposed it is the other way round."
  (seq-do (pcase-lambda (`(,text ,who))
            (ert-info (text :prefix "Of: ")
              (should (equal (capitolato-test-who text) who))))
          '(("(claim l (Π ((s Scorta)) (Σ Nome (λ (n) (≡ (quanto s n) 1)))))"
             ((("s") (("n" ("s") 0 nil)))))
            ;; Only for the cases of which the law speaks: after the condition.
            ("(claim l (Π ((s Scorta) (m Nome)) (→ (≡ (quanto s m) 1) (Σ Nome (λ (n) (≡ (quanto s n) 1))))))"
             ((("s" "m") (("n" ("s" "m") 1 nil)))))
            ;; What is supposed of every one: the project gives one of which it is not true.
            ("(claim l (Π ((s Scorta)) (→ (Π ((n Nome)) (≡ (quanto s n) 0)) (≡ s s))))"
             ((("s") (("n" ("s") 0 t)))))
            ("(claim l (Π ((s Scorta)) (¬ (Π ((n Nome)) (≡ (quanto s n) 0)))))"
             ((("s") (("n" ("s") 0 t)))))
            ;; It cannot see what comes after it.
            ("(claim l (Σ Scorta (λ (s) (Π ((n Nome)) (≡ (quanto s n) 0)))))"
             ((("n") (("s" nil 0 nil)))))
            ;; Nor what is beside it, or is never named.
            ("(claim l (Π ((s Scorta) (m Nome)) (Either (Π ((n Nome)) (≡ (quanto s n) 0)) (Σ Nome (λ (o) (≡ (quanto s o) 1))))))"
             ((("s" "m" "n") (("o" ("s") 0 nil)))))
            ;; One that is given can need another; and in each part there is what it needs.
            ("(claim l (Σ Scorta (λ (s) (Σ Nome (λ (n) (× (≡ (quanto s n) 1) (≡ s s)))))))"
             ((nil (("s" nil 0 nil) ("n" ("s") 0 nil))) (nil (("s" nil 0 nil))))))))

(ert-deftest capitolato-tries-the-parts-of-a-law-one-by-one ()
  "Of an `and', each part has its cases and its conditions, that are counted."
  (let ((laws (capitolato-test-laws
               "(claim l (Π ((s Scorta) (n Nome)) (× (≡ s s) (→ (≡ (quanto s n) 1) (× (≡ 0 0) (≡ n n))))))")))
    (should (equal (seq-map (lambda (law) (alist-get 'parte law)) laws) '(1 2 3)))
    (should (equal (seq-map (lambda (law) (length (alist-get 'se law))) laws) '(0 1 1)))))

(ert-deftest capitolato-says-a-law-in-one-way ()
  "A law said in two ways is one law: it is drawn, and counted, in the same way."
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

(ert-deftest capitolato-reads-lists ()
  "A list is a type wherever there is one, and what is written of it is one list."
  (let ((said (lambda (law)
                (alist-get 'uguali (seq-elt (capitolato-test-laws (concat "(claim elenco (→ Scorta (List Nome))) " law)) 0))))
        (named (lambda (name) `((nome . ,name)))))
    (seq-do (pcase-lambda (`(,text ,data))
              (ert-info (text :prefix "Of: ")
                (should (equal (seq-elt (funcall said (format "(claim l (Π ((s Scorta) (n Nome) (m Nome) (altri (List Nome))) (≡ (elenco s) %s)))" text)) 1)
                               data))))
            `(("nil" ((lista . [])))
              ("(list n m)" ((lista . [,(funcall named "n") ,(funcall named "m")])))
              ("(:: n (:: m nil))" ((lista . [,(funcall named "n") ,(funcall named "m")])))
              ("(:: n altri)" ((op . "++") (di . [((lista . [,(funcall named "n")])) ,(funcall named "altri")])))
              ("(++ altri (list n))" ((op . "++") (di . [,(funcall named "altri") ((lista . [,(funcall named "n")]))])))))
    (let ((law (seq-elt (capitolato-test-laws
                         "(claim l (Π ((q (List (List Nat)))) (Σ (List Nome) (λ (p) (≡ (length p) (length q))))))")
                        0)))
      (should (equal (alist-get 'per-ogni law) [["q" ((lista . ((lista . "Nat"))))]]))
      (should (equal (alist-get 'tipo (seq-elt (alist-get 'dati law) 0)) '((lista . "Nome")))))))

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
              "(claim l (Π ((s Scorta)) (× (≡ s s) (≡ s s))))"
              "(claim elenco (→ Scorta (List Nome)))"
              "(claim l (Π ((p (List Nome))) (≡ 0 0)))"
              "(claim l (≡ 0 0))"))))

(defconst capitolato-test-design
  "* Le parole
Un nome, =(claim no Type)=, fuori da un blocco non conta.
#+begin_src capitolato
(claim N Type)
(claim q (→ N Nat))
#+end_src
** =uno=
Un'altra, che non c'entra.

Una frase con =•= e *forza*,
su due righe.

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
    (should (equal (seq-map (lambda (law) (seq-map (lambda (key) (alist-get key law)) '(sezione legge frase)))
                            (alist-get 'leggi data))
                   '(("uno" "l" "Una frase con • e forza, su due righe.")))))
  (should (string-prefix-p
           "design.org:14:32: l: unknown name: m"
           (condition-case problem
               (capitolato-read (string-replace "(q n))))" "(q m))))" capitolato-test-design) "design.org")
             (bottega-error (nth 1 problem))))))

(ert-deftest capitolato-two-sections-have-a-law-of-one-name ()
  "In a design a law is of its section: two can have one with the same name, and both are checked."
  (let ((design (concat capitolato-test-design
                        "** =due=\n#+begin_src capitolato\n(claim l (Π ((n N)) (≡ (q n) 0)))\n#+end_src\n")))
    (should (equal (seq-map (lambda (law) (list (alist-get 'sezione law) (alist-get 'legge law)))
                            (alist-get 'leggi (capitolato-read design "design.org")))
                   '(("uno" "l") ("due" "l"))))
    (should (string-search "unknown name: m"
                           (condition-case problem
                               (capitolato-read (string-replace "(q n) 0" "(q m) 0" design) "design.org")
                             (bottega-error (nth 1 problem)))))))

;;; capitolato-test.el ends here
