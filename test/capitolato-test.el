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
    ("(claim l (Π ((s Scorta) (n Nome)) (¬ (≡ (quanto s n) 0))))"
     . "cases cannot say that this is false")
    ("(claim l (Π ((quanto Nat)) (≡ quanto quanto)))"
     . "`quanto' is claimed already")
    ("(capita l (Π ((s Scorta) (n Nome)) (≡ (quanto s n) 1)))"
     . "there is no law `l'")
    ("(claim l (Π ((s Scorta) (n Nome)) (≡ (quanto s n) (quanto s n))))
(capita l (Π ((s Scorta) (m Nome)) (≡ (quanto s m) 1)))"
     . "`m' is not bound so by the law `l'")
    ("(claim f (→ (→ Nat Nat) Nat))"
     . "an operation takes and gives types with a name")
    ("(define x 1)"
     . "it is (claim NAME TYPE) or (capita LAW (Π ...))"))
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
                  (capitolato-read "(claim N Type) (claim q (→ N Nat)) (claim l (Π ((n N) (m N)) (→ (¬ (≡ n m)) (≡ (q n) (+ (q m) 1)))))
(capita l (Π ((n N)) (≡ (q n) 2)))" "prova"))
                 (concat "{\"capitolato\":1,\"specifica\":\"prova\",\"tipi\":[\"N\"],"
                         "\"operazioni\":[{\"op\":\"q\",\"prende\":[\"N\"],\"dà\":\"Nat\"}],"
                         "\"leggi\":[{\"legge\":\"l\",\"per-ogni\":[[\"n\",\"N\"],[\"m\",\"N\"]],"
                         "\"se\":[{\"diversi\":[{\"nome\":\"n\"},{\"nome\":\"m\"}]}],"
                         "\"uguali\":[{\"op\":\"q\",\"di\":[{\"nome\":\"n\"}]},"
                         "{\"op\":\"+\",\"di\":[{\"op\":\"q\",\"di\":[{\"nome\":\"m\"}]},{\"valore\":1}]}],"
                         "\"deve-capitare\":[{\"uguali\":[{\"op\":\"q\",\"di\":[{\"nome\":\"n\"}]},"
                         "{\"valore\":2}]}]}]}"))))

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
