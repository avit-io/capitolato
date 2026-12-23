;;; capitolato-elisp.el --- The laws of a specification, for Sinopia  -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "30.1"))

;;; Commentary:
;; It writes, from the data of a specification on the standard input, a file of Emacs Lisp:
;;
;;   capitolato scorta.capitolato | emacs --batch -Q -l capitolato-elisp.el \
;;     -f capitolato-elisp-main scorta-leggi > scorta-leggi.el
;;
;; What it writes is a function, that takes what the project gives, a keyword for each thing, and
;; gives the laws as values of `sinopia-law'; and one that makes tests of ERT of them.  Values do
;; not change, as in the good parts of Sinopia, so a law is written as it reads.
;;
;; What a law says that there is, the project gives, from what the law has already.  Nobody looks
;; for it: the test asks for it, and tries it.

;;; Code:

(require 'json)
(require 'seq)

(defconst capitolato-elisp-enough 20
  "How often the conditions of a law have to hold: once in so many cases.
So a law is not green because nothing was tried.")

(defun capitolato-elisp--term (term)
  "TERM, data of a specification, as code."
  (pcase term
    ((map ('nome (and (pred stringp) name))) (capitolato-elisp--name name))
    ((map ('op (and (pred stringp) op)) ('di of))
     (let ((of (seq-map #'capitolato-elisp--term of)))
       (pcase op
         ("+" (cons '+ of))
         ("++" (cons 'append of))
         ("length" (cons 'length of))
         (_ `(funcall ,(capitolato-elisp--name op) ,@of)))))
    ((map ('lista (and (pred vectorp) these)))
     (and (not (seq-empty-p these)) (cons 'list (seq-map #'capitolato-elisp--term these))))
    ((map ('valore value)) (if (eq value :false) nil value))))

(defun capitolato-elisp--name (name)
  "NAME as a symbol that can be bound."
  (if (member name '("t" "nil")) (intern (concat name "-")) (intern name)))

(defun capitolato-elisp--same (bool-p sides)
  "That the two SIDES are the same, as code; if BOOL-P, both true or both not."
  (pcase (list bool-p (seq-elt sides 0) (seq-elt sides 1))
    ((or `(,_ ,term ,(map ('valore 't))) `(,_ ,(map ('valore 't)) ,term)) (capitolato-elisp--term term))
    ((or `(,_ ,term ,(map ('valore :false))) `(,_ ,(map ('valore :false)) ,term))
     `(not ,(capitolato-elisp--term term)))
    (`(nil ,a ,b) `(equal ,(capitolato-elisp--term a) ,(capitolato-elisp--term b)))
    (`(,_ ,a ,b) `(eq (not ,(capitolato-elisp--term a)) (not ,(capitolato-elisp--term b))))))

(defun capitolato-elisp--type (spec law term)
  "The type of TERM in LAW of SPEC."
  (pcase term
    ((map ('nome (and (pred stringp) name)))
     (or (seq-some (lambda (it) (and (equal (seq-elt it 0) name) (seq-elt it 1))) (alist-get 'per-ogni law))
         (seq-some (lambda (it) (and (equal (alist-get 'dato it) name) (alist-get 'tipo it)))
                   (alist-get 'dati law))))
    ((map ('op (and (pred stringp) op)))
     (seq-some (lambda (it) (and (equal (alist-get 'op it) op) (alist-get 'dà it)))
               (alist-get 'operazioni spec)))))

(defun capitolato-elisp--holds (spec law formula)
  "FORMULA, what LAW of SPEC says somewhere, as code."
  (let ((inside (lambda (it) (capitolato-elisp--holds spec law it))))
    (pcase formula
      ((map ('allora (and then (guard then))) ('se conditions))
       `(or ,(capitolato-elisp--not (capitolato-elisp--all (seq-map inside conditions)))
            ,(funcall inside then)))
      ((map ('non (and it (guard it)))) (capitolato-elisp--not (funcall inside it)))
      ((map ('e (and both (guard both)))) (cons 'and (seq-map inside both)))
      ((map ('o (and both (guard both)))) (cons 'or (seq-map inside both)))
      ((map ('vero (and it (guard it)))) (eq it t))
      (_ (let* ((different (alist-get 'diversi formula))
                (sides (or different (alist-get 'uguali formula)))
                (same (capitolato-elisp--same
                       (equal (capitolato-elisp--type spec law (seq-elt sides 0)) "Bool") sides)))
           (if different `(not ,same) same))))))

(defun capitolato-elisp--all (conditions)
  "That CONDITIONS, code, all hold, as code."
  (pcase conditions ('nil t) (`(,one) one) (_ (cons 'and conditions))))

(defun capitolato-elisp--end (law)
  "What LAW says at its end, after its conditions, as data."
  (seq-filter (lambda (it) (memq (car it) '(uguali diversi non e o vero))) law))

(defun capitolato-elisp--uses-p (name data)
  "Whether NAME is a name in DATA."
  (pcase data
    ((pred vectorp) (seq-some (lambda (it) (capitolato-elisp--uses-p name it)) data))
    ((map ('nome (and (pred stringp) it))) (equal it name))
    ((pred consp) (seq-some (lambda (it) (capitolato-elisp--uses-p name (cdr it))) data))))

(defun capitolato-elisp--used (law)
  "The cases of LAW, (NAME TYPE), that it names again."
  (seq-filter (lambda (it)
                (or (capitolato-elisp--uses-p (seq-elt it 0)
                                              (vector (alist-get 'se law) (capitolato-elisp--end law)))
                    (seq-some (lambda (given) (seq-contains-p (alist-get 'da given) (seq-elt it 0)))
                              (alist-get 'dati law))))
              (alist-get 'per-ogni law)))

(defun capitolato-elisp--gives (law given)
  "What the project gives GIVEN of LAW with, a symbol: the same for every part."
  (intern (format "%s-%s" (alist-get 'dato given) (alist-get 'legge law))))

(defun capitolato-elisp--steps (spec law)
  "What comes before the end of LAW of SPEC, in its order.
Each is (if CONDITIONS), code, or (let NAME CODE), for what the project gives."
  (let* ((conditions (seq-map (lambda (it) (capitolato-elisp--holds spec law it)) (alist-get 'se law)))
         (given (append (alist-get 'dati law) nil))
         (after (seq-map (lambda (it) (alist-get 'dopo it)) given)))
    (seq-remove
     (lambda (step) (equal step '(if nil)))
     (append
      (seq-mapcat (pcase-lambda (`(,it ,from ,to))
                    (list (list 'if (seq-subseq conditions from to))
                          (list 'let (capitolato-elisp--name (alist-get 'dato it))
                                `(funcall ,(capitolato-elisp--gives law it)
                                          ,@(seq-map #'capitolato-elisp--name (alist-get 'da it))))))
                  (seq-mapn #'list given (cons 0 after) after))
      (list (list 'if (seq-drop conditions (or (car (last after)) 0))))))))

(defun capitolato-elisp--case (spec binder)
  "What the project draws BINDER from, a symbol.
There is one for a type of the model of SPEC, and one for each name of another."
  (pcase-let ((`[,name ,type] binder))
    (intern (concat "caso-" (if (seq-contains-p (alist-get 'tipi spec) type) (downcase type) name)))))

(defun capitolato-elisp--not (code)
  "That CODE does not hold, as code."
  (pcase code (`(not ,inner) inner) (_ (list 'not code))))

(defun capitolato-elisp--arguments (names code)
  "NAMES as the arguments of a function whose body is CODE.
One that is not in CODE begins with _."
  (seq-map (lambda (name)
             (if (capitolato-elisp--in-p name code) name (intern (format "_%s" name))))
           names))

(defun capitolato-elisp--list (names)
  "NAMES, symbols, as the text of a list: the empty one is written as one."
  (if names (prin1-to-string names) "()"))

(defun capitolato-elisp--indented (code column)
  "CODE as text, that begins at COLUMN.
What has another part inside takes more lines."
  (let ((below (lambda (more inside)
                 (concat "\n" (make-string (+ column more) ?\s)
                         (capitolato-elisp--indented inside (+ column more)) ")"))))
    (pcase code
      (`(or ,fails ,then) (format "(or %S%s" fails (funcall below 4 then)))
      (`(let ,names ,then) (format "(let %S%s" names (funcall below 2 then)))
      (_ (prin1-to-string code)))))

(defun capitolato-elisp--word (text)
  "TEXT, that can be a title with spaces, as a part of the name of a test."
  (string-trim (replace-regexp-in-string "[^[:alnum:]]+" "-" (downcase text)) "-" "-"))

(defun capitolato-elisp--title (law)
  "The name of LAW, with its part."
  (concat (alist-get 'legge law)
          (if (alist-get 'parte law) (format "/%s" (alist-get 'parte law)) "")))

(defun capitolato-elisp--law (spec law)
  "LAW of SPEC, as the text of the list (LAW SPEAKS-P)."
  (let* ((used (capitolato-elisp--used law))
         (names (seq-map (lambda (it) (capitolato-elisp--name (seq-elt it 0))) used))
         (steps (reverse (capitolato-elisp--steps spec law)))
         ;; A law holds of a case if a condition does not, or if what comes after it does.
         (holds (seq-reduce (lambda (code step)
                              (pcase step
                                (`(if ,conditions)
                                 `(or ,(capitolato-elisp--not (capitolato-elisp--all conditions)) ,code))
                                (`(let ,name ,given) `(let ((,name ,given)) ,code))))
                            steps
                            (capitolato-elisp--holds spec law (capitolato-elisp--end law))))
         ;; It speaks of it if they all do.
         (speaks (seq-reduce (lambda (code step)
                               (pcase step
                                 (`(if ,conditions)
                                  (capitolato-elisp--all (append conditions (and (not (eq code t)) (list code)))))
                                 ((guard (eq code t)) t)
                                 (`(let ,name ,given) `(let ((,name ,given)) ,code))))
                             steps
                             t))
         (arguments (lambda (code) (capitolato-elisp--list (capitolato-elisp--arguments names code)))))
    (concat
     (format "   (list (sinopia-law '%s/%s\n                      \"Da %s.\"\n                      %S\n"
             ;; Two specifications can have a law with one name: a test has that of what it is in, too.
             (capitolato-elisp--word
              (or (alist-get 'sezione law) (file-name-sans-extension (alist-get 'specifica spec))))
             (capitolato-elisp--title law) (alist-get 'specifica spec)
             (cons 'list (seq-map (lambda (it) (capitolato-elisp--case spec it)) used)))
     (format "                      (lambda %s\n                        %s))\n"
             (funcall arguments holds) (capitolato-elisp--indented holds 24))
     (if (eq speaks t) "         #'always)"
       (format "         (lambda %s %S))" (funcall arguments speaks) speaks)))))

(defun capitolato-elisp--in-p (name code)
  "Whether the symbol NAME is in CODE."
  (if (consp code)
      (or (capitolato-elisp--in-p name (car code)) (capitolato-elisp--in-p name (cdr code)))
    (eq name code)))

(defun capitolato-elisp--keys (spec)
  "What the project gives for SPEC, symbols.
They are the operations, the cases, and what the laws say that there is."
  (seq-uniq
   (append (seq-map (lambda (op) (capitolato-elisp--name (alist-get 'op op))) (alist-get 'operazioni spec))
           (seq-mapcat (lambda (law)
                         (seq-map (lambda (it) (capitolato-elisp--case spec it))
                                  (capitolato-elisp--used law)))
                       (alist-get 'leggi spec))
           (seq-mapcat (lambda (law)
                         (seq-map (lambda (it) (capitolato-elisp--gives law it)) (alist-get 'dati law)))
                       (alist-get 'leggi spec)))))

(defun capitolato-elisp--asked (spec)
  "What the laws of SPEC ask of the project beside cases, as text for who gives it."
  (string-join
   (seq-uniq
    (seq-mapcat
     (lambda (law)
       (seq-map (lambda (it)
                  (format "\n\n:%s, da (%s):\n%s"
                          (capitolato-elisp--gives law it)
                          (string-join (alist-get 'da it) " ")
                          (if (eq (alist-get 'smentisce it) t)
                              (format "la legge suppone qualcosa di ogni %s: qui, uno di cui non è vero, se c'è."
                                      (alist-get 'dato it))
                            (format "la legge dice che c'è: %s." (alist-get 'dato it)))))
                (alist-get 'dati law)))
     (alist-get 'leggi spec)))
   ""))

(defconst capitolato-elisp--text ";;; @NAME@.el --- Generato da @SPEC@, non si cambia a mano  -*- lexical-binding: t; -*-

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'sinopia-law)

(cl-defun @NAME@ (&key @KEYS@)
  \"Le leggi di @SPEC@, per ciò che dà il progetto.
Ognuna è una lista: la legge, e se parla di un caso.@ASKED@\"
  (list
@LAWS@))

(defun @NAME@-rare-p (law speaks-p)
  \"Se LAW parla, secondo SPEAKS-P, di meno di un caso su @ENOUGH@.
Allora non prova niente.\"
  (let ((tally (sinopia-law-tally law (lambda (&rest arguments)
                                        (if (apply speaks-p arguments) '(all case) '(all))))))
    (< (* @ENOUGH@ (alist-get 'case tally 0)) (alist-get 'all tally 0))))

(defun @NAME@-ert (laws)
  \"Fa di LAWS, ognuna con ciò di cui parla, dei test di ERT.\"
  (seq-do
   (pcase-lambda (`(,law ,speaks-p))
     (sinopia-law-ert law)
     (unless (eq speaks-p #'always)
       (let ((name (intern (format \"%s-si-prova\" (sinopia-law-name law)))))
         (ert-set-test
          name
          (make-ert-test
           :name name
           :documentation \"La condizione della legge è vera abbastanza spesso.\"
           :body (lambda () (should-not (@NAME@-rare-p law speaks-p))))))))
   laws))

(provide '@NAME@)
;;; @NAME@.el ends here
"
  "What a file of laws is.  What is between two @ changes.")

(defun capitolato-elisp-write (spec name)
  "The text of the file NAME, with the laws of SPEC."
  (unless (member (alist-get 'capitolato spec) '(1 2))
    (error "Version %s is not known" (alist-get 'capitolato spec)))
  (let ((case-fold-search nil)
        (words
         `(("@NAME@" . ,name)
           ("@SPEC@" . ,(alist-get 'specifica spec))
           ("@ENOUGH@" . ,(number-to-string capitolato-elisp-enough))
           ("@KEYS@" . ,(string-join
                       (seq-map (lambda (key) (format "(%s (error \"Manca :%s\"))" key key))
                                (capitolato-elisp--keys spec))
                       (concat "\n" (make-string (+ 17 (length name)) ?\s))))
           ("@ASKED@" . ,(capitolato-elisp--asked spec))
           ("@LAWS@" . ,(string-join (seq-map (lambda (law) (capitolato-elisp--law spec law))
                                            (alist-get 'leggi spec))
                                   "\n")))))
    (replace-regexp-in-string "@[A-Z]+@"
                              (lambda (word) (alist-get word words nil nil #'equal))
                              capitolato-elisp--text t t)))

(defun capitolato-elisp-main ()
  "Write the file named on the command line, from the data on the standard input."
  (let ((name (car command-line-args-left))
        (coding-system-for-read 'utf-8)
        (locale-coding-system 'utf-8))
    (setq command-line-args-left nil)
    (princ (capitolato-elisp-write
            (with-temp-buffer
              (insert-file-contents "/dev/stdin")
              (json-parse-string (buffer-string) :object-type 'alist :false-object :false))
            name))))

(provide 'capitolato-elisp)
;;; capitolato-elisp.el ends here
