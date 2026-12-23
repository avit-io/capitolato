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
;; What a law says of every case at its beginning, Sinopia draws.  Where it says inside that there
;; is something, or says something of every one, that is looked for in the world of its type: the
;; cases of that type, and the values that the project lists.  A type has one world in a law.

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
       (if (equal op "+") (cons '+ of) `(funcall ,(capitolato-elisp--name op) ,@of))))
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

(defun capitolato-elisp--end (law)
  "What LAW says at its end, after its cases and its conditions, as data."
  (seq-filter (lambda (it) (memq (car it) '(uguali diversi non esiste vale e o vero))) law))

(defun capitolato-elisp--inside (formula)
  "What FORMULA, data, has inside it that is true or false: a list."
  (append (and (alist-get 'allora formula) (alist-get 'se formula))
          (seq-keep (lambda (key) (alist-get key formula)) '(non allora vale))
          (alist-get 'e formula)
          (alist-get 'o formula)
          nil))

(defun capitolato-elisp--bound-in (formula)
  "The names that FORMULA, data, binds, each [NAME TYPE]."
  (append (alist-get 'per-ogni formula)
          (alist-get 'esiste formula)
          (seq-mapcat #'capitolato-elisp--bound-in (capitolato-elisp--inside formula))))

(defun capitolato-elisp--sought (law)
  "What LAW looks for in the world of its type, each [NAME TYPE].
They are the names that it binds inside what it says, and names again."
  (seq-filter (lambda (it) (capitolato-elisp--names-p law (seq-elt it 0)))
              (seq-mapcat #'capitolato-elisp--bound-in
                          (append (alist-get 'se law) (list (capitolato-elisp--end law))))))

(defun capitolato-elisp--type (spec law term)
  "The type of TERM in LAW of SPEC."
  (pcase term
    ((map ('nome (and (pred stringp) name)))
     (seq-some (lambda (it) (and (equal (seq-elt it 0) name) (seq-elt it 1)))
               (append (alist-get 'per-ogni law) (capitolato-elisp--sought law))))
    ((map ('op (and (pred stringp) op)))
     (seq-some (lambda (it) (and (equal (alist-get 'op it) op) (alist-get 'dà it)))
               (alist-get 'operazioni spec)))))

(defun capitolato-elisp--world (type)
  "The name of the world of TYPE: the values of that type that a law is tried with."
  (intern (format "mondo-%s" type)))

(defun capitolato-elisp--listed (spec binder)
  "Where the project lists the values among which BINDER is looked for.
BINDER is [NAME TYPE].  A symbol: one for a type of the model of SPEC, and one
for each name of another, as for the cases.  None for Bool, that has two."
  (pcase-let ((`[,name ,type] binder))
    (unless (equal type "Bool")
      (intern (concat "ogni-" (if (seq-contains-p (alist-get 'tipi spec) type) (downcase type) name))))))

(defun capitolato-elisp--over (law which binders code)
  "CODE, that holds of every one of BINDERS or of some, as WHICH says.
WHICH is `seq-every-p' or `seq-some'.  Each is looked for in the world of its
type; of one that LAW never names again there is nothing to look for."
  (seq-reduce (pcase-lambda (code `[,name ,type])
                (if (seq-contains-p (capitolato-elisp--sought law) (vector name type))
                    `(,which (lambda (,(capitolato-elisp--name name)) ,code) ,(capitolato-elisp--world type))
                  code))
              (reverse binders)
              code))

(defun capitolato-elisp--holds (spec law formula)
  "FORMULA, what LAW of SPEC says somewhere, as code."
  (let ((inside (lambda (it) (capitolato-elisp--holds spec law it))))
    (pcase formula
      ((map ('allora (and then (guard then))) ('se conditions))
       `(or ,(capitolato-elisp--not (capitolato-elisp--all (seq-map inside conditions)))
            ,(funcall inside then)))
      ((map ('per-ogni (and binders (guard binders))) ('vale it))
       (capitolato-elisp--over law 'seq-every-p binders (funcall inside it)))
      ((map ('esiste (and binders (guard binders))) ('vale it))
       (capitolato-elisp--over law 'seq-some binders (funcall inside it)))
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

(defun capitolato-elisp--in-worlds (spec law code)
  "CODE, with the worlds that it names: one for each type LAW of SPEC looks in.
The world of a type is the cases of that type, and what the project lists."
  (let ((worlds
         (seq-keep
          (lambda (type)
            (let ((cases (seq-keep (pcase-lambda (`[,name ,its])
                                     (and (equal its type) (capitolato-elisp--name name)))
                                   (capitolato-elisp--used law)))
                  (lists (seq-uniq (seq-keep (lambda (it)
                                               (and (equal (seq-elt it 1) type)
                                                    (capitolato-elisp--listed spec it)))
                                             (capitolato-elisp--sought law)))))
              (and (capitolato-elisp--in-p (capitolato-elisp--world type) code)
                   (list (capitolato-elisp--world type)
                         (cond ((equal type "Bool") '(list nil t))
                               (cases `(append (list ,@cases) ,@lists))
                               ((cdr lists) (cons 'append lists))
                               (t (car lists)))))))
          (seq-uniq (seq-map (lambda (it) (seq-elt it 1)) (capitolato-elisp--sought law))))))
    (if worlds `(let ,worlds ,code) code)))

(defun capitolato-elisp--names-p (law name)
  "Whether LAW names again NAME, in what it says."
  (capitolato-elisp--uses-p name (vector (alist-get 'se law) (capitolato-elisp--end law))))

(defun capitolato-elisp--uses-p (name data)
  "Whether NAME is a name in DATA."
  (pcase data
    ((pred vectorp) (seq-some (lambda (it) (capitolato-elisp--uses-p name it)) data))
    ((map ('nome (and (pred stringp) it))) (equal it name))
    ((pred consp) (seq-some (lambda (it) (capitolato-elisp--uses-p name (cdr it))) data))))

(defun capitolato-elisp--used (law)
  "The cases of LAW, (NAME TYPE), that it names again."
  (seq-filter (lambda (it) (capitolato-elisp--names-p law (seq-elt it 0)))
              (alist-get 'per-ogni law)))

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

(defun capitolato-elisp--word (text)
  "TEXT, that can be a title with spaces, as a part of the name of a test."
  (string-trim (replace-regexp-in-string "[^[:alnum:]]+" "-" (downcase text)) "-" "-"))

(defun capitolato-elisp--law (spec law)
  "LAW of SPEC, as the text of the list (LAW SPEAKS-P)."
  (let* ((used (capitolato-elisp--used law))
         (names (seq-map (lambda (it) (capitolato-elisp--name (seq-elt it 0))) used))
         (conditions (seq-map (lambda (it) (capitolato-elisp--holds spec law it)) (alist-get 'se law)))
         (speaks (capitolato-elisp--all conditions))
         (holds (capitolato-elisp--holds spec law (capitolato-elisp--end law)))
         (tried (if (eq speaks t) holds `(or ,(capitolato-elisp--not speaks) ,holds)))
         (function (lambda (code)
                     (format "(lambda %s %S)" (capitolato-elisp--list (capitolato-elisp--arguments names code))
                             code))))
    (concat
     (format "   (list (sinopia-law '%s/%s\n                      \"Da %s.\"\n                      %S\n"
             ;; Two specifications can have a law with one name: a test has that of what it is in, too.
             (capitolato-elisp--word
              (or (alist-get 'sezione law) (file-name-sans-extension (alist-get 'specifica spec))))
             (alist-get 'legge law) (alist-get 'specifica spec)
             (cons 'list (seq-map (lambda (it) (capitolato-elisp--case spec it)) used)))
     (format "                      (lambda %s\n"
             (capitolato-elisp--list (capitolato-elisp--arguments names tried)))
     (pcase (capitolato-elisp--in-worlds spec law tried)
       ((and `(or ,fails ,then) (guard (not (eq speaks t))))
        (format "                        (or %S\n                            %S)))\n" fails then))
       (`(let ,worlds ,code)
        (format "                        (let %S\n                          %S)))\n" worlds code))
       (code (format "                        %S))\n" code)))
     (format "         %s)"
             (if (eq speaks t) "#'always" (funcall function (capitolato-elisp--in-worlds spec law speaks)))))))

(defun capitolato-elisp--in-p (name code)
  "Whether the symbol NAME is in CODE."
  (if (consp code)
      (or (capitolato-elisp--in-p name (car code)) (capitolato-elisp--in-p name (cdr code)))
    (eq name code)))

(defun capitolato-elisp--keys (spec)
  "What the project gives for SPEC, symbols.
They are the operations, the cases, and the lists of the values among which
a law looks for something."
  (seq-uniq
   (append (seq-map (lambda (op) (capitolato-elisp--name (alist-get 'op op))) (alist-get 'operazioni spec))
           (seq-mapcat (lambda (law)
                         (seq-map (lambda (it) (capitolato-elisp--case spec it))
                                  (capitolato-elisp--used law)))
                       (alist-get 'leggi spec))
           (seq-mapcat (lambda (law)
                         (seq-keep (lambda (it) (capitolato-elisp--listed spec it))
                                   (capitolato-elisp--sought law)))
                       (alist-get 'leggi spec)))))

(defconst capitolato-elisp--text ";;; @NAME@.el --- Generato da @SPEC@, non si cambia a mano  -*- lexical-binding: t; -*-

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'sinopia-law)

(cl-defun @NAME@ (&key @KEYS@)
  \"Le leggi di @SPEC@, per ciò che dà il progetto.
Ognuna è una lista: la legge, e se parla di un caso.\"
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
