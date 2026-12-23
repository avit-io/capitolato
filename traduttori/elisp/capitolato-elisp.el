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

;;; Code:

(require 'json)
(require 'seq)

(defconst capitolato-elisp-enough 20
  "How often what has to happen does: once in so many cases.
Once in all may be by chance.")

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

(defun capitolato-elisp--type (spec law term)
  "The type of TERM in LAW of SPEC."
  (pcase term
    ((map ('nome (and (pred stringp) name)))
     (seq-some (lambda (it) (and (equal (seq-elt it 0) name) (seq-elt it 1))) (alist-get 'per-ogni law)))
    ((map ('op (and (pred stringp) op)))
     (seq-some (lambda (it) (and (equal (alist-get 'op it) op) (alist-get 'dà it)))
               (alist-get 'operazioni spec)))))

(defun capitolato-elisp--holds (spec law condition)
  "CONDITION of LAW of SPEC, as code."
  (let* ((different (alist-get 'diversi condition))
         (sides (or different (alist-get 'uguali condition)))
         (same (capitolato-elisp--same (equal (capitolato-elisp--type spec law (seq-elt sides 0)) "Bool")
                                       sides)))
    (if different `(not ,same) same)))

(defun capitolato-elisp--uses-p (name data)
  "Whether NAME is a name in DATA."
  (pcase data
    ((pred vectorp) (seq-some (lambda (it) (capitolato-elisp--uses-p name it)) data))
    ((map ('nome (and (pred stringp) it))) (equal it name))
    ((pred consp) (seq-some (lambda (it) (capitolato-elisp--uses-p name (cdr it))) data))))

(defun capitolato-elisp--used (law)
  "The cases of LAW, (NAME TYPE), that it names again."
  (seq-filter (lambda (it)
                (capitolato-elisp--uses-p (seq-elt it 0)
                                          (vector (alist-get 'se law) (alist-get 'uguali law)
                                                  (alist-get 'deve-capitare law))))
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

(defun capitolato-elisp--law (spec law)
  "LAW of SPEC, as the text of the list (LAW SPEAKS-P SITUATIONS)."
  (let* ((used (capitolato-elisp--used law))
         (names (seq-map (lambda (it) (capitolato-elisp--name (seq-elt it 0))) used))
         (conditions (seq-map (lambda (it) (capitolato-elisp--holds spec law it)) (alist-get 'se law)))
         (speaks (pcase conditions ('nil t) (`(,one) one) (_ (cons 'and conditions))))
         (holds (capitolato-elisp--holds spec law `((uguali . ,(alist-get 'uguali law)))))
         (function (lambda (code)
                     (format "(lambda %S %S)" (capitolato-elisp--arguments names code) code))))
    (concat
     (format "   (list (sinopia-law '%s/%s\n                      \"Da %s.\"\n                      %S\n"
             ;; Two specifications can have a law with one name: a test has that of what it is in, too.
             (or (alist-get 'sezione law) (file-name-sans-extension (alist-get 'specifica spec)))
             (alist-get 'legge law) (alist-get 'specifica spec)
             (cons 'list (seq-map (lambda (it) (capitolato-elisp--case spec it)) used)))
     (format "                      (lambda %S\n" (capitolato-elisp--arguments names (list speaks holds)))
     (if (eq speaks t)
         (format "                        %S))\n" holds)
       (format "                        (or %S\n                            %S)))\n"
               (capitolato-elisp--not speaks) holds))
     (format "         %s\n" (if (eq speaks t) "#'always" (funcall function speaks)))
     (format "         (list%s))"
             (string-join
              (seq-map (lambda (it)
                         (let ((code (capitolato-elisp--holds spec law it)))
                           (format "\n          (cons \"%S\"\n                %s)" code (funcall function code))))
                       (alist-get 'deve-capitare law)))))))

(defun capitolato-elisp--in-p (name code)
  "Whether the symbol NAME is in CODE."
  (if (consp code)
      (or (capitolato-elisp--in-p name (car code)) (capitolato-elisp--in-p name (cdr code)))
    (eq name code)))

(defun capitolato-elisp--keys (spec)
  "What the project gives for SPEC, symbols: the operations, and the cases."
  (seq-uniq
   (append (seq-map (lambda (op) (capitolato-elisp--name (alist-get 'op op))) (alist-get 'operazioni spec))
           (seq-mapcat (lambda (law)
                         (seq-map (lambda (it) (capitolato-elisp--case spec it))
                                  (capitolato-elisp--used law)))
                       (alist-get 'leggi spec)))))

(defconst capitolato-elisp--text ";;; @NAME@.el --- Generato da @SPEC@, non si cambia a mano  -*- lexical-binding: t; -*-

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'sinopia-law)

(cl-defun @NAME@ (&key @KEYS@)
  \"Le leggi di @SPEC@, per ciò che dà il progetto.
Ognuna è una lista: la legge, se parla di un caso, e che cosa deve capitare.\"
  (list
@LAWS@))

(defun @NAME@-rare (law speaks-p situations)
  \"Ciò che di SITUATIONS capita in meno di un caso su @ENOUGH@.
I casi sono quelli di LAW di cui la legge parla, secondo SPEAKS-P: se sono meno
di uno su @ENOUGH@ anche loro, la legge non prova niente, e lo dice.\"
  (let* ((tally (sinopia-law-tally
                 law
                 (lambda (&rest arguments)
                   (cons 'all
                         (and (apply speaks-p arguments)
                              (cons 'case
                                    (seq-keep (pcase-lambda (`(,words . ,happens-p))
                                                (and (apply happens-p arguments) words))
                                              situations)))))))
         (often (lambda (class) (alist-get class tally 0 nil #'equal))))
    (append (and (< (* @ENOUGH@ (funcall often 'case)) (funcall often 'all))
                 '(\"la condizione della legge\"))
            (seq-filter (lambda (words) (< (* @ENOUGH@ (funcall often words)) (funcall often 'case)))
                        (seq-map #'car situations)))))

(defun @NAME@-ert (laws)
  \"Fa di LAWS, le leggi con le loro situazioni, dei test di ERT.\"
  (seq-do
   (pcase-lambda (`(,law ,speaks-p ,situations))
     (let ((name (intern (format \"%s-si-prova\" (sinopia-law-name law)))))
       (sinopia-law-ert law)
       (when (or situations (not (eq speaks-p #'always)))
         (ert-set-test
          name
          (make-ert-test
           :name name
           :documentation \"I casi provano la legge: ciò che deve capitare capita.\"
           :body (lambda () (should (equal (@NAME@-rare law speaks-p situations) nil))))))))
   laws))

(provide '@NAME@)
;;; @NAME@.el ends here
"
  "What a file of laws is.  What is between two @ changes.")

(defun capitolato-elisp-write (spec name)
  "The text of the file NAME, with the laws of SPEC."
  (unless (equal (alist-get 'capitolato spec) 1)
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
