;;; capitolato-elisp.el --- The laws of a specification, for Sinopia  -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "30.1"))

;;; Commentary:
;; It writes, from the data of a specification on the standard input, a file of Emacs Lisp:
;;
;;   capitolato scorta.capitolato | emacs --batch -Q -l capitolato-elisp.el \
;;     -f capitolato-elisp-main scorta-leggi > scorta-leggi.el
;;
;; What it writes is laws of Sinopia, as one writes them by hand.  A word of the specification is a
;; function of the project, whose name begins with a prefix that one chooses: `metti' is
;; `scorta-metti', `presente', that is a question, is `scorta-presente-p', and what takes nothing is
;; a variable.  A case is from a function too, `scorta-gen-nome'.
;;
;; A law under a condition gives `beside' for a case of which it does not speak: it holds, and it
;; is counted.  So the condition is written once, and who reads finds it where it is.
;;
;; What a law says that there is, the project gives, from what the law has already.  Nobody looks
;; for it: the test asks for it, and tries it.

;;; Code:

(require 'json)
(require 'seq)

(defconst capitolato-elisp-enough 20
  "How often the conditions of a law have to hold: once in so many cases.
So a law is not green because nothing was tried.")

(defvar capitolato-elisp-prefix "the"
  "What the names of the project begin with: those of the words, and of the cases.")

(defun capitolato-elisp--word (spec name)
  "The word NAME of SPEC as a name of the project: a question ends with -p."
  (let ((op (seq-find (lambda (it) (equal (alist-get 'op it) name)) (alist-get 'operazioni spec))))
    (intern (format "%s-%s%s" capitolato-elisp-prefix name
                    (if (and (equal (alist-get 'dà op) "Bool") (not (seq-empty-p (alist-get 'prende op))))
                        "-p" "")))))

(defun capitolato-elisp--append (parts)
  "PARTS, code of lists, one after the other, as code."
  (pcase (seq-mapcat (lambda (it) (if (eq (car-safe it) 'append) (cdr it) (list it))) parts)
    (`((list ,one) ,more) (list 'cons one more))
    (all (cons 'append all))))

(defun capitolato-elisp--term (spec term)
  "TERM, data of SPEC, as code."
  (pcase term
    ((map ('nome (and (pred stringp) name))) (capitolato-elisp--name name))
    ((map ('op (and (pred stringp) op)) ('di of))
     (let ((of (seq-map (lambda (it) (capitolato-elisp--term spec it)) of)))
       (pcase op
         ("+" (cons '+ of))
         ("++" (capitolato-elisp--append of))
         ("length" (cons 'length of))
         (_ (if of (cons (capitolato-elisp--word spec op) of) (capitolato-elisp--word spec op))))))
    ((map ('lista (and (pred vectorp) these)))
     (and (not (seq-empty-p these))
          (cons 'list (seq-map (lambda (it) (capitolato-elisp--term spec it)) these))))
    ((map ('valore value)) (if (eq value :false) nil value))))

(defun capitolato-elisp--name (name)
  "NAME as a symbol that can be bound."
  (if (member name '("t" "nil")) (intern (concat name "-")) (intern name)))

(defun capitolato-elisp--same (spec bool-p sides)
  "That the two SIDES, terms of SPEC, are the same, as code.
If BOOL-P, that both are true or both are not."
  (let ((code (lambda (it) (capitolato-elisp--term spec it))))
    (pcase (list bool-p (seq-elt sides 0) (seq-elt sides 1))
      ((or `(,_ ,term ,(map ('valore 't))) `(,_ ,(map ('valore 't)) ,term)) (funcall code term))
      ((or `(,_ ,term ,(map ('valore :false))) `(,_ ,(map ('valore :false)) ,term)
           `(,_ ,term ((lista . []))) `(,_ ((lista . [])) ,term))
       (list (if bool-p 'not 'null) (funcall code term)))
      (`(nil ,a ,b) (list 'equal (funcall code a) (funcall code b)))
      (`(,_ ,a ,b) `(eq (not ,(funcall code a)) (not ,(funcall code b)))))))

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
                       spec (equal (capitolato-elisp--type spec law (seq-elt sides 0)) "Bool") sides)))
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
  (intern (format "%s-%s-%s" capitolato-elisp-prefix (alist-get 'dato given) (alist-get 'legge law))))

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
                                (cons (capitolato-elisp--gives law it)
                                      (seq-map #'capitolato-elisp--name (alist-get 'da it))))))
                  (seq-mapn #'list given (cons 0 after) after))
      (list (list 'if (seq-drop conditions (or (car (last after)) 0))))))))

(defun capitolato-elisp--case (spec binder)
  "What the project draws BINDER from, as code.
There is one for a type of the model of SPEC, and one for each name of another."
  (pcase-let ((`[,name ,type] binder))
    (list (intern (format "%s-gen-%s" capitolato-elisp-prefix
                          (if (seq-contains-p (alist-get 'tipi spec) type) (downcase type) name))))))

(defun capitolato-elisp--not (code)
  "That CODE does not hold, as code."
  (pcase code (`(not ,inner) inner) (_ (list 'not code))))

(defun capitolato-elisp--slug (text)
  "TEXT, that can be a title with spaces, as a part of the name of a test."
  (string-trim (replace-regexp-in-string "[^[:alnum:]]+" "-" (downcase text)) "-" "-"))

;;;; Code as text, as one writes it

(defconst capitolato-elisp-width 100
  "How long a line can be.")

(defun capitolato-elisp--text (code column after)
  "CODE as text, that begins at COLUMN and has AFTER brackets to close behind it.
On a line, if it fits; or else each of its parts is on one, where one reads it."
  (let* ((flat (prin1-to-string code))
         (part (lambda (it at last) (capitolato-elisp--text it at (if last (1+ after) 0))))
         (lines (lambda (parts at)
                  (string-join (seq-map-indexed (lambda (it n) (funcall part it at (= n (1- (length parts))))) parts)
                               (concat "\n" (make-string at ?\s))))))
    (if (or (<= (+ column (string-width flat) after) capitolato-elisp-width) (atom code)) flat
      (pcase code
        (`(if ,condition ,then ,else)
         (concat "(if " (funcall part condition (+ column 4) nil)
                 "\n" (make-string (+ column 4) ?\s) (funcall part then (+ column 4) nil)
                 "\n" (make-string (+ column 2) ?\s) (funcall part else (+ column 2) t) ")"))
        (`(lambda ,names ,body)
         (concat (format "(lambda %s\n" (or names "()")) (make-string (+ column 2) ?\s)
                 (funcall part body (+ column 2) t) ")"))
        (`(,(and which (or 'let 'let*)) ,names ,body)
         (let ((at (+ column 3 (string-width (symbol-name which)))))
           (concat (format "(%s (" which)
                   (string-join
                    (seq-map (pcase-lambda (`(,name ,value))
                               (format "(%s %s)" name
                                       (funcall part value (+ at 2 (string-width (symbol-name name))) nil)))
                             names)
                    (concat "\n" (make-string at ?\s)))
                   ")\n" (make-string (+ column 2) ?\s) (funcall part body (+ column 2) t) ")")))
        (`(,name . ,parts)
         (concat (format "(%s " name) (funcall lines parts (+ column 2 (string-width (format "%s" name)))) ")"))))))

(defun capitolato-elisp--words (text)
  "TEXT as a string of code, in lines that are not too long."
  (prin1-to-string
   (cadr (seq-reduce (pcase-lambda (`(,used ,text) word)
                       (let ((more (string-width word)))
                         (cond ((null text) (list (+ 5 more) word))
                               ((> (+ used 1 more) (- capitolato-elisp-width 4)) (list more (concat text "\n" word)))
                               (t (list (+ used 1 more) (concat text " " word))))))
                     (split-string text)
                     (list 0 nil)))))

;;;; A law

(defun capitolato-elisp--title (spec law)
  "The name of LAW of SPEC, as a test has it.
Two sections can have a law with one name, so it has that of its own, or of the
specification, unless it is the same; and its part, if it has one."
  (let ((of (capitolato-elisp--slug
             (or (alist-get 'sezione law) (file-name-sans-extension (alist-get 'specifica spec)))))
        (name (alist-get 'legge law)))
    (intern (concat (if (equal of name) "" (concat of "/")) name
                    (if (alist-get 'parte law) (format "/%s" (alist-get 'parte law)) "")))))

(defun capitolato-elisp--holds-of (spec law)
  "What LAW of SPEC says of a case, as code: `beside' if it does not speak of it."
  (seq-reduce (lambda (code step)
                (pcase step
                  (`(if ,conditions) `(if ,(capitolato-elisp--all conditions) ,code 'beside))
                  (`(let ,name ,given)
                   (pcase code
                     (`(,(or 'let 'let*) ,more ,then) `(let* ((,name ,given) ,@more) ,then))
                     (_ `(let ((,name ,given)) ,code))))))
              (reverse (capitolato-elisp--steps spec law))
              (capitolato-elisp--holds spec law (capitolato-elisp--end law))))

(defun capitolato-elisp--law (spec law)
  "LAW of SPEC, as the text of a law of Sinopia."
  (let ((used (capitolato-elisp--used law)))
    (concat
     (format "   (sinopia-law\n    '%s\n" (capitolato-elisp--title spec law))
     (format "    %s\n" (capitolato-elisp--words
                         (or (alist-get 'frase law) (format "As %s says." (alist-get 'specifica spec)))))
     (format "    %s\n" (capitolato-elisp--text
                         (cons 'list (seq-map (lambda (it) (capitolato-elisp--case spec it)) used)) 4 0))
     (format "    %s)" (capitolato-elisp--text
                        (list 'lambda (seq-map (lambda (it) (capitolato-elisp--name (seq-elt it 0))) used)
                              (capitolato-elisp--holds-of spec law))
                        4 1)))))

(defun capitolato-elisp--asked (spec)
  "What SPEC asks of the project beside its words and its cases: comments."
  (string-join
   (seq-uniq
    (seq-mapcat
     (lambda (law)
       (seq-map (lambda (it)
                  (format ";; - `%s', of %s: %s.\n"
                          (capitolato-elisp--gives law it)
                          (if (seq-empty-p (alist-get 'da it)) "nothing"
                            (string-join (alist-get 'da it) ", "))
                          (if (eq (alist-get 'smentisce it) t)
                              (format "a %s for which what the law supposes is not true, if there is one"
                                      (alist-get 'dato it))
                            (format "the %s that the law says there is" (alist-get 'dato it)))))
                (alist-get 'dati law)))
     (alist-get 'leggi spec)))
   ""))

(defconst capitolato-elisp--file ";;; @NAME@.el --- The laws of @SPEC@, as tests  -*- lexical-binding: t; -*-

;;; Commentary:
;; Capitolato wrote it from @SPEC@: a law changes there, and not here.
;; Its words are functions of who requires this, and begin with `@PREFIX@-'.
@ASKED@
;;; Code:

(require 'ert)
(require 'seq)
(require 'sinopia-law)

(defun @NAME@ ()
  \"The laws of @SPEC@.\"
  (list
@LAWS@))

(defun @NAME@-ert (law)
  \"Make LAW a test: it holds, and it speaks of one case in @ENOUGH@ at least.
One that speaks of less is green for nothing: the cases are to be made better.\"
  (let ((name (sinopia-law-name law))
        (says (lambda (&rest case)
                (list (pcase (ignore-errors (apply (sinopia-law-prop law) case))
                        ('nil (list 'counterexample case))
                        ('beside 'beside))))))
    (ert-set-test
     name
     (make-ert-test
      :name name
      :documentation (sinopia-law-doc law)
      :body (lambda ()
              (let ((tally (sinopia-law-tally law says)))
                (when-let* ((found (seq-find #'consp (seq-map #'car tally))))
                  (ert-fail (cons name found)))
                (when (> (alist-get 'beside tally 0) @MOST@)
                  (ert-fail (list name 'speaks-of-too-few-cases)))))))))

(provide '@NAME@)
;; Local Variables:
;; byte-compile-warnings: (not unresolved free-vars)
;; End:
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
           ("@PREFIX@" . ,capitolato-elisp-prefix)
           ("@ENOUGH@" . ,(number-to-string capitolato-elisp-enough))
           ("@MOST@" . ,(number-to-string (- 100 (/ 100 capitolato-elisp-enough))))
           ("@ASKED@" . ,(let ((asked (capitolato-elisp--asked spec)))
                           (if (string-empty-p asked) "" (concat ";;\n;; Beside the words and the cases there has to be:\n" asked))))
           ("@LAWS@" . ,(string-join (seq-map (lambda (law) (capitolato-elisp--law spec law))
                                            (alist-get 'leggi spec))
                                   "\n")))))
    (replace-regexp-in-string "@[A-Z]+@"
                              (lambda (word) (alist-get word words nil nil #'equal))
                              capitolato-elisp--file t t)))

(defun capitolato-elisp-main ()
  "Write a file from the data on the standard input.
On the command line are its name, and what the names of the project begin with:
without it, it is the name of the specification."
  (let ((name (car command-line-args-left))
        (prefix (cadr command-line-args-left))
        (coding-system-for-read 'utf-8)
        (locale-coding-system 'utf-8))
    (setq command-line-args-left nil)
    (let* ((spec (with-temp-buffer
                   (insert-file-contents "/dev/stdin")
                   (json-parse-string (buffer-string) :object-type 'alist :false-object :false)))
           (capitolato-elisp-prefix
            (or prefix (capitolato-elisp--slug (file-name-sans-extension (alist-get 'specifica spec))))))
      (princ (capitolato-elisp-write spec name)))))

(provide 'capitolato-elisp)
;;; capitolato-elisp.el ends here
