;;; capitolato.el --- A specification, checked, as data for who writes the tests  -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "30.1"))

;;; Commentary:
;; A specification is a file of claims, in the form of Bottega, with no define.  A claim is
;;
;;   (claim NAME Type)                a type of the model;
;;   (claim NAME TYPE)                an operation the project gives, with (→ TYPE ... TYPE);
;;   (claim NAME LAW)                 a law.
;;
;; A law is said with the words that say what is true: Π, for every; Σ, there is; →, if; ¬, not;
;; ×, and; Either, or; and ≡, the two are the same.  They go one inside the other as one wants.
;;
;; A law is tried on the cases for which its conditions hold.  So the case that matters is said as
;; a condition: who writes the tests has to make them fail if it hardly ever comes.  What is said
;; of every case at the beginning of a law, and under which conditions, is kept apart for this:
;; a law that is (Π (BINDER ...) (→ CONDITION ... (≡ A B))) is as data what it has always been.
;;
;; It can also be in a design written in Org: then it is the blocks of source whose language is
;; capitolato, and all the rest is for who reads.  A law is of the heading it is under.
;;
;; Bottega says whether they make sense.  It wants a define for each claim, so it is given each
;; law with the types and the operations bound by a Π around it.  The parts are those that were
;; read, with their places, so an error is at its line of the specification.
;;
;; Of the words of Bottega a law can use those that every language has: numbers, true, false and +,
;; and the types Nat and Bool.  All the others are of the model, and are claimed.
;;
;; What comes out is JSON, with nothing to run in it.  Who writes the tests starts from there.

;;; Code:

(require 'json)
(require 'seq)
(require 'bottega)

(define-error 'capitolato-error "Capitolato")

(defun capitolato--fail (syntax format &rest arguments)
  "Say, at the place of SYNTAX, what FORMAT and ARGUMENTS say."
  (signal 'capitolato-error (list (bottega--stx-loc syntax) (apply #'format format arguments))))

(defun capitolato--datum (syntax)
  "SYNTAX without its places."
  (bottega--syntax->datum syntax))

(defun capitolato--parts (syntax)
  "The parts of SYNTAX, or nil if it is not a list."
  (let ((inside (bottega--stx-e syntax)))
    (and (consp inside) inside)))

;;;; What each form is

(defun capitolato--form (syntax)
  "What SYNTAX is: (KIND NAME BODY SYNTAX).
KIND is `type', `operation' or `law'."
  (pcase (capitolato--parts syntax)
    (`(,head ,name ,body)
     (pcase (list (capitolato--datum head) (capitolato--datum name) (capitolato--datum body))
       (`(claim ,(and name (pred symbolp)) Type) (list 'type name body syntax))
       (`(claim ,(and name (pred symbolp)) ,(or `(,(or 'Π 'Σ '≡ '¬ '× 'Either) . ,_) '⊤ '⊥))
        (list 'law name body syntax))
       ;; An arrow is an operation if it gives a type, and a law if it ends as a law does.
       (`(claim ,(and name (pred symbolp)) (→ . ,(app last `((,(or 'Π 'Σ '≡ '¬ '× 'Either) . ,_)))))
        (list 'law name body syntax))
       (`(claim ,(and name (pred symbolp)) ,_) (list 'operation name body syntax))
       (_ (capitolato--fail syntax "it is (claim NAME TYPE)"))))
    (_ (capitolato--fail syntax "it is (claim NAME TYPE)"))))

(defun capitolato--of (kinds forms)
  "Those of FORMS whose kind is one of KINDS."
  (seq-filter (lambda (form) (memq (car form) kinds)) forms))

;;;; Whether it makes sense

(defun capitolato--module (forms)
  "FORMS as a module of Bottega, where what is claimed is bound around each law."
  (let* ((given (capitolato--of '(type operation) forms))
         (names (seq-map #'cadr given)))
    (seq-mapcat
     (pcase-lambda (`(,name (,_ ,_ ,body ,syntax)))
       (let* ((loc (bottega--stx-loc syntax))
              (here (lambda (inside) (bottega--stx inside loc)))
              (word (lambda (symbol) (funcall here symbol)))
              (binders (funcall here (seq-map (pcase-lambda (`(,_ ,name ,type ,_))
                                                (funcall here (list (funcall word name) type)))
                                              given))))
         (list (funcall here (list (funcall word 'claim) (funcall word name)
                                   (funcall here (list (funcall word 'Π) binders (funcall word 'Type)))))
               (funcall here (list (funcall word 'define)
                                   (funcall here (seq-map word (cons name names)))
                                   body)))))
     (seq-map (lambda (form) (list (cadr form) form)) (capitolato--of '(law) forms)))))

(defun capitolato--sensible (forms)
  "FORMS, if Bottega understands every law; or its error."
  (bottega-with-checked nil (capitolato--module forms) nil)
  forms)

;;;; What it says, as data

(defun capitolato--operation (form)
  "What the operation FORM takes, and what it gives: (TYPES TYPE)."
  (let ((said (pcase (capitolato--datum (nth 2 form))
                (`(→ . ,types) (list (butlast types) (car (last types))))
                (type (list nil type)))))
    (unless (seq-every-p #'symbolp (cons (cadr said) (car said)))
      (capitolato--fail (nth 2 form) "an operation takes and gives types with a name"))
    said))

(defun capitolato--term (claimed bound syntax)
  "The term SYNTAX as data.
CLAIMED is an alist from the operations to how many things each takes, and
BOUND are the binders."
  (let ((parts (cdr (capitolato--parts syntax))))
    (pcase (capitolato--datum syntax)
      ((and (pred natnump) number) `((valore . ,number)))
      ('true '((valore . t)))
      ('false '((valore . :false)))
      ((and (pred symbolp) name (guard (assq name bound))) `((nome . ,(symbol-name name))))
      ((or `(,(and op (pred symbolp)) . ,_) (and op (pred symbolp)))
       (pcase (if (eq op '+) 2 (alist-get op claimed))
         ('nil (capitolato--fail syntax "`%s' is not claimed here, and not every language has it" op))
         ((pred (= (length parts)))
          `((op . ,(symbol-name op))
            (di . ,(vconcat (seq-map (lambda (inner) (capitolato--term claimed bound inner)) parts)))))
         (_ (capitolato--fail syntax "`%s' is not given all it takes: cases cannot compare functions" op))))
      (_ (capitolato--fail syntax "it cannot be tried on cases")))))

(defun capitolato--equality (claimed bound syntax)
  "The two sides of SYNTAX, (≡ A B), as data.
CLAIMED and BOUND are those of `capitolato--term'."
  (pcase (capitolato--datum syntax)
    (`(≡ ,_ ,_)
     (vconcat (seq-map (lambda (side) (capitolato--term claimed bound side))
                       (cdr (capitolato--parts syntax)))))
    (_ (capitolato--fail syntax "cases cannot say that this is false: it has to be (≡ A B)"))))

;;;; What a law says

(defun capitolato--new (claimed bound syntax name)
  "Fail, at SYNTAX, if NAME has an origin already.
It has one if it is in CLAIMED or in BOUND, alists."
  (cond ((assq name claimed)
         (capitolato--fail syntax "`%s' is claimed already: a case has a name of its own" name))
        ((assq name bound)
         (capitolato--fail syntax "`%s' is bound already: a case has a name of its own" name))))

(defun capitolato--binders (claimed bound syntax)
  "The binders of SYNTAX, (Π (BINDER ...) BODY): a list (NAME TYPE).
A name has one origin, so none of them is in CLAIMED or in BOUND, alists."
  (reverse
   (seq-reduce (lambda (binders binder)
                 (pcase (capitolato--datum binder)
                   (`(,(and name (pred symbolp)) ,(and type (pred symbolp)))
                    (capitolato--new claimed (append binders bound) binder name)
                    (cons (list name type) binders))
                   (_ (capitolato--fail binder "a case is (NAME TYPE), with the name of a type"))))
               (capitolato--parts (nth 1 (capitolato--parts syntax)))
               nil)))

(defun capitolato--one (claimed bound syntax)
  "What SYNTAX says that there is: ((NAME TYPE) REST).
It is (Σ TYPE (λ (NAME) REST)), and REST is syntax.  NAME is not in CLAIMED or
in BOUND, alists."
  (pcase (capitolato--datum syntax)
    (`(Σ ,(and type (pred symbolp)) (λ (,(and name (pred symbolp))) ,_))
     (capitolato--new claimed bound syntax name)
     (list (list name type) (nth 2 (capitolato--parts (nth 2 (capitolato--parts syntax))))))
    (_ (capitolato--fail syntax "what there is, is (Σ TYPE (λ (NAME) ...)), with the name of a type"))))

(defun capitolato--names (binders)
  "BINDERS, each (NAME TYPE), as data."
  (vconcat (seq-map (pcase-lambda (`(,name ,type)) (vector (symbol-name name) (symbol-name type)))
                    binders)))

(defun capitolato--formula (claimed bound syntax)
  "SYNTAX, that is true or false of the names in BOUND, as data.
CLAIMED is that of `capitolato--term'."
  (let ((parts (cdr (capitolato--parts syntax)))
        (inside (lambda (bound syntax) (capitolato--formula claimed bound syntax))))
    (pcase (capitolato--datum syntax)
      (`(≡ ,_ ,_) `((uguali . ,(capitolato--equality claimed bound syntax))))
      (`(¬ (≡ ,_ ,_)) `((diversi . ,(capitolato--equality claimed bound (car parts)))))
      (`(¬ ,_) `((non . ,(funcall inside bound (car parts)))))
      (`(→ ,_ ,_ . ,_)
       `((se . ,(vconcat (seq-map (lambda (it) (funcall inside bound it)) (butlast parts))))
         (allora . ,(funcall inside bound (car (last parts))))))
      (`(Π ,_ ,_)
       (let ((binders (capitolato--binders claimed bound syntax)))
         `((per-ogni . ,(capitolato--names binders))
           (vale . ,(funcall inside (append binders bound) (nth 1 parts))))))
      (`(Σ . ,_)
       (pcase-let ((`(,binder ,rest) (capitolato--one claimed bound syntax)))
         `((esiste . ,(capitolato--names (list binder)))
           (vale . ,(funcall inside (cons binder bound) rest)))))
      (`(× ,_ ,_) `((e . ,(vconcat (seq-map (lambda (it) (funcall inside bound it)) parts)))))
      (`(Either ,_ ,_) `((o . ,(vconcat (seq-map (lambda (it) (funcall inside bound it)) parts)))))
      ('⊤ '((vero . t)))
      ('⊥ '((vero . :false)))
      (_ (capitolato--fail
          syntax "cases cannot say that this is false: it is said with Π, Σ, →, ¬, ×, Either and ≡")))))

;; A law, as it is read, is an alist: its `cases', each (NAME TYPE), its `conditions', and its
;; `end', as data.  What is said of every case at its beginning is taken apart, so that the cases
;; are drawn one by one, and those of which the law does not speak are counted.

(defun capitolato--add (law key it)
  "LAW with IT as the last of what it has under KEY."
  (cons (cons key (append (alist-get key law) (list it))) law))

(defun capitolato--if (claimed law syntax)
  "LAW with the condition SYNTAX.
If there is something of which it holds, that is one more case; and if it is
two, they are two conditions.  CLAIMED is that of `capitolato--term'."
  (let ((bound (alist-get 'cases law)))
    (pcase (capitolato--datum syntax)
      (`(Σ . ,_)
       (pcase-let ((`(,binder ,rest) (capitolato--one claimed bound syntax)))
         (capitolato--if claimed (capitolato--add law 'cases binder) rest)))
      (`(× ,_ ,_)
       (seq-reduce (lambda (law it) (capitolato--if claimed law it)) (cdr (capitolato--parts syntax)) law))
      (_ (capitolato--add law 'conditions (capitolato--formula claimed bound syntax))))))

(defun capitolato--says (claimed law syntax &optional not)
  "LAW with what SYNTAX says, or, if NOT, with the contrary.
What it says of every case, and under which conditions, is taken apart; the
rest is its end.  CLAIMED is that of `capitolato--term'."
  (let ((parts (cdr (capitolato--parts syntax)))
        (bound (alist-get 'cases law)))
    (pcase (list not (capitolato--datum syntax))
      (`(nil (Π ,_ ,_))
       (capitolato--says claimed
                         (seq-reduce (lambda (law it) (capitolato--add law 'cases it))
                                     (capitolato--binders claimed bound syntax)
                                     law)
                         (nth 1 parts)))
      (`(nil (→ ,_ ,_ . ,_))
       (capitolato--says claimed
                         (seq-reduce (lambda (law it) (capitolato--if claimed law it)) (butlast parts) law)
                         (car (last parts))))
      ;; That there is none is said of every case.
      (`(t (Σ . ,_))
       (pcase-let ((`(,binder ,rest) (capitolato--one claimed bound syntax)))
         (capitolato--says claimed (capitolato--add law 'cases binder) rest t)))
      (`(,_ (¬ ,_)) (capitolato--says claimed law (car parts) (not not)))
      (`(t (≡ ,_ ,_)) (cons (cons 'end `((diversi . ,(capitolato--equality claimed bound syntax)))) law))
      (`(t ,_) (cons (cons 'end `((non . ,(capitolato--formula claimed bound syntax)))) law))
      (_ (cons (cons 'end (capitolato--formula claimed bound syntax)) law)))))

(defun capitolato--law (claimed form)
  "The law FORM as data.
CLAIMED is that of `capitolato--term'."
  (pcase-let* ((`(,_ ,name ,body ,_) form)
               (law (capitolato--says claimed nil body)))
    `((legge . ,(symbol-name name))
      (per-ogni . ,(capitolato--names (alist-get 'cases law)))
      (se . ,(vconcat (alist-get 'conditions law)))
      ,@(alist-get 'end law))))

(defun capitolato--plain-p (law)
  "Whether LAW, data, is said as every law was at first.
It is of some case, and its conditions and its end are that two things are the
same, or, for a condition, that they are not."
  (and (not (seq-empty-p (alist-get 'per-ogni law)))
       (alist-get 'uguali law)
       (seq-every-p (lambda (it) (or (alist-get 'uguali it) (alist-get 'diversi it)))
                    (alist-get 'se law))))

(defun capitolato--data (name forms heading-of)
  "FORMS, those of the specification NAME, as data.
HEADING-OF gives of the syntax of a law the heading it is under, or nil.
The version is the first that can say them: 1 if every law is said as every
law was at first, so that who reads only those reads what it always read."
  (let* ((claimed (seq-map (lambda (form) (cons (cadr form) (length (car (capitolato--operation form)))))
                           (capitolato--of '(operation) forms)))
         (laws (seq-map (lambda (law)
                          (let ((heading (funcall heading-of (nth 3 law))))
                            (append (capitolato--law claimed law)
                                    (and heading `((sezione . ,heading))))))
                        (capitolato--of '(law) forms))))
    `((capitolato . ,(if (seq-every-p #'capitolato--plain-p laws) 1 2))
      (specifica . ,name)
      (tipi . ,(vconcat (seq-map (lambda (form) (symbol-name (cadr form)))
                                 (capitolato--of '(type) forms))))
      (operazioni . ,(vconcat (seq-map (lambda (form)
                                         `((op . ,(symbol-name (cadr form)))
                                           (prende . ,(vconcat (seq-map #'symbol-name
                                                                        (car (capitolato--operation form)))))
                                           (dà . ,(symbol-name (cadr (capitolato--operation form))))))
                                       (capitolato--of '(operation) forms))))
      (leggi . ,(vconcat laws)))))

;;;; A design in Org

(defun capitolato--org-lines (text)
  "The lines of TEXT, an Org file, each (LINE HEADING): what is of a specification.
LINE is empty where it is not in a block of capitolato, so that each line has
the number it has in the file.  HEADING is the one it is under, or nil."
  (pcase-let ((case-fold-search t)
              (`(,lines . ,_)
               (seq-reduce
                (pcase-lambda (`(,lines ,heading ,in) line)
                  (cond ((and in (string-match-p "\\`[ \t]*#\\+end_src" line))
                         (list (cons (list "" heading) lines) heading nil))
                        (in (list (cons (list line heading) lines) heading t))
                        ((string-match "\\`\\*+ +\\(.*?\\) *\\'" line)
                         (let ((heading (string-trim (match-string 1 line) "=" "=")))
                           (list (cons (list "" heading) lines) heading nil)))
                        (t (list (cons (list "" heading) lines) heading
                                 (string-match-p "\\`[ \t]*#\\+begin_src +capitolato\\_>" line)))))
                (split-string text "\n")
                (list nil nil nil))))
    (reverse lines)))

(defun capitolato-read (text name)
  "The specification TEXT, whose file is NAME, as data; or an error.
If NAME is of an Org file, it is what the blocks of capitolato in it say, and
each law has its heading."
  (let* ((lines (and (string-suffix-p ".org" name) (capitolato--org-lines text)))
         (text (if lines (string-join (seq-map #'car lines) "\n") text)))
    (capitolato--data
     name
     (capitolato--sensible (seq-map #'capitolato--form (bottega-read-forms text name)))
     (lambda (syntax)
       (nth 1 (nth (1- (aref (bottega--stx-loc syntax) 2)) lines))))))

(defun capitolato-json (data)
  "DATA, of a specification, as a text of JSON."
  (let ((text (json-serialize data)))
    ;; Some versions of Emacs give its bytes, and others its letters.
    (if (multibyte-string-p text) text (decode-coding-string text 'utf-8))))

(defun capitolato-main ()
  "Write the data of the specification in the file on the command line, as JSON.
What is read and written is UTF-8, whatever the language of who runs it."
  (let ((file (car command-line-args-left))
        (coding-system-for-read 'utf-8)
        (locale-coding-system 'utf-8))
    (setq command-line-args-left nil)
    (condition-case problem
        (princ (concat (capitolato-json
                        (capitolato-read (with-temp-buffer (insert-file-contents file) (buffer-string))
                                         (file-name-nondirectory file)))
                       "\n"))
      (capitolato-error
       (pcase-let ((`(,_ ,loc ,what) problem))
         (message "%s: %s" (bottega--srcloc-string loc) what)
         (kill-emacs 1)))
      (bottega-error (message "%s" (bottega--error-message problem)) (kill-emacs 1)))))

(provide 'capitolato)
;;; capitolato.el ends here
