;;; capitolato.el --- A specification, checked, as data for who writes the tests  -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "30.1"))

;;; Commentary:
;; A specification is a file of claims, in the form of Bottega, with no define.  A claim is
;;
;;   (claim NAME Type)                a type of the model;
;;   (claim NAME TYPE)                an operation the project gives, with (→ TYPE ... TYPE);
;;   (claim NAME (Π (BINDER ...) (→ CONDITION ... (≡ A B))))    a law;
;;
;; and (capita LAW (Π (BINDER ...) CONDITION)) says what some case of LAW has to be.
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
KIND is `type', `operation', `law' or `capita'."
  (pcase (capitolato--parts syntax)
    (`(,head ,name ,body)
     (pcase (list (capitolato--datum head) (capitolato--datum name) (capitolato--datum body))
       (`(claim ,(and name (pred symbolp)) Type) (list 'type name body syntax))
       (`(claim ,(and name (pred symbolp)) (Π . ,_)) (list 'law name body syntax))
       (`(claim ,(and name (pred symbolp)) ,_) (list 'operation name body syntax))
       (`(capita ,(and name (pred symbolp)) (Π . ,_)) (list 'capita name body syntax))
       (_ (capitolato--fail syntax "it is (claim NAME TYPE) or (capita LAW (Π ...))"))))
    (_ (capitolato--fail syntax "it is (claim NAME TYPE) or (capita LAW (Π ...))"))))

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
     (seq-map-indexed (lambda (form k)
                        (list (if (eq (car form) 'law) (cadr form)
                                (intern (format "%s/capita-%d" (cadr form) k)))
                              form))
                      (capitolato--of '(law capita) forms)))))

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

(defun capitolato--binders (claimed syntax)
  "The binders of SYNTAX, (Π (BINDER ...) BODY): a list (NAME TYPE).
A name has one origin, so none of them is among CLAIMED."
  (seq-map (lambda (binder)
             (pcase (capitolato--datum binder)
               ((and `(,name ,_) (guard (assq name claimed)))
                (capitolato--fail binder "`%s' is claimed already: a case has a name of its own" name))
               ((and it `(,(pred symbolp) ,(pred symbolp))) it)
               (_ (capitolato--fail binder "a case is (NAME TYPE), with the name of a type"))))
           (capitolato--parts (nth 1 (capitolato--parts syntax)))))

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

(defun capitolato--condition (claimed bound syntax)
  "The condition SYNTAX as data.
CLAIMED and BOUND are those of `capitolato--term'."
  (pcase (capitolato--datum syntax)
    (`(¬ ,_)
     `((diversi . ,(capitolato--equality claimed bound (nth 1 (capitolato--parts syntax))))))
    (_ `((uguali . ,(capitolato--equality claimed bound syntax))))))

(defun capitolato--law (claimed capita form)
  "The law FORM as data, with those of CAPITA that are about it.
CLAIMED is that of `capitolato--term'."
  (pcase-let* ((`(,_ ,name ,body ,_) form)
               (bound (capitolato--binders claimed body))
               (says (nth 2 (capitolato--parts body)))
               (`(,conditions ,equality)
                (pcase (capitolato--datum says)
                  (`(→ . ,_) (let ((parts (cdr (capitolato--parts says))))
                               (list (butlast parts) (car (last parts)))))
                  (_ (list nil says)))))
    `((legge . ,(symbol-name name))
      (per-ogni . ,(vconcat (seq-map (pcase-lambda (`(,name ,type))
                                       (vector (symbol-name name) (symbol-name type)))
                                     bound)))
      (se . ,(vconcat (seq-map (lambda (it) (capitolato--condition claimed bound it)) conditions)))
      (uguali . ,(capitolato--equality claimed bound equality))
      (deve-capitare
       . ,(vconcat
           (seq-keep
            (pcase-lambda (`(,_ ,about ,body ,_))
              (when (eq about name)
                (seq-do (lambda (binder)
                          (unless (member binder bound)
                            (capitolato--fail body "`%s' is not bound so by the law `%s'"
                                              (car binder) name)))
                        (capitolato--binders claimed body))
                (capitolato--condition claimed bound (nth 2 (capitolato--parts body)))))
            capita))))))

(defun capitolato--data (name forms heading-of)
  "FORMS, those of the specification NAME, as data.
HEADING-OF gives of the syntax of a law the heading it is under, or nil."
  (let ((laws (capitolato--of '(law) forms))
        (capita (capitolato--of '(capita) forms))
        (claimed (seq-map (lambda (form) (cons (cadr form) (length (car (capitolato--operation form)))))
                          (capitolato--of '(operation) forms))))
    (seq-do (pcase-lambda (`(,_ ,about ,_ ,syntax))
              (unless (seq-some (lambda (law) (eq (cadr law) about)) laws)
                (capitolato--fail syntax "there is no law `%s'" about)))
            capita)
    `((capitolato . 1)
      (specifica . ,name)
      (tipi . ,(vconcat (seq-map (lambda (form) (symbol-name (cadr form)))
                                 (capitolato--of '(type) forms))))
      (operazioni . ,(vconcat (seq-map (lambda (form)
                                         `((op . ,(symbol-name (cadr form)))
                                           (prende . ,(vconcat (seq-map #'symbol-name
                                                                        (car (capitolato--operation form)))))
                                           (dà . ,(symbol-name (cadr (capitolato--operation form))))))
                                       (capitolato--of '(operation) forms))))
      (leggi . ,(vconcat (seq-map (lambda (law)
                                    (let ((heading (funcall heading-of (nth 3 law))))
                                      (append (capitolato--law claimed capita law)
                                              (and heading `((sezione . ,heading))))))
                                  laws))))))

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
