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
;; a condition: who writes the tests has to make them fail if it hardly ever comes.  What a law
;; says that there is, nobody looks for: the project gives it, from what the law has already.
;;
;; A law that is (Π (BINDER ...) (→ CONDITION ... (≡ A B))) is as data what it has always been.
;;
;; It can also be in a design written in Org: then it is the blocks of source whose language is
;; capitolato, and all the rest is for who reads.  A law is of the heading it is under, and the
;; paragraph above its block is what it says in words.
;;
;; Bottega says whether they make sense.  It wants a define for each claim, so it is given each
;; law with the types and the operations bound by a Π around it.  The parts are those that were
;; read, with their places, so an error is at its line of the specification.
;;
;; Of the words of Bottega a law can use those that every language has: numbers, true, false and +,
;; and lists, with nil, ::, list, ++ and length.  The types are Nat, Bool, those of the model, and
;; List of one of them.  All the other words are of the model, and are claimed.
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

(defconst capitolato--words '("Nat" "Bool" "List" "true" "false" "+" "nil" "::" "list" "++" "length")
  "The words of Bottega that a law can use: nobody can claim them.")

(defun capitolato--word-p (datum)
  "Whether DATUM is one of the words of Bottega that a law can use.
Its nil is a symbol, and not that of Emacs."
  (and datum (symbolp datum) (member (symbol-name datum) capitolato--words)))

(defun capitolato--law-p (datum)
  "Whether DATUM says that something is true.
An arrow does if what it ends with does: if not, it is an operation."
  (pcase datum
    ((or '⊤ '⊥ `(,(or 'Π 'Σ '≡ '¬ '× 'Either) . ,_)) t)
    (`(→ . ,parts) (capitolato--law-p (car (last parts))))))

(defun capitolato--form (syntax)
  "What SYNTAX is: (KIND NAME BODY SYNTAX).
KIND is `type', `operation' or `law'."
  (pcase (capitolato--parts syntax)
    ((and `(,_ ,name ,_) (guard (capitolato--word-p (capitolato--datum name))))
     (capitolato--fail name "`%s' is a word of Bottega: a claim has a name of its own"
                       (capitolato--datum name)))
    (`(,head ,name ,body)
     (pcase (list (capitolato--datum head) (capitolato--datum name) (capitolato--datum body))
       (`(claim ,(and name (pred symbolp)) Type) (list 'type name body syntax))
       (`(claim ,(and name (pred symbolp)) ,(pred capitolato--law-p)) (list 'law name body syntax))
       (`(claim ,(and name (pred symbolp)) ,_) (list 'operation name body syntax))
       (_ (capitolato--fail syntax "it is (claim NAME TYPE)"))))
    (_ (capitolato--fail syntax "it is (claim NAME TYPE)"))))

(defun capitolato--of (kinds forms)
  "Those of FORMS whose kind is one of KINDS."
  (seq-filter (lambda (form) (memq (car form) kinds)) forms))

;;;; Whether it makes sense

(defun capitolato--once (forms)
  "FORMS, if each word is claimed once; or an error at the second.
Laws are not looked at: two sections can have one with the same name."
  (seq-reduce (pcase-lambda (names `(,_ ,name ,_ ,syntax))
                (when (memq name names)
                  (capitolato--fail syntax "`%s' is claimed already" name))
                (cons name names))
              (capitolato--of '(type operation) forms)
              nil)
  forms)

(defun capitolato--in-turns (laws)
  "LAWS in as many lists as it takes for no list to have two of one name."
  (let* ((names (seq-map #'cadr laws))
         (turns (seq-map-indexed (lambda (law k) (list (seq-count (lambda (it) (eq it (cadr law))) (seq-take names k)) law))
                                 laws)))
    (seq-map (lambda (group) (seq-map #'cadr (cdr group))) (seq-group-by #'car turns))))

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
  (let ((given (capitolato--of '(type operation) (capitolato--once forms))))
    (seq-do (lambda (laws) (bottega-with-checked nil (capitolato--module (append given laws)) nil))
            (capitolato--in-turns (capitolato--of '(law) forms))))
  forms)

;;;; What it says, as data

(defun capitolato--type (datum)
  "The type DATUM as data, or nil if a law cannot speak of it.
It is a name, or (lista . TYPE) for a list."
  (pcase datum
    ((and (pred symbolp) (pred identity)) (symbol-name datum))
    (`(List ,inner)
     (let ((type (capitolato--type inner)))
       (and type `((lista . ,type)))))))

(defun capitolato--operation (form)
  "What the operation FORM takes, and what it gives: (TYPES TYPE), as data."
  (let* ((said (pcase (capitolato--datum (nth 2 form))
                 (`(→ . ,types) types)
                 (type (list type))))
         (types (seq-map #'capitolato--type said)))
    (unless (seq-every-p #'identity types)
      (capitolato--fail (nth 2 form) "an operation takes and gives types with a name, or lists of them"))
    (list (butlast types) (car (last types)))))

(defun capitolato--term (claimed bound syntax)
  "The term SYNTAX as data.
CLAIMED is an alist from the operations to how many things each takes, and
BOUND are the binders."
  (let ((parts (cdr (capitolato--parts syntax)))
        (inside (lambda (inner) (capitolato--term claimed bound inner))))
    (pcase (capitolato--datum syntax)
      ((and (pred natnump) number) `((valore . ,number)))
      ('true '((valore . t)))
      ('false '((valore . :false)))
      ((and (pred symbolp) name (guard (assq name bound))) `((nome . ,(symbol-name name))))
      ((and (pred capitolato--word-p) (app symbol-name "nil")) '((lista . [])))
      (`(list . ,_) `((lista . ,(vconcat (seq-map inside parts)))))
      ;; What is put before a list that is written, is of it; and before another, it is one more list.
      (`(:: ,_ ,_)
       (pcase (seq-map inside parts)
         (`(,first ((lista . ,rest))) `((lista . ,(vconcat (list first) rest))))
         (`(,first ,rest) `((op . "++") (di . ,(vector `((lista . ,(vector first))) rest))))))
      ((or `(,(and op (pred symbolp)) . ,_) (and op (pred symbolp)))
       (pcase (alist-get op '((+ . 2) (++ . 2) (length . 1)) (alist-get op claimed))
         ('nil (capitolato--fail syntax "`%s' is not claimed here, and not every language has it" op))
         ((pred (= (length parts)))
          `((op . ,(symbol-name op))
            (di . ,(vconcat (seq-map inside parts)))))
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

;; A law is made of what is compared, and of names.  Where it comes from says who gives a name:
;;
;;   a law PROMISES what it says, and what a → ends with;
;;   it SUPPOSES the conditions of a →, and what is under a ¬ is the other way round.
;;
;; `For every one' that is promised, or `there is one' that is supposed, is a case: it is drawn, for
;; nobody can choose it.  `There is one' that is promised is given by the project, from what is
;; bound around it, as a proof would: a test does not look for it.  `For every one' that is
;; supposed is given too: the one of which it is not true, if there is one.  So, on a case, a law
;; that is green is true of that case, whatever the project gives: it cannot help a wrong program.
;;
;; With no more names to bind, what is left is made of →, ×, Either and ¬ of comparisons.
;;
;; In the words of logic: the law in prenex form, with a function of Skolem for each `there is one'.
;; To bring out what is supposed of every one is of classical logic, and not of Bottega: a test that
;; passes is no proof there.

(defun capitolato--bind (claimed binders scope syntax name type kind)
  "BINDERS with one more, at SYNTAX: NAME, of TYPE.
KIND is `case', if it is drawn; if the project gives it, from the names in
SCOPE, it is `witness', or `against' if something is not true of it.
A name has one origin in a law, so NAME is not in BINDERS, nor in CLAIMED."
  (cond ((assq name claimed)
         (capitolato--fail syntax "`%s' is claimed already: a case has a name of its own" name))
        ((assq name binders)
         (capitolato--fail syntax "`%s' is bound already: in a law a name has one origin" name)))
  (append binders (list (list name type kind (seq-map #'car scope)))))

(defun capitolato--not (formula)
  "That FORMULA, data, is not true, as data."
  (pcase formula
    (`((uguali . ,sides)) `((diversi . ,sides)))
    (`((diversi . ,sides)) `((uguali . ,sides)))
    (`((non . ,it)) it)
    (_ `((non . ,formula)))))

(defun capitolato--under (claimed binders scope promised binder rest)
  "What REST says, where one more name is in SCOPE: that of BINDER.
BINDER is (SYNTAX NAME TYPE KIND), as in `capitolato--bind'.  CLAIMED, BINDERS
and PROMISED are those of `capitolato--formula'."
  (pcase-let ((`(,syntax ,name ,type ,kind) binder))
    (capitolato--formula claimed
                         (capitolato--bind claimed binders scope syntax name type kind)
                         (append scope (list (list name type)))
                         promised
                         rest)))

(defun capitolato--each (claimed binders scope all)
  "What each of ALL says, (PROMISED SYNTAX): (FORMULAS BINDERS).
The others are those of `capitolato--formula'."
  (seq-reduce (pcase-lambda (`(,formulas ,binders) `(,promised ,syntax))
                (pcase-let ((`(,formula ,binders)
                             (capitolato--formula claimed binders scope promised syntax)))
                  (list (append formulas (list formula)) binders)))
              all
              (list nil binders)))

(defun capitolato--formula (claimed binders scope promised syntax)
  "What SYNTAX says, as data in which no name is bound: (FORMULA BINDERS).
CLAIMED is that of `capitolato--term'.  BINDERS are the names bound until now
in the law, each (NAME TYPE KIND FROM), as in `capitolato--bind', and those of
SYNTAX are added.  SCOPE are the ones that SYNTAX can name, (NAME TYPE).
PROMISED is whether the law promises it, or supposes it."
  (let ((parts (cdr (capitolato--parts syntax))))
    (pcase (capitolato--datum syntax)
      (`(≡ ,_ ,_) (list `((uguali . ,(capitolato--equality claimed scope syntax))) binders))
      ('⊤ (list '((vero . t)) binders))
      ('⊥ (list '((vero . :false)) binders))
      (`(¬ ,_)
       (pcase-let ((`(,formula ,binders)
                    (capitolato--formula claimed binders scope (not promised) (car parts))))
         (list (capitolato--not formula) binders)))
      (`(→ ,_ ,_ . ,_)
       (pcase-let ((`(,formulas ,binders)
                    (capitolato--each claimed binders scope
                                      (append (seq-map (lambda (it) (list (not promised) it)) (butlast parts))
                                              (list (list promised (car (last parts))))))))
         (list `((se . ,(vconcat (butlast formulas))) (allora . ,(car (last formulas)))) binders)))
      (`(,(and word (or '× 'Either)) ,_ ,_)
       (pcase-let ((`(,formulas ,binders)
                    (capitolato--each claimed binders scope
                                      (seq-map (lambda (it) (list promised it)) parts))))
         (list (list (cons (if (eq word '×) 'e 'o) (vconcat formulas))) binders)))
      (`(Π () ,_) (capitolato--formula claimed binders scope promised (nth 1 parts)))
      (`(Π ,_ ,_)
       (pcase-let* ((`(,binder . ,others) (capitolato--parts (car parts)))
                    (here (lambda (inside) (bottega--stx inside (bottega--stx-loc syntax))))
                    (rest (funcall here (list (car (capitolato--parts syntax)) (funcall here others) (nth 1 parts)))))
         (pcase (capitolato--datum binder)
           (`(,(and name (pred symbolp)) ,(app capitolato--type (and type (pred identity))))
            (capitolato--under claimed binders scope promised (list binder name type (if promised 'case 'against)) rest))
           (_ (capitolato--fail binder "a case is (NAME TYPE), with the name of a type, or a list of one")))))
      (`(Σ ,(app capitolato--type (and type (pred identity))) (λ (,(and name (pred symbolp))) ,_))
       (capitolato--under claimed binders scope promised (list syntax name type (if promised 'witness 'case))
                          (nth 2 (capitolato--parts (nth 1 parts)))))
      (`(Σ . ,_)
       (capitolato--fail syntax "what there is, is (Σ TYPE (λ (NAME) ...)), with the name of a type, or a list of one"))
      (_ (capitolato--fail
          syntax "cases cannot say that this is false: it is said with Π, Σ, →, ¬, ×, Either and ≡")))))

(defun capitolato--both (formula)
  "FORMULA, a condition, as those that have to hold: two for an `and'."
  (pcase formula
    (`((e . ,both)) (seq-mapcat #'capitolato--both both))
    (_ (list formula))))

(defun capitolato--proofs (conditions formula)
  "What has to be tried for FORMULA to be true under CONDITIONS.
Each is (CONDITIONS END).  They are more than one for an `and': each is tried
on its cases, and it is counted of how many of them it speaks."
  (pcase formula
    (`((se . ,more) (allora . ,end))
     (capitolato--proofs (append conditions (seq-mapcat #'capitolato--both more)) end))
    (`((e . ,both)) (seq-mapcat (lambda (it) (capitolato--proofs conditions it)) both))
    (_ (list (list conditions formula)))))

;;;; A law as data

(defun capitolato--named (data)
  "The names that DATA, formulas and terms, names."
  (pcase data
    ((pred vectorp) (seq-mapcat #'capitolato--named data))
    (`((nome . ,name)) (list (intern name)))
    ((pred consp) (seq-mapcat (lambda (it) (and (consp it) (capitolato--named (cdr it)))) data))))

(defun capitolato--needed (binders names)
  "Those of BINDERS that the project gives and that NAMES need, in their order.
One is needed if it is in NAMES, or if another that is needed is given from it."
  (cadr (seq-reduce (pcase-lambda (`(,names ,needed) `(,name ,type ,kind ,from))
                      (if (and (not (eq kind 'case)) (memq name names))
                          (list (append from names) (cons (list name type kind from) needed))
                        (list names needed)))
                    (reverse binders)
                    (list names nil))))

(defun capitolato--given (binders conditions)
  "BINDERS, that the project gives, and CONDITIONS, as data: (GIVEN CONDITIONS).
A condition comes before what is given, unless it names it: so the project is
asked only for the cases of which the law speaks.  Each says after how many."
  (let* ((names (seq-map #'car binders))
         (level (lambda (condition)
                  (seq-reduce (lambda (most name) (max most (1+ (or (seq-position names name) -1))))
                              (capitolato--named condition)
                              0))))
    (list (vconcat
           (seq-map-indexed
            (pcase-lambda (`(,name ,type ,kind ,from) index)
              `((dato . ,(symbol-name name))
                (tipo . ,type)
                (smentisce . ,(if (eq kind 'against) t :false))
                (da . ,(vconcat (seq-map #'symbol-name from)))
                (dopo . ,(seq-count (lambda (it) (<= (funcall level it) index)) conditions))))
            binders))
          (vconcat (seq-sort-by level #'< conditions)))))

(defun capitolato--laws (claimed form)
  "The law FORM as data: one, or one for each thing that has to be tried.
CLAIMED is that of `capitolato--term'."
  (pcase-let* ((`(,_ ,law ,body ,_) form)
               (`(,formula ,binders) (capitolato--formula claimed nil nil t body))
               (named (capitolato--named formula))
               ;; The project gives a name from those around it that the law names again.
               (binders (seq-map (pcase-lambda (`(,name ,type ,kind ,from))
                                   (list name type kind (seq-filter (lambda (it) (memq it named)) from)))
                                 binders))
               (proofs (capitolato--proofs nil formula)))
    (seq-map-indexed
     (pcase-lambda (`(,conditions ,end) index)
       (pcase-let ((`(,given ,conditions)
                    (capitolato--given
                     (capitolato--needed binders (append (capitolato--named (vconcat conditions))
                                                         (capitolato--named end)))
                     conditions)))
         `((legge . ,(symbol-name law))
           ,@(and (cdr proofs) `((parte . ,(1+ index))))
           (per-ogni . ,(vconcat (seq-keep (pcase-lambda (`(,name ,type ,kind ,_))
                                             (and (eq kind 'case)
                                                  (vector (symbol-name name) type)))
                                           binders)))
           (se . ,conditions)
           ,@(and (not (seq-empty-p given)) `((dati . ,given)))
           ,@end)))
     proofs)))

(defun capitolato--plain-p (law)
  "Whether LAW, data, is said as every law was at first.
It is one thing to try, of some case, and nothing is given.  Its end is that two
things are the same, and its conditions that they are, or that they are not."
  (and (not (seq-empty-p (alist-get 'per-ogni law)))
       (not (alist-get 'dati law))
       (not (alist-get 'parte law))
       (alist-get 'uguali law)
       (seq-every-p (lambda (it) (or (alist-get 'uguali it) (alist-get 'diversi it)))
                    (alist-get 'se law))))

(defun capitolato--lists-p (data)
  "Whether there is a list in DATA, types or terms."
  (pcase data
    ((pred vectorp) (seq-some #'capitolato--lists-p data))
    (`(lista . ,_) t)
    (`(op . "length") t)
    ((pred consp) (or (capitolato--lists-p (car data)) (capitolato--lists-p (cdr data))))))

(defun capitolato--data (name forms above)
  "FORMS, those of the specification NAME, as data.
ABOVE gives of the syntax of a law what is above it in a design: an alist.
The version is the first that can say them: 1 if there are no lists, and every
law is said as every law was at first; so who reads only those reads what it
always read."
  (let* ((claimed (seq-map (lambda (form) (cons (cadr form) (length (car (capitolato--operation form)))))
                           (capitolato--of '(operation) forms)))
         (laws (seq-mapcat (lambda (law)
                             (let ((above (funcall above (nth 3 law))))
                               (seq-map (lambda (it) (append it above)) (capitolato--laws claimed law))))
                           (capitolato--of '(law) forms)))
         (operations (seq-map (lambda (form)
                                (pcase-let ((`(,takes ,gives) (capitolato--operation form)))
                                  `((op . ,(symbol-name (cadr form)))
                                    (prende . ,(vconcat takes))
                                    (dà . ,gives))))
                              (capitolato--of '(operation) forms))))
    ;; A test has the name of its section and its own.
    (seq-reduce (lambda (names form)
                  (let ((name (list (alist-get 'sezione (funcall above (nth 3 form))) (cadr form))))
                    (when (member name names)
                      (capitolato--fail (nth 3 form) "`%s' is claimed already" (cadr form)))
                    (cons name names)))
                (capitolato--of '(law) forms)
                nil)
    `((capitolato . ,(if (and (seq-every-p #'capitolato--plain-p laws)
                              (not (capitolato--lists-p (list operations laws))))
                         1 2))
      (specifica . ,name)
      (tipi . ,(vconcat (seq-map (lambda (form) (symbol-name (cadr form)))
                                 (capitolato--of '(type) forms))))
      (operazioni . ,(vconcat operations))
      (leggi . ,(vconcat laws)))))

;;;; A design in Org

(defun capitolato--plain (lines)
  "LINES of Org, a paragraph, as one text without its marks; nil if there are none."
  (and lines
       (replace-regexp-in-string "\\([=~*]\\)\\([^ =~*]\\|[^ =~*][^=~*]*[^ =~*]\\)\\1" "\\2"
                                 (string-join (seq-map #'string-trim lines) " "))))

(defun capitolato--org-lines (text)
  "The lines of TEXT, an Org file, as what is of a specification.
Each is (LINE HEADING SENTENCE).  LINE is empty where it is not in a block of
capitolato, so that each has the number it has in the file.  HEADING is the one
it is under, and SENTENCE the paragraph right above its block; or nil."
  (pcase-let ((case-fold-search t)
              (`(,lines . ,_)
               (seq-reduce
                ;; ABOVE is a paragraph, its lines, and OPEN whether the next line can be of it.
                (pcase-lambda (`(,lines ,heading ,in ,above ,open) line)
                  (let ((outside (cons (list "" heading nil) lines)))
                    (cond ((and in (string-match-p "\\`[ \t]*#\\+end_src" line)) (list outside heading nil nil nil))
                          (in (list (cons (list line heading (capitolato--plain above)) lines) heading t above nil))
                          ((string-match "\\`\\*+ +\\(.*?\\) *\\'" line)
                           (let ((heading (string-trim (match-string 1 line) "=" "=")))
                             (list (cons (list "" heading nil) lines) heading nil nil nil)))
                          ((string-match-p "\\`[ \t]*#\\+begin_src +capitolato\\_>" line)
                           (list outside heading t above nil))
                          ((string-blank-p line) (list outside heading nil above nil))
                          ;; A table, a list or a block is no sentence.
                          ((string-match-p "\\`[ \t]*\\([|#]\\|[-+] \\|[0-9]+[.)] \\)" line)
                           (list outside heading nil nil nil))
                          (t (list outside heading nil (append (and open above) (list line)) t)))))
                (split-string text "\n")
                (list nil nil nil nil nil))))
    (reverse lines)))

(defun capitolato-read (text name)
  "The specification TEXT, whose file is NAME, as data; or an error.
If NAME is of an Org file, it is what the blocks of capitolato in it say, and
each law has its heading and its sentence."
  (let* ((lines (and (string-suffix-p ".org" name) (capitolato--org-lines text)))
         (text (if lines (string-join (seq-map #'car lines) "\n") text)))
    (capitolato--data
     name
     (capitolato--sensible (seq-map #'capitolato--form (bottega-read-forms text name)))
     (lambda (syntax)
       (pcase (nth (1- (aref (bottega--stx-loc syntax) 2)) lines)
         (`(,_ ,heading ,sentence)
          (append (and heading `((sezione . ,heading))) (and sentence `((frase . ,sentence))))))))))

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
