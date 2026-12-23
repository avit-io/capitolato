;;; magazzino-test.el --- Un magazzino che è una alist, provato  -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'seq)
(require 'sinopia-law)
(require 'scorta-leggi)

(defun magazzino-carica (magazzino nome quantità)
  "MAGAZZINO con altre QUANTITÀ di NOME."
  (magazzino-metti magazzino nome (+ quantità (magazzino-quanto magazzino nome))))

(defun magazzino-metti (magazzino nome quantità)
  "MAGAZZINO con QUANTITÀ di NOME."
  (cons (cons nome quantità) (magazzino-togli magazzino nome)))

(defun magazzino-togli (magazzino nome)
  "MAGAZZINO senza NOME."
  (seq-remove (pcase-lambda (`(,altro . ,_)) (equal altro nome)) magazzino))

(defun magazzino-quanto (magazzino nome)
  "Quanto c'è di NOME in MAGAZZINO."
  (alist-get nome magazzino 0 nil #'equal))

;;;; Che cosa vogliono dire, qui, le parole di scorta.capitolato

(defconst scorta-nuova nil)
(defalias 'scorta-metti #'magazzino-metti)
(defalias 'scorta-carica #'magazzino-carica)
(defalias 'scorta-togli #'magazzino-togli)
(defalias 'scorta-quanto #'magazzino-quanto)
(defalias 'scorta-vuota-p #'null)

(defun scorta-presente-p (scorta nome)
  "Se in SCORTA c'è NOME."
  (assoc nome scorta))

(defun scorta-nomi (scorta)
  "I nomi che ci sono in SCORTA."
  (seq-map #'car scorta))

(defun scorta-uno-di-ognuno (scorta nomi)
  "SCORTA con uno in più di ognuno di NOMI."
  (seq-reduce (lambda (scorta nome) (magazzino-carica scorta nome 1)) nomi scorta))

(defun scorta-avvisa (nome)
  "La mossa di avvisare che NOME manca."
  (list 'avvisa nome))

(defun scorta-ordina (nome quantità)
  "La mossa di ordinare QUANTITÀ di NOME."
  (list 'ordina nome quantità))

(defun scorta-da-fare (scorta nome)
  "Ciò che c'è da fare per NOME in SCORTA, nell'ordine."
  (unless (scorta-presente-p scorta nome) (list (scorta-avvisa nome) (scorta-ordina nome 10))))

;;;; Da dove si pescano i casi

(defun scorta-gen-nome ()
  "Un generatore di nomi."
  (sinopia-gen-element '("viti" "dadi" "chiodi")))

(defun scorta-gen-scorta ()
  "Un generatore di scorte: ciò che resta dopo averci messo delle cose."
  (sinopia-gen-map
   (lambda (righe)
     (seq-reduce (pcase-lambda (scorta `(,nome ,quantità)) (magazzino-metti scorta nome quantità)) righe nil))
   (sinopia-gen-list (sinopia-gen-tuple (list (scorta-gen-nome) (sinopia-gen-nat))))))

(defalias 'scorta-gen-quantità #'sinopia-gen-nat)
(defalias 'scorta-gen-prima #'sinopia-gen-nat)
(defalias 'scorta-gen-dopo #'sinopia-gen-nat)

(defun scorta-gen-primi ()
  "Un generatore di elenchi di nomi."
  (sinopia-gen-list (scorta-gen-nome)))

(defalias 'scorta-gen-altri #'scorta-gen-primi)

;;;; Ciò che le leggi dicono che c'è

(defalias 'scorta-nome-se-non-è-vuota-qualcosa-c-è #'caar)
(defalias 'scorta-nome-una-con-due-cose #'caar)

(defun scorta-nome-se-niente-c-è-è-vuota (scorta)
  "Un nome che c'è in SCORTA; o uno qualunque, se è vuota."
  (or (caar scorta) "viti"))

(defun scorta-scorta-una-con-due-cose ()
  "Una scorta con due cose."
  '(("viti" . 3) ("dadi" . 5)))

(defun scorta-altro-una-con-due-cose (scorta _nome)
  "La seconda cosa di SCORTA."
  (car (nth 1 scorta)))

(defun scorta-prima-di-lui-chi-c-è-è-in-elenco (scorta nome)
  "I nomi di SCORTA che vengono prima di NOME."
  (seq-take-while (lambda (altro) (not (equal altro nome))) (scorta-nomi scorta)))

(defun scorta-dopo-di-lui-chi-c-è-è-in-elenco (scorta _nome prima)
  "I nomi di SCORTA che vengono dopo quelli di PRIMA e quello che li segue."
  (seq-drop (scorta-nomi scorta) (1+ (length prima))))

;;;; Rotti apposta, uno alla volta: se passano lo stesso, è il traduttore a non andare

(pcase (getenv "ROTTO")
  ("dimentica" (defalias 'scorta-metti (lambda (_ nome quantità) (list (cons nome quantità)))))
  ("non-toglie" (defalias 'scorta-togli (lambda (scorta _) scorta)))
  ("toglie-tutto" (defalias 'scorta-togli #'ignore))
  ("sostituisce" (defalias 'scorta-carica #'magazzino-metti))
  ("mai" (defalias 'scorta-presente-p #'ignore))
  ("sempre" (defalias 'scorta-presente-p #'always))
  ("mai-vuota" (defalias 'scorta-vuota-p #'ignore))
  ("al-contrario" (let ((da-fare (symbol-function 'scorta-da-fare)))
                    (defalias 'scorta-da-fare (lambda (scorta nome) (reverse (funcall da-fare scorta nome))))))
  ("salta-uno" (defalias 'scorta-nomi (lambda (scorta) (seq-map #'car (cdr scorta)))))
  ("solo-il-primo" (let ((tutti (symbol-function 'scorta-uno-di-ognuno)))
                     (defalias 'scorta-uno-di-ognuno
                       (lambda (scorta nomi) (funcall tutti scorta (seq-take nomi 1))))))
  ;; Qui il programma è giusto, ed è rotto ciò che gli sta intorno.
  ("nome-sbagliato" (defalias 'scorta-nome-se-non-è-vuota-qualcosa-c-è (lambda (_) "bulloni")))
  ("casi-poveri" (defalias 'scorta-gen-scorta (lambda () (sinopia-gen-element '(nil))))))

(seq-do #'scorta-leggi-ert (scorta-leggi))

(provide 'magazzino-test)
;;; magazzino-test.el ends here
