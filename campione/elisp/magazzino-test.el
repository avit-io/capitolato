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

(defconst magazzino-test-nome (sinopia-gen-element '("viti" "dadi" "chiodi")))

(defconst magazzino-test-scorta
  (sinopia-gen-map
   (lambda (righe)
     (seq-reduce (pcase-lambda (magazzino `(,nome ,quantità)) (magazzino-metti magazzino nome quantità))
                 righe nil))
   (sinopia-gen-list (sinopia-gen-tuple (list magazzino-test-nome (sinopia-gen-nat))))))

(defconst magazzino-test-rotti
  (list (list "dimentica" :metti (lambda (_ nome quantità) (list (cons nome quantità))))
        (list "non-toglie" :togli (lambda (magazzino _) magazzino))
        (list "toglie-tutto" :togli (lambda (_ _) nil))
        (list "sostituisce" :carica #'magazzino-metti)
        (list "mai" :presente #'ignore)
        (list "sempre" :presente #'always)
        (list "mai-vuota" :vuota #'ignore)
        ;; Qui il programma è giusto, ed è rotto ciò che gli sta intorno.
        (list "nome-sbagliato" :nome-se-non-è-vuota-qualcosa-c-è (lambda (_) "bulloni"))
        (list "casi-poveri" :caso-scorta (sinopia-gen-element '(nil))))
  "Rotti apposta, uno alla volta.
Se passano lo stesso, è il traduttore a non andare.")

;; Di due valori per la stessa chiave conta il primo: ciò che è rotto viene prima.
(scorta-leggi-ert
 (apply #'scorta-leggi
        (append (alist-get (getenv "ROTTO") magazzino-test-rotti nil nil #'equal)
                (list :nuova (lambda () nil)
                      :metti #'magazzino-metti
                      :carica #'magazzino-carica
                      :togli #'magazzino-togli
                      :quanto #'magazzino-quanto
                      :presente (lambda (magazzino nome) (assoc nome magazzino))
                      :vuota #'null
                      ;; Ciò che le leggi dicono che c'è.
                      :nome-se-non-è-vuota-qualcosa-c-è #'caar
                      :nome-se-niente-c-è-è-vuota (lambda (magazzino) (or (caar magazzino) "viti"))
                      :scorta-una-con-due-cose (lambda () '(("viti" . 3) ("dadi" . 5)))
                      :nome-una-con-due-cose #'caar
                      :altro-una-con-due-cose (lambda (magazzino _) (car (nth 1 magazzino)))
                      :caso-nome magazzino-test-nome
                      :caso-scorta magazzino-test-scorta
                      :caso-quantità (sinopia-gen-nat)
                      :caso-prima (sinopia-gen-nat)
                      :caso-dopo (sinopia-gen-nat)))))

(provide 'magazzino-test)
;;; magazzino-test.el ends here
