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

(defun magazzino-test-da-fare (magazzino nome)
  "Ciò che c'è da fare per NOME in MAGAZZINO, nell'ordine."
  (unless (assoc nome magazzino) (list (list 'avvisa nome) (list 'ordina nome 10))))

(defun magazzino-test-uno-di-ognuno (magazzino nomi)
  "MAGAZZINO con uno in più di ognuno di NOMI."
  (seq-reduce (lambda (magazzino nome) (magazzino-carica magazzino nome 1)) nomi magazzino))

(defconst magazzino-test-rotti
  (list (list "dimentica" :metti (lambda (_ nome quantità) (list (cons nome quantità))))
        (list "non-toglie" :togli (lambda (magazzino _) magazzino))
        (list "toglie-tutto" :togli (lambda (_ _) nil))
        (list "sostituisce" :carica #'magazzino-metti)
        (list "mai" :presente #'ignore)
        (list "sempre" :presente #'always)
        (list "mai-vuota" :vuota #'ignore)
        (list "al-contrario" :da-fare (lambda (magazzino nome) (reverse (magazzino-test-da-fare magazzino nome))))
        (list "salta-uno" :nomi (lambda (magazzino) (seq-map #'car (cdr magazzino))))
        (list "solo-il-primo" :uno-di-ognuno (lambda (magazzino nomi)
                                               (magazzino-test-uno-di-ognuno magazzino (seq-take nomi 1))))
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
                      :nomi (lambda (magazzino) (seq-map #'car magazzino))
                      :uno-di-ognuno #'magazzino-test-uno-di-ognuno
                      :avvisa (lambda (nome) (list 'avvisa nome))
                      :ordina (lambda (nome quantità) (list 'ordina nome quantità))
                      :da-fare #'magazzino-test-da-fare
                      ;; Ciò che le leggi dicono che c'è.
                      :nome-se-non-è-vuota-qualcosa-c-è #'caar
                      :nome-se-niente-c-è-è-vuota (lambda (magazzino) (or (caar magazzino) "viti"))
                      :scorta-una-con-due-cose (lambda () '(("viti" . 3) ("dadi" . 5)))
                      :prima-di-lui-chi-c-è-è-in-elenco
                      (lambda (magazzino nome) (seq-take-while (lambda (it) (not (equal it nome)))
                                                               (seq-map #'car magazzino)))
                      :dopo-di-lui-chi-c-è-è-in-elenco
                      (lambda (magazzino _ prima) (seq-drop (seq-map #'car magazzino) (1+ (length prima))))
                      :nome-una-con-due-cose #'caar
                      :altro-una-con-due-cose (lambda (magazzino _) (car (nth 1 magazzino)))
                      :caso-nome magazzino-test-nome
                      :caso-primi (sinopia-gen-list magazzino-test-nome)
                      :caso-altri (sinopia-gen-list magazzino-test-nome)
                      :caso-scorta magazzino-test-scorta
                      :caso-quantità (sinopia-gen-nat)
                      :caso-prima (sinopia-gen-nat)
                      :caso-dopo (sinopia-gen-nat)))))

(provide 'magazzino-test)
;;; magazzino-test.el ends here
