;;; scorta-leggi.el --- Generato da scorta.capitolato, non si cambia a mano  -*- lexical-binding: t; -*-

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'sinopia-law)

(cl-defun scorta-leggi (&key (vuota (error "Manca :vuota"))
                             (metti (error "Manca :metti"))
                             (carica (error "Manca :carica"))
                             (togli (error "Manca :togli"))
                             (quanto (error "Manca :quanto"))
                             (presente (error "Manca :presente"))
                             (caso-nome (error "Manca :caso-nome"))
                             (caso-scorta (error "Manca :caso-scorta"))
                             (caso-quantità (error "Manca :caso-quantità"))
                             (caso-prima (error "Manca :caso-prima"))
                             (caso-dopo (error "Manca :caso-dopo")))
  "Le leggi di scorta.capitolato, per ciò che dà il progetto.
Ognuna è una lista: la legge, se parla di un caso, e che cosa deve capitare."
  (list
   (list (sinopia-law 'vuota-è-zero
                      "Da scorta.capitolato."
                      (list caso-nome)
                      (lambda (nome)
                        (equal (funcall quanto (funcall vuota) nome) 0)))
         (lambda (_nome) t)
         (list))
   (list (sinopia-law 'messo-si-ritrova
                      "Da scorta.capitolato."
                      (list caso-scorta caso-nome caso-quantità)
                      (lambda (scorta nome quantità)
                        (equal (funcall quanto (funcall metti scorta nome quantità) nome) quantità)))
         (lambda (_scorta _nome _quantità) t)
         (list))
   (list (sinopia-law 'tolto-è-zero
                      "Da scorta.capitolato."
                      (list caso-scorta caso-nome)
                      (lambda (scorta nome)
                        (equal (funcall quanto (funcall togli scorta nome) nome) 0)))
         (lambda (_scorta _nome) t)
         (list
          (cons "(funcall presente scorta nome)"
                (lambda (scorta nome) (funcall presente scorta nome)))))
   (list (sinopia-law 'mettere-lascia-gli-altri
                      "Da scorta.capitolato."
                      (list caso-scorta caso-nome caso-nome caso-quantità)
                      (lambda (scorta nome altro quantità)
                        (or (equal nome altro)
                            (equal (funcall quanto (funcall metti scorta nome quantità) altro) (funcall quanto scorta altro)))))
         (lambda (_scorta nome altro _quantità) (not (equal nome altro)))
         (list
          (cons "(not (equal (funcall quanto scorta altro) 0))"
                (lambda (scorta _nome altro _quantità) (not (equal (funcall quanto scorta altro) 0))))))
   (list (sinopia-law 'togliere-lascia-gli-altri
                      "Da scorta.capitolato."
                      (list caso-scorta caso-nome caso-nome)
                      (lambda (scorta nome altro)
                        (or (equal nome altro)
                            (equal (funcall quanto (funcall togli scorta nome) altro) (funcall quanto scorta altro)))))
         (lambda (_scorta nome altro) (not (equal nome altro)))
         (list
          (cons "(not (equal (funcall quanto scorta altro) 0))"
                (lambda (scorta _nome altro) (not (equal (funcall quanto scorta altro) 0))))
          (cons "(funcall presente scorta nome)"
                (lambda (scorta nome _altro) (funcall presente scorta nome)))))
   (list (sinopia-law 'caricare-somma
                      "Da scorta.capitolato."
                      (list caso-scorta caso-nome caso-quantità)
                      (lambda (scorta nome quantità)
                        (equal (funcall quanto (funcall carica scorta nome quantità) nome) (+ (funcall quanto scorta nome) quantità))))
         (lambda (_scorta _nome _quantità) t)
         (list))
   (list (sinopia-law 'l-ordine-non-conta
                      "Da scorta.capitolato."
                      (list caso-scorta caso-nome caso-nome caso-prima caso-dopo)
                      (lambda (scorta nome altro prima dopo)
                        (or (equal nome altro)
                            (equal (funcall quanto (funcall metti (funcall metti scorta nome prima) altro dopo) nome) (funcall quanto (funcall metti (funcall metti scorta altro dopo) nome prima) nome)))))
         (lambda (_scorta nome altro _prima _dopo) (not (equal nome altro)))
         (list))
   (list (sinopia-law 'assente-è-zero
                      "Da scorta.capitolato."
                      (list caso-scorta caso-nome)
                      (lambda (scorta nome)
                        (or (funcall presente scorta nome)
                            (equal (funcall quanto scorta nome) 0))))
         (lambda (scorta nome) (not (funcall presente scorta nome)))
         (list))
   (list (sinopia-law 'messo-è-presente
                      "Da scorta.capitolato."
                      (list caso-scorta caso-nome caso-quantità)
                      (lambda (scorta nome quantità)
                        (or (equal quantità 0)
                            (funcall presente (funcall metti scorta nome quantità) nome))))
         (lambda (_scorta _nome quantità) (not (equal quantità 0)))
         (list))))

(defun scorta-leggi-rare (law speaks-p situations)
  "Ciò che di SITUATIONS capita in meno di un caso su 20.
I casi sono quelli di LAW di cui la legge parla, secondo SPEAKS-P."
  (let* ((tally (sinopia-law-tally
                 law
                 (lambda (&rest arguments)
                   (and (apply speaks-p arguments)
                        (cons 'case
                              (seq-keep (pcase-lambda (`(,words . ,happens-p))
                                          (and (apply happens-p arguments) words))
                                        situations))))))
         (often (lambda (class) (alist-get class tally 0 nil #'equal))))
    (seq-filter (lambda (words) (< (* 20 (funcall often words)) (funcall often 'case)))
                (seq-map #'car situations))))

(defun scorta-leggi-ert (laws)
  "Fa di LAWS, le leggi con le loro situazioni, dei test di ERT."
  (seq-do
   (pcase-lambda (`(,law ,speaks-p ,situations))
     (let ((name (intern (format "%s-si-prova" (sinopia-law-name law)))))
       (sinopia-law-ert law)
       (when situations
         (ert-set-test
          name
          (make-ert-test
           :name name
           :documentation "I casi provano la legge: ciò che deve capitare capita."
           :body (lambda () (should (equal (scorta-leggi-rare law speaks-p situations) nil))))))))
   laws))

(provide 'scorta-leggi)
;;; scorta-leggi.el ends here
