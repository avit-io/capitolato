;;; scorta-leggi.el --- Generato da scorta.capitolato, non si cambia a mano  -*- lexical-binding: t; -*-

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'sinopia-law)

(cl-defun scorta-leggi (&key (nuova (error "Manca :nuova"))
                             (metti (error "Manca :metti"))
                             (carica (error "Manca :carica"))
                             (togli (error "Manca :togli"))
                             (quanto (error "Manca :quanto"))
                             (presente (error "Manca :presente"))
                             (caso-nome (error "Manca :caso-nome"))
                             (caso-scorta (error "Manca :caso-scorta"))
                             (caso-quantità (error "Manca :caso-quantità"))
                             (caso-prima (error "Manca :caso-prima"))
                             (caso-dopo (error "Manca :caso-dopo"))
                             (ogni-nome (error "Manca :ogni-nome"))
                             (ogni-scorta (error "Manca :ogni-scorta")))
  "Le leggi di scorta.capitolato, per ciò che dà il progetto.
Ognuna è una lista: la legge, e se parla di un caso."
  (list
   (list (sinopia-law 'scorta/una-nuova-è-vuota
                      "Da scorta.capitolato."
                      (list caso-nome)
                      (lambda (nome)
                        (equal (funcall quanto (funcall nuova) nome) 0)))
         #'always)
   (list (sinopia-law 'scorta/messo-si-ritrova
                      "Da scorta.capitolato."
                      (list caso-scorta caso-nome caso-quantità)
                      (lambda (scorta nome quantità)
                        (equal (funcall quanto (funcall metti scorta nome quantità) nome) quantità)))
         #'always)
   (list (sinopia-law 'scorta/tolto-è-zero
                      "Da scorta.capitolato."
                      (list caso-scorta caso-nome)
                      (lambda (scorta nome)
                        (or (not (funcall presente scorta nome))
                            (equal (funcall quanto (funcall togli scorta nome) nome) 0))))
         (lambda (scorta nome) (funcall presente scorta nome)))
   (list (sinopia-law 'scorta/mettere-lascia-gli-altri
                      "Da scorta.capitolato."
                      (list caso-scorta caso-nome caso-nome caso-quantità)
                      (lambda (scorta nome altro quantità)
                        (or (not (and (not (equal nome altro)) (funcall presente scorta altro)))
                            (equal (funcall quanto (funcall metti scorta nome quantità) altro) (funcall quanto scorta altro)))))
         (lambda (scorta nome altro _quantità) (and (not (equal nome altro)) (funcall presente scorta altro))))
   (list (sinopia-law 'scorta/mettere-non-ne-porta-altri
                      "Da scorta.capitolato."
                      (list caso-scorta caso-nome caso-nome caso-quantità)
                      (lambda (scorta nome altro quantità)
                        (or (not (and (not (equal nome altro)) (not (funcall presente scorta altro))))
                            (not (funcall presente (funcall metti scorta nome quantità) altro)))))
         (lambda (scorta nome altro _quantità) (and (not (equal nome altro)) (not (funcall presente scorta altro)))))
   (list (sinopia-law 'scorta/togliere-lascia-gli-altri
                      "Da scorta.capitolato."
                      (list caso-scorta caso-nome caso-nome)
                      (lambda (scorta nome altro)
                        (or (not (and (not (equal nome altro)) (funcall presente scorta altro)))
                            (equal (funcall quanto (funcall togli scorta nome) altro) (funcall quanto scorta altro)))))
         (lambda (scorta nome altro) (and (not (equal nome altro)) (funcall presente scorta altro))))
   (list (sinopia-law 'scorta/caricare-somma
                      "Da scorta.capitolato."
                      (list caso-scorta caso-nome caso-quantità)
                      (lambda (scorta nome quantità)
                        (equal (funcall quanto (funcall carica scorta nome quantità) nome) (+ (funcall quanto scorta nome) quantità))))
         #'always)
   (list (sinopia-law 'scorta/l-ordine-non-conta
                      "Da scorta.capitolato."
                      (list caso-scorta caso-nome caso-nome caso-prima caso-dopo)
                      (lambda (scorta nome altro prima dopo)
                        (or (equal nome altro)
                            (equal (funcall quanto (funcall metti (funcall metti scorta nome prima) altro dopo) nome) (funcall quanto (funcall metti (funcall metti scorta altro dopo) nome prima) nome)))))
         (lambda (_scorta nome altro _prima _dopo) (not (equal nome altro))))
   (list (sinopia-law 'scorta/assente-è-zero
                      "Da scorta.capitolato."
                      (list caso-scorta caso-nome)
                      (lambda (scorta nome)
                        (or (funcall presente scorta nome)
                            (equal (funcall quanto scorta nome) 0))))
         (lambda (scorta nome) (not (funcall presente scorta nome))))
   (list (sinopia-law 'scorta/messo-è-presente
                      "Da scorta.capitolato."
                      (list caso-scorta caso-nome caso-quantità)
                      (lambda (scorta nome quantità)
                        (or (equal quantità 0)
                            (funcall presente (funcall metti scorta nome quantità) nome))))
         (lambda (_scorta _nome quantità) (not (equal quantità 0))))
   (list (sinopia-law 'scorta/dopo-aver-messo-qualcosa-c-è
                      "Da scorta.capitolato."
                      (list caso-scorta caso-nome caso-quantità)
                      (lambda (scorta nome quantità)
                        (let ((mondo-Nome (append (list nome) ogni-nome)))
                          (or (equal quantità 0) (seq-some (lambda (uno) (funcall presente (funcall metti scorta nome quantità) uno)) mondo-Nome)))))
         (lambda (_scorta _nome quantità) (not (equal quantità 0))))
   (list (sinopia-law 'scorta/non-sono-tutte-vuote
                      "Da scorta.capitolato."
                      (list)
                      (lambda ()
                        (let ((mondo-Scorta ogni-scorta) (mondo-Nome ogni-nome))
                          (seq-some (lambda (una) (seq-some (lambda (uno) (funcall presente una uno)) mondo-Nome)) mondo-Scorta))))
         #'always)
   (list (sinopia-law 'scorta/in-una-nuova-non-c-è-niente
                      "Da scorta.capitolato."
                      (list caso-nome)
                      (lambda (nome)
                        (not (funcall presente (funcall nuova) nome))))
         #'always)
   (list (sinopia-law 'scorta/una-scorta-vuota-c-è
                      "Da scorta.capitolato."
                      (list)
                      (lambda ()
                        (let ((mondo-Scorta ogni-scorta) (mondo-Nome ogni-nome))
                          (seq-some (lambda (vuota) (seq-every-p (lambda (nome) (not (funcall presente vuota nome))) mondo-Nome)) mondo-Scorta))))
         #'always)))

(defun scorta-leggi-rare-p (law speaks-p)
  "Se LAW parla, secondo SPEAKS-P, di meno di un caso su 20.
Allora non prova niente."
  (let ((tally (sinopia-law-tally law (lambda (&rest arguments)
                                        (if (apply speaks-p arguments) '(all case) '(all))))))
    (< (* 20 (alist-get 'case tally 0)) (alist-get 'all tally 0))))

(defun scorta-leggi-ert (laws)
  "Fa di LAWS, ognuna con ciò di cui parla, dei test di ERT."
  (seq-do
   (pcase-lambda (`(,law ,speaks-p))
     (sinopia-law-ert law)
     (unless (eq speaks-p #'always)
       (let ((name (intern (format "%s-si-prova" (sinopia-law-name law)))))
         (ert-set-test
          name
          (make-ert-test
           :name name
           :documentation "La condizione della legge è vera abbastanza spesso."
           :body (lambda () (should-not (scorta-leggi-rare-p law speaks-p))))))))
   laws))

(provide 'scorta-leggi)
;;; scorta-leggi.el ends here
