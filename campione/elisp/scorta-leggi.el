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
                             (vuota (error "Manca :vuota"))
                             (nomi (error "Manca :nomi"))
                             (uno-di-ognuno (error "Manca :uno-di-ognuno"))
                             (avvisa (error "Manca :avvisa"))
                             (ordina (error "Manca :ordina"))
                             (da-fare (error "Manca :da-fare"))
                             (caso-nome (error "Manca :caso-nome"))
                             (caso-scorta (error "Manca :caso-scorta"))
                             (caso-quantità (error "Manca :caso-quantità"))
                             (caso-prima (error "Manca :caso-prima"))
                             (caso-dopo (error "Manca :caso-dopo"))
                             (caso-primi (error "Manca :caso-primi"))
                             (caso-altri (error "Manca :caso-altri"))
                             (nome-se-non-è-vuota-qualcosa-c-è (error "Manca :nome-se-non-è-vuota-qualcosa-c-è"))
                             (nome-se-niente-c-è-è-vuota (error "Manca :nome-se-niente-c-è-è-vuota"))
                             (scorta-una-con-due-cose (error "Manca :scorta-una-con-due-cose"))
                             (nome-una-con-due-cose (error "Manca :nome-una-con-due-cose"))
                             (altro-una-con-due-cose (error "Manca :altro-una-con-due-cose"))
                             (prima-di-lui-chi-c-è-è-in-elenco (error "Manca :prima-di-lui-chi-c-è-è-in-elenco"))
                             (dopo-di-lui-chi-c-è-è-in-elenco (error "Manca :dopo-di-lui-chi-c-è-è-in-elenco")))
  "Le leggi di scorta.capitolato, per ciò che dà il progetto.
Ognuna è una lista: la legge, e se parla di un caso.

:nome-se-non-è-vuota-qualcosa-c-è, da (scorta):
la legge dice che c'è: nome.

:nome-se-niente-c-è-è-vuota, da (scorta):
la legge suppone qualcosa di ogni nome: qui, uno di cui non è vero, se c'è.

:scorta-una-con-due-cose, da ():
la legge dice che c'è: scorta.

:nome-una-con-due-cose, da (scorta):
la legge dice che c'è: nome.

:altro-una-con-due-cose, da (scorta nome):
la legge dice che c'è: altro.

:prima-di-lui-chi-c-è-è-in-elenco, da (scorta nome):
la legge dice che c'è: prima-di-lui.

:dopo-di-lui-chi-c-è-è-in-elenco, da (scorta nome prima-di-lui):
la legge dice che c'è: dopo-di-lui."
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
   (list (sinopia-law 'scorta/se-non-è-vuota-qualcosa-c-è
                      "Da scorta.capitolato."
                      (list caso-scorta)
                      (lambda (scorta)
                        (or (funcall vuota scorta)
                            (let ((nome (funcall nome-se-non-è-vuota-qualcosa-c-è scorta)))
                              (funcall presente scorta nome)))))
         (lambda (scorta) (not (funcall vuota scorta))))
   (list (sinopia-law 'scorta/se-niente-c-è-è-vuota
                      "Da scorta.capitolato."
                      (list caso-scorta)
                      (lambda (scorta)
                        (let ((nome (funcall nome-se-niente-c-è-è-vuota scorta)))
                          (or (funcall presente scorta nome)
                              (funcall vuota scorta)))))
         (lambda (scorta) (let ((nome (funcall nome-se-niente-c-è-è-vuota scorta))) (not (funcall presente scorta nome)))))
   (list (sinopia-law 'scorta/una-con-due-cose/1
                      "Da scorta.capitolato."
                      (list)
                      (lambda ()
                        (let ((scorta (funcall scorta-una-con-due-cose)))
                          (let ((nome (funcall nome-una-con-due-cose scorta)))
                            (let ((altro (funcall altro-una-con-due-cose scorta nome)))
                              (not (equal nome altro)))))))
         #'always)
   (list (sinopia-law 'scorta/una-con-due-cose/2
                      "Da scorta.capitolato."
                      (list)
                      (lambda ()
                        (let ((scorta (funcall scorta-una-con-due-cose)))
                          (let ((nome (funcall nome-una-con-due-cose scorta)))
                            (funcall presente scorta nome)))))
         #'always)
   (list (sinopia-law 'scorta/una-con-due-cose/3
                      "Da scorta.capitolato."
                      (list)
                      (lambda ()
                        (let ((scorta (funcall scorta-una-con-due-cose)))
                          (let ((nome (funcall nome-una-con-due-cose scorta)))
                            (let ((altro (funcall altro-una-con-due-cose scorta nome)))
                              (funcall presente scorta altro))))))
         #'always)
   (list (sinopia-law 'scorta/in-una-nuova-non-c-è-niente
                      "Da scorta.capitolato."
                      (list caso-nome)
                      (lambda (nome)
                        (not (funcall presente (funcall nuova) nome))))
         #'always)
   (list (sinopia-law 'scorta/togliere-toglie-solo-quello/1
                      "Da scorta.capitolato."
                      (list caso-scorta caso-nome)
                      (lambda (scorta nome)
                        (not (funcall presente (funcall togli scorta nome) nome))))
         #'always)
   (list (sinopia-law 'scorta/togliere-toglie-solo-quello/2
                      "Da scorta.capitolato."
                      (list caso-scorta caso-nome caso-nome)
                      (lambda (scorta nome altro)
                        (or (not (and (not (equal nome altro)) (funcall presente scorta altro)))
                            (funcall presente (funcall togli scorta nome) altro))))
         (lambda (scorta nome altro) (and (not (equal nome altro)) (funcall presente scorta altro))))
   (list (sinopia-law 'scorta/se-manca-si-avvisa-e-poi-si-ordina
                      "Da scorta.capitolato."
                      (list caso-scorta caso-nome)
                      (lambda (scorta nome)
                        (or (funcall presente scorta nome)
                            (equal (funcall da-fare scorta nome) (list (funcall avvisa nome) (funcall ordina nome 10))))))
         (lambda (scorta nome) (not (funcall presente scorta nome))))
   (list (sinopia-law 'scorta/se-c-è-non-c-è-da-fare
                      "Da scorta.capitolato."
                      (list caso-scorta caso-nome)
                      (lambda (scorta nome)
                        (or (not (funcall presente scorta nome))
                            (equal (funcall da-fare scorta nome) nil))))
         (lambda (scorta nome) (funcall presente scorta nome)))
   (list (sinopia-law 'scorta/chi-c-è-è-in-elenco
                      "Da scorta.capitolato."
                      (list caso-scorta caso-nome)
                      (lambda (scorta nome)
                        (or (not (funcall presente scorta nome))
                            (let ((prima-di-lui (funcall prima-di-lui-chi-c-è-è-in-elenco scorta nome)))
                              (let ((dopo-di-lui (funcall dopo-di-lui-chi-c-è-è-in-elenco scorta nome prima-di-lui)))
                                (equal (funcall nomi scorta) (append prima-di-lui (append (list nome) dopo-di-lui))))))))
         (lambda (scorta nome) (funcall presente scorta nome)))
   (list (sinopia-law 'scorta/un-nome-nuovo-allunga-l-elenco
                      "Da scorta.capitolato."
                      (list caso-scorta caso-nome)
                      (lambda (scorta nome)
                        (or (funcall presente scorta nome)
                            (equal (length (funcall nomi (funcall metti scorta nome 1))) (+ (length (funcall nomi scorta)) 1)))))
         (lambda (scorta nome) (not (funcall presente scorta nome))))
   (list (sinopia-law 'scorta/in-due-volte-è-lo-stesso
                      "Da scorta.capitolato."
                      (list caso-scorta caso-primi caso-altri caso-nome)
                      (lambda (scorta primi altri nome)
                        (equal (funcall quanto (funcall uno-di-ognuno scorta (append primi altri)) nome) (funcall quanto (funcall uno-di-ognuno (funcall uno-di-ognuno scorta primi) altri) nome))))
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
