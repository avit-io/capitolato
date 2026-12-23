;;; scorta-leggi.el --- The laws of scorta.capitolato, as tests  -*- lexical-binding: t; -*-

;;; Commentary:
;; Capitolato wrote it from scorta.capitolato: a law changes there, and not here.
;; Its words are functions of who requires this, and begin with `scorta-'.
;;
;; Beside the words and the cases there has to be:
;; - `scorta-nome-se-non-è-vuota-qualcosa-c-è', of scorta: the nome that the law says there is.
;; - `scorta-nome-se-niente-c-è-è-vuota', of scorta: a nome for which what the law supposes is not true, if there is one.
;; - `scorta-scorta-una-con-due-cose', of nothing: the scorta that the law says there is.
;; - `scorta-nome-una-con-due-cose', of scorta: the nome that the law says there is.
;; - `scorta-altro-una-con-due-cose', of scorta, nome: the altro that the law says there is.
;; - `scorta-prima-di-lui-chi-c-è-è-in-elenco', of scorta, nome: the prima-di-lui that the law says there is.
;; - `scorta-dopo-di-lui-chi-c-è-è-in-elenco', of scorta, nome, prima-di-lui: the dopo-di-lui that the law says there is.

;;; Code:

(require 'ert)
(require 'seq)
(require 'sinopia-law)

(defun scorta-leggi ()
  "The laws of scorta.capitolato."
  (list
   (sinopia-law
    'scorta/una-nuova-è-vuota
    "As scorta.capitolato says."
    (list (scorta-gen-nome))
    (lambda (nome) (equal (scorta-quanto scorta-nuova nome) 0)))
   (sinopia-law
    'scorta/messo-si-ritrova
    "As scorta.capitolato says."
    (list (scorta-gen-scorta) (scorta-gen-nome) (scorta-gen-quantità))
    (lambda (scorta nome quantità)
      (equal (scorta-quanto (scorta-metti scorta nome quantità) nome) quantità)))
   (sinopia-law
    'scorta/tolto-è-zero
    "As scorta.capitolato says."
    (list (scorta-gen-scorta) (scorta-gen-nome))
    (lambda (scorta nome)
      (if (scorta-presente-p scorta nome)
          (equal (scorta-quanto (scorta-togli scorta nome) nome) 0)
        'beside)))
   (sinopia-law
    'scorta/mettere-lascia-gli-altri
    "As scorta.capitolato says."
    (list (scorta-gen-scorta) (scorta-gen-nome) (scorta-gen-nome) (scorta-gen-quantità))
    (lambda (scorta nome altro quantità)
      (if (and (not (equal nome altro)) (scorta-presente-p scorta altro))
          (equal (scorta-quanto (scorta-metti scorta nome quantità) altro)
                 (scorta-quanto scorta altro))
        'beside)))
   (sinopia-law
    'scorta/mettere-non-ne-porta-altri
    "As scorta.capitolato says."
    (list (scorta-gen-scorta) (scorta-gen-nome) (scorta-gen-nome) (scorta-gen-quantità))
    (lambda (scorta nome altro quantità)
      (if (and (not (equal nome altro)) (not (scorta-presente-p scorta altro)))
          (not (scorta-presente-p (scorta-metti scorta nome quantità) altro))
        'beside)))
   (sinopia-law
    'scorta/togliere-lascia-gli-altri
    "As scorta.capitolato says."
    (list (scorta-gen-scorta) (scorta-gen-nome) (scorta-gen-nome))
    (lambda (scorta nome altro)
      (if (and (not (equal nome altro)) (scorta-presente-p scorta altro))
          (equal (scorta-quanto (scorta-togli scorta nome) altro) (scorta-quanto scorta altro))
        'beside)))
   (sinopia-law
    'scorta/caricare-somma
    "As scorta.capitolato says."
    (list (scorta-gen-scorta) (scorta-gen-nome) (scorta-gen-quantità))
    (lambda (scorta nome quantità)
      (equal (scorta-quanto (scorta-carica scorta nome quantità) nome)
             (+ (scorta-quanto scorta nome) quantità))))
   (sinopia-law
    'scorta/l-ordine-non-conta
    "As scorta.capitolato says."
    (list (scorta-gen-scorta)
          (scorta-gen-nome)
          (scorta-gen-nome)
          (scorta-gen-prima)
          (scorta-gen-dopo))
    (lambda (scorta nome altro prima dopo)
      (if (not (equal nome altro))
          (equal (scorta-quanto (scorta-metti (scorta-metti scorta nome prima) altro dopo) nome)
                 (scorta-quanto (scorta-metti (scorta-metti scorta altro dopo) nome prima) nome))
        'beside)))
   (sinopia-law
    'scorta/assente-è-zero
    "As scorta.capitolato says."
    (list (scorta-gen-scorta) (scorta-gen-nome))
    (lambda (scorta nome)
      (if (not (scorta-presente-p scorta nome)) (equal (scorta-quanto scorta nome) 0) 'beside)))
   (sinopia-law
    'scorta/messo-è-presente
    "As scorta.capitolato says."
    (list (scorta-gen-scorta) (scorta-gen-nome) (scorta-gen-quantità))
    (lambda (scorta nome quantità)
      (if (not (equal quantità 0))
          (scorta-presente-p (scorta-metti scorta nome quantità) nome)
        'beside)))
   (sinopia-law
    'scorta/se-non-è-vuota-qualcosa-c-è
    "As scorta.capitolato says."
    (list (scorta-gen-scorta))
    (lambda (scorta)
      (if (not (scorta-vuota-p scorta))
          (let ((nome (scorta-nome-se-non-è-vuota-qualcosa-c-è scorta)))
            (scorta-presente-p scorta nome))
        'beside)))
   (sinopia-law
    'scorta/se-niente-c-è-è-vuota
    "As scorta.capitolato says."
    (list (scorta-gen-scorta))
    (lambda (scorta)
      (let ((nome (scorta-nome-se-niente-c-è-è-vuota scorta)))
        (if (not (scorta-presente-p scorta nome)) (scorta-vuota-p scorta) 'beside))))
   (sinopia-law
    'scorta/una-con-due-cose/1
    "As scorta.capitolato says."
    (list)
    (lambda ()
      (let* ((scorta (scorta-scorta-una-con-due-cose))
             (nome (scorta-nome-una-con-due-cose scorta))
             (altro (scorta-altro-una-con-due-cose scorta nome)))
        (not (equal nome altro)))))
   (sinopia-law
    'scorta/una-con-due-cose/2
    "As scorta.capitolato says."
    (list)
    (lambda ()
      (let* ((scorta (scorta-scorta-una-con-due-cose))
             (nome (scorta-nome-una-con-due-cose scorta)))
        (scorta-presente-p scorta nome))))
   (sinopia-law
    'scorta/una-con-due-cose/3
    "As scorta.capitolato says."
    (list)
    (lambda ()
      (let* ((scorta (scorta-scorta-una-con-due-cose))
             (nome (scorta-nome-una-con-due-cose scorta))
             (altro (scorta-altro-una-con-due-cose scorta nome)))
        (scorta-presente-p scorta altro))))
   (sinopia-law
    'scorta/in-una-nuova-non-c-è-niente
    "As scorta.capitolato says."
    (list (scorta-gen-nome))
    (lambda (nome) (not (scorta-presente-p scorta-nuova nome))))
   (sinopia-law
    'scorta/togliere-toglie-solo-quello/1
    "As scorta.capitolato says."
    (list (scorta-gen-scorta) (scorta-gen-nome))
    (lambda (scorta nome) (not (scorta-presente-p (scorta-togli scorta nome) nome))))
   (sinopia-law
    'scorta/togliere-toglie-solo-quello/2
    "As scorta.capitolato says."
    (list (scorta-gen-scorta) (scorta-gen-nome) (scorta-gen-nome))
    (lambda (scorta nome altro)
      (if (and (not (equal nome altro)) (scorta-presente-p scorta altro))
          (scorta-presente-p (scorta-togli scorta nome) altro)
        'beside)))
   (sinopia-law
    'scorta/se-manca-si-avvisa-e-poi-si-ordina
    "As scorta.capitolato says."
    (list (scorta-gen-scorta) (scorta-gen-nome))
    (lambda (scorta nome)
      (if (not (scorta-presente-p scorta nome))
          (equal (scorta-da-fare scorta nome) (list (scorta-avvisa nome) (scorta-ordina nome 10)))
        'beside)))
   (sinopia-law
    'scorta/se-c-è-non-c-è-da-fare
    "As scorta.capitolato says."
    (list (scorta-gen-scorta) (scorta-gen-nome))
    (lambda (scorta nome)
      (if (scorta-presente-p scorta nome) (null (scorta-da-fare scorta nome)) 'beside)))
   (sinopia-law
    'scorta/chi-c-è-è-in-elenco
    "As scorta.capitolato says."
    (list (scorta-gen-scorta) (scorta-gen-nome))
    (lambda (scorta nome)
      (if (scorta-presente-p scorta nome)
          (let* ((prima-di-lui (scorta-prima-di-lui-chi-c-è-è-in-elenco scorta nome))
                 (dopo-di-lui (scorta-dopo-di-lui-chi-c-è-è-in-elenco scorta nome prima-di-lui)))
            (equal (scorta-nomi scorta) (append prima-di-lui (cons nome dopo-di-lui))))
        'beside)))
   (sinopia-law
    'scorta/un-nome-nuovo-allunga-l-elenco
    "As scorta.capitolato says."
    (list (scorta-gen-scorta) (scorta-gen-nome))
    (lambda (scorta nome)
      (if (not (scorta-presente-p scorta nome))
          (equal (length (scorta-nomi (scorta-metti scorta nome 1)))
                 (+ (length (scorta-nomi scorta)) 1))
        'beside)))
   (sinopia-law
    'scorta/in-due-volte-è-lo-stesso
    "As scorta.capitolato says."
    (list (scorta-gen-scorta) (scorta-gen-primi) (scorta-gen-altri) (scorta-gen-nome))
    (lambda (scorta primi altri nome)
      (equal (scorta-quanto (scorta-uno-di-ognuno scorta (append primi altri)) nome)
             (scorta-quanto (scorta-uno-di-ognuno (scorta-uno-di-ognuno scorta primi) altri)
                            nome))))))

(defun scorta-leggi-ert (law)
  "Make LAW a test: it holds, and it speaks of one case in 20 at least.
One that speaks of less is green for nothing: the cases are to be made better."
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
                (when (> (alist-get 'beside tally 0) 95)
                  (ert-fail (list name 'speaks-of-too-few-cases)))))))))

(provide 'scorta-leggi)
;; Local Variables:
;; byte-compile-warnings: (not unresolved free-vars)
;; End:
;;; scorta-leggi.el ends here
