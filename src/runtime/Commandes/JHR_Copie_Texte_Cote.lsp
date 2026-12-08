;;; Copier seulement le remplacement de texte d'une cote.
;;; La marque <> reste dans le libelle pour afficher la mesure de chaque cote.

(defun jhct:automatic-text-p (value)
  (and value (vl-string-search "<>" value)
       (/= (vl-string-trim " " value) "<>")))

(defun jhct:put-override (entity value / item)
  (setq item (vlax-ename->vla-object entity))
  (vla-put-TextOverride item value)
  (= value (vla-get-TextOverride item)))

(defun c:JHR_COPIE_TEXTE_COTE (/ *error* doc picked source data value selection index entity
                              layer plans modified same locked failed result undo-open)
  (vl-load-com)
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object))
        modified 0 same 0 locked 0 failed 0)
  (defun *error* (message)
    (if undo-open (vl-catch-all-apply 'vla-EndUndoMark (list doc)))
    (if (and message (not (wcmatch (strcase message) "*CANCEL*,*QUIT*,*ANNUL*,*BREAK*")))
      (princ (strcat "\nCopie du texte de cote interrompue : " message)))
    (princ))
  (setq picked (entsel "\nChoisir la cote modele : ")
        source (car picked) data (if source (entget source)))
  (cond
    ((not picked))
    ((/= (cdr (assoc 0 data)) "DIMENSION") (princ "\nChoisir une cote AutoCAD."))
    ((not (jhct:automatic-text-p (setq value (cdr (assoc 1 data)))))
      (princ "\nLa cote modele doit contenir un libelle et la mesure automatique, par exemple : Clair de vue <>."))
    (T
      (princ "\nSelectionner les cotes destinataires, puis Entree : ")
      (if (setq selection (ssget (list '(0 . "DIMENSION") (cons 410 (getvar "CTAB")))))
        (progn
          (setq index 0)
          (repeat (sslength selection)
            (setq entity (ssname selection index) index (1+ index) data (entget entity)
                  layer (tblsearch "LAYER" (cdr (assoc 8 data))))
            (cond
              ((equal source entity))
              ((equal value (cdr (assoc 1 data))) (setq same (1+ same)))
              ((/= 0 (logand 4 (cdr (assoc 70 layer)))) (setq locked (1+ locked)))
              (T (setq plans (cons entity plans)))))
          (if plans
            (progn
              (if (= 1 (logand 9 (getvar "UNDOCTL")))
                (progn (vla-StartUndoMark doc) (setq undo-open T)))
              (foreach entity (reverse plans)
                (setq result (vl-catch-all-apply 'jhct:put-override (list entity value)))
                (if (eq result T)
                  (setq modified (1+ modified))
                  (setq failed (1+ failed))))
              (if undo-open (progn (vla-EndUndoMark doc) (setq undo-open nil)))))
          (princ (strcat "\nTexte de cote : " (itoa modified) " copie(s), " (itoa same)
            " deja identique(s), " (itoa locked) " verrouillee(s), " (itoa failed) " echec(s)."))))))
  (princ))

(princ)
