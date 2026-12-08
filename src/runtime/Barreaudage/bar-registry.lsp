;;; Shared BR piece definitions. Loading defines functions only.
;;; The caller owns its undo group and removes only definitions returned created=T.
;;; Allocated numbers persist even after rollback/deletion; they are never renumbered.
(defun jhrbr:stop (message) (setq *jhrbr:last-error* message) (exit))
(defun jhrbr:meta (object / row application item text result)
  (setq row (entget (handent (vla-get-Handle object)) '("JHR_BARREAUDAGE")) application (cadr (assoc -3 row)) text "")
  (foreach item (cdr application) (if (= (car item) 1000) (setq text (strcat text (cdr item)))))
  (if (and (> (strlen text) 0) (<= (strlen text) 16000))
    (progn (setq result (vl-catch-all-apply 'read (list text)))
      (if (and (not (vl-catch-all-error-p result)) (listp result)) result nil)) nil))
(defun jhrbr:number (name / suffix codes code valid number)
  (setq name (strcase name))
  (if (and (> (strlen name) 2) (= (substr name 1 2) "BR") (<= (strlen name) 11))
    (progn
      (setq suffix (substr name 3) codes (vl-string->list suffix) valid T)
      (foreach code codes (if (or (< code 48) (> code 57)) (setq valid nil)))
      (if valid (progn (setq number (atoi suffix)) (if (> number 0) number nil)) nil)) nil))
(defun jhrbr:counter-read (/ dict row value item values)
  (setq dict (dictsearch (namedobjdict) "JHR_BARREAUDAGE_REGISTRY"))
  (if dict
    (progn
      (if (/= (cdr (assoc 0 dict)) "DICTIONARY") (jhrbr:stop "Registre BR : le dictionnaire reserve est incompatible."))
      (setq row (dictsearch (cdr (assoc -1 dict)) "LAST_BR"))
      (if row
        (progn
          (if (/= (cdr (assoc 0 row)) "XRECORD")
            (jhrbr:stop "Registre BR : compteur absent ou invalide ; aucun repere cree."))
          ;; Older entmod updates can append payload groups in a native Xrecord.
          ;; Take the highest allocated number, then replace the payload on write.
          (foreach item row
            (if (= (car item) 90)
              (progn
                (setq value (cdr item))
                (if (or (not (numberp value)) (< value 0) (> value 999999998) (/= value (fix value)))
                  (jhrbr:stop "Registre BR : compteur absent ou invalide ; aucun repere cree."))
                (setq values (cons value values)))))
          (if (not values) (jhrbr:stop "Registre BR : compteur absent ou invalide ; aucun repere cree."))
          (apply 'max values)) 0)) 0))
(defun jhrbr:counter-payload (record number / codes values)
  ;; SetXRecordData replaces the native payload; entmod may append it instead.
  (setq codes (vlax-make-safearray vlax-vbInteger '(0 . 0))
    values (vlax-make-safearray vlax-vbVariant '(0 . 0)))
  (vlax-safearray-fill codes '(90))
  (vlax-safearray-fill values (list (vlax-make-variant number vlax-vbLong)))
  (vla-SetXRecordData (vlax-ename->vla-object record) (vlax-make-variant codes) (vlax-make-variant values)))
(defun jhrbr:counter-write (number / nod dict dictionary record row newdict newrecord verified)
  (setq nod (namedobjdict) dict (dictsearch nod "JHR_BARREAUDAGE_REGISTRY"))
  (if dict (setq dictionary (cdr (assoc -1 dict)))
    (progn
      (setq dictionary (entmakex '((0 . "DICTIONARY") (100 . "AcDbDictionary") (281 . 1))) newdict dictionary)
      (if (or (not dictionary) (not (dictadd nod "JHR_BARREAUDAGE_REGISTRY" dictionary)))
        (progn (if newdict (entdel newdict)) (jhrbr:stop "Impossible de creer le registre des reperes BR.")))))
  (setq row (dictsearch dictionary "LAST_BR"))
  (if row
    (progn
      (setq record (cdr (assoc -1 row)))
      (jhrbr:counter-payload record number))
    (progn
      (setq record (entmakex (list '(0 . "XRECORD") '(100 . "AcDbXrecord") '(280 . 1) (cons 90 number))) newrecord record)
      (if (or (not record) (not (dictadd dictionary "LAST_BR" record)))
        (progn (if newrecord (entdel newrecord)) (jhrbr:stop "Impossible de memoriser le compteur BR.")))))
  (setq verified (jhrbr:counter-read))
  (if (/= verified number)
    (jhrbr:stop (strcat "Relecture du compteur BR non confirmee : demande=" (vl-prin1-to-string number)
      ", relu=" (vl-prin1-to-string verified) "."))) number)
(defun jhrbr:end ()
  (setq *jhrbr:document* nil *jhrbr:index* nil *jhrbr:highest* nil *jhrbr:counter* nil) T)
(defun jhrbr:assert-document (doc / actual)
  (setq actual (vla-get-ActiveDocument (vlax-get-acad-object)))
  (if (/= (strcase (vla-get-FullName doc)) (strcase (vla-get-FullName actual)))
    (jhrbr:stop "Registre BR : le dessin attendu n'est plus actif.")) T)
(defun jhrbr:begin (doc / blocks index definition name number metadata)
  ;; One catalogue pass per caller batch; matching geometry is rechecked on reuse.
  (jhrbr:end) (jhrbr:assert-document doc)
  (setq *jhrbr:index* nil *jhrbr:highest* 0 *jhrbr:counter* (jhrbr:counter-read) blocks (vla-get-Blocks doc) index 0)
  (repeat (vla-get-Count blocks)
    (setq definition (vla-Item blocks index) index (1+ index) name (vla-get-Name definition) number (jhrbr:number name))
    (if number
      (progn
        (setq *jhrbr:highest* (max *jhrbr:highest* number) metadata (jhrbr:meta definition))
        (if (and (equal (jhrbn:get 'type metadata) "barre-repere") (jhrbn:get 'geometry-key metadata))
          (setq *jhrbr:index* (cons (list (jhrbn:get 'geometry-key metadata) definition metadata) *jhrbr:index*))))))
  (setq *jhrbr:document* (strcase (vla-get-FullName doc))) T)
(defun jhrbr:valid-definition (definition metadata / result)
  (setq result (vl-catch-all-apply
    '(lambda (/ object row vertices item geometry key valid)
      (setq key (jhrbn:get 'geometry-key metadata) valid
        (and (equal (jhrbn:get 'type metadata) "barre-repere") key
          (equal (strcase (vla-get-Name definition)) (strcase (jhrbn:get 'repere metadata)))
          (equal (strcase (vla-get-Name definition)) (strcase (jhrbn:get 'name metadata)))
          (= (vla-get-Count definition) 1)
          (equal (jhrbn:point (vla-get-Origin definition)) '(0.0 0.0 0.0) 0.000001)))
      (if valid
        (progn
          (setq object (vla-Item definition 0) row (entget (handent (vla-get-Handle object))))
          (setq valid (and (= (vla-get-ObjectName object) "AcDbPolyline")
            (= (vla-get-Closed object) :vlax-true)
            (equal (jhrbn:point (vla-get-Normal object)) '(0.0 0.0 1.0) 0.000001)
            (< (abs (vla-get-Elevation object)) 0.000001)) vertices nil)
          (if valid
            (foreach item row
              (cond ((= (car item) 10) (setq vertices (cons (list (car (cdr item)) (cadr (cdr item))) vertices)))
                ((member (car item) '(38 39 40 41 42 43)) (if (> (abs (cdr item)) 0.00000001) (setq valid nil))))))
          (if (and valid (<= (length vertices) 128))
            (progn
              (setq geometry (jhrbr:geometry (reverse vertices) (jhrbn:get 'shape metadata) (jhrbn:get 'diameter metadata)))
              (setq valid (and (jhrbn:get 'ok geometry) (= (jhrbn:get 'key geometry) key)
                (equal (jhrbn:get 'origin geometry) '(0.0 0.0) 0.000001))))
            (setq valid nil)))) valid) nil))
  (and (not (vl-catch-all-error-p result)) result))
(defun jhrbr:ensure (doc points shape diameter / *jhrbr:last-error* geometry key blocks entry definition name number metadata found created result implicit attempts)
  (setq *jhrbr:last-error* nil created nil)
  (setq result (vl-catch-all-apply
    '(lambda ()
      (setq geometry (jhrbr:geometry points shape diameter))
      (if (not (jhrbn:get 'ok geometry)) (jhrbr:stop (jhrbn:get 'reason geometry)))
      (jhrbr:assert-document doc)
      (if (not (equal *jhrbr:document* (strcase (vla-get-FullName doc))))
        (progn (setq implicit T) (jhrbr:begin doc)))
      (setq key (jhrbn:get 'key geometry) blocks (vla-get-Blocks doc))
      (foreach entry *jhrbr:index*
        (if (and (not found) (= (car entry) key) (jhrbr:valid-definition (cadr entry) (caddr entry)))
          (setq found (cadr entry))))
      (if found
        (list (cons 'ok T) (cons 'name (vla-get-Name found)) (cons 'definition found) (cons 'created nil)
          (cons 'origin (jhrbn:get 'origin geometry)) (cons 'geometry geometry))
        (progn
          (setq number (1+ (max *jhrbr:counter* *jhrbr:highest*)) attempts 0 name (strcat "BR" (itoa number)))
          (while (and (< attempts 2000) (tblsearch "BLOCK" name))
            (setq number (1+ number) attempts (1+ attempts) name (strcat "BR" (itoa number))))
          (if (= attempts 2000) (jhrbr:stop "Trop de collisions de noms BR ; relancer la commande."))
          (if (> number 999999998) (jhrbr:stop "Compteur BR epuise ; aucun repere cree."))
          ;; Reserve first, so a later build failure cannot recycle a deleted piece number.
          (jhrbr:counter-write number) (setq *jhrbr:counter* number *jhrbr:highest* number)
          (setq definition (vla-Add blocks (vlax-3d-point '(0.0 0.0 0.0)) name) created definition)
          (jhrbn:poly definition (jhrbn:get 'points geometry))
          (jhrbn:mark definition (append (list (cons 'type "barre-repere") (cons 'repere name) (cons 'name name)
            (cons 'geometry-key key) (cons 'shape shape) (cons 'diameter diameter)) geometry))
          (setq metadata (jhrbr:meta definition))
          (if (not (jhrbr:valid-definition definition metadata)) (jhrbr:stop "Le nouveau bloc BR ne correspond pas a sa geometrie attendue."))
          (setq *jhrbr:index* (cons (list key definition metadata) *jhrbr:index*))
          (list (cons 'ok T) (cons 'name name) (cons 'definition definition) (cons 'created T)
            (cons 'origin (jhrbn:get 'origin geometry)) (cons 'geometry geometry))))) nil))
  (if implicit (jhrbr:end))
  (if (vl-catch-all-error-p result)
    (progn
      (if created (jhrbn:cleanup (list created)))
      (list (cons 'ok nil) (cons 'reason (if *jhrbr:last-error* *jhrbr:last-error* (vl-catch-all-error-message result))))) result))
(princ)
