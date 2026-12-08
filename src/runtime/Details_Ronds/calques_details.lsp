;;; Visibilite des calques de cotes dans une fenetre de presentation.
;;; Aucun acces CAD, commande ou changement d'etat au chargement.
;;; Noms canoniques releves dans Guide_AutoCAD_JHR/correspondance_cotations.json.
;;; Le contenu reel du dessin reste l'autorite : aucun calque n'est cree ici.

(defun jdrvl:version () "1.1")

(defun jdrvl:get (key data) (cdr (assoc key data)))
(defun jdrvl:failure (reason) (list (cons 'ok nil) (cons 'reason reason)))
(defun jdrvl:canonical ()
  '(("COTE  ECH  1-10" . 10.0) ("COTE  ECH 1-20" . 20.0)
    ("COTE   ECH 1-8" . 8.0) ("COTE   ECH 1-2" . 2.0)
    ("COTE    ECH 1-3" . 3.0) ("COTE    ECH 1-30" . 30.0)
    ("COTE    ECH 1-1" . 1.0) ("COTE    ECH 1-4" . 4.0)
    ("COTE  ECH 1-16" . 16.0) ("COTE   ECH 1-50" . 50.0)
    ("COTE   ECH 1-100" . 100.0) ("COTE   ECH 1-40" . 40.0)))

(defun jdrvl:upper (value)
  (vl-string-translate (strcat (chr 201) (chr 200) (chr 202) (chr 203))
                       "EEEE" (strcase value)))
(defun jdrvl:tokens (value / index character code kind previous token output)
  (setq value (jdrvl:upper value) index 1 previous 0 token "")
  (repeat (strlen value)
    (setq character (substr value index 1) code (ascii character)
      kind (cond ((and (>= code 65) (<= code 90)) 1)
                 ((or (and (>= code 48) (<= code 57)) (= code 46) (= code 44)) 2)
                 (T 0)))
    (if (and (/= token "") (or (= kind 0) (/= kind previous)))
      (setq output (cons token output) token ""))
    (if (/= kind 0) (setq token (strcat token character)))
    (setq previous kind index (1+ index)))
  (if (/= token "") (setq output (cons token output)))
  (reverse output))

(defun jdrvl:denominator (name / canonical tokens numerator denominator)
  (setq canonical (assoc (strcase name) (jdrvl:canonical)))
  (if canonical (cdr canonical)
    (progn
      (setq tokens (jdrvl:tokens name))
      (if (and (member (length tokens) '(3 4))
               (member (car tokens) '("COTE" "COTES" "COTATION" "COTATIONS"))
               (member (cadr tokens) '("ECH" "ECHELLE"))
          )
        (progn
          (setq numerator (distof (vl-string-translate "," "." (nth 2 tokens)) 2)
            denominator (if (= (length tokens) 4)
              (distof (vl-string-translate "," "." (nth 3 tokens)) 2) 1.0))
          (if (and numerator denominator (> numerator 0.0) (> denominator 0.0)
                   (or (= (length tokens) 4) (= numerator 1.0)))
            (/ denominator numerator)))))))

(defun jdrvl:same-scale-p (a b)
  (and (numberp a) (numberp b) (<= (abs (- a b)) (* 1e-8 (max 1.0 (abs b))))))
(defun jdrvl:preview-visible-p (name denominator / scale)
  (setq scale (jdrvl:denominator name))
  (or (not scale) (jdrvl:same-scale-p scale denominator)))
(defun jdrvl:member-name (name names / found other)
  (foreach other names (if (= (strcase name) (strcase other)) (setq found T))) found)
(defun jdrvl:minus-names (first second / name output)
  (foreach name first
    (if (not (jdrvl:member-name name second)) (setq output (cons name output))))
  (reverse output))
(defun jdrvl:intersect-names (first second / name output)
  (foreach name first
    (if (jdrvl:member-name name second) (setq output (cons name output))))
  (reverse output))
(defun jdrvl:plan (names denominator / name scale kept frozen warning)
  (if (not (and (numberp denominator) (> denominator 0.0)))
    (jdrvl:failure "Echelle 1:n positive requise pour les calques de cotes.")
    (progn
      (foreach name names
        (if (and (eq (type name) 'STR) (setq scale (jdrvl:denominator name))
                 (not (jdrvl:member-name name (append kept frozen))))
          (if (jdrvl:same-scale-p scale denominator)
            (setq kept (cons name kept)) (setq frozen (cons name frozen)))))
      (if (not kept)
        (setq warning (if frozen
          "Aucun calque de cotes ne correspond a cette echelle ; les autres cotes sont gelees dans cette fenetre."
          "Aucun calque de cotes d'echelle n'a ete trouve ; aucun calque n'a ete change.")))
      (list (cons 'ok T) (cons 'reason "") (cons 'kept (reverse kept))
        (cons 'frozen (reverse frozen)) (cons 'warning warning)))))

;;; Escape every wildcard metacharacter; the command must target exact names.
(defun jdrvl:literal-pattern (name / index character output)
  (setq index 1 output "")
  (repeat (strlen name)
    (setq character (substr name index 1))
    (if (member (ascii character) '(35 64 46 42 63 126 91 93 45 44 96))
      (setq output (strcat output (chr 96))))
    (setq output (strcat output character) index (1+ index)))
  output)

(defun jdrvl:frozen-from-data (data / item entity name names)
  (foreach item data
    (if (= (car item) 331)
      (progn
        (setq entity (cdr item))
        (if (eq (type entity) 'STR) (setq entity (handent entity)))
        (if (and entity (setq name (cdr (assoc 2 (entget entity))))
                 (not (jdrvl:member-name name names)))
          (setq names (cons name names))))))
  (reverse names))
(defun jdrvl:native-change (operation names selected / name)
  (foreach name names
    (if selected
      (command-s "_.VPLAYER" operation (jdrvl:literal-pattern name) "_Select" selected "" "")
      (command-s "_.VPLAYER" operation (jdrvl:literal-pattern name) "_Current" ""))))

(defun jdrvl:apply-worker (doc viewport denominator selected / entity data layer names name report before after
    to-freeze to-thaw missing kept-frozen unexpected preserved hidden warning)
  (vl-load-com)
  (cond
    ((or (/= (getvar "TILEMODE") 0)
         (and selected (/= (getvar "CVPORT") 1))
         (and (not selected) (= (vla-get-MSpace doc) :vlax-false)))
      (jdrvl:failure "Espace incorrect pour le filtrage des cotes."))
    ((and (not selected) (not (= (vla-get-Handle (vla-get-ActivePViewport doc)) (vla-get-Handle viewport))))
      (jdrvl:failure "La fenetre active ne correspond pas a la nouvelle fenetre ; aucun calque change."))
    (T
      (setq entity (vlax-vla-object->ename viewport) data (entget entity))
      (if (not (and data (= (cdr (assoc 0 data)) "VIEWPORT")))
        (jdrvl:failure "Nouvelle fenetre introuvable ; aucun calque change.")
        (progn
          (vlax-for layer (vla-get-Layers doc) (setq names (cons (vla-get-Name layer) names)))
          (setq report (jdrvl:plan (reverse names) denominator))
          (if (not (jdrvl:get 'ok report)) report
            (progn
              (setq before (jdrvl:frozen-from-data data)
                to-freeze (jdrvl:minus-names (jdrvl:get 'frozen report) before)
                to-thaw (jdrvl:intersect-names (jdrvl:get 'kept report) before))
              ;; Seules les differences de la fenetre cible sont appliquees.
              (if (and selected (or to-freeze to-thaw))
                (progn (vla-StartUndoMark doc) (setq jdrvl:undo-open T jdrvl:previous before)))
              (jdrvl:native-change "_Freeze" to-freeze selected)
              (jdrvl:native-change "_Thaw" to-thaw selected)
              (setq data (entget entity))
              (if (not data) (jdrvl:failure "La fenetre a disparu pendant le filtrage des cotes.")
                (progn
                  (setq after (jdrvl:frozen-from-data data)
                    missing (jdrvl:minus-names (jdrvl:get 'frozen report) after)
                    kept-frozen (jdrvl:intersect-names (jdrvl:get 'kept report) after)
                    preserved (jdrvl:minus-names before (jdrvl:get 'kept report))
                    unexpected (jdrvl:minus-names after (append before (jdrvl:get 'frozen report))))
                  (cond
                    ((or missing kept-frozen (jdrvl:minus-names preserved after) unexpected)
                      (jdrvl:failure "Gel local des cotes non confirme."))
                    (T
                      (foreach name (jdrvl:get 'kept report)
                        (setq layer (vla-Item (vla-get-Layers doc) name))
                        (if (or (= (vla-get-Freeze layer) :vlax-true) (= (vla-get-LayerOn layer) :vlax-false))
                          (setq hidden (cons name hidden))))
                      (setq warning (jdrvl:get 'warning report))
                      (if hidden
                        (setq warning "Les cotes correspondantes restent masquees globalement ; aucun reglage global n'a ete modifie."))
                      (append (list (cons 'ok T) (cons 'reason "") (cons 'warning warning)
                        (cons 'globally-hidden (reverse hidden))
                        (cons 'changed-freeze to-freeze) (cons 'changed-thaw to-thaw)
                        (cons 'viewport (vla-get-Handle viewport))) report))))))))))))

(defun jdrvl:restore-selected (selected before / data current)
  (if (setq data (entget selected))
    (progn
      (setq current (jdrvl:frozen-from-data data))
      (jdrvl:native-change "_Freeze" (jdrvl:minus-names before current) selected)
      (jdrvl:native-change "_Thaw" (jdrvl:minus-names current before) selected)
      (setq current (jdrvl:frozen-from-data (entget selected)))
      (not (or (jdrvl:minus-names before current) (jdrvl:minus-names current before))))))

(defun jdrvl:apply-to (doc viewport denominator selected / outcome jdrvl:undo-open jdrvl:previous rollback)
  (setq outcome (vl-catch-all-apply 'jdrvl:apply-worker (list doc viewport denominator selected)))
  (if (vl-catch-all-error-p outcome)
    (setq outcome (jdrvl:failure (strcat "Filtrage local des cotes : " (vl-catch-all-error-message outcome)))))
  (if jdrvl:undo-open
    (progn
      (if (not (jdrvl:get 'ok outcome))
        (progn
          (setq rollback (vl-catch-all-apply 'jdrvl:restore-selected (list selected jdrvl:previous)))
          (if (or (vl-catch-all-error-p rollback) (not rollback))
            (setq outcome (jdrvl:failure "Gel local incomplet. ANNULER restaure le filtrage de cette fenetre.")))))
      (vla-EndUndoMark doc)))
  outcome)

(defun jdrvl:apply (doc viewport denominator)
  (jdrvl:apply-to doc viewport denominator nil))

(defun jdrvl:paper-viewport-p (data / id)
  (setq id (cdr (assoc 69 data)))
  (and (= (cdr (assoc 0 data)) "VIEWPORT")
       (numberp id) (> id 1) (= (cdr (assoc 410 data)) (getvar "CTAB"))))

(defun jdrvl:circle-geometry (entity / data)
  (if (and entity (setq data (entget entity)) (= (cdr (assoc 0 data)) "CIRCLE"))
    (list (trans (cdr (assoc 10 data)) entity 0) (cdr (assoc 40 data)))))

(defun jdrvl:point-in-viewport-p (point data boundary / clip centre)
  (if (setq clip (jdrvl:circle-geometry boundary))
    (<= (distance (list (car point) (cadr point)) (car clip)) (cadr clip))
    (progn
      (setq centre (cdr (assoc 10 data)))
      (and (<= (abs (- (car point) (car centre))) (* 0.5 (cdr (assoc 40 data))))
           (<= (abs (- (cadr point) (cadr centre))) (* 0.5 (cdr (assoc 41 data))))))))

(defun jdrvl:picked-viewport (picked point / data windows i entity boundary circle exact same inside)
  (if picked (setq data (entget picked)))
  (cond
    ((jdrvl:paper-viewport-p data) picked)
    ((setq windows (ssget "_X" (list '(0 . "VIEWPORT") (cons 410 (getvar "CTAB")))))
      ;; Une fenetre decoupee peut renvoyer son contour, voire le cercle
      ;; imprimable superpose cree par Detail 2D.
      (setq circle (jdrvl:circle-geometry picked) i 0)
      (repeat (sslength windows)
        (setq entity (ssname windows i) data (entget entity) i (1+ i))
        (if (jdrvl:paper-viewport-p data)
          (progn
            (setq boundary (cdr (assoc 340 data)))
            (cond
              ((and picked (equal boundary picked)) (setq exact (cons entity exact)))
              ((and circle (equal circle (jdrvl:circle-geometry boundary) 1e-6))
                (setq same (cons entity same))))
            (if (and point (jdrvl:point-in-viewport-p point data boundary))
              (setq inside (cons entity inside))))))
      (cond
        (exact (if (= (length exact) 1) (car exact)))
        (same (if (= (length same) 1) (car same)))
        ((= (length inside) 1) (car inside))))))

(defun jdrvl:format-scale (scale / ratio number)
  (setq ratio (if (< scale 1.0) (/ 1.0 scale) scale)
        number (rtos ratio 2 (if (jdrvl:same-scale-p ratio (fix (+ ratio 0.5))) 0 6)))
  (if (< scale 1.0) (strcat "1:" number) (strcat number ":1")))

(defun c:JHR_COTES_FENETRE (/ *error* doc point picked entity viewport scale report freezes thaws)
  (defun *error* (message)
    (if (and message (not (wcmatch (strcase message) "*CANCEL*,*QUIT*,*ANNUL*")))
      (princ (strcat "\nCotes de la fenetre : " message)))
    (princ))
  (vl-load-com)
  (cond
    ((/= (getvar "TILEMODE") 0)
      (princ "\nOuvrir une presentation pour choisir la fenetre a filtrer."))
    (T
      (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)))
      (if (/= (getvar "CVPORT") 1) (vla-put-MSpace doc :vlax-false))
      (if (setq point (getpoint "\nCliquer dans la fenetre a filtrer ou sur son bord : "))
        (progn
          (setq picked (car (nentselp "" point))
                entity (jdrvl:picked-viewport picked (trans point 1 0)))
          (if entity
            (progn
              (setq viewport (vlax-ename->vla-object entity) scale (vla-get-CustomScale viewport))
              (if (and (numberp scale) (> scale 0.0))
                (progn
                  (princ (strcat "\nEchelle detectee : " (jdrvl:format-scale scale) "."))
                  (setq report (jdrvl:apply-to doc viewport (/ 1.0 scale) entity))
                  (if (jdrvl:get 'ok report)
                    (progn
                      (setq freezes (length (jdrvl:get 'changed-freeze report))
                            thaws (length (jdrvl:get 'changed-thaw report)))
                      (if (= (+ freezes thaws) 0)
                        (princ "\nLes calques de cotes sont deja filtres dans cette fenetre.")
                        (princ (strcat "\nCotes de la fenetre : " (itoa freezes) " calque(s) gele(s), "
                          (itoa thaws) " retabli(s).")))
                      (if (jdrvl:get 'warning report)
                        (princ (strcat "\n" (jdrvl:get 'warning report)))))
                    (princ (strcat "\n" (jdrvl:get 'reason report)))))
                (princ "\nL'echelle de cette fenetre est illisible.")))
            (princ "\nAucune fenetre unique trouvee a cet endroit. Relancer et cliquer sur son bord.")))
        (princ "\nSelection de la fenetre annulee."))))
  (princ))
