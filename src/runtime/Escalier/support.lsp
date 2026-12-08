;;; JHR stair 2D: one shared tread definition, origin = tread nose.
;;; Loading this file does not inspect or change any drawing.
(vl-load-com)

(defun e2db:fail (message)
  (setq *e2db:last-error* message)
  (list nil message))

(defun e2db:positive (value)
  (and (numberp value) (> value 0.0) (< value 1000000.0)))

(defun e2db:block (name / doc blocks result)
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object))
        blocks (vla-get-Blocks doc)
        result (vl-catch-all-apply 'vla-Item (list blocks name)))
  (if (vl-catch-all-error-p result) nil result))

(defun e2db:origin-zero-p (definition / result)
  ;; Origin is the native definition base point, independent of entity bounds.
  ;; Missing/unreadable Origin is a refusal, never inferred from the profile.
  (if (and definition (vlax-property-available-p definition 'Origin))
    (progn
      (setq result (vl-catch-all-apply
        '(lambda () (vlax-safearray->list
          (vlax-variant-value (vla-get-Origin definition)))) nil))
      (and (not (vl-catch-all-error-p result))
           (= (length result) 3)
           (numberp (car result)) (numberp (cadr result)) (numberp (caddr result))
           (< (abs (car result)) 0.001)
           (< (abs (cadr result)) 0.001)
           (< (abs (caddr result)) 0.001)))
    nil))

(defun e2db:unit-scale-p (reference)
  (and (< (abs (- (vla-get-XScaleFactor reference) 1.0)) 0.000001)
       (< (abs (- (vla-get-YScaleFactor reference) 1.0)) 0.000001)
       (< (abs (- (vla-get-ZScaleFactor reference) 1.0)) 0.000001)))

(defun e2db:bounds (definition / item result low high a b minimum maximum)
  ;; Definition-local bounds of physical profile geometry; ignore annotations.
  (vlax-for item definition
    (if (member (vla-get-ObjectName item)
          '("AcDbLine" "AcDbPolyline" "AcDb2dPolyline" "AcDbArc"
            "AcDbCircle" "AcDbEllipse" "AcDbSpline" "AcDbHatch" "AcDbBlockReference"))
      (progn
        (setq result (vl-catch-all-apply
          '(lambda () (vla-GetBoundingBox item 'low 'high)) nil))
        (if (not (vl-catch-all-error-p result))
          (progn
            (setq a (vlax-safearray->list low) b (vlax-safearray->list high))
            (if minimum
              (setq minimum (mapcar 'min minimum a) maximum (mapcar 'max maximum b))
              (setq minimum a maximum b)))))))
  (if minimum (list minimum maximum) nil))

(defun e2db:profile-depth (definition / bb a b)
  (if (and (e2db:origin-zero-p definition) (setq bb (e2db:bounds definition)))
    (progn
      (setq a (car bb) b (cadr bb))
      ;; Upper front nose at local (0,0), profile extends right and down.
      (if (and (< (abs (car a)) 0.01) (< (abs (cadr b)) 0.01)
               (< (abs (caddr a)) 0.01) (< (abs (caddr b)) 0.01)
               (> (car b) 0.0) (< (cadr a) 0.0))
        (car b)
        nil))))

(defun e2db:effective-name (reference)
  (if (vlax-property-available-p reference 'EffectiveName)
    (vla-get-EffectiveName reference)
    (vla-get-Name reference)))

(defun e2db:example-reference (name / selection index reference found)
  ;; Read only INSERTs; dynamic instances have anonymous actual names.
  (setq index 0 found nil selection (ssget "_X" '((0 . "INSERT"))))
  (if selection
    (while (and (< index (sslength selection)) (not found))
      (setq reference (vlax-ename->vla-object (ssname selection index)))
      (if (= (strcase (e2db:effective-name reference)) (strcase name))
        (setq found reference))
      (setq index (1+ index))))
  found)

(defun e2db:numeric-property (property / value)
  (setq value (vla-get-Value property))
  (and (member (vlax-variant-type value) '(2 3 4 5))
       (numberp (vlax-variant-value value))))

(defun e2db:depth-property (reference / props item label explicit fallback explicit-count numeric-count)
  (setq explicit nil fallback nil explicit-count 0 numeric-count 0)
  (if (= (vla-get-IsDynamicBlock reference) :vlax-true)
    (progn
      (setq props (vlax-invoke reference 'GetDynamicBlockProperties))
      (foreach item props
        (setq label (strcase (vl-string-trim " " (vla-get-PropertyName item))))
        (if (e2db:numeric-property item)
          (progn
            (if (not (= (vla-get-ReadOnly item) :vlax-true))
              (setq numeric-count (1+ numeric-count)))
            (if (= label "PROFONDEUR")
              (setq explicit item explicit-count (1+ explicit-count)))
            (if (member label '("DISTANCE1" "DISTANCE 1")) (setq fallback item)))))))
  (cond
    ((> explicit-count 1) nil)
    ((= explicit-count 1) explicit)
    ((and fallback (= numeric-count 1)) fallback)
    (T nil)))

(defun e2db:checkdepth (name requested / definition dynamic example property current-depth current-value)
  ;; Returns (T "static" nil), (T "dynamic" property-name), or (nil reason).
  ;; Never inserts a probe, changes a property or edits the definition.
  (setq *e2db:last-error* nil)
  (cond
    ((not (e2db:positive requested)) (e2db:fail "Profondeur de marche invalide."))
    ((not (setq definition (e2db:block name)))
      (e2db:fail "Bloc marche profil absent."))
    ((not (e2db:origin-zero-p definition))
      (e2db:fail "Origine de la definition absente/illisible ou differente de (0,0,0)."))
    ((not (= (vla-get-IsDynamicBlock definition) :vlax-true))
      (setq current-depth (e2db:profile-depth definition))
      (if (and current-depth (< (abs (- requested current-depth)) 0.01))
        (list T "static" nil)
        (e2db:fail "Bloc statique : profondeur differente ou base hors nez. Un bloc dynamique est requis.")))
    ((not (setq example (e2db:example-reference name)))
      (e2db:fail "Bloc dynamique : inserer un exemplaire pour identifier sa propriete Profondeur."))
    ((not (e2db:unit-scale-p example))
      (e2db:fail "La reference exemple du bloc doit etre a echelle 1 sur les trois axes."))
    ((not (setq property (e2db:depth-property example)))
      (e2db:fail "Propriete Profondeur absente/ambigue ; Distance1 n'est accepte que s'il est numerique et unique."))
    ((= (vla-get-ReadOnly property) :vlax-true)
      (e2db:fail "Propriete Profondeur en lecture seule."))
    (T
      (setq current-depth (e2db:profile-depth (e2db:block (vla-get-Name example)))
            current-value (vlax-variant-value (vla-get-Value property)))
      (if (and current-depth (< (abs (- current-depth current-value)) 0.01))
        (list T "dynamic" (vla-get-PropertyName property))
        (e2db:fail "La propriete ne correspond pas a la profondeur du profil ou la base n'est pas au nez.")))))

(defun e2db:insertdepth (space name point requested / check reference result property old actual)
  ;; Returns the new VLA block reference or nil. Only a failed NEW insertion is removed.
  (setq check (e2db:checkdepth name requested) reference nil)
  (if (car check)
    (progn
      (setq result (vl-catch-all-apply 'vla-InsertBlock
        (list space (vlax-3d-point point) name 1.0 1.0 1.0 0.0)))
      (if (vl-catch-all-error-p result)
        (e2db:fail (vl-catch-all-error-message result))
        (progn
          (setq reference result)
          (setq result (vl-catch-all-apply
            '(lambda ()
              (if (= (cadr check) "dynamic")
                (progn
                  (setq property (e2db:depth-property reference) old (vla-get-Value property))
                  (vla-put-Value property (vlax-make-variant requested (vlax-variant-type old)))
                  (vla-Update reference)
                  (setq actual (e2db:profile-depth (e2db:block (vla-get-Name reference))))
                  (if (not (and actual (< (abs (- requested actual)) 0.01)))
                    (progn
                      (e2db:fail "Reglage dynamique sans profondeur geometrique attendue ; insertion retiree.")
                      nil)
                    T))
                T)) nil))
          (if (or (vl-catch-all-error-p result) (not result))
            (progn
              (vl-catch-all-apply 'vla-Delete (list reference))
              (setq reference nil)
              (if (vl-catch-all-error-p result)
                (e2db:fail (vl-catch-all-error-message result)))))))))
  reference)

(defun e2db:create-profile (name depth thickness / definition header)
  ;; Explicit caller action only. Never replaces or reapplies an existing block.
  (setq *e2db:last-error* nil)
  (cond
    ((not (and (e2db:positive depth) (e2db:positive thickness)))
      (e2db:fail "Profondeur et epaisseur doivent etre positives.") nil)
    ((e2db:block name)
      (e2db:fail "Bloc deja present : definition conservee sans modification.") nil)
    (T
      (entmake (list '(0 . "BLOCK") '(100 . "AcDbEntity") '(8 . "0")
        '(100 . "AcDbBlockBegin") (cons 2 name) '(70 . 0) '(10 0.0 0.0 0.0)))
      (entmake (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") '(8 . "0")
        '(62 . 256) '(6 . "ByLayer") '(370 . -1) '(100 . "AcDbPolyline")
        '(90 . 4) '(70 . 1) '(10 0.0 0.0) (cons 10 (list depth 0.0))
        (cons 10 (list depth (- thickness))) (cons 10 (list 0.0 (- thickness)))))
      (entmake '((0 . "ENDBLK") (100 . "AcDbEntity") (8 . "0") (100 . "AcDbBlockEnd")))
      (setq definition (e2db:block name))
      (if (and definition (e2db:origin-zero-p definition))
        (progn
          (if (vlax-property-available-p definition 'Units T) (vla-put-Units definition 4))
          (regapp "JHR_ESC2D")
          (setq header (tblobjname "BLOCK" name))
          (if header (entmod (append (entget header)
            (list (list -3 (list "JHR_ESC2D" (cons 1040 depth) (cons 1040 thickness) '(1070 . 1)))))))
          definition)
        (progn (e2db:fail "Creation ou origine (0,0,0) de la definition non confirmee.") nil)))))

(defun c:JHRE2DBLOC (/ depth thickness)
  (if (e2db:block "marche profil")
    (princ "\nLe bloc marche profil existe deja : aucune modification.")
    (progn
      (initget 7) (setq depth (getreal "\nProfondeur du profil de marche (mm) : "))
      (initget 7) (setq thickness (getreal "\nEpaisseur graphique du profil (mm) : "))
      (if (e2db:create-profile "marche profil" depth thickness)
        (princ "\nBloc partage marche profil cree, base au nez, echelle d'insertion 1.")
        (princ (strcat "\n" *e2db:last-error*)))))
  (princ))

(princ)
