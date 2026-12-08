;;; Per-drawing settings only. Loading this file does not read/change a drawing.
;;; The current DWG is touched only by an explicit load-state/save-state call.

(defun e2ds:fail (message)
  (setq *e2ds:last-error* message)
  nil)

(defun e2ds:settings-p (settings / allowed seen item okay)
  (setq allowed '("H" "L" "G" "width" "R" "landing" "P" "thick"
    "erp" "hm" "gm" "strict" "bm" "bx" "bt" "am" "ax"
    "limon" "gap" "section" "sd" "b" "tw" "tf" "reargap" "capthick" "baseplate" "fixthick" "headplate" "headthick" "foot_custom_plate" "head_custom_plate"
    "foot_custom_angle" "foot_custom_mirrorU" "foot_custom_mirrorV" "foot_custom_anchor"
    "head_custom_angle" "head_custom_mirrorU" "head_custom_mirrorV" "head_custom_anchor"
    "r1" "r2" "profiletype" "flangeslope" "tf_from_toe" "overall" "widthmode" "endmode" "endlevel" "returnlen" "returnauto" "basemode" "basex" "angleA" "angleB" "width_start" "overall_start"
    "cutA_enabled" "cutA_pos" "cutA_dir" "cutA_mode" "cutA_depth" "cutB_enabled" "cutB_pos" "cutB_dir" "cutB_mode" "cutB_depth" "foot_plate_auto" "foot_plateU" "foot_plateV" "foot_holes" "foot_dia" "foot_cols" "foot_rows" "foot_pitchU" "foot_pitchV" "foot_shiftU" "foot_shiftV" "head_plate_auto" "head_plateU" "head_plateV" "head_holes" "head_dia" "head_cols" "head_rows" "head_pitchU" "head_pitchV" "head_shiftU" "head_shiftV" "foot_plate_shiftU" "foot_plate_shiftV" "foot_symbol" "foot_symbol_profile" "foot_symbol_enabled" "head_plate_shiftU" "head_plate_shiftV" "head_symbol" "head_symbol_profile" "head_symbol_enabled" "foot_symbol_angle" "foot_symbol_profile_angle" "head_symbol_angle" "head_symbol_profile_angle" "foot_symbol_side" "head_symbol_side" "tread_symbol_side" "tread_symbol_cut" "tread_symbol_side_enabled" "tread_symbol_cut_enabled" "tread_symbol_last_side" "tread_symbol_last_cut" "tread_symbol_last_side_enabled" "tread_symbol_last_cut_enabled" "top_tread_numbers" "top_number_height" "top_walking_line" "layer_visible" "layer_hidden" "layer_cut" "layer_hatch" "background_mask") seen nil okay (listp settings))
  (if okay
    (foreach item settings
      (if (and (listp item) (eq (type (car item)) 'STR)
               (eq (type (cdr item)) 'STR) (member (car item) allowed)
               (not (member (car item) seen)) (<= (strlen (cdr item)) 1024))
        (setq seen (cons (car item) seen))
        (setq okay nil))))
  okay)

(defun e2ds:values-p (settings driver count)
  (and (e2ds:settings-p settings)
       (member driver '("L" "G"))
       (or (null count) (and (eq (type count) 'INT) (>= count 2) (<= count 100000)))))

(defun e2ds:record-p (record / settings driver count)
  ;; Only a fixed data tree is accepted; read is never followed by eval.
  (and (listp record) (= (length record) 3)
       (listp (nth 0 record)) (eq (car (nth 0 record)) 'settings)
       (listp (nth 1 record)) (eq (car (nth 1 record)) 'driver)
       (listp (nth 2 record)) (eq (car (nth 2 record)) 'count)
       (e2ds:values-p (cdr (nth 0 record)) (cdr (nth 1 record)) (cdr (nth 2 record)))))

(defun e2ds:chunks (text / result)
  (setq result nil)
  (while (> (strlen text) 240)
    (setq result (cons (cons 1 (substr text 1 240)) result) text (substr text 241)))
  (reverse (cons (cons 1 text) result)))

(defun e2ds:parse-version (text / value)
  ;; A wrapper makes extra complete expressions visible instead of read's
  ;; usual behaviour of silently ignoring everything after its first value.
  (if (and (> (strlen text) 0) (<= (strlen text) 32768))
    (progn
      (setq value (vl-catch-all-apply 'read (list (strcat "(" text ")"))))
      (if (and (not (vl-catch-all-error-p value)) (listp value) (= (length value) 1)
          (e2ds:record-p (car value))) (car value) nil)) nil))
(defun e2ds:read-versions (data / parts item text total current bad malformed versions value headers unknown)
  ;; Read-only recovery: each repeated V1 header starts an independent version.
  ;; Return valid records oldest -> newest; never discard an intentional empty
  ;; record merely because an earlier version contained more settings.
  (setq *e2ds:state-warning* nil total 0 parts nil malformed 0 headers 0)
  (cond
    ((or (not (listp data)) (> (length data) 20000) (/= (cdr (assoc 0 data)) "XRECORD"))
      (e2ds:fail "Memoire d'escalier absente ou incompatible ; donnees conservees."))
    (T
      (foreach item data
        (if (= (car item) 1)
          (if (and (eq (type (cdr item)) 'STR) (<= (strlen (cdr item)) 240))
            (progn (setq total (+ total (strlen (cdr item)))) (setq parts (cons (cdr item) parts)))
            (setq bad T))))
      (setq parts (reverse parts))
      (if (or bad (> total 1048576) (not parts) (/= (car parts) "JHR_ESC2D_STATE_V1"))
        (e2ds:fail "Format de memoire inconnu ou trop long ; donnees conservees.")
        (progn
          (setq text "" current nil bad nil versions nil)
          (foreach item parts
            (cond
              ((= item "JHR_ESC2D_STATE_V1")
                (if current
                  (progn
                    (setq value (if bad nil (e2ds:parse-version text)))
                    (if value (setq versions (cons value versions)) (setq malformed (1+ malformed)))))
                (setq current T text "" bad nil headers (1+ headers)))
              ((= (substr item 1 17) "JHR_ESC2D_STATE_V") (setq unknown T))
              (T (if (<= (+ (strlen text) (strlen item)) 32768)
                   (setq text (strcat text item)) (setq bad T)))))
          (setq value (if bad nil (e2ds:parse-version text)))
          (if value (setq versions (cons value versions)) (setq malformed (1+ malformed)))
          (cond
            ((or unknown (> headers 1024)) (e2ds:fail "Version de memoire inconnue ; donnees conservees."))
            ((not versions) (e2ds:fail "Memoire d'escalier invalide ; donnees conservees."))
            (T
              (if (or (> headers 1) (> malformed 0))
                (setq *e2ds:state-warning* (strcat "Memoire historique : " (itoa headers) " version(s), "
                  (itoa malformed) " version(s) incomplete(s) ; derniere version valide chargee.")))
              (reverse versions))))))))
(defun e2ds:load-internal (/ data versions)
  (setq data (dictsearch (namedobjdict) "JHR_ESC2D_STATE"))
  (if data
    (progn (setq versions (e2ds:read-versions data)) (if versions (last versions) nil)) nil))

(defun e2ds:load-state (/ result)
  ;; Missing state: nil and no error. Invalid state: nil and last-error.
  (setq *e2ds:last-error* nil *e2ds:state-warning* nil)
  (setq result (vl-catch-all-apply 'e2ds:load-internal nil))
  (if (vl-catch-all-error-p result)
    (e2ds:fail (vl-catch-all-error-message result)) result))

(defun e2ds:core-empty-p (settings / empty key value)
  (setq empty T)
  (foreach key '("H" "L" "G" "width")
    (setq value (cdr (assoc key settings)))
    (if (and value (/= value "")) (setq empty nil))) empty)
(defun e2ds:has-dimensions-p (versions / record settings found)
  (foreach record versions
    (setq settings (cdr (assoc 'settings record)))
    (if (and (cdr (assoc "H" settings)) (/= (cdr (assoc "H" settings)) "")
        (cdr (assoc "L" settings)) (/= (cdr (assoc "L" settings)) "")) (setq found T))) found)
(defun e2ds:payload (data / result item)
  (foreach item data (if (= (car item) 1) (setq result (cons item result)))) (reverse result))
(defun e2ds:replace-payload (entity payload / codes values size)
  ;; Unlike entmod, this native method REPLACES Xrecord user data in place.
  (setq size (1- (length payload)) codes (vlax-make-safearray vlax-vbInteger (cons 0 size))
    values (vlax-make-safearray vlax-vbVariant (cons 0 size)))
  (vlax-safearray-fill codes (mapcar 'car payload))
  (vlax-safearray-fill values (mapcar '(lambda (pair) (vlax-make-variant (cdr pair) vlax-vbString)) payload))
  (vla-SetXRecordData (vlax-ename->vla-object entity) (vlax-make-variant codes) (vlax-make-variant values)))
(defun e2ds:verify-payload (payload record / data versions)
  (setq data (dictsearch (namedobjdict) "JHR_ESC2D_STATE"))
  (if (and (equal (e2ds:payload data) payload) (setq versions (e2ds:read-versions data))
      (= (length versions) 1) (equal (car versions) record)) T
    (e2ds:fail "Relecture de la memoire d'escalier non confirmee.")))
(defun e2ds:save-internal (settings driver count / data record text payload entity versions result)
  (if (not (e2ds:values-p settings driver count))
    (e2ds:fail "Parametres de memoire invalides ; aucune ecriture.")
    (progn
      (setq record (list (cons 'settings settings) (cons 'driver driver) (cons 'count count))
        text (vl-prin1-to-string record))
      (if (> (strlen text) 32768)
        (e2ds:fail "Parametres de memoire trop longs ; aucune ecriture.")
        (progn
          (setq payload (cons '(1 . "JHR_ESC2D_STATE_V1") (e2ds:chunks text))
            data (dictsearch (namedobjdict) "JHR_ESC2D_STATE"))
          (cond
            ((and data (not (setq versions (e2ds:read-versions data)))) nil)
            ((and data (e2ds:core-empty-p settings) (e2ds:has-dimensions-p versions))
              (e2ds:fail "Memoire non remplacee : les dimensions vides ecraseraient un escalier deja renseigne."))
            (data
              (if (equal (e2ds:payload data) payload) T
                (progn
                  (setq entity (cdr (assoc -1 data)))
                  (e2ds:replace-payload entity payload)
                  (e2ds:verify-payload payload record))))
            (T
              (setq entity (entmakex (append
                '((0 . "XRECORD") (100 . "AcDbXrecord") (280 . 1)) payload)))
              (cond
                ((not entity) (e2ds:fail "Impossible de creer la memoire du dessin."))
                ((dictadd (namedobjdict) "JHR_ESC2D_STATE" entity) (e2ds:verify-payload payload record))
                (T (entdel entity) (e2ds:fail "Impossible de rattacher la memoire au dessin."))))))))))

(defun e2ds:save-state (settings driver count / result)
  ;; Persists in the current DWG database; does NOT save the DWG file.
  (setq *e2ds:last-error* nil)
  (setq result (vl-catch-all-apply 'e2ds:save-internal (list settings driver count)))
  (if (vl-catch-all-error-p result)
    (e2ds:fail (vl-catch-all-error-message result)) result))

(princ)
