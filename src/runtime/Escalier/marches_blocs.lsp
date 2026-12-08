;;; User tread references copied intact, never modify source blocks.
(defun e2dt:get (key values) (cdr (assoc key values)))
(defun e2dt:name (view)
  (cdr (assoc view '(("side" . "JHR_ESC2D_SYM_MARCHE_COTE") ("cut" . "JHR_ESC2D_SYM_MARCHE_COUPE")
    ("last_side" . "JHR_ESC2D_SYM_DERNIERE_COTE") ("last_cut" . "JHR_ESC2D_SYM_DERNIERE_COUPE")))))
(defun e2dt:side-type-p (view) (member view '("side" "last_side")))
(defun e2dt:key (view) (strcat "tread_symbol_" view))
(defun e2dt:active (settings view / name)
  (setq name (e2dt:get (e2dt:key view) settings))
  (and (= (e2dt:get (strcat (e2dt:key view) "_enabled") settings) "1") name (/= name "") (= name (e2dt:name view))))
(defun e2dt:fail (message) (setq *e2dt:last-error* message) nil)
(defun e2dt:remember-source (name source / entity data apps app tag)
  ;; Separate metadata preserves the ownership/signature application's XData.
  (regapp "JHR_ESC2D_TREAD_SOURCE")
  (setq entity (e2dv:record name) data (entget entity '("*")) apps (cdr (assoc -3 data)) tag "JHR_ESC2D_TREAD_SOURCE")
  (setq apps (vl-remove-if '(lambda (app) (= (car app) tag)) apps)
    app (list tag '(1000 . "source-v1") (cons 1000 (vla-get-Handle source)) (cons 1000 (vla-get-Name source))))
  (if (not (entmod (append (vl-remove-if '(lambda (row) (= (car row) -3)) data) (list (cons -3 (append apps (list app)))))))
    (progn (e2dt:fail "Origine du bloc marche non memorisee.") (exit))) T)
(defun e2dt:pick-worker (view selected / *e2dv:doc* *e2dv:blocks* *e2dv:changes* *e2dv:last-error* *e2dv:serial* name source existing destination outcome copied preview-lines key *e2dsy:hidden-count*)
  (setq name (e2dt:name view))
  (if (and name selected)
    (if (not (= (cdr (assoc 0 (entget (car selected)))) "INSERT")) (e2dt:fail "Choisir une reference de bloc INSERT.")
      (progn
        (setq *e2dv:doc* (vla-get-ActiveDocument (vlax-get-acad-object)) *e2dv:blocks* (vla-get-Blocks *e2dv:doc*)
          *e2dv:changes* nil *e2dv:serial* 0 *e2dsy:hidden-count* 0 source (vlax-ename->vla-object (car selected)) existing (e2dv:block name))
        (cond
          ((= (vla-get-Name source) name) (e2dt:fail "Le bloc marche ne peut pas contenir sa propre reference."))
          ((and existing (not (e2dv:owned name))) (e2dt:fail "Un bloc utilisateur porte ce nom ; il est conserve."))
          (T (setq outcome (vl-catch-all-apply
              '(lambda () (setq destination (e2dv:edit name) copied (e2dsy:copy-reference source destination))
                (setq preview-lines (e2dsy:snapshot copied))
                ;; Hidden elevations need an inherited-line appearance. A cut
                ;; instead keeps the exact native selected reference: forcing
                ;; its nested hatches to ByBlock can turn a coloured SOLID
                ;; background and its grain into the same colour.
                (if (e2dt:side-type-p view)
                  (progn
                    (vla-put-Name copied (e2dsy:inherited-block (vla-get-Name copied) "JHR_ESC2D_TREAD_" 0))
                    (e2dsy:inherit-properties copied)))
                (e2dt:remember-source name source)) nil))
            (if (vl-catch-all-error-p outcome)
              (progn (e2dv:finish T) (e2dt:fail (vl-catch-all-error-message outcome)))
              (progn
                (setq key (e2dsy:cache-key name) *e2dsy:previews* (cons (cons key preview-lines)
                  (vl-remove-if '(lambda (row) (= (car row) key)) *e2dsy:previews*)))
                (setq *e2dt:preview-cache* nil *e2dv:projection-cache* nil)
                (e2dv:finish nil) name))))))))
(defun e2dt:source-info (name / data apps application rows item *e2dv:doc* *e2dv:blocks*)
  ;; Read only the separate source marker. No fallback based on a guessed name.
  (setq *e2dv:doc* (vla-get-ActiveDocument (vlax-get-acad-object)) *e2dv:blocks* (vla-get-Blocks *e2dv:doc*))
  (if (and (e2dv:block name) (e2dv:owned name))
    (progn
      (setq data (entget (e2dv:record name) '("JHR_ESC2D_TREAD_SOURCE"))
        apps (cdr (assoc -3 data)) application (assoc "JHR_ESC2D_TREAD_SOURCE" apps))
      (foreach item (cdr application)
        (if (= (car item) 1000) (setq rows (cons (cdr item) rows))))
      (setq rows (reverse rows))
      (if (and (= (length rows) 3) (= (car rows) "source-v1"))
        (list (cons 'handle (cadr rows)) (cons 'name (caddr rows))) nil)) nil))
(defun e2dt:restore-cut-source (view / name info entity source)
  ;; Explicit repair only; reuses the same managed wrapper so placed view
  ;; references, block names and insertion positions remain untouched.
  (setq *e2dt:last-error* nil name (e2dt:name view))
  (if (not (member view '("cut" "last_cut")))
    (e2dt:fail "La restauration native concerne uniquement les marches coupees.")
    (progn
      (setq info (e2dt:source-info name) entity (if info (handent (e2dt:get 'handle info))))
      (cond
        ((not info) (e2dt:fail "Origine du bloc marche coupee inconnue : choisir a nouveau le bloc source."))
        ((not (and entity (= (cdr (assoc 0 (entget entity))) "INSERT")))
          (e2dt:fail "Reference source de marche coupee absente : choisir a nouveau le bloc source."))
        (T
          (setq source (vlax-ename->vla-object entity))
          (if (/= (vla-get-Name source) (e2dt:get 'name info))
            (e2dt:fail "La reference source a change de definition ; choisir a nouveau le bloc source.")
            (e2dt:pick-worker view (list entity '(0.0 0.0 0.0)))))))))
(defun e2dt:pick (view / selected outcome)
  (setq *e2dt:last-error* nil)
  (if (not (e2dt:name view)) (e2dt:fail "Vue de marche inconnue.")
    (progn
      (setq selected (vl-catch-all-apply 'entsel (list "\nChoisir le bloc marche, base au nez (Entree annule) : ")))
      (if (not (vl-catch-all-error-p selected))
        (if selected
          (progn (setq outcome (vl-catch-all-apply 'e2dt:pick-worker (list view selected)))
            (if (vl-catch-all-error-p outcome) (e2dt:fail (vl-catch-all-error-message outcome)) outcome)))))))
(defun e2dt:projected (result settings start stop / station direction mode depth edge first last lo hi a b)
  (setq station (e2dc:station result settings "B") mode (e2dc:setting settings "cutB_mode" "section")
    direction (if (= (e2dc:setting settings "cutB_dir" "+") "-") -1.0 1.0)
    first (e2dp:edge result settings start) last (e2dp:edge result settings stop))
  (if (and (not (= mode "section")) first last)
    (progn
      (setq lo (min (car first) (cadr first) (car last) (cadr last))
        hi (max (car first) (cadr first) (car last) (cadr last))
        a (min (* direction (- lo station)) (* direction (- hi station)))
        b (max (* direction (- lo station)) (* direction (- hi station)))
        depth (if (= mode "depth") (e2dc:number settings "cutB_depth" 0.0) nil))
      (and (>= b -0.000001) (or (not depth) (<= a (+ depth 0.000001)))))))
(defun e2dt:special-last (result index)
  (= index (- (e2dt:get 'n result) (if (> (e2dt:get 'landing result) 0.0) 1 2))))
(defun e2dt:placement-type (result settings view index / start stop depth type special limit)
  (if (and (e2dt:get 'ok result) (numberp index))
    (progn
  (setq special (e2dt:special-last result index)
    limit (- (e2dt:get 'n result) (if (> (e2dt:get 'landing result) 0.0) 0 1)))
  (if (and (e2dt:get 'ok result) (numberp index) (>= index 0) (< index limit))
    (progn
      (setq type (if (= view "side") "side"
        (if (and (= view "cutB") (e2dt:get 'ok (e2dc:validate result settings "B")))
          (progn
            (setq start (* index (e2dt:get 'g result))
              depth (if (= index (1- (e2dt:get 'n result))) (e2dt:get 'landing result)
                (e2dp:normal-depth result settings index)) stop (+ start depth))
            (if (e2dc:tread-range result settings (e2dc:station result settings "B") start stop) "cut"
              (if (e2dt:projected result settings start stop) "side"))))))
      (if (and type special) (if (e2dt:active settings (strcat "last_" type)) (strcat "last_" type)) type))))))
(defun e2dt:replacement-type (result settings view index / type)
  (setq type (e2dt:placement-type result settings view index))
  (if (and type (e2dt:active settings type)) type))
(defun e2dt:in-window (point window)
  (or (not window) (and (= (length window) 4)
    (>= (car point) (nth 0 window)) (<= (car point) (nth 1 window))
    (>= (cadr point) (nth 2 window)) (<= (cadr point) (nth 3 window)))))
(defun e2dt:placements (result settings view / output i start stop depth type direction station point valid)
  (setq output nil valid (and (e2dt:get 'ok result) (member view '("side" "cutB"))))
  (if (and valid (= view "cutB")) (setq valid (e2dt:get 'ok (e2dc:validate result settings "B"))))
  (if valid
    (progn
      (setq i 0 direction (if (and (= view "cutB") (= (e2dc:setting settings "cutB_dir" "+") "-")) -1.0 1.0))
      (repeat (if (> (e2dt:get 'landing result) 0.0) (e2dt:get 'n result) (1- (e2dt:get 'n result)))
        (setq start (* i (e2dt:get 'g result)) depth (if (= i (1- (e2dt:get 'n result))) (e2dt:get 'landing result) (e2dp:normal-depth result settings i)) stop (+ start depth) type nil)
        (setq type (e2dt:placement-type result settings view i))
        (if type
          (progn
            (setq point (list (* direction (- start (if (= view "cutB") (e2dc:arrival result) 0.0))) (* (1+ i) (e2dt:get 'h result))))
            (if (e2dt:in-window point (e2dt:get "_tread_window" settings))
              (setq output (append output (list (list (cons 'index i) (cons 'symbolview type) (cons 'point point) (cons 'rotation 0.0) (cons 'mirrorX direction))))))))
        (setq i (1+ i))))) output)
(defun e2dt:ensure-cache (name / key definition object lines *e2dsy:count* *e2dsy:temporary*)
  (setq key (e2dsy:cache-key name))
  (if (not (assoc key *e2dsy:previews*))
    (progn
      (setq definition (e2dv:block name) lines nil *e2dsy:count* 0 *e2dsy:temporary* nil)
      (if (and definition (e2dv:owned name))
        (foreach object (e2dv:objects definition)
          ;; New wrappers preserve nested references. Snapshot only a disposable
          ;; preview copy; the persistent hierarchy is never exploded.
          (setq lines (append lines (if (= (vla-get-ObjectName object) "AcDbBlockReference")
            (e2dsy:snapshot object) (e2dsy:extract object 0))))))
      (setq *e2dsy:previews* (cons (cons key lines) *e2dsy:previews*))))
  (cdr (assoc key *e2dsy:previews*)))
(defun e2dt:preview-uncached (result settings view / placement type name lines row first last output)
  (setq output nil)
  (foreach placement (e2dt:placements result settings view)
    (setq type (e2dt:get 'symbolview placement) name (e2dt:get (e2dt:key type) settings))
    (if (e2dt:active settings type)
      (progn
        (e2dt:ensure-cache name) (setq lines (cdr (assoc (e2dsy:cache-key name) *e2dsy:previews*)))
        (foreach row lines
          (setq first (e2dsy:project-point (list (nth 0 row) (nth 1 row)) placement)
            last (e2dsy:project-point (list (nth 2 row) (nth 3 row)) placement)
            output (cons (list (car first) (cadr first) (car last) (cadr last) (if (e2dt:side-type-p type) 8 (nth 4 row))) output)))))) (reverse output))
;;; Retain one transformed preview per view; native block contents are untouched.
(setq *e2dt:preview-cache* nil)
(defun e2dt:preview (result settings view / type name snapshots key cached rows)
  (setq snapshots nil)
  (foreach type '("side" "cut" "last_side" "last_cut")
    (if (e2dt:active settings type)
      (progn
        (setq name (e2dt:get (e2dt:key type) settings))
        (e2dt:ensure-cache name)
        (setq snapshots (cons (cons name (cdr (assoc (e2dsy:cache-key name) *e2dsy:previews*))) snapshots)))))
  (setq key (list result view snapshots
    (vl-remove-if '(lambda (p) (member (car p)
      '("top_number_height" "top_tread_numbers" "top_walking_line"
        "layer_visible" "layer_hidden" "layer_cut" "layer_hatch"))) settings))
    cached (assoc view *e2dt:preview-cache*))
  (if (and cached (equal key (cadr cached)))
    (nth 2 cached)
    (progn
      (setq rows (e2dt:preview-uncached result settings view)
        *e2dt:preview-cache* (cons (list view key rows)
          (vl-remove-if '(lambda (entry) (= (car entry) view)) *e2dt:preview-cache*)))
      rows)))
(defun e2dt:draw-worker (block result settings view anchorX anchorY / placement type name point mirror object count)
  (setq count 0)
  (foreach placement (e2dt:placements result settings view)
    (setq type (e2dt:get 'symbolview placement) name (e2dt:get (e2dt:key type) settings))
    (if (e2dt:active settings type)
      (progn
        (if (not (and (tblsearch "BLOCK" name) (e2dv:owned name))) (progn (e2dt:fail "Bloc marche absent ou non gere : choisir sa reference.") (exit)))
        (setq point (e2dt:get 'point placement) mirror (e2dt:get 'mirrorX placement)
          object (vla-InsertBlock block (vlax-3d-point (list (- (car point) anchorX) (- (cadr point) anchorY) 0.0)) name mirror 1.0 1.0 0.0)
          *e2dt:created* (cons object *e2dt:created*) count (1+ count))
        (vla-put-Layer object (e2dv:layer (if (e2dt:side-type-p type) "hidden" "visible")))
        (vla-put-Color object 256) (vla-put-Linetype object "ByLayer")))) count)
(defun e2dt:draw (block result settings view anchorX anchorY / *e2dt:created* outcome object)
  (setq *e2dt:created* nil *e2dt:last-error* nil
    outcome (vl-catch-all-apply 'e2dt:draw-worker (list block result settings view anchorX anchorY)))
  (if (vl-catch-all-error-p outcome)
    (progn (foreach object *e2dt:created* (vl-catch-all-apply 'vla-Delete (list object)))
      (if (not *e2dt:last-error*) (e2dt:fail (vl-catch-all-error-message outcome))) nil) outcome))
