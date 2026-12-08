;;; Libelle tangent au-dessus du cercle : plan uniquement, aucun objet cree.
;;; Entrees en WCS XY, hauteur modele ; rotations en radians, TEXT gauche/base.
;;; Les avances sont mesurees avec le style reel par textbox, blancs compris.

(defun jdrtxt:version () "1.1")

(defun jdrtxt:get (key data) (cdr (assoc key data)))

(defun jdrtxt:char-spacing (height)
  (if (and (numberp height) (> height 0.0)) (* 0.2 height)))

(defun jdrtxt:ensure-native (/ name loaded module outcome)
  (foreach name (arx)
    (if (wcmatch (strcase name) "*CTEXTAPP*") (setq loaded T)))
  (if loaded T
    (progn
      (setq module (findfile "ctextapp.arx"))
      (if module
        (progn
          (setq outcome (vl-catch-all-apply 'arxload (list module)))
          (not (vl-catch-all-error-p outcome)))))))

;;; Objet natif Express Tools : un seul texte, editable avec ARCTEXT.
;;; Le 330 final est le lien vers l'ARC, distinct du proprietaire de l'entite.
(defun jdrtxt:native-data (text centre radius height styleName fontName bigfont is-shx arc-entity alignment)
  (if (and (jdrtxt:valid-input-p text centre radius height styleName)
           (= (type fontName) 'STR) (/= fontName "") arc-entity
           (numberp alignment))
    (list '(0 . "ARCALIGNEDTEXT") '(100 . "AcDbEntity") '(67 . 0)
      '(410 . "Model") '(8 . "0") '(100 . "AcDbArcAlignedText")
      (cons 1 text) (cons 2 fontName) (cons 3 (if bigfont bigfont ""))
      (cons 7 styleName) (cons 10 centre) (cons 40 radius) '(41 . 1.0)
      (cons 42 height) (cons 43 (jdrtxt:char-spacing height)) (cons 44 (* 0.35 height))
      '(45 . 0.0) '(46 . 0.0) (cons 50 (/ pi 6.0))
      (cons 51 (* pi (/ 5.0 6.0))) '(70 . 0) '(71 . 1)
      (cons 72 alignment) '(73 . 1) '(74 . 0) '(75 . 0) '(76 . 0)
      '(77 . 1) '(78 . 0) (cons 79 (if is-shx 1 0)) '(90 . 256)
      '(210 0.0 0.0 1.0) '(280 . 1) (cons 330 arc-entity))))

(defun jdrtxt:box-width (text height styleName / result lo hi)
  (setq result (vl-catch-all-apply 'textbox
    (list (list (cons 0 "TEXT") (cons 1 text) (cons 7 styleName)
                (cons 40 height) (cons 41 1.0) (cons 50 0.0)
                (cons 51 0.0) (cons 71 0) (cons 72 0) (cons 73 0)))))
  (if (and (not (vl-catch-all-error-p result)) (listp result)
           (= (length result) 2))
    (progn (setq lo (car result) hi (cadr result))
      (if (and (listp lo) (listp hi) (numberp (car lo)) (numberp (car hi)))
        (- (car hi) (car lo))))))

(defun jdrtxt:metrics (text height styleName / sentinel index char advance result ok)
  ;; Encadrer chaque caractere garde les espaces dans l'emprise mesuree.
  (setq sentinel (jdrtxt:box-width "||" height styleName) index 1 ok T)
  (if (numberp sentinel)
    (progn
      (repeat (strlen text)
        (setq char (substr text index 1)
              advance (jdrtxt:box-width (strcat "|" char "|") height styleName))
        (if (and (numberp advance) (>= (- advance sentinel) 0.0))
          (setq result (cons (cons char (- advance sentinel)) result))
          (setq ok nil))
        (setq index (1+ index)))
      (if ok (reverse result)))))

(defun jdrtxt:valid-input-p (text centre radius height styleName / ok code)
  (setq ok (and (= (type text) 'STR) (> (strlen text) 0) (<= (strlen text) 128)
    (listp centre) (= (length centre) 3)
    (numberp (car centre)) (numberp (cadr centre)) (numberp (caddr centre))
    (numberp radius) (> radius 0.0) (numberp height) (> height 0.0)
    (= (type styleName) 'STR) (> (strlen styleName) 0)))
  (if ok (foreach code (vl-string->list text) (if (< code 32) (setq ok nil))))
  ok)

(defun jdrtxt:plan (text centre radius height styleName / metrics item total baseline
                   maxSweep cursor advance theta rotation point glyphs char)
  (if (and (jdrtxt:valid-input-p text centre radius height styleName)
           (setq metrics (jdrtxt:metrics text height styleName)))
    (progn
      (setq total 0.0)
      (foreach item metrics (setq total (+ total (cdr item))))
      (if (> total 1e-10)
        (progn
          (setq maxSweep (/ (* 2.0 pi) 3.0)
                baseline (max (+ radius (* 0.35 height)) (/ total maxSweep))
                cursor 0.0)
          (foreach item metrics
            (setq char (car item) advance (cdr item)
                  theta (- (/ pi 2.0) (/ (- (+ cursor (* 0.5 advance)) (* 0.5 total)) baseline))
                  rotation (- theta (/ pi 2.0)))
            ;; Le milieu de la ligne de base de chaque glyphe est tangent au cercle.
            ;; L'origine TEXT est decalee de sa demi-avance, sans reduire la hauteur.
            (if (and (/= char " ") (/= char (chr 160)))
              (progn
                (setq point (list
                  (- (+ (car centre) (* baseline (cos theta))) (* 0.5 advance (cos rotation)))
                  (- (+ (cadr centre) (* baseline (sin theta))) (* 0.5 advance (sin rotation)))
                  (caddr centre)))
                (setq glyphs (cons (list (cons 'char char) (cons 'point point)
                  (cons 'rotation rotation) (cons 'height height) (cons 'style-name styleName)
                  (cons 'advance advance)) glyphs))))
            (setq cursor (+ cursor advance)))
          (if glyphs (list (cons 'text text) (cons 'centre centre) (cons 'radius radius)
            (cons 'height height) (cons 'style-name styleName) (cons 'baseline-radius baseline)
            (cons 'width total) (cons 'sweep (/ total baseline))
            (cons 'glyphs (reverse glyphs)))))))))
