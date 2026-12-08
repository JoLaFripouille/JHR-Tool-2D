;;; Pure stringer outline; no entity, system-variable or global-state mutation.
;;; settings: string keys; numeric values may be numbers or DCL text (decimal comma accepted).
;;; gap > 0 raises the upper edge along the normal to the nose line.
;;; Invalid data or a return shorter than its mitre intersections returns nil.
(defun e2dl:get (key values) (cdr (assoc key values)))
(defun e2dl:number (key values / value)
  (setq value (e2dl:get key values))
  (if (numberp value) value
    (if value (distof (vl-string-translate "," "." value) 2))))
(defun e2dl:line (x1 y1 x2 y2) (list x1 y1 x2 y2 4))
(defun e2dl:raw-segments (result settings / h g run height gap sd mode level length-return m co upper lower start-upper start-lower end-upper end-lower top-level lower-level finish basemode basex start-upper-y start-lower-y base-lines automatic landing topinset)
  (setq h (e2dl:get 'h result) g (e2dl:get 'g result)
    run (e2dl:get 'run result) height (e2dl:get 'height result)
    gap (e2dl:number "gap" settings) sd (e2dl:number "sd" settings)
    mode (e2dl:get "endmode" settings) level (e2dl:get "endlevel" settings)
    length-return (e2dl:number "returnlen" settings)
    basemode (e2dl:get "basemode" settings) basex (e2dl:number "basex" settings))
  (setq topinset (e2dl:number "topinset" settings))
  (if (not topinset) (setq topinset 0.0))
  (if (not basemode) (setq basemode "floor"))
  (if (not basex) (setq basex 0.0))
  (if (and (numberp length-return) (numberp (e2dl:get 'landing result)))
    (setq length-return (max length-return (e2dl:get 'landing result))))
  (if (not mode) (setq mode "floor"))
  (if (not level) (setq level "flush"))
  (setq automatic (e2dl:get "returnauto" settings) landing (e2dl:get 'landing result))
  (if (and (= mode "return") (not (= automatic "0")) (numberp landing))
    (if (> landing 0.0) (setq length-return landing)
      (setq mode "vertical" length-return 0.0)))
  (if (and (e2dl:get 'ok result)
      (numberp h) (> h 0.0) (numberp g) (> g 0.0)
      (numberp run) (> run 0.0) (numberp height) (> height 0.0)
      (numberp gap) (numberp sd) (> sd 0.0)
      (or (= basemode "floor") (= basemode "vertical"))
      (or (= mode "floor") (= mode "return") (= mode "vertical"))
      (or (= level "flush") (= level "offset"))
      (or (= mode "floor") (= mode "vertical") (and (numberp length-return) (> length-return 0.0))))
    (progn
      (setq m (/ (float h) g) co (cos (atan m))
        upper (+ h (/ gap co)) lower (- upper (/ sd co))
        start-upper (/ (- upper) m) start-lower (/ (- lower) m)
        start-upper-y 0.0 start-lower-y 0.0)
      (if (= basemode "vertical")
        (setq start-upper basex start-lower (+ basex sd)
          start-upper-y (+ (* m start-upper) upper)
          start-lower-y (+ (* m start-lower) lower)
          base-lines (list
            (e2dl:line start-upper 0.0 start-upper start-upper-y)
            (e2dl:line start-lower 0.0 start-lower start-lower-y)
            (e2dl:line start-upper 0.0 start-lower 0.0)
            (e2dl:line start-upper start-upper-y start-lower start-lower-y)))
        (setq base-lines (list (e2dl:line start-upper 0.0 start-lower 0.0))))
      (if (and (>= start-upper-y 0.0) (>= start-lower-y 0.0))
        (if (or (= mode "floor") (= mode "vertical"))
          (progn
            (if (= mode "vertical")
              (setq end-upper run end-lower run top-level (+ (* m run) upper) lower-level (+ (* m run) lower))
              (setq end-upper (/ (- height upper) m) end-lower (/ (- height lower) m) top-level height lower-level height))
            (if (and (< start-upper-y top-level) (< start-lower-y lower-level) (<= start-upper end-upper) (<= start-lower end-lower))
              (append (list
                (e2dl:line start-upper start-upper-y end-upper top-level)
                (e2dl:line start-lower start-lower-y end-lower lower-level))
                base-lines (list (e2dl:line end-upper top-level end-lower lower-level)))))
          (progn
            (setq top-level (- (if (= level "offset") (+ height (/ gap co)) height) topinset)
              lower-level (- top-level sd) finish (+ run length-return)
              end-upper (/ (- top-level upper) m) end-lower (/ (- lower-level lower) m))
            (if (and (> lower-level 0.0) (<= end-upper finish) (<= end-lower finish)
                (< start-upper-y top-level) (< start-lower-y lower-level))
              (append (list
                (e2dl:line start-upper start-upper-y end-upper top-level)
                (e2dl:line start-lower start-lower-y end-lower lower-level)
                (e2dl:line end-upper top-level finish top-level)
                (e2dl:line end-lower lower-level finish lower-level))
                base-lines (list
                  (e2dl:line finish top-level finish lower-level)
                  (e2dl:line end-upper top-level end-lower lower-level))))))))))

;;; Inner flange edges only; caller appends to contour exactly once.
(defun e2dl:raw-details (result settings / tf sd gap basex co mode level automatic landing inset inner lines count index output basemode)
  (setq tf (e2dl:number "tf" settings) sd (e2dl:number "sd" settings) gap (e2dl:number "gap" settings))
  (if (and tf sd gap (> tf 0.0) (> sd (* 2.0 tf)))
    (progn
      (setq co (cos (atan (/ (float (e2dl:get 'h result)) (e2dl:get 'g result))))
        basex (e2dl:number "basex" settings) basemode (e2dl:get "basemode" settings)
        mode (e2dl:get "endmode" settings) level (e2dl:get "endlevel" settings)
        automatic (e2dl:get "returnauto" settings) landing (e2dl:get 'landing result)
        inset (if (= level "offset") (- tf (/ tf co)) tf))
      (if (not basex) (setq basex 0.0))
      (setq inner (append (list (cons "gap" (- gap tf)) (cons "sd" (- sd (* 2.0 tf)))
        (cons "basex" (+ basex tf)) (cons "topinset" inset)) settings)
        lines (e2dl:raw-segments result inner)
        count (if (and (= mode "return") (or (= automatic "0") (> landing 0.0))) 4 2)
        index 0 output nil)
      (if lines
        (progn
          (repeat count (setq output (append output (list (nth index lines))) index (1+ index)))
          (if (= basemode "vertical")
            (setq output (append output (list (nth count lines) (nth (1+ count) lines)))))
          output)))))

;;; Clip a segment against the absolute finished-floor ceiling.
(defun e2dl:clip-line (line ceiling / x1 y1 x2 y2 hit clipped)
  (setq x1 (nth 0 line) y1 (nth 1 line) x2 (nth 2 line) y2 (nth 3 line))
  (cond
    ((and (> y1 ceiling) (> y2 ceiling)) nil)
    ((and (<= y1 ceiling) (<= y2 ceiling)) line)
    (T
      (setq hit (+ x1 (* (- x2 x1) (/ (- ceiling y1) (- y2 y1)))))
      (setq clipped (if (> y1 ceiling) (e2dl:line hit ceiling x2 y2) (e2dl:line x1 y1 hit ceiling)))
      (if (> (+ (abs (- (nth 0 clipped) (nth 2 clipped))) (abs (- (nth 1 clipped) (nth 3 clipped)))) 0.000001) clipped))))
(defun e2dl:cut-range (lines ceiling / line x1 y1 x2 y2 xs)
  (setq xs nil)
  (foreach line lines
    (setq x1 (nth 0 line) y1 (nth 1 line) x2 (nth 2 line) y2 (nth 3 line))
    (if (or (and (> y1 ceiling) (<= y2 ceiling)) (and (> y2 ceiling) (<= y1 ceiling)))
      (setq xs (cons (+ x1 (* (- x2 x1) (/ (- ceiling y1) (- y2 y1)))) xs))))
  (if xs (list (apply 'min xs) (apply 'max xs))))
(defun e2dl:clipped (lines ceiling / line clipped output)
  (setq output nil)
  (foreach line lines
    (setq clipped (e2dl:clip-line line ceiling))
    (if clipped (setq output (append output (list clipped)))))
  output)
(defun e2dl:base-segments (result settings / raw height limits output)
  (setq raw (e2dl:raw-segments result settings) height (e2dl:get 'height result))
  (if raw
    (progn
      (setq limits (e2dl:cut-range raw height) output (e2dl:clipped raw height))
      (if (and limits (> (- (cadr limits) (car limits)) 0.000001))
        (setq output (append output (list (e2dl:line (car limits) height (cadr limits) height)))))
      output)))
;;; Separate closing plate: only the removed upper tip, only for a U profile.
(defun e2dl:base-cap (result settings / raw height limits tw tf thick first bottom left right)
  (setq tw (e2dl:number "tw" settings) tf (e2dl:number "tf" settings)
    thick (e2dl:number "capthick" settings) height (e2dl:get 'height result))
  (if (not thick) (setq thick 12.0))
  (if (and tw tf (> tw 0.0) (> tf 0.0) (> thick 0.0) (> height thick))
    (progn
      (setq raw (e2dl:raw-segments result settings) limits (e2dl:cut-range raw height))
      (if (and raw limits (> (- (cadr limits) (car limits)) 0.000001))
        (progn
          (setq first (car raw) bottom (- height thick) left (car limits) right (cadr limits)
            first (+ (nth 0 first) (* (- (nth 2 first) (nth 0 first))
              (/ (- bottom (nth 1 first)) (- (nth 3 first) (nth 1 first))))))
          (list (e2dl:line left height right height) (e2dl:line right height right bottom)
            (e2dl:line right bottom first bottom) (e2dl:line first bottom left height)))))))
(defun e2dl:base-details (result settings / lines plate height thick)
  (setq lines (e2dl:raw-details result settings) plate (e2dl:base-cap result settings)
    height (e2dl:get 'height result) thick (e2dl:number "capthick" settings))
  (if (not thick) (setq thick 12.0))
  (if plate (setq height (- height thick)))
  (e2dl:clipped lines height))

;;; A welded end plate takes its thickness before the fixed slab-contact plane.
;;; Untrimmed helpers above stay available to measure the real contact section.
(defun e2dl:head-limit (result settings / ep end)
  (if (and (= (e2dl:get "headplate" settings) "2")
       (numberp (e2dl:get 'run result)) (numberp (e2dl:get 'landing result)))
    (progn
      (setq ep (e2dl:number "headthick" settings) end (+ (e2dl:get 'run result) (e2dl:get 'landing result)))
      (if (not ep) (setq ep 10.0))
      (if (and (> ep 0.0) (> end ep)) (- end ep)))))
(defun e2dl:head-material-at (result settings x / limit)
  (setq limit (e2dl:head-limit result settings))
  (or (not limit) (<= x (+ limit 0.0000001))))
(defun e2dl:head-clip (lines limit close / row x1 x2 y1 y2 hit clipped output hits low high already)
  (if (not limit) lines
    (progn
      (setq output nil hits nil)
      (foreach row lines
        (setq x1 (nth 0 row) y1 (nth 1 row) x2 (nth 2 row) y2 (nth 3 row) clipped nil)
        (cond
          ((and (<= x1 limit) (<= x2 limit)) (setq clipped row))
          ((and (> x1 limit) (> x2 limit)) nil)
          (T
            (setq hit (+ y1 (* (- y2 y1) (/ (- limit x1) (- x2 x1)))) hits (cons hit hits))
            (setq clipped (if (> x1 limit)
              (list limit hit x2 y2 (nth 4 row)) (list x1 y1 limit hit (nth 4 row))))))
        (if (and clipped (> (+ (abs (- (nth 0 clipped) (nth 2 clipped)))
            (abs (- (nth 1 clipped) (nth 3 clipped)))) 0.000001))
          (setq output (append output (list clipped)))))
      (if (and close hits)
        (progn
          (setq low (apply 'min hits) high (apply 'max hits) already nil)
          (foreach row output
            (if (and (< (abs (- (nth 0 row) limit)) 0.000001) (< (abs (- (nth 2 row) limit)) 0.000001)
                (< (abs (- (min (nth 1 row) (nth 3 row)) low)) 0.000001)
                (< (abs (- (max (nth 1 row) (nth 3 row)) high)) 0.000001)) (setq already T)))
          (if (and (not already) (> (- high low) 0.000001))
            (setq output (append output (list (e2dl:line limit low limit high)))))))
      output)))
(defun e2dl:segments (result settings)
  (e2dl:head-clip (e2dl:base-segments result settings) (e2dl:head-limit result settings) T))
(defun e2dl:cap (result settings)
  (e2dl:head-clip (e2dl:base-cap result settings) (e2dl:head-limit result settings) T))
(defun e2dl:details (result settings)
  (e2dl:head-clip (e2dl:base-details result settings) (e2dl:head-limit result settings) nil))
