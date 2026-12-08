;;; Pure layout calculations. Millimetres; no drawing/database operations.
(defun jhrb:fail (reason) (list (cons 'ok nil) (cons 'reason reason)))
(defun jhrb:ceil (value / whole) (setq whole (fix value)) (if (> value whole) (1+ whole) whole))
(defun jhrb:point-p (point)
  (and (listp point) (>= (length point) 2) (numberp (car point)) (numberp (cadr point))))
(defun jhrb:face-layout (len dia postStart postEnd gapMax marginStart marginEnd / usable count gap index centres)
  (if (or (not (numberp len)) (not (numberp dia)) (not (numberp gapMax))
          (not (numberp postStart)) (not (numberp postEnd)) (not (numberp marginStart)) (not (numberp marginEnd))
          (<= len 0.0) (<= dia 0.0) (<= gapMax 0.0)
          (< postStart 0.0) (< postEnd 0.0) (< marginStart 0.0) (< marginEnd 0.0))
    (jhrb:fail "Dimensions invalides.")
    (if (or (/= marginStart 0.0) (/= marginEnd 0.0))
      (jhrb:fail "Vide egal : marges additionnelles non nulles non prises en charge.")
    (progn
      (setq usable (- len (/ (+ postStart postEnd) 2.0) marginStart marginEnd))
      (if (<= usable 0.0) (jhrb:fail "Les montants et marges occupent toute la largeur.")
        (progn
          (setq count (max 0 (jhrb:ceil (/ (- usable gapMax) (+ dia gapMax)))))
          (setq gap (/ (- usable (* count dia)) (1+ count)) index 0 centres nil)
          (if (or (< gap -0.000001) (> count 2000)) (jhrb:fail "Section trop grande ou plus de 2000 barreaux.")
            (progn
              (repeat count
                (setq centres (cons (+ (/ postStart 2.0) marginStart gap (/ dia 2.0) (* index (+ dia gap))) centres)
                      index (1+ index)))
              (list (cons 'ok T) (cons 'count count) (cons 'gap gap) (cons 'centres (reverse centres))
                    (cons 'length len) (cons 'usable usable))))))))))

(defun jhrb:dist (a b / dx dy) (setq dx (- (car b) (car a)) dy (- (cadr b) (cadr a))) (sqrt (+ (* dx dx) (* dy dy))))
(defun jhrb:chain-info (chain shape / rest a b len total segments ux uy oldx oldy valid angle frame)
  (setq rest chain total 0.0 segments nil valid (and (listp chain) (> (length chain) 1)))
  (while (and valid (cdr rest))
    (setq a (car rest) b (cadr rest))
    (if (and (jhrb:point-p a) (jhrb:point-p b)) (setq len (jhrb:dist a b)) (setq len 0.0))
    (if (<= len 0.000001) (setq valid nil)
      (progn
        (setq ux (/ (- (car b) (car a)) len) uy (/ (- (cadr b) (cadr a)) len) angle (atan uy ux))
        ;; Squares retain an identical contour only for straight or right-angle turns.
        (if (and oldx (or (< (+ (* oldx ux) (* oldy uy)) -0.000001)
                         (and (= shape "square") (> (abs (+ (* oldx ux) (* oldy uy))) 0.000001)
                              (< (+ (* oldx ux) (* oldy uy)) 0.999999)))) (setq valid nil))
        (if (not frame) (setq frame (list ux uy)))
        (setq segments (cons (list (car a) (cadr a) (car b) (cadr b) len total ux uy angle) segments)
              total (+ total len) oldx ux oldy uy)))
    (setq rest (cdr rest)))
  (if valid (list total (reverse segments) frame) nil))

(defun jhrb:on-segment (segment station / offset)
  (setq offset (- station (nth 5 segment)))
  (list (+ (nth 0 segment) (* offset (nth 6 segment)))
        (+ (nth 1 segment) (* offset (nth 7 segment))) (nth 8 segment) station))

(defun jhrb:clearance (a b dia shape frame / dx dy qx qy)
  (setq dx (- (car b) (car a)) dy (- (cadr b) (cadr a)))
  (if (= shape "round") (- (sqrt (+ (* dx dx) (* dy dy))) dia)
    (progn
      (setq qx (- (abs (+ (* dx (car frame)) (* dy (cadr frame)))) dia)
            qy (- (abs (- (* dy (car frame)) (* dx (cadr frame)))) dia))
      (if (and (<= qx 0.0) (<= qy 0.0)) (max qx qy)
        (sqrt (+ (* (max 0.0 qx) (max 0.0 qx)) (* (max 0.0 qy) (max 0.0 qy))))))))

(defun jhrb:next (segments previous dia shape frame gap / result seg lower upper middle candidate)
  (while (and segments (not result))
    (setq seg (car segments) lower (max (nth 3 previous) (nth 5 seg)) upper (+ (nth 5 seg) (nth 4 seg)))
    (if (and (> upper (+ lower 0.0000001))
             (>= (jhrb:clearance previous (jhrb:on-segment seg upper) dia shape frame) gap))
      (progn
        ;; The distance to a convex contour along a segment is convex. With the
        ;; entry point inside the gap envelope, this is its first exit.
        (repeat 38
          (setq middle (/ (+ lower upper) 2.0) candidate (jhrb:on-segment seg middle))
          (if (< (jhrb:clearance previous candidate dia shape frame) gap) (setq lower middle) (setq upper middle)))
        (setq result (jhrb:on-segment seg (/ (+ lower upper) 2.0)))))
    (setq segments (cdr segments)))
  result)

(defun jhrb:pack (info dia postStart postEnd shape gap count / segments frame first station positions previous index final remaining valid)
  (setq segments (cadr info) frame (caddr info) first (car segments)
        station (+ (/ postStart 2.0) gap (/ dia 2.0)) valid T positions nil index 1)
  (if (> station (nth 4 first)) nil
    (progn
      (setq previous (jhrb:on-segment first station) positions (list previous))
      (while (and valid (< index count))
        (setq previous (jhrb:next segments previous dia shape frame gap))
        (if previous (setq positions (cons previous positions)) (setq valid nil))
        (setq index (1+ index)))
      (if valid
        (progn
          (setq final (last segments))
          (if (< (nth 3 previous) (nth 5 final))
            (setq remaining (- (car info) (nth 3 previous) (/ (+ postEnd dia) 2.0)))
            (setq remaining (- (+ (* (- (nth 2 final) (car previous)) (nth 6 final))
                                  (* (- (nth 3 final) (cadr previous)) (nth 7 final))) (/ (+ postEnd dia) 2.0))))
          (list (reverse positions) remaining)) nil))))

(defun jhrb:enough (info dia ps pe maxgap shape count / packed)
  (setq packed (jhrb:pack info dia ps pe shape maxgap count))
  (or (not packed) (<= (cadr packed) maxgap)))

(defun jhrb:top-layout (chain dia postStart postEnd gapMax shape / info usable upper lower middle count low high packed gap positions valid rest other)
  (if (or (not (member shape '("round" "square"))) (not (numberp dia)) (<= dia 0.0)
          (not (numberp gapMax)) (<= gapMax 0.0) (not (numberp postStart)) (not (numberp postEnd)) (< postStart 0.0) (< postEnd 0.0))
    (jhrb:fail "Dimensions ou forme invalides.")
    (progn
      (setq info (jhrb:chain-info chain shape))
      (if (not info) (jhrb:fail "Chaine invalide : segments droits ; carres avec angles de 90 degres uniquement.")
        (progn
          (setq usable (- (car info) (/ (+ postStart postEnd) 2.0)))
          (if (and (= (length (cadr info)) 1) (<= usable gapMax))
            (if (> usable 0.0) (list (cons 'ok T) (cons 'count 0) (cons 'gap usable) (cons 'positions nil)) (jhrb:fail "Largeur insuffisante."))
            (progn
              (setq upper (max 1 (jhrb:ceil (/ (- usable gapMax) (+ dia gapMax)))) lower 1)
              (if (or (<= usable 0.0) (> upper 2000)) (jhrb:fail "Largeur insuffisante ou plus de 2000 barreaux.")
                (progn
                  ;; Find the smallest count able to meet the maximum real gap.
                  (while (< lower upper)
                    (setq middle (fix (/ (+ lower upper) 2)))
                    (if (jhrb:enough info dia postStart postEnd gapMax shape middle) (setq upper middle) (setq lower (1+ middle))))
                  (setq count lower low 0.0 high gapMax)
                  (repeat 42
                    (setq middle (/ (+ low high) 2.0) packed (jhrb:pack info dia postStart postEnd shape middle count))
                    (if (or (not packed) (< (cadr packed) middle)) (setq high middle) (setq low middle)))
                  (setq gap (/ (+ low high) 2.0) packed (jhrb:pack info dia postStart postEnd shape gap count))
                  (if (or (not packed) (> (abs (- (cadr packed) gap)) 0.0001)) (jhrb:fail "Aucune repartition a vide egal dans cette chaine.")
                    (progn
                      (setq positions (car packed) rest positions valid T)
                      ;; Reject self-near chains whose non-neighbouring pieces would overlap.
                      (while rest
                        (setq other (cddr rest))
                        (while other
                          (if (< (jhrb:clearance (car rest) (car other) dia shape (caddr info)) (- gap 0.0001)) (setq valid nil))
                          (setq other (cdr other)))
                        (setq rest (cdr rest)))
                      (if (not valid) (jhrb:fail "La chaine repliee provoque un vide inegal ou un chevauchement de barreaux.")
                        (list (cons 'ok T) (cons 'count count) (cons 'gap gap) (cons 'positions positions)
                              (cons 'length (car info)) (cons 'usable usable))))))))))))))
;;; Face panel fill: all bars remain vertical in world XY. Panel vertices are
;;; INSIDE boundaries. Horizontal spacing uses xmin/xmax; with vertical end
;;; faces their clear gaps match the inter-bar gaps. At oblique end faces the
;;; physical clear gap necessarily varies with height, rather than being equal.
(defun jhrb:cross3 (a b p)
  (- (* (- (car b) (car a)) (- (cadr p) (cadr a)))
     (* (- (cadr b) (cadr a)) (- (car p) (car a)))))
(defun jhrb:panel-info (points / clean p prev prevprev rest a b area xmin xmax ymin valid edges index edge other c d c1 c2 c3 c4 dx firstsign oldsign sign changes)
  (setq clean nil valid (and (listp points) (>= (length points) 3) (<= (length points) 129)))
  (if valid
    (foreach p points
      (if (not (jhrb:point-p p)) (setq valid nil)
        (setq clean (cons (list (car p) (cadr p)) clean)))))
  (if valid
    (progn
      (setq clean (reverse clean))
      (if (equal (car clean) (last clean) 0.000001)
        (setq clean (reverse (cdr (reverse clean)))))
      (if (or (< (length clean) 3) (> (length clean) 128)) (setq valid nil))))
  (if valid
    (progn
      (setq xmin (apply 'min (mapcar 'car clean)) xmax (apply 'max (mapcar 'car clean))
        ymin (apply 'min (mapcar 'cadr clean)) area 0.0 prev (last clean)
        prevprev (nth (- (length clean) 2) clean) edges nil index 0 changes 0)
      (foreach p clean
        (setq area (+ area (- (* (car prev) (cadr p)) (* (car p) (cadr prev)))))
        (if (< (jhrb:dist prev p) 0.000001) (setq valid nil))
        ;; A local reversal along the same edge retraces material and is not
        ;; a simple contour, even if no non-adjacent segment crosses it.
        (if (and (< (abs (jhrb:cross3 prevprev prev p)) 0.0000001)
            (< (+ (* (- (car prev) (car prevprev)) (- (car p) (car prev)))
                  (* (- (cadr prev) (cadr prevprev)) (- (cadr p) (cadr prev)))) -0.0000001)) (setq valid nil))
        (setq dx (- (car p) (car prev)))
        (if (> (abs dx) 0.0000001)
          (progn
            (setq sign (if (> dx 0.0) 1 -1))
            (if (and oldsign (/= sign oldsign)) (setq changes (1+ changes)))
            (if (not firstsign) (setq firstsign sign))
            (setq oldsign sign)))
        (setq edges (cons (list prev p index) edges) index (1+ index) prevprev prev prev p))
      (if (and firstsign oldsign (/= firstsign oldsign)) (setq changes (1+ changes)))
      ;; Exactly one left-to-right chain and one right-to-left chain. This
      ;; admits concave palier/ramp combinations but excludes disconnected
      ;; vertical slices, so clipping a bar never creates detached islands.
      (if (or (< (- xmax xmin) 0.000001) (< (abs area) 0.000001) (/= changes 2)) (setq valid nil))
      (setq rest edges)
      (while (and valid rest)
        (setq edge (car rest) a (car edge) b (cadr edge) other (cdr rest))
        (while (and valid other)
          (setq c (car (car other)) d (cadr (car other)))
          (if (and (/= (abs (- (nth 2 edge) (nth 2 (car other)))) 1)
              (/= (abs (- (nth 2 edge) (nth 2 (car other)))) (1- (length edges)))
              (<= (max (min (car a) (car b)) (min (car c) (car d))) (min (max (car a) (car b)) (max (car c) (car d))))
              (<= (max (min (cadr a) (cadr b)) (min (cadr c) (cadr d))) (min (max (cadr a) (cadr b)) (max (cadr c) (cadr d)))))
            (progn
              (setq c1 (jhrb:cross3 a b c) c2 (jhrb:cross3 a b d) c3 (jhrb:cross3 c d a) c4 (jhrb:cross3 c d b))
              (if (and (<= (* c1 c2) 0.0) (<= (* c3 c4) 0.0)) (setq valid nil))))
          (setq other (cdr other)))
        (setq rest (cdr rest)))))
  (if valid (list (cons 'points clean) (cons 'origin (list xmin ymin)) (cons 'length (- xmax xmin))) nil))
(defun jhrb:clip-x (points bound keepgreater / output prev current pin cin ratio crossing)
  (setq output nil prev (last points) pin (if keepgreater (>= (car prev) bound) (<= (car prev) bound)))
  (foreach current points
    (setq cin (if keepgreater (>= (car current) bound) (<= (car current) bound)))
    (if (or (and pin (not cin)) (and cin (not pin)))
      (progn
        (setq ratio (/ (- bound (car prev)) (- (car current) (car prev)))
          crossing (list bound (+ (cadr prev) (* ratio (- (cadr current) (cadr prev))))))
        (if (or (not output) (not (equal crossing (car output) 0.0000001))) (setq output (cons crossing output)))))
    (if (and cin (or (not output) (not (equal current (car output) 0.0000001)))) (setq output (cons current output)))
    (setq prev current pin cin))
  (setq output (reverse output))
  (if (and output (equal (car output) (last output) 0.0000001)) (setq output (reverse (cdr (reverse output)))))
  output)
(defun jhrb:panel-layout (points diameter maximum / info stats centres bars centre polygon xmin)
  (setq info (jhrb:panel-info points))
  (if (not info)
    (jhrb:fail "Contour simple ferme requis : une seule ouverture verticale par abscisse (3 a 128 sommets).")
    (progn
      (setq stats (jhrb:face-layout (cdr (assoc 'length info)) diameter 0.0 0.0 maximum 0.0 0.0))
      (if (not (cdr (assoc 'ok stats))) stats
        (progn
          (setq xmin (car (cdr (assoc 'origin info))) centres nil bars nil)
          (foreach centre (cdr (assoc 'centres stats))
            (setq centre (+ xmin centre) centres (cons centre centres)
              polygon (jhrb:clip-x (jhrb:clip-x (cdr (assoc 'points info)) (- centre (/ diameter 2.0)) T)
                (+ centre (/ diameter 2.0)) nil)
              bars (cons polygon bars)))
          (append (list (cons 'centres (reverse centres)) (cons 'bars (reverse bars)) (assoc 'origin info))
            (vl-remove-if '(lambda (item) (= (car item) 'centres)) stats)))))))
(princ)
