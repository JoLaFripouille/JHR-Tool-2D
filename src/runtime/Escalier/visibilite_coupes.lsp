;;; Triangle depth occlusion for projected edges; no CAD/DCL/state mutations.
(defun e2dv:cross (a b c) (- (* (- (car b) (car a)) (- (cadr c) (cadr a))) (* (- (cadr b) (cadr a)) (- (car c) (car a)))))
(defun e2dv:mix (a b t1) (list (+ (car a) (* t1 (- (car b) (car a)))) (+ (cadr a) (* t1 (- (cadr b) (cadr a)))) (+ (nth 2 a) (* t1 (- (nth 2 b) (nth 2 a))))))
(defun e2dv:project (point axis station direction) (list (nth (- 1 axis) point) (nth 2 point) (* direction (- (nth axis point) station))))
(defun e2dv:clip-poly (points axis value keep-less / previous current pv cv pi ci output hit)
  (setq previous (car (reverse points)) pv (nth axis previous) pi (if keep-less (<= pv value) (>= pv value)) output nil)
  (foreach current points
    (setq cv (nth axis current) ci (if keep-less (<= cv value) (>= cv value)))
    (if (not (eq pi ci))
      (progn (setq hit (e2dv:mix previous current (/ (- value pv) (- cv pv)))) (setq output (append output (list hit)))))
    (if ci (setq output (append output (list current))))
    (setq previous current pv cv pi ci)) output)
(defun e2dv:fan (points / first previous current output)
  (setq output nil)
  (if (>= (length points) 3)
    (progn
      (setq first (car points) previous (cadr points))
      (foreach current (cdr (cdr points)) (setq output (append output (list (list first previous current))) previous current)))) output)
(defun e2dv:prepared (faces axis station direction depth height / face points triangle output)
  (setq output nil)
  (foreach face faces
    (setq points (e2dv:clip-poly face 2 height T))
    (if points (setq points (e2dv:clip-poly points 2 0.0 nil)))
    (setq face nil)
    (foreach triangle points (setq face (append face (list (e2dv:project triangle axis station direction)))))
    (if face (setq face (e2dv:clip-poly face 2 0.0 nil)))
    (if face (setq face (e2dv:clip-poly face 2 depth T)))
    (foreach triangle (e2dv:fan face)
      (if (> (abs (e2dv:cross (car triangle) (cadr triangle) (nth 2 triangle))) 0.000001) (setq output (cons triangle output))))) output)
(defun e2dv:covered (a b triangle / p q r area sign range i first last edge-start edge-end aa bb du dz fa fb)
  (setq p (car triangle) q (cadr triangle) r (nth 2 triangle) area (e2dv:cross p q r) sign (if (> area 0.0) 1.0 -1.0) range '(0.0 1.0) i 0)
  (repeat 3
    (if range
      (progn
        (setq edge-start (nth i triangle) edge-end (nth (if (= i 2) 0 (1+ i)) triangle)
          first (e2dv:mix a b (car range)) last (e2dv:mix a b (cadr range)))
        (setq range (e2dc:half range (* sign (e2dv:cross edge-start edge-end first)) (* sign (e2dv:cross edge-start edge-end last))))))
    (setq i (1+ i)))
  (if range
    (progn
      (setq du (/ (- (* (- (nth 2 q) (nth 2 p)) (- (cadr r) (cadr p))) (* (- (nth 2 r) (nth 2 p)) (- (cadr q) (cadr p)))) area)
        dz (/ (- (* (- (car q) (car p)) (- (nth 2 r) (nth 2 p))) (* (- (car r) (car p)) (- (nth 2 q) (nth 2 p)))) area)
        first (e2dv:mix a b (car range)) last (e2dv:mix a b (cadr range))
        fa (- (nth 2 first) (+ (nth 2 p) (* du (- (car first) (car p))) (* dz (- (cadr first) (cadr p)))) 0.001)
        fb (- (nth 2 last) (+ (nth 2 p) (* du (- (car last) (car p))) (* dz (- (cadr last) (cadr p)))) 0.001))
      (e2dc:half range fa fb))))
(defun e2dv:union (ranges / sorted range output previous)
  (setq sorted (vl-sort ranges '(lambda (a b) (< (car a) (car b)))) output nil previous nil)
  (foreach range sorted
    (if (> (- (cadr range) (car range)) 0.0000001)
      (if (and previous (<= (car range) (+ (cadr previous) 0.0000001)))
        (setq previous (list (car previous) (max (cadr previous) (cadr range))))
        (progn (if previous (setq output (append output (list previous)))) (setq previous range)))))
  (if previous (setq output (append output (list previous)))) output)
(defun e2dv:piece (a b lo hi color / first last)
  (setq first (e2dv:mix a b lo) last (e2dv:mix a b hi))
  (if (> (+ (abs (- (car last) (car first))) (abs (- (cadr last) (cadr first)))) 0.001)
    (e2dc:line (car first) (cadr first) (car last) (cadr last) color)))
(defun e2dv:classify-edge (a b triangles color / triangle range hidden current output row)
  (setq hidden nil current 0.0 output nil)
  (foreach triangle triangles
    (if (and (>= (max (car a) (car b)) (min (car (car triangle)) (car (cadr triangle)) (car (nth 2 triangle))))
      (<= (min (car a) (car b)) (max (car (car triangle)) (car (cadr triangle)) (car (nth 2 triangle))))
      (>= (max (cadr a) (cadr b)) (min (cadr (car triangle)) (cadr (cadr triangle)) (cadr (nth 2 triangle))))
      (<= (min (cadr a) (cadr b)) (max (cadr (car triangle)) (cadr (cadr triangle)) (cadr (nth 2 triangle)))))
      (progn (setq range (e2dv:covered a b triangle)) (if range (setq hidden (cons range hidden))))))
  (foreach range (e2dv:union hidden)
    (if (> (car range) current) (progn (setq row (e2dv:piece a b current (car range) color)) (if row (setq output (append output (list row))))))
    (setq row (e2dv:piece a b (car range) (cadr range) 8)) (if row (setq output (append output (list row))))
    (setq current (max current (cadr range))))
  (if (< current 1.0) (progn (setq row (e2dv:piece a b current 1.0 color)) (if row (setq output (append output (list row)))))) output)
(defun e2dv:surface (a b / i j output)
  (setq i 0 output nil)
  (repeat (length a)
    (setq j (if (= i (1- (length a))) 0 (1+ i))
      output (append output (list (list (nth i a) (nth j a) (nth j b)) (list (nth i a) (nth j b) (nth i b)))) i (1+ i))) output)
(defun e2dv:loft-loop (result settings x side local / raw cp cs sign origin point output)
  (setq raw (e2dc:slice (e2dl:raw-segments result settings) x 0) output nil)
  (if raw
    (progn (setq cp (cadr (e2dp:trig (e2dc:number settings (if (= side 0) "angleA" "angleB") 90.0)))
      cs (/ (e2dc:number settings "sd" 240.0) (max 0.0000001 (- (cadr raw) (car raw))))
      sign (if (= side 0) 1.0 -1.0) origin (e2dp:edge result settings x) origin (if (= side 0) (car origin) (cadr origin)))
      (foreach point local (setq output (append output (list (list x (+ origin (* sign (/ (car point) cp))) (+ (car raw) (/ (cadr point) cs))))))))) output)
(defun e2dv:u-surface (first last floor-level / triangles triangle polygon output)
  (setq triangles (e2dv:surface first last))
  (if (> floor-level 0.0)
    (progn
      (foreach triangle triangles
        (setq polygon (e2dv:clip-poly triangle 2 floor-level nil))
        (if polygon (setq output (append output (e2dv:fan polygon))))) output)
    triangles))
(defun e2dv:faces (result settings / n g thick i depth level front rear a b output rows row xs local side previous current x points low high footprint plate platekind floor-level)
  (setq n (e2dc:get 'n result) g (e2dc:get 'g result) thick (e2dc:number settings "thick" 40.0) i 0 output nil)
  (repeat n
    (setq depth (if (= i (1- n)) (e2dc:get 'landing result) (e2dp:normal-depth result settings i)) level (* (1+ i) (e2dc:get 'h result)))
    (if (and depth (> depth 0.0))
      (progn (setq front (e2dp:edge result settings (* i g)) rear (e2dp:edge result settings (+ (* i g) depth)))
        (if (and front rear)
          (progn
            (setq a (list (list (* i g) (car front) level) (list (* i g) (cadr front) level) (list (+ (* i g) depth) (cadr rear) level) (list (+ (* i g) depth) (car rear) level)) b nil)
            (foreach row a (setq b (append b (list (list (car row) (cadr row) (- level thick))))))
            (setq output (append output (e2dv:fan a) (e2dv:fan b) (e2dv:surface a b)))))))
    (setq i (1+ i)))
  (if (= (e2dc:get "limon" settings) "1")
    (progn
      (setq rows (e2dl:raw-segments result settings) xs nil side 0 local (e2dsx:local settings 2.0)
        floor-level (e2df:material-floor result settings))
      (foreach row rows (setq xs (append xs (list (nth 0 row) (nth 2 row)))))
      (setq xs (vl-sort xs '<))
      (repeat 2
        (setq previous nil)
        (foreach x xs
          (setq current (e2dv:loft-loop result settings x side local))
          (if (and previous current) (setq output (append output (e2dv:u-surface previous current floor-level))))
          (setq previous current))
        ;; Convex closing plates, using their actual side polygon and footprint.
        (foreach platekind '("cap")
          (setq plate (if (= platekind "cap") (e2dl:cap result settings) (e2df:side result settings)))
          (if plate
            (progn
              (setq a nil b nil)
              (foreach row plate
                (setq x (nth 0 row) points (e2dc:sweep-bounds result settings x side (= platekind "foot")))
                (if points (setq a (append a (list (list x (car points) (nth 1 row)))) b (append b (list (list x (cadr points) (nth 1 row)))))))
              (if a (setq output (append output (e2dv:fan a) (e2dv:fan b) (e2dv:surface a b)))))))
        (setq side (1+ side))))) (append output (e2dv:foot-faces result settings) (e2dv:head-faces result settings)))

(defun e2dv:foot-faces (result settings / side first last output ep)
  (setq side 0 output nil ep (e2df:number "fixthick" settings 12.0))
  (repeat 2
    (setq first (e2dc:foot-loop result settings side 0.0) last (e2dc:foot-loop result settings side ep))
    (if (and first last) (setq output (append output (e2dv:fan first) (e2dv:fan last) (e2dv:surface first last))))
    (setq side (1+ side))) output)
(defun e2dv:projection-uncached (result settings view / station direction axis mode depth triangles wire a b range color output part index treadcount)
  (setq station (e2dc:station result settings view) direction (if (= (e2dc:setting settings (e2dc:key view "dir") "+") "-") -1.0 1.0)
    axis (if (= view "A") 0 1) mode (e2dc:setting settings (e2dc:key view "mode") "section") output nil index 0
    treadcount (* 12 (+ (1- (e2dc:get 'n result)) (if (> (e2dc:get 'landing result) 0.0) 1 0))))
  (if (not (= mode "section"))
    (progn
      (setq depth (if (= mode "depth") (e2dc:number settings (e2dc:key view "depth") 0.0) (* 4.0 (+ (e2dc:arrival result) (e2dc:number settings "width" 0.0))))
        triangles (e2dv:prepared (e2dv:faces result settings) axis station direction depth (e2dc:get 'height result)))
      (foreach wire (append (e2dc:wires result settings) (e2dv:head-wires result settings))
        (setq a (e2dv:project (list (nth 0 wire) (nth 1 wire) (nth 2 wire)) axis station direction)
          b (e2dv:project (list (nth 3 wire) (nth 4 wire) (nth 5 wire)) axis station direction)
          range (if (and (= view "B") (< index treadcount)
            (or (= (e2dc:get "tread_symbol_side_enabled" settings) "1") (= (e2dc:get "tread_symbol_cut_enabled" settings) "1")
              (= (e2dc:get "tread_symbol_last_side_enabled" settings) "1") (= (e2dc:get "tread_symbol_last_cut_enabled" settings) "1"))
            (e2dt:replacement-type result settings "cutB" (fix (/ index 12)))) nil
            (e2dc:half '(0.0 1.0) (nth 2 a) (nth 2 b))))
        (if range
          (progn
            (setq range (e2dc:half range
              (- depth (nth 2 (e2dv:mix a b (car range))))
              (- depth (nth 2 (e2dv:mix a b (cadr range))))))
            (if range
              (progn
                (setq color 6 part (e2dv:classify-edge (e2dv:mix a b (car range)) (e2dv:mix a b (cadr range)) triangles color))
                (setq output (append output part))))))
        (setq index (1+ index)))))
  (e2dv:dedupe (e2dv:visible-priority (e2dv:dedupe output))))

(defun e2dv:same (a b / direct reverse-match)
  (setq direct (+ (abs (- (nth 0 a) (nth 0 b))) (abs (- (nth 1 a) (nth 1 b))) (abs (- (nth 2 a) (nth 2 b))) (abs (- (nth 3 a) (nth 3 b))))
    reverse-match (+ (abs (- (nth 0 a) (nth 2 b))) (abs (- (nth 1 a) (nth 3 b))) (abs (- (nth 2 a) (nth 0 b))) (abs (- (nth 3 a) (nth 1 b)))))
  (< (min direct reverse-match) 0.00001))
(defun e2dv:dedupe (lines / row old found output)
  (setq output nil)
  (foreach row lines
    (setq found nil)
    (foreach old output (if (e2dv:same row old) (setq found old)))
    (if (or (not found) (and (= (nth 4 found) 8) (/= (nth 4 row) 8)))
      (progn
        (if found (setq output (vl-remove-if '(lambda (item) (e2dv:same row item)) output)))
        (setq output (append output (list row)))))) output)
;;; At most one scene per section. Text/layer edits never change occlusion geometry.
(setq *e2dv:projection-cache* nil)
(defun e2dv:projection-key (result settings view)
  (list result view (vl-remove-if '(lambda (p) (member (car p)
    '("top_number_height" "top_tread_numbers" "top_walking_line"
      "layer_visible" "layer_hidden" "layer_cut" "layer_hatch"))) settings)))
(defun e2dv:projection (result settings view / key cached rows)
  (setq key (e2dv:projection-key result settings view) cached (assoc view *e2dv:projection-cache*))
  (if (and cached (equal key (cadr cached)))
    (nth 2 cached)
    (progn
      (setq rows (e2dv:projection-uncached result settings view)
        *e2dv:projection-cache* (cons (list view key rows)
          (vl-remove-if '(lambda (entry) (= (car entry) view)) *e2dv:projection-cache*)))
      rows)))

;;; Loaded after coupes.lsp: replace only the projection dispatcher.
(defun e2dc:projection (result settings view) (e2dv:projection result settings view))

;;; A foreground visible edge wins even over a partly coincident hidden edge.
(defun e2dv:visible-priority (lines / visible hidden row item a b dx dy axis lo hi ranges range current piece output)
  (setq visible (vl-remove-if '(lambda (row) (= (nth 4 row) 8)) lines)
    hidden (vl-remove-if '(lambda (row) (/= (nth 4 row) 8)) lines) output visible)
  (foreach row hidden
    (setq a (list (nth 0 row) (nth 1 row) 0.0) b (list (nth 2 row) (nth 3 row) 0.0)
      dx (- (nth 2 row) (nth 0 row)) dy (- (nth 3 row) (nth 1 row)) axis (if (> (abs dx) (abs dy)) 0 1) ranges nil current 0.0)
    (if (> (+ (abs dx) (abs dy)) 0.000001)
      (progn
        (foreach item visible
          (if (and (< (abs (e2dv:cross a b (list (nth 0 item) (nth 1 item)))) 0.0001)
                   (< (abs (e2dv:cross a b (list (nth 2 item) (nth 3 item)))) 0.0001))
            (progn
              (setq lo (/ (- (nth axis item) (nth axis a)) (- (nth axis b) (nth axis a)))
                hi (/ (- (nth (+ axis 2) item) (nth axis a)) (- (nth axis b) (nth axis a)))
                range (list (max 0.0 (min lo hi)) (min 1.0 (max lo hi))))
              (if (> (cadr range) (car range)) (setq ranges (cons range ranges))))))
        (foreach range (e2dv:union ranges)
          (if (> (car range) current)
            (progn (setq piece (e2dv:piece a b current (car range) 8)) (if piece (setq output (append output (list piece))))))
          (setq current (max current (cadr range))))
        (if (< current 1.0) (progn (setq piece (e2dv:piece a b current 1.0 8)) (if piece (setq output (append output (list piece))))))))) output)

(defun e2dv:head-faces (result settings / side rows footprint part row i band a b output)
  (setq rows (e2df:head-side result settings) footprint (e2df:head-top result settings) side 0 output nil)
  (if (and rows footprint)
    (repeat 2
      (setq part nil i 0 a nil b nil)
      (repeat 4 (setq part (append part (list (nth (+ (* side 4) i) footprint))) i (1+ i)))
      (foreach row rows
        (setq band (e2dc:slice part (nth 0 row) 0))
        (if band
          (setq a (append a (list (list (nth 0 row) (car band) (nth 1 row))))
            b (append b (list (list (nth 0 row) (cadr band) (nth 1 row)))))))
      (if a (setq output (append output (e2dv:fan a) (e2dv:fan b) (e2dv:surface a b))))
      (setq side (1+ side)))) output)

(defun e2dv:head-wires (result settings / rows footprint side part i row first last output)
  (setq rows (e2df:head-side result settings) footprint (e2df:head-top result settings) side 0 output nil)
  (if (and rows footprint)
    (repeat 2
      (setq part nil i 0)
      (repeat 4 (setq part (append part (list (nth (+ (* side 4) i) footprint))) i (1+ i)))
      (foreach row rows
        (setq first (e2dc:slice part (nth 0 row) 0) last (e2dc:slice part (nth 2 row) 0))
        (if (and first last)
          (setq output (append output (list
            (list (nth 0 row) (car first) (nth 1 row) (nth 2 row) (car last) (nth 3 row))
            (list (nth 0 row) (cadr first) (nth 1 row) (nth 2 row) (cadr last) (nth 3 row))
            (list (nth 0 row) (car first) (nth 1 row) (nth 0 row) (cadr first) (nth 1 row))
            (list (nth 2 row) (car last) (nth 3 row) (nth 2 row) (cadr last) (nth 3 row)))))))
      (setq side (1+ side)))) output)
