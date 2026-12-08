;;; Parameter sections A/B and bounded wire projections. No CAD/DCL calls.
;;; A horizontal coordinate = plan Y; B = plan X - slab nose. '-' mirrors it.
;;; Projection is wireframe, not a hidden-surface or fabrication validation.
(defun e2dc:get (key values) (cdr (assoc key values)))
(defun e2dc:key (view suffix) (strcat "cut" view "_" suffix))
(defun e2dc:number (settings key fallback) (e2dp:field key settings fallback))
(defun e2dc:setting (settings key fallback / value) (setq value (e2dc:get key settings)) (if value value fallback))
(defun e2dc:arrival (result) (+ (e2dc:get 'run result) (e2dc:get 'landing result)))
(defun e2dc:station (result settings view / band ta)
  (if (= view "A") (- (e2dc:arrival result) (e2dc:number settings "cutA_pos" 3122.9))
    (progn (setq band (e2dc:number settings "b" 0.0) ta (e2dp:trig (e2dc:number settings "angleA" 90.0)))
      (- (/ band (cadr ta)) (e2dc:number settings "cutB_pos" 638.1)))))
(defun e2dc:validate (result settings view / mode pos depth)
  (setq mode (e2dc:setting settings (e2dc:key view "mode") "section")
    pos (e2dc:number settings (e2dc:key view "pos") (if (= view "A") 3122.9 638.1))
    depth (e2dc:number settings (e2dc:key view "depth") 0.0))
  (cond
    ((not (member view '("A" "B"))) (e2dp:failure "Coupe A ou B requise."))
    ((not (e2dc:get 'ok result)) (e2dp:failure "Escalier non calcule."))
    ((not (and pos (>= pos 0.0))) (e2dp:failure "Position de coupe positive requise."))
    ((not (member mode '("section" "depth" "full"))) (e2dp:failure "Mode de coupe inconnu."))
    ((not (member (e2dc:setting settings (e2dc:key view "dir") "+") '("+" "-"))) (e2dp:failure "Sens + ou - requis."))
    ((and (= mode "depth") (not (and depth (> depth 0.0)))) (e2dp:failure "Profondeur de regard positive requise."))
    ((not (and (e2dc:number settings "thick" nil) (> (e2dc:number settings "thick" nil) 0.0))) (e2dp:failure "Epaisseur de marche requise."))
    ((and (= (e2dc:get "limon" settings) "1")
      (not (and (> (e2dc:number settings "tw" 0.0) 0.0) (> (e2dc:number settings "tf" 0.0) 0.0)
        (> (e2dc:number settings "b" 0.0) (e2dc:number settings "tw" 0.0))))) (e2dp:failure "Section U complete requise."))
    (T (list (cons 'ok T) (cons 'reason "")))))
(defun e2dc:line (a b c d color) (list a b c d color))
(defun e2dc:box (a b c d color)
  (list (e2dc:line a b c b color) (e2dc:line c b c d color) (e2dc:line c d a d color) (e2dc:line a d a b color)))
(defun e2dc:slice (lines station axis / row a b u v hits)
  (setq hits nil)
  (foreach row lines
    (setq a (nth axis row) b (nth (+ axis 2) row) u (nth (- 1 axis) row) v (nth (- 3 axis) row))
    (if (and (>= station (min a b)) (<= station (max a b)))
      (if (< (abs (- b a)) 0.000001) (setq hits (append hits (list u v)))
        (setq hits (cons (+ u (* (- v u) (/ (- station a) (- b a)))) hits)))))
  (if hits (list (apply 'min (append hits (list (car hits)))) (apply 'max (append hits (list (car hits)))))))
(defun e2dc:clipx (lines lo hi color / row a b t0 t1 aa bb out)
  (setq out nil)
  (foreach row lines
    (setq a (nth 0 row) b (nth 2 row))
    (if (and (>= (max a b) lo) (<= (min a b) hi))
      (progn
        (if (< (abs (- b a)) 0.000001) (setq t0 0.0 t1 1.0)
          (setq aa (/ (- lo a) (- b a)) bb (/ (- hi a) (- b a)) t0 (max 0.0 (min aa bb)) t1 (min 1.0 (max aa bb))))
        (setq out (append out (list (e2dc:line (+ a (* t0 (- b a))) (+ (nth 1 row) (* t0 (- (nth 3 row) (nth 1 row))))
          (+ a (* t1 (- b a))) (+ (nth 1 row) (* t1 (- (nth 3 row) (nth 1 row)))) color)))))))
  out)
(defun e2dc:half (range first last / cross)
  (cond ((and (>= first 0.0) (>= last 0.0)) range) ((and (< first 0.0) (< last 0.0)) nil)
    (T (setq cross (+ (car range) (* (- (cadr range) (car range)) (/ (- first) (- last first)))))
      (if (< first 0.0) (list cross (cadr range)) (list (car range) cross)))))
(defun e2dc:band (result settings x side web / edge width wall co inner outer)
  (setq edge (e2dp:edge result settings x) width (e2dc:number settings "b" 0.0)
    wall (if web (e2dc:number settings "tw" 0.0) width)
    co (cadr (e2dp:trig (e2dc:number settings (if (= side 0) "angleA" "angleB") 90.0))))
  (if edge
    ;; The web backs onto the tread; the flange span extends outwards.
    (if (= side 0) (list (car edge) (+ (car edge) (/ wall co)))
      (list (- (cadr edge) (/ wall co)) (cadr edge)))))
(defun e2dc:band-range (result settings side web y lo hi / range first last)
  (setq range (list lo hi) first (e2dc:band result settings lo side web) last (e2dc:band result settings hi side web))
  (if (and first last)
    (progn
      (setq range (e2dc:half range (- y (car first)) (- y (car last))))
      (if range
        (progn (setq first (e2dc:band result settings (car range) side web) last (e2dc:band result settings (cadr range) side web))
          (e2dc:half range (- (cadr first) y) (- (cadr last) y)))))))
(defun e2dc:u-section (band web z inner / low high bottom top ib it iw)
  (setq low (car band) high (cadr band) bottom (car z) top (cadr z)
    ib (if inner (car inner) bottom) it (if inner (cadr inner) top))
  ;; Rectangular material pieces deliberately keep their shared interfaces.
  (append (e2dc:box (car web) bottom (cadr web) top 4)
    (e2dc:box low bottom high ib 4) (e2dc:box low it high top 4)))
(defun e2dc:side-lines (result settings)
  (e2df:clip-bottom result settings (e2dl:segments result settings)))
(defun e2dc:detail-lines (result settings)
  (e2df:clipped-lines result settings (e2dl:details result settings)))
(defun e2dc:section-a (result settings x / n i g depth thick level edge lines side contour details z inner band web plate footprint part)
  (setq n (e2dc:get 'n result) g (e2dc:get 'g result) thick (e2dc:number settings "thick" 40.0) i 0 lines nil)
  (repeat (1- n)
    (setq depth (e2dp:normal-depth result settings i) level (* (1+ i) (e2dc:get 'h result)))
    (if (and depth (>= x (* i g)) (<= x (+ (* i g) depth)) (setq edge (e2dp:edge result settings x)))
      (setq lines (append lines (e2dc:box (cadr edge) (- level thick) (car edge) level 7))))
    (setq i (1+ i)))
  (if (and (> (e2dc:get 'landing result) 0.0) (>= x (e2dc:get 'run result)) (<= x (e2dc:arrival result)) (setq edge (e2dp:edge result settings x)))
    (setq lines (append lines (e2dc:box (cadr edge) (- (e2dc:get 'height result) thick) (car edge) (e2dc:get 'height result) 7))))
  (if (= (e2dc:get "limon" settings) "1")
    (progn
      (setq contour (e2dc:side-lines result settings) details (e2dc:detail-lines result settings)
        z (e2dc:slice contour x 0) inner (e2dc:slice details x 0) side 0)
      (repeat 2
        (setq band (e2dc:band result settings x side nil) web (e2dc:band result settings x side T))
        (if (and z band web) (setq lines (append lines (e2dc:u-section band web z inner))))
        (setq plate (e2dc:slice (e2dl:cap result settings) x 0))
        (if (and plate band) (setq lines (append lines (e2dc:box (car band) (car plate) (cadr band) (cadr plate) 4))))
        (setq side (1+ side)))
      (setq plate (e2dc:slice (e2df:side result settings) x 0) footprint (e2df:top result settings))
      (if plate
        (progn
          (setq side 0)
          (repeat 2
            (setq part nil i 0)
            (repeat 4 (setq part (append part (list (nth (+ (* side 4) i) footprint))) i (1+ i)))
            (setq band (e2dc:slice part x 0))
            (if band (setq lines (append lines (e2dc:box (car band) (car plate) (cadr band) (cadr plate) 4))))
            (setq side (1+ side)))))))
  (append lines (e2dc:head-a result settings x)))
(defun e2dc:tread-range (result settings y start stop / range first last)
  (setq range (list start stop) first (e2dp:edge result settings start) last (e2dp:edge result settings stop))
  (if (and first last)
    (progn
      (setq range (e2dc:half range (- (car first) y) (- (car last) y)))
      (if range
        (progn (setq first (e2dp:edge result settings (car range)) last (e2dp:edge result settings (cadr range)))
          (e2dc:half range (- y (cadr first)) (- y (cadr last))))))))
(defun e2dc:section-b (result settings y / n i g depth thick level range lines contour details xs row lo hi side domain web plate inner z endpoint)
  (setq n (e2dc:get 'n result) g (e2dc:get 'g result) thick (e2dc:number settings "thick" 40.0) i 0 lines nil)
  (repeat n
    (setq depth (if (= i (1- n)) (e2dc:get 'landing result) (e2dp:normal-depth result settings i))
      level (if (= i (1- n)) (e2dc:get 'height result) (* (1+ i) (e2dc:get 'h result))))
    (if (and depth (> depth 0.0) (setq range (e2dc:tread-range result settings y (* i g) (+ (* i g) depth)))
      (not (and (or (= (e2dc:get "tread_symbol_cut_enabled" settings) "1") (= (e2dc:get "tread_symbol_last_cut_enabled" settings) "1"))
        (member (e2dt:replacement-type result settings "cutB" i) '("cut" "last_cut")))))
      (setq lines (append lines (e2dc:box (car range) (- level thick) (cadr range) level 7))))
    (setq i (1+ i)))
  (if (= (e2dc:get "limon" settings) "1")
    (progn
      (setq contour (e2dc:side-lines result settings) details (e2dc:detail-lines result settings) xs nil side 0)
      (foreach row contour (setq xs (append xs (list (nth 0 row) (nth 2 row)))))
      (if xs
        (progn
          (setq lo (apply 'min xs) hi (apply 'max xs))
          (repeat 2
            (setq domain (e2dc:band-range result settings side nil y lo hi) web (e2dc:band-range result settings side T y lo hi))
            (if domain
              (progn
                (setq lines (append lines (e2dc:clipx contour (car domain) (cadr domain) 4)))
                (if web
                  (setq lines (append lines (e2dc:clipx details (car domain) (car web) 4) (e2dc:clipx details (cadr web) (cadr domain) 4)))
                  (setq lines (append lines (e2dc:clipx details (car domain) (cadr domain) 4))))
                (foreach endpoint domain
                  (setq z (e2dc:slice contour endpoint 0) inner (e2dc:slice details endpoint 0))
                  (if z
                    (if (or (not inner) (and web (>= endpoint (car web)) (<= endpoint (cadr web))))
                      (setq lines (append lines (list (e2dc:line endpoint (car z) endpoint (cadr z) 4))))
                      (setq lines (append lines (list (e2dc:line endpoint (car z) endpoint (car inner) 4) (e2dc:line endpoint (cadr inner) endpoint (cadr z) 4)))))))
                (setq plate (e2dl:cap result settings))
                (setq lines (append lines (e2dc:clipx plate (car domain) (cadr domain) 4)))))
            (setq side (1+ side)))))))
  (append lines (e2dc:foot-b result settings y) (e2dc:head-b result settings y)))
(defun e2dc:segments (result settings view / valid station mode direction depth end section far lines row arrival)
  (setq valid (e2dc:validate result settings view))
  (if (e2dc:get 'ok valid)
    (progn
      (setq station (e2dc:station result settings view) mode (e2dc:setting settings (e2dc:key view "mode") "section")
        direction (if (= (e2dc:setting settings (e2dc:key view "dir") "+") "-") -1.0 1.0)
        arrival (e2dc:arrival result) section (if (= view "A") (e2dc:section-a result settings station) (e2dc:section-b result settings station))
        lines section)
      (if (not (= mode "section")) (setq lines (append lines (e2dc:projection result settings view))))
      ;; Draw projection first so material cut outlines remain legible on top.
      (setq lines (append (vl-remove-if '(lambda (row) (/= (nth 4 row) 8)) lines)
        (vl-remove-if '(lambda (row) (= (nth 4 row) 8)) lines)))
      (setq section nil)
      (foreach row lines
        (setq section (append section (list (e2dc:line (* direction (- (nth 0 row) (if (= view "B") arrival 0.0))) (nth 1 row)
          (* direction (- (nth 2 row) (if (= view "B") arrival 0.0))) (nth 3 row) (nth 4 row))))))
      section)))

;;; Actual swept edges, clipped in the viewing-depth axis before projection.
(defun e2dc:project-wire (row view lo hi / axis a b aa bb t0 t1 outaxis)
  (setq axis (if (= view "A") 0 1) outaxis (- 1 axis) a (nth axis row) b (nth (+ axis 3) row))
  (if (and (>= (max a b) lo) (<= (min a b) hi))
    (progn
      (if (< (abs (- b a)) 0.000001) (setq t0 0.0 t1 1.0)
        (setq aa (/ (- lo a) (- b a)) bb (/ (- hi a) (- b a)) t0 (max 0.0 (min aa bb)) t1 (min 1.0 (max aa bb))))
      (e2dc:line (+ (nth outaxis row) (* t0 (- (nth (+ outaxis 3) row) (nth outaxis row))))
        (+ (nth 2 row) (* t0 (- (nth 5 row) (nth 2 row))))
        (+ (nth outaxis row) (* t1 (- (nth (+ outaxis 3) row) (nth outaxis row))))
        (+ (nth 2 row) (* t1 (- (nth 5 row) (nth 2 row)))) 8))))
(defun e2dc:sweep-bounds (result settings x side plate / footprint part i band web)
  (if (= plate "inside")
    (progn
      (setq band (e2dc:band result settings x side nil) web (e2dc:band result settings x side T))
      (if (and band web) (if (= side 0) (list (cadr web) (cadr band)) (list (car band) (car web)))))
  (if plate
    (progn
      (setq footprint (e2df:top result settings) part nil i 0)
      (if footprint
        (progn (repeat 4 (setq part (append part (list (nth (+ (* side 4) i) footprint))) i (1+ i)))
          (e2dc:slice part x 0))))
    (e2dc:band result settings x side nil))))
(defun e2dc:swept (lines result settings side plate / row first last output)
  (setq output nil)
  (foreach row lines
    (setq first (e2dc:sweep-bounds result settings (nth 0 row) side plate) last (e2dc:sweep-bounds result settings (nth 2 row) side plate))
    (if (and first last)
      (setq output (append output (list
        (list (nth 0 row) (car first) (nth 1 row) (nth 2 row) (car last) (nth 3 row))
        (list (nth 0 row) (cadr first) (nth 1 row) (nth 2 row) (cadr last) (nth 3 row))
        (list (nth 0 row) (car first) (nth 1 row) (nth 0 row) (cadr first) (nth 1 row))
        (list (nth 2 row) (car last) (nth 3 row) (nth 2 row) (cadr last) (nth 3 row)))))))
  output)
(defun e2dc:wires (result settings / n i j g depth thick level front rear vertices edges pair output side)
  (setq n (e2dc:get 'n result) g (e2dc:get 'g result) thick (e2dc:number settings "thick" 40.0) output nil i 0
    edges '((0 1) (1 2) (2 3) (3 0) (4 5) (5 6) (6 7) (7 4) (0 4) (1 5) (2 6) (3 7)))
  (repeat n
    (setq depth (if (= i (1- n)) (e2dc:get 'landing result) (e2dp:normal-depth result settings i))
      level (* (1+ i) (e2dc:get 'h result)))
    (if (and depth (> depth 0.0))
      (progn
        (setq front (e2dp:edge result settings (* i g)) rear (e2dp:edge result settings (+ (* i g) depth)))
        (if (and front rear)
          (progn
            (setq vertices (list
              (list (* i g) (car front) level) (list (* i g) (cadr front) level)
              (list (+ (* i g) depth) (cadr rear) level) (list (+ (* i g) depth) (car rear) level)
              (list (* i g) (car front) (- level thick)) (list (* i g) (cadr front) (- level thick))
              (list (+ (* i g) depth) (cadr rear) (- level thick)) (list (+ (* i g) depth) (car rear) (- level thick))))
            (foreach pair edges (setq output (append output (list (append (nth (car pair) vertices) (nth (cadr pair) vertices))))))))))
    (setq i (1+ i)))
  (if (= (e2dc:get "limon" settings) "1")
    (progn
      (setq side 0)
      (repeat 2
        (setq output (append output
          (e2dc:swept (e2dc:side-lines result settings) result settings side nil)
          (e2dc:swept (e2dc:detail-lines result settings) result settings side "inside")
          (e2dc:swept (e2dl:cap result settings) result settings side nil)) side (1+ side)))
      (setq output (append output (e2dc:foot-wires result settings) (e2dc:head-wires result settings)))))
  output)

(defun e2dc:foot-loop (result settings side level / footprint i row points)
  (setq footprint (e2df:top result settings) i 0 points nil)
  (if footprint
    (repeat 4
      (setq row (nth (+ (* side 4) i) footprint)
        points (append points (list (list (nth 0 row) (nth 1 row) level))) i (1+ i)))) points)
(defun e2dc:foot-wires (result settings / side first last i j output ep)
  (setq side 0 output nil ep (e2df:number "fixthick" settings 12.0))
  (repeat 2
    (setq first (e2dc:foot-loop result settings side 0.0) last (e2dc:foot-loop result settings side ep) i 0)
    (if (and first last)
      (repeat 4
        (setq j (if (= i 3) 0 (1+ i)) output (append output (list
          (append (nth i first) (nth j first)) (append (nth i last) (nth j last)) (append (nth i first) (nth i last)))) i (1+ i))))
    (setq side (1+ side))) output)

(defun e2dc:foot-b (result settings y / footprint side i part range lines plate)
  (setq footprint (e2df:top result settings) plate (e2df:side result settings) side 0 lines nil)
  (if (and footprint plate)
    (repeat 2
      (setq part nil i 0)
      (repeat 4 (setq part (append part (list (nth (+ (* side 4) i) footprint))) i (1+ i)))
      (setq range (e2dc:slice part y 1))
      (if range (setq lines (append lines (e2dc:box (car range) 0.0 (cadr range) (e2df:number "fixthick" settings 12.0) 4))))
      (setq side (1+ side))))
  lines)

;;; Only the new outside mode is added here; established inside views are unchanged.
(defun e2dc:head-a (result settings x / footprint side i part band z output)
  (if (e2df:head-outside settings)
    (progn
      (setq footprint (e2df:head-top result settings) z (e2dc:slice (e2df:head-side result settings) x 0)
        side 0 output nil)
      (if (and footprint z)
        (repeat 2
          (setq part nil i 0)
          (repeat 4 (setq part (append part (list (nth (+ (* side 4) i) footprint))) i (1+ i)))
          (setq band (e2dc:slice part x 0))
          (if band (setq output (append output (e2dc:box (car band) (car z) (cadr band) (cadr z) 4))))
          (setq side (1+ side)))) output)))
(defun e2dc:head-b (result settings y / footprint valid side i part range output)
  (if (e2df:head-outside settings)
    (progn
      (setq footprint (e2df:head-top result settings) valid (e2df:headvalidate result settings) side 0 output nil)
      (if (and footprint (e2df:get 'ok valid) (e2df:get 'active valid))
        (repeat 2
          (setq part nil i 0)
          (repeat 4 (setq part (append part (list (nth (+ (* side 4) i) footprint))) i (1+ i)))
          (setq range (e2dc:slice part y 1))
          (if range (setq output (append output (e2dc:box (car range) (e2df:get 'lower valid)
            (cadr range) (e2df:get 'upper valid) 4))))
          (setq side (1+ side)))) output)))
(defun e2dc:head-wires (result settings / footprint valid side i row low high first last j output)
  (if (e2df:head-outside settings)
    (progn
      (setq footprint (e2df:head-top result settings) valid (e2df:headvalidate result settings) side 0 output nil)
      (if (and footprint (e2df:get 'ok valid) (e2df:get 'active valid))
        (progn
          (setq low (e2df:get 'lower valid) high (e2df:get 'upper valid))
          (repeat 2
            (setq first nil last nil i 0)
            (repeat 4
              (setq row (nth (+ (* side 4) i) footprint)
                first (append first (list (list (nth 0 row) (nth 1 row) low)))
                last (append last (list (list (nth 0 row) (nth 1 row) high))) i (1+ i)))
            (setq i 0)
            (repeat 4
              (setq j (if (= i 3) 0 (1+ i)) output (append output (list
                (append (nth i first) (nth j first)) (append (nth i last) (nth j last))
                (append (nth i first) (nth i last)))) i (1+ i)))
            (setq side (1+ side))))) output)))

;;; Legacy fallback; visibilite_coupes.lsp, loaded last, installs depth classification.
(defun e2dc:projection (result settings view / station direction mode depth end row projected output)
  (setq station (e2dc:station result settings view) direction (if (= (e2dc:setting settings (e2dc:key view "dir") "+") "-") -1.0 1.0)
    mode (e2dc:setting settings (e2dc:key view "mode") "section") output nil)
  (if (not (= mode "section"))
    (progn
      (setq depth (if (= mode "depth") (e2dc:number settings (e2dc:key view "depth") 0.0) (* 4.0 (+ (e2dc:arrival result) (e2dc:number settings "width" 0.0)))) end (+ station (* direction depth)))
      (foreach row (e2dc:wires result settings)
        (setq projected (e2dc:project-wire row view (min station end) (max station end)))
        (if projected (setq output (append output (list projected))))))) output)
