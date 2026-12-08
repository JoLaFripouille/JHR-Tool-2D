;;; Bounded, pure planar face extraction. No CAD/database or boundary-search calls.
;;; Input: <=200 straight XY segments and an interior point. Output: ok/points/reason.
(defun jhrbp:fail (message) (list (cons 'ok nil) (cons 'reason message)))
(defun jhrbp:sub (a b) (list (- (car a) (car b)) (- (cadr a) (cadr b))))
(defun jhrbp:add (a b) (list (+ (car a) (car b)) (+ (cadr a) (cadr b))))
(defun jhrbp:cross (a b) (- (* (car a) (cadr b)) (* (cadr a) (car b))))
(defun jhrbp:dot (a b) (+ (* (car a) (car b)) (* (cadr a) (cadr b))))
(defun jhrbp:near (a b / d)
  (setq d (jhrbp:sub a b)) (<= (jhrbp:dot d d) (* *jhrbp:tol* *jhrbp:tol*)))
(defun jhrbp:on (p a b / ab ap squared parameter)
  (setq ab (jhrbp:sub b a) ap (jhrbp:sub p a) squared (jhrbp:dot ab ab))
  (if (<= squared (* *jhrbp:tol* *jhrbp:tol*)) (jhrbp:near p a)
    (progn (setq parameter (/ (jhrbp:dot ap ab) squared))
      (and (>= parameter (- (/ *jhrbp:tol* (sqrt squared))))
        (<= parameter (+ 1.0 (/ *jhrbp:tol* (sqrt squared))))
        (<= (abs (jhrbp:cross ap ab)) (* *jhrbp:tol* (sqrt squared)))))))
(defun jhrbp:intersections (a b c d / ab cd ac denominator parameter other threshold result point)
  (setq ab (jhrbp:sub b a) cd (jhrbp:sub d c) ac (jhrbp:sub c a)
    denominator (jhrbp:cross ab cd)
    threshold (* 1e-12 (sqrt (* (jhrbp:dot ab ab) (jhrbp:dot cd cd)))))
  (if (> (abs denominator) threshold)
    (progn (setq parameter (/ (jhrbp:cross ac cd) denominator) other (/ (jhrbp:cross ac ab) denominator))
      (if (and (>= parameter -1e-10) (<= parameter 1.0000000001) (>= other -1e-10) (<= other 1.0000000001))
        (list (jhrbp:add a (list (* parameter (car ab)) (* parameter (cadr ab))))) nil))
    (progn
      ;; Collinear overlaps are split at their endpoints, then deduplicated.
      (foreach point (list a b c d)
        (if (and (jhrbp:on point a b) (jhrbp:on point c d)) (setq result (cons point result)))) result)))
(defun jhrbp:node (point / index rest found)
  (setq rest *jhrbp:nodes* index 0)
  (while (and rest (not found))
    (if (jhrbp:near point (car rest)) (setq found index)
      (setq index (1+ index) rest (cdr rest))))
  (if found found
    (progn (setq *jhrbp:nodes* (append *jhrbp:nodes* (list point))) index)))
(defun jhrbp:area (points / previous current total)
  (setq previous (car (reverse points)) total 0.0)
  (foreach current points (setq total (+ total (jhrbp:cross previous current)) previous current)) (/ total 2.0))
(defun jhrbp:inside (point points / previous current toggle x y)
  (setq previous (car (reverse points)) x (car point) y (cadr point))
  (foreach current points
    (if (and (or (and (> (cadr previous) y) (<= (cadr current) y)) (and (> (cadr current) y) (<= (cadr previous) y)))
        (< x (+ (car current) (* (- y (cadr current)) (/ (- (car previous) (car current)) (- (cadr previous) (cadr current)))))))
      (setq toggle (not toggle)))
    (setq previous current)) toggle)
(defun jhrbp:next (edge adjacency / u v base candidate point angle delta best bestDelta)
  (setq u (car edge) v (cadr edge) base (jhrbp:sub (nth u *jhrbp:nodes*) (nth v *jhrbp:nodes*))
    base (atan (cadr base) (car base)))
  (foreach candidate (cdr (assoc v adjacency))
    (if (/= candidate u)
      (progn (setq point (jhrbp:sub (nth candidate *jhrbp:nodes*) (nth v *jhrbp:nodes*))
        angle (atan (cadr point) (car point)) delta (- base angle))
        (if (< delta 0.0) (setq delta (+ delta (* 2.0 pi))))
        (if (or (not bestDelta) (< delta bestDelta)) (setq best candidate bestDelta delta)))))
  ;; At a dead end the reverse edge closes a zero-area walk, never a panel.
  (list v (if best best u)))
(defun jhrbp:clean (points / changed output previous current following rest)
  (setq changed T)
  (while (and changed (> (length points) 3))
    (setq changed nil output nil previous (car (reverse points)) rest points)
    (while rest
      (setq current (car rest) following (if (cdr rest) (cadr rest) (car points)))
      (if (jhrbp:on current previous following) (setq changed T) (setq output (cons current output)))
      (setq previous current rest (cdr rest)))
    (setq points (reverse output))) points)
(defun jhrbp:valid-point (point)
  (and (listp point) (>= (length point) 2) (numberp (car point)) (numberp (cadr point))))
(defun jhrbp:sharp-segments (points bulges closed / count edgeCount valid message index point a b previousIndex nextIndex previousPoint nextPoint
    previousDirection nextDirection denominator factor corner output bulge)
  ;; Replace rounded joins by the intersection of their existing straight tangents.
  ;; The original polyline is not edited; no arc chord/tessellation is generated.
  (setq count (length points) edgeCount (if closed count (1- count)) valid T output nil)
  (if (or (< count 2) (> edgeCount 200) (/= (length bulges) edgeCount))
    (setq valid nil message "Polyligne : 2 a 200 segments et une courbure par segment requis."))
  (if valid
    (progn
      (foreach point points (if (not (jhrbp:valid-point point)) (setq valid nil)))
      (foreach bulge bulges (if (not (numberp bulge)) (setq valid nil)))
      (if (not valid) (setq message "Coordonnees ou courbures de polyligne invalides."))))
  (setq index 0)
  (while (and valid (< index edgeCount))
    (setq a (nth index points) b (nth (if (= (1+ index) count) 0 (1+ index)) points) bulge (nth index bulges))
    (if (< (abs bulge) 1e-12)
      (setq output (cons (list a b) output))
      (progn
        (setq previousIndex (if (= index 0) (if closed (1- edgeCount) nil) (1- index))
          nextIndex (if (= (1+ index) edgeCount) (if closed 0 nil) (1+ index)))
        (if (or (not previousIndex) (not nextIndex) (>= (abs bulge) 1.0)
            (> (abs (nth previousIndex bulges)) 1e-12) (> (abs (nth nextIndex bulges)) 1e-12))
          (setq valid nil message "Un conge doit etre encadre par deux segments droits distincts."))
        (if valid
          (progn
            (setq previousPoint (nth previousIndex points)
              nextPoint (nth (if (= (1+ nextIndex) count) 0 (1+ nextIndex)) points)
              previousDirection (jhrbp:sub a previousPoint) nextDirection (jhrbp:sub nextPoint b)
              denominator (jhrbp:cross previousDirection nextDirection))
            (if (<= (abs denominator) (* 1e-10 (sqrt (* (jhrbp:dot previousDirection previousDirection) (jhrbp:dot nextDirection nextDirection)))))
              (setq valid nil message "Impossible de reconstituer un angle vif : tangentes paralleles ou nulles.")
              (progn
                (setq factor (/ (jhrbp:cross (jhrbp:sub b a) nextDirection) denominator)
                  corner (jhrbp:add a (list (* factor (car previousDirection)) (* factor (cadr previousDirection)))))
                (if (or (< factor -1e-8) (> (jhrbp:dot (jhrbp:sub corner b) nextDirection) 1e-6) (< (* denominator bulge) 0.0))
                  (setq valid nil message "Courbure ambigue : les droites ne definissent pas un conge d'angle.")
                  (setq output (cons (list corner b) (cons (list a corner) output))))))))))
    (if (> (length output) 200) (setq valid nil message "Plus de 200 segments apres reconstitution des angles."))
    (setq index (1+ index)))
  (if valid (list (cons 'ok T) (cons 'segments (reverse output))) (jhrbp:fail message)))
(defun jhrbp:simple-walk (points / seen valid point)
  (setq valid T)
  (foreach point points
    (if (member point seen) (setq valid nil) (setq seen (cons point seen)))) valid)
(defun jhrbp:face-at (segments seed / *jhrbp:tol* *jhrbp:nodes* valid local span segment point rest other splits intersections ordered edges
    a b index nodeA nodeB previous adjacency entry neighbours edge visited walk current polygon area best bestArea step limit onBoundary tooComplex)
  (setq valid (and (listp segments) (> (length segments) 2) (<= (length segments) 200) (jhrbp:valid-point seed)) local nil span 1.0)
  (if valid
    (foreach segment segments
      (if (and (listp segment) (= (length segment) 2) (jhrbp:valid-point (car segment)) (jhrbp:valid-point (cadr segment)))
        (progn (setq a (jhrbp:sub (car segment) seed) b (jhrbp:sub (cadr segment) seed))
          (setq local (cons (list a b) local) span (max span (abs (car a)) (abs (cadr a)) (abs (car b)) (abs (cadr b)))))
        (setq valid nil))))
  (if (not valid) (jhrbp:fail "Contour : entre 3 et 200 segments XY droits requis.")
    (progn
      (setq *jhrbp:tol* (max 1e-7 (* span 1e-9)) *jhrbp:nodes* nil edges nil)
      ;; Split every source edge at all intersections. The 200-edge cap bounds O(n2).
      (foreach segment local
        (setq a (car segment) b (cadr segment))
        (if (and (not tooComplex) (not (jhrbp:near a b)))
          (progn
            (if (jhrbp:on '(0.0 0.0) a b) (setq onBoundary T))
            (setq splits (list a b))
            (foreach other local
              (setq intersections (jhrbp:intersections a b (car other) (cadr other)))
              (foreach point intersections (setq splits (cons point splits))))
            (setq ordered (vl-sort splits '(lambda (p q) (< (jhrbp:dot (jhrbp:sub p a) (jhrbp:sub b a)) (jhrbp:dot (jhrbp:sub q a) (jhrbp:sub b a))))) previous nil)
            (foreach point ordered
              (if (not tooComplex)
                (progn
                  (setq nodeA (jhrbp:node point))
                  (if (and previous (/= previous nodeA))
                    (progn (setq edge (if (< previous nodeA) (list previous nodeA) (list nodeA previous)))
                      (if (not (member edge edges)) (setq edges (cons edge edges)))))
                  (setq previous nodeA)
                  (if (> (length edges) 1200) (setq tooComplex T))))))))
      (cond
        (onBoundary (jhrbp:fail "Cliquer a l'interieur du panneau, pas sur son contour."))
        (tooComplex (jhrbp:fail "Contour trop complexe : limiter la zone aux profils du panneau."))
        (T
          (setq adjacency nil)
          (foreach edge edges
            (foreach segment (list edge (reverse edge))
              (setq a (car segment) b (cadr segment) entry (assoc a adjacency))
              (if entry (setq adjacency (subst (append entry (list b)) entry adjacency))
                (setq adjacency (cons (list a b) adjacency)))))
          (setq visited nil limit (* 2 (length edges)))
          (foreach segment edges
            (foreach edge (list segment (reverse segment))
              (if (not (member edge visited))
                (progn
                  (setq current edge walk nil polygon nil step 0)
                  (while (and (< step limit) (not (member current walk)))
                    (setq walk (cons current walk) visited (cons current visited)
                      polygon (cons (nth (car current) *jhrbp:nodes*) polygon)
                      current (jhrbp:next current adjacency) step (1+ step)))
                  (if (and (equal current edge) (>= (length polygon) 3))
                    (progn (setq polygon (reverse polygon) area (jhrbp:area polygon))
                      (if (and (> area (* *jhrbp:tol* *jhrbp:tol*)) (jhrbp:simple-walk polygon) (jhrbp:inside '(0.0 0.0) polygon)
                        (or (not bestArea) (< area bestArea))) (setq best polygon bestArea area))))))))
          (if best
            (list (cons 'ok T) (cons 'points (mapcar '(lambda (p) (jhrbp:add p seed)) (jhrbp:clean best))))
            (jhrbp:fail "Aucun panneau ferme au point clique. Choisir uniquement ses profils ou fermer les raccords.")))))))
(princ)
