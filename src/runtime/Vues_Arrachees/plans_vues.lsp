;;; JHR vues arrachees : calcul pur, sans commande ni modification du dessin.
;;; boxes : ((xmin ymin xmax ymax) ...), coordonnees modele WCS en mm.
;;; paper-origin : coin bas gauche de l'enveloppe des fenetres, en mm papier.
;;; clip-points est un polygone ferme (sans repetition du premier point).
;;; Les ruptures rentrent dans les fenetres : bounds reste leur enveloppe.

(defun jva:get (key data) (cdr (assoc key data)))
(defun jva:failure (reason) (list (cons 'ok nil) (cons 'reason reason)))
(defun jva:point (x y) (list x y 0.0))
(defun jva:box-valid-p (box)
  (and (listp box) (= (length box) 4)
       (numberp (nth 0 box)) (numberp (nth 1 box))
       (numberp (nth 2 box)) (numberp (nth 3 box))
       (> (nth 2 box) (nth 0 box)) (> (nth 3 box) (nth 1 box))))
(defun jva:box-centre (box)
  (jva:point (/ (+ (nth 0 box) (nth 2 box)) 2.0)
             (/ (+ (nth 1 box) (nth 3 box)) 2.0)))

;;; Insertion stable : contrairement a vl-sort, ne supprime aucun doublon.
(defun jva:insert-box (box boxes axis / before after item inserted)
  (foreach item boxes
    (if (and (not inserted) (< (nth axis box) (nth axis item)))
      (setq before (cons box before) inserted T))
    (setq before (cons item before)))
  (if (not inserted) (setq before (cons box before)))
  (reverse before))
(defun jva:sort-boxes (boxes axis / ordered box)
  (foreach box boxes (setq ordered (jva:insert-box box ordered axis)))
  ordered)

(defun jva:auto-axis (boxes / box centre xmin xmax ymin ymax)
  (foreach box boxes
    (setq centre (jva:box-centre box))
    (if xmin
      (setq xmin (min xmin (car centre)) xmax (max xmax (car centre))
            ymin (min ymin (cadr centre)) ymax (max ymax (cadr centre)))
      (setq xmin (car centre) xmax xmin ymin (cadr centre) ymax ymin)))
  (if (>= (- xmax xmin) (- ymax ymin)) "Horizontal" "Vertical"))

;;; Une dent sur deux reste sur le bord ; les autres rentrent dans la zone.
(defun jva:cut-edge (a b normal amplitude / len intervals j ratio offset points)
  (if (<= amplitude 0.0) (list a b)
    (progn
  (setq len (distance a b)
        ;; Borner avant FIX evite aussi un depassement entier aux echelles extremes.
        intervals (max 2 (fix (min 300.0 (+ 0.999999999 (/ len 3.0))))) j 0)
  (repeat (1+ intervals)
    (setq ratio (/ (float j) intervals)
          offset (if (or (= j 0) (= j intervals) (= (rem j 2) 0)) 0.0
                   (* amplitude (+ 0.75 (* 0.25 (abs (sin (* j 2.3999632297)))))))
          points (cons (jva:point
                         (+ (car a) (* ratio (- (car b) (car a))) (* offset (car normal)))
                         (+ (cadr a) (* ratio (- (cadr b) (cadr a))) (* offset (cadr normal)))) points)
          j (1+ j)))
  (reverse points))))
(defun jva:without-last (items) (reverse (cdr (reverse items))))

(defun jva:clip (part primary first-p last-p gap / centre width height left right bottom top
                 bl br tr tl amplitude lower-edge right-edge upper-edge left-edge breaks points)
  (setq centre (jva:get 'paper-centre part) width (jva:get 'paper-width part)
        height (jva:get 'paper-height part)
        left (- (car centre) (/ width 2.0)) right (+ (car centre) (/ width 2.0))
        bottom (- (cadr centre) (/ height 2.0)) top (+ (cadr centre) (/ height 2.0))
        bl (jva:point left bottom) br (jva:point right bottom)
        tr (jva:point right top) tl (jva:point left top)
        amplitude (if jva:*straight-breaks* 0.0
                    (min 1.0 (/ gap 4.0) (/ (if (= primary 0) width height) 4.0)))
        lower-edge (if (and (= primary 1) (not first-p))
                     (jva:cut-edge bl br '(0.0 1.0) amplitude) (list bl br))
        right-edge (if (and (= primary 0) (not last-p))
                     (jva:cut-edge br tr '(-1.0 0.0) amplitude) (list br tr))
        upper-edge (if (and (= primary 1) (not last-p))
                     (jva:cut-edge tr tl '(0.0 -1.0) amplitude) (list tr tl))
        left-edge (if (and (= primary 0) (not first-p))
                    (jva:cut-edge tl bl '(1.0 0.0) amplitude) (list tl bl))
        points (append (jva:without-last lower-edge) (jva:without-last right-edge)
                       (jva:without-last upper-edge) (jva:without-last left-edge)))
  (if (not first-p) (setq breaks (list (if (= primary 0) left-edge lower-edge))))
  (if (not last-p) (setq breaks (append breaks (list (if (= primary 0) right-edge upper-edge)))))
  (list (cons 'clip-points points) (cons 'breaks breaks)))

(defun jva:plan (boxes axis denominator gap paper-origin
    / reason box axis-name primary transverse ordered previous-end start end
      factor transverse-min cursor centre paper-centre width height part parts
      clip index breaks line point
      xmin ymin xmax ymax)
  (cond
    ((or (not (listp boxes)) (< (length boxes) 2))
      (setq reason "Choisir au moins deux zones distinctes."))
    ((> (length boxes) 20)
      (setq reason "Limiter une vue arrachee a 20 zones."))
    ((not (and (numberp denominator) (> denominator 0.0)))
      (setq reason "L'echelle 1:n exige n strictement positif."))
    ((not (and (numberp gap) (> gap 0.0)))
      (setq reason "L'espace papier entre les zones doit etre strictement positif."))
    ((not (and (listp paper-origin) (>= (length paper-origin) 2)
               (numberp (car paper-origin)) (numberp (cadr paper-origin))))
      (setq reason "Le point de placement papier doit contenir X et Y numeriques."))
    ((not (and (= (type axis) 'STR)
               (member (strcase axis) '("AUTO" "HORIZONTAL" "VERTICAL"))))
      (setq reason "Choisir Auto, Horizontal ou Vertical.")))
  (if (not reason)
    (foreach box boxes
      (if (not (jva:box-valid-p box))
        (setq reason "Chaque zone doit etre un rectangle non vide (xmin ymin xmax ymax)."))))
  (if (not reason)
    (progn
      (setq axis-name (cond ((= (strcase axis) "AUTO") (jva:auto-axis boxes))
                           ((= (strcase axis) "HORIZONTAL") "Horizontal")
                           (T "Vertical"))
            primary (if (= axis-name "Horizontal") 0 1)
            transverse (- 1 primary)
            ordered (jva:sort-boxes boxes primary))
      (foreach box ordered
        (setq start (nth primary box) end (nth (+ primary 2) box))
        (if (and previous-end (< start (- previous-end 1e-8)))
          (setq reason "Les zones se chevauchent suivant le sens d'assemblage."))
        (setq previous-end end))))
  (if reason (jva:failure reason)
    (progn
      (setq factor (/ 1.0 denominator)
            transverse-min (apply 'min (mapcar '(lambda (b) (nth transverse b)) ordered))
            cursor (nth primary paper-origin) index 0)
      (foreach box ordered
        (setq centre (jva:box-centre box)
              width (* factor (- (nth 2 box) (nth 0 box)))
              height (* factor (- (nth 3 box) (nth 1 box)))
              paper-centre
                (if (= primary 0)
                  (jva:point (+ cursor (/ width 2.0))
                    (+ (cadr paper-origin) (* factor (- (cadr centre) transverse-min))))
                  (jva:point (+ (car paper-origin) (* factor (- (car centre) transverse-min)))
                    (+ cursor (/ height 2.0))))
              part (list (cons 'model-centre centre) (cons 'paper-centre paper-centre)
                         (cons 'paper-width width) (cons 'paper-height height)
                         (cons 'model-box box) (cons 'custom-scale factor)))
        (setq clip (jva:clip part primary (= index 0) (= index (1- (length ordered))) gap)
              part (append part (list (cons 'clip-points (jva:get 'clip-points clip))))
              breaks (append breaks (jva:get 'breaks clip)))
        (setq parts (cons part parts) index (1+ index)
              cursor (+ cursor (if (= primary 0) width height) gap)))
      (setq parts (reverse parts))
      (foreach part parts
        (setq centre (jva:get 'paper-centre part) width (/ (jva:get 'paper-width part) 2.0)
              height (/ (jva:get 'paper-height part) 2.0))
        (if xmin
          (setq xmin (min xmin (- (car centre) width)) ymin (min ymin (- (cadr centre) height))
                xmax (max xmax (+ (car centre) width)) ymax (max ymax (+ (cadr centre) height)))
          (setq xmin (- (car centre) width) ymin (- (cadr centre) height)
                xmax (+ (car centre) width) ymax (+ (cadr centre) height))))
      (foreach line breaks
        (foreach point line
          (setq xmin (min xmin (car point)) ymin (min ymin (cadr point))
                xmax (max xmax (car point)) ymax (max ymax (cadr point)))))
      (list (cons 'ok T) (cons 'reason "") (cons 'axis axis-name)
            (cons 'parts parts) (cons 'breaks breaks)
            (cons 'bounds (list xmin ymin xmax ymax))))))

;;; Wrapper optionnel : l'API historique a cinq arguments conserve les zigzags.
;;; La liaison locale dynamique n'ecrit aucune variable globale.
(defun jva:plan-options (boxes axis denominator gap paper-origin zigzag / jva:*straight-breaks*)
  (setq jva:*straight-breaks* (not zigzag))
  (jva:plan boxes axis denominator gap paper-origin))
(princ)

(defun jva:plans-version () "0.3.2")
(princ)
