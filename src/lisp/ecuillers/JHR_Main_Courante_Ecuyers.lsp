;;; Repartition des ecuyers avec l'entraxe exact, mesure le long du rampant.

(defun jhr-maincourante:choisir-ecuyers (/ choix source entraxe maximum)
  (setq choix (entsel "\nSelectionner le bloc modele d'ecuyer <Sans ecuyers> : ")
        source (if choix (car choix)))
  (cond
    ((not source) nil)
    ((not (equal (cdr (assoc 0 (entget source))) "INSERT"))
     (princ "\nSelectionner une reference de bloc pour les ecuyers.")
     nil)
    (T
     (initget 70)
     (setq entraxe (getdist "\nEntraxe le long du rampant <800 mm> : "))
     (initget 68)
     (setq maximum (getdist "\nRetrait maximal aux extremites <0 : sans limite> : "))
     (list source (if entraxe entraxe 800.0) (if maximum maximum 0.0)))))

(defun jhr-maincourante:positions-ecuyers (p1 p2 entraxe / longueur intervalles retrait distance-along points direction)
  (setq longueur (distance p1 p2))
  (if (and (> longueur 1e-8) (> entraxe 0.0))
    (progn
      ;; Garder un retrait aux deux extremites quand l'entraxe divise exactement la longueur.
      (setq intervalles (max 0 (fix (/ (- longueur 1e-8) entraxe))))
      (if (> intervalles 9999)
        (progn (princ "\nTrop d'ecuyers : verifier l'entraxe et les unites.") nil)
        (progn
          (setq retrait (/ (- longueur (* intervalles entraxe)) 2.0)
                direction (mapcar '(lambda (a b) (/ (- b a) longueur)) p1 p2)
                distance-along retrait)
          (repeat (1+ intervalles)
            (setq points (cons (mapcar '(lambda (origine axe) (+ origine (* distance-along axe))) p1 direction) points)
                  distance-along (+ distance-along entraxe)))
          (reverse points))))))

(defun jhr-maincourante:placer-ecuyers (settings p1 p2 / source points donnee origine fin point avant copie issue entites maximum dx dy orientation horizontal cible)
  (if settings
    (progn
      (setq source (car settings)
            points (jhr-maincourante:positions-ecuyers p1 p2 (cadr settings))
            donnee (entget source)
            maximum (if (caddr settings) (caddr settings) 0.0)
            dx (- (car p2) (car p1))
            dy (- (cadr p2) (cadr p1))
            orientation (if (< dx 0.0) -1.0 1.0))
      (cond
        ((not donnee)
         (princ "\nLe bloc modele des ecuyers n'est plus disponible."))
        ((/= 0 (logand 4 (cdr (assoc 70 (tblsearch "LAYER" (cdr (assoc 8 donnee)))))))
         (princ "\nLe calque du bloc modele des ecuyers est verrouille."))
        ((and points (> maximum 0.0) (> (- (distance p1 (car points)) maximum) 1e-8))
         (princ "\nLe retrait maximal des ecuyers est incompatible avec cet entraxe sur la volee."))
        (points
         (setq origine (trans (cdr (assoc 10 donnee)) source 1)
               fin (if (= 0 (getvar "COPYMODE")) (list "")))
         (foreach point points
           (if (not issue)
             (progn
               ;; COPIER conserve l'etat dynamique et les attributs de la reference.
               (setq avant (entlast)
                     copie (vl-catch-all-apply 'command-s
                             (append (list "_.COPY" source "" "_non" origine "_non" point) fin)))
               (if (and (not (equal avant (entlast)))
                        (equal (cdr (assoc 0 (entget (entlast)))) "INSERT"))
                 (setq entites (cons (entlast) entites))
                 (setq issue T))
               (if (vl-catch-all-error-p copie) (setq issue T))
               (if (and (not issue) (not (equal dy 0.0 1e-8)))
                 (progn
                   ;; Les deux directions de reference sont des points UCS, sans conversion d'angle.
                   (setq horizontal (list (+ (car point) 1.0) (cadr point) (caddr point))
                         cible (list (+ (car point) (* orientation dx)) (+ (cadr point) (* orientation dy)) (caddr point))
                         copie (vl-catch-all-apply 'command-s
                                 (list "_.ROTATE" (car entites) "" "_non" point "_Reference"
                                       "_non" point "_non" horizontal "_Points" "_non" point "_non" cible)))
                   (if (vl-catch-all-error-p copie) (setq issue T)))))))
         (if issue
           (progn
             (foreach copie entites (entdel copie))
             (princ "\nAutoCAD n'a pas pu positionner et orienter les ecuyers.")
             (setq entites nil)))))))
  (reverse entites))

;;; Les points et limites des commandes sont exprimes dans le SCU courant.
(defun jhr-maincourante:segments-ecuyers (ent / data hauteur sommets resultat code point bulge reste)
  (setq data (entget ent))
  (cond
    ((equal (cdr (assoc 0 data)) "LINE")
     (list (list (trans (cdr (assoc 10 data)) 0 1) (trans (cdr (assoc 11 data)) 0 1) 0.0)))
    ((equal (cdr (assoc 0 data)) "LWPOLYLINE")
     (setq hauteur (if (assoc 38 data) (cdr (assoc 38 data)) 0.0))
     (foreach code data
       (cond
         ((= (car code) 10)
          (if point (setq sommets (cons (list point bulge) sommets)))
          (setq point (trans (list (cadr code) (caddr code) hauteur) ent 1) bulge 0.0))
         ((= (car code) 42) (setq bulge (cdr code)))))
     (if point
       (progn
         (setq sommets (reverse (cons (list point bulge) sommets))
               reste (if (= 1 (logand 1 (cdr (assoc 70 data))))
                       (append sommets (list (car sommets)))
                       sommets))
         (while (cdr reste)
           (setq resultat (cons (list (caar reste) (caadr reste) (cadar reste)) resultat)
                 reste (cdr reste)))
         (reverse resultat))))))

(defun jhr-maincourante:point-rampant (bord x / a b t-local)
  (setq a (car bord) b (cadr bord) t-local (/ (- x (car a)) (- (car b) (car a))))
  (mapcar '(lambda (u v) (+ u (* t-local (- v u)))) a b))

(defun jhr-maincourante:dessous-ecuyers (ent / data droits reste segment a b pente meilleure score
    autre pente-autre xg xd test y ya)
  (setq data (entget ent))
  (foreach segment (jhr-maincourante:segments-ecuyers ent)
    (setq a (car segment) b (cadr segment))
    (if (and (equal (caddr segment) 0.0 1e-8)
             (equal (caddr a) (caddr b) 1e-7)
             (not (equal (car a) (car b) 1e-7))
             (not (equal (cadr a) (cadr b) 1e-7)))
      (setq droits (cons (if (< (car a) (car b)) (list a b) (list b a)) droits))))
  (cond
    ((equal (cdr (assoc 0 data)) "LINE") (car droits))
    ((and (equal (cdr (assoc 0 data)) "LWPOLYLINE")
          (= 1 (logand 1 (cdr (assoc 70 data)))))
     (setq reste droits score 0.0)
     (while (cdr reste)
       (setq segment (car reste) a (car segment) b (cadr segment)
             pente (/ (- (cadr b) (cadr a)) (- (car b) (car a))))
       (foreach autre (cdr reste)
         (setq xg (max (car a) (caar autre))
               xd (min (car b) (caadr autre))
               pente-autre (/ (- (cadadr autre) (cadar autre)) (- (caadr autre) (caar autre))))
         (if (and (> (- xd xg) 1e-7)
                  (equal (caddr a) (caddar autre) 1e-7)
                  (equal pente pente-autre (* 1e-7 (max 1.0 (abs pente)))))
           (progn
             (setq test (* (- xd xg) (sqrt (+ 1.0 (* pente pente))))
                   y (cadr (jhr-maincourante:point-rampant segment (/ (+ xg xd) 2.0)))
                   ya (cadr (jhr-maincourante:point-rampant autre (/ (+ xg xd) 2.0))))
             (if (and (> test score) (not (equal y ya 1e-7)))
               (setq score test meilleure (if (< y ya) segment autre))))))
       (setq reste (cdr reste)))
     meilleure)))

(defun jhr-maincourante:abscisse-verticale (choix / segment a b p axe ratio distance2 meilleur borne)
  (setq p (cadr choix))
  (foreach segment (jhr-maincourante:segments-ecuyers (car choix))
    (setq a (car segment) b (cadr segment) axe (mapcar '- b a))
    (if (> (distance a b) 1e-7)
      (progn
        (setq ratio (/ (apply '+ (mapcar '* (mapcar '- p a) axe)) (apply '+ (mapcar '* axe axe)))
              ratio (max 0.0 (min 1.0 ratio))
              distance2 (distance p (mapcar '(lambda (origine d) (+ origine (* ratio d))) a axe)))
        (if (or (null meilleur) (< distance2 meilleur))
          (setq meilleur distance2
                borne (if (and (equal (caddr segment) 0.0 1e-8)
                                (equal (car a) (car b) 1e-7)
                                (equal (caddr a) (caddr b) 1e-7)
                                (not (equal (cadr a) (cadr b) 1e-7)))
                        (car a)))))))
  borne)

(defun jhr-maincourante:limiter-ecuyers (bord x1 x2 / gauche droite)
  (setq gauche (max (caar bord) (min x1 x2)) droite (min (caadr bord) (max x1 x2)))
  (if (> (- droite gauche) 1e-7)
    (list (jhr-maincourante:point-rampant bord gauche)
          (jhr-maincourante:point-rampant bord droite))))

(defun jhr-maincourante:bornes-ecuyers (/ premiere seconde x1 x2 cote)
  ;; Les abscisses nil laissent libre le cote correspondant.
  (cond
    ((not (setq premiere (entsel "\nChoisir une limite verticale <Tout le rampant> : "))) (list nil nil))
    ((not (setq x1 (jhr-maincourante:abscisse-verticale premiere)))
     (princ "\nChoisir une ligne ou un segment droit et vertical.") nil)
    ((setq seconde (entsel "\nChoisir la seconde limite verticale <Une seule limite> : "))
     (if (and (setq x2 (jhr-maincourante:abscisse-verticale seconde)) (not (equal x1 x2 1e-7)))
       (list (min x1 x2) (max x1 x2))
       (progn (princ "\nChoisir une seconde limite verticale distincte.") nil)))
    (T
     (initget 1 "Gauche Droite")
     (setq cote (getkword "\nCote a conserver [Gauche/Droite] : "))
     (if (equal cote "Gauche") (list nil x1) (list x1 nil)))))

(defun jhr-maincourante:poser-ecuyers-sur (ent / *error* bord bornes reglages groupe copies)
  (defun *error* (message)
    (if groupe (vl-catch-all-apply 'command-s '("_.UNDO" "_End")))
    (if (and message (not (wcmatch (strcase message) "*CANCEL*,*QUIT*,*ANNUL*,*BREAK*")))
      (princ (strcat "\nEcuyers : " message)))
    (princ))
  (if (setq bord (jhr-maincourante:dessous-ecuyers ent))
    (if (setq bornes (jhr-maincourante:bornes-ecuyers))
      (if (setq bord (jhr-maincourante:limiter-ecuyers bord
                      (if (car bornes) (car bornes) (caar bord))
                      (if (cadr bornes) (cadr bornes) (caadr bord))))
        (if (setq reglages (jhr-maincourante:choisir-ecuyers))
          (progn
            (if (= 1 (logand 11 (getvar "UNDOCTL")))
              (progn (command-s "_.UNDO" "_Begin") (setq groupe T)))
            (if (setq copies (jhr-maincourante:placer-ecuyers reglages (car bord) (cadr bord)))
              (princ (strcat "\n" (itoa (length copies)) " ecuyer(s) pose(s) sous le rampant.")))))
        (princ "\nLes limites laissent la sous-face hors de la zone choisie.")))
    (princ "\nSous-face indetectable. Choisir le contour ferme de la main courante ou sa ligne inclinee."))
  (*error* nil)
  copies)

(defun c:JHR_ECUYERS_MAIN_COURANTE (/ choix)
  (if (setq choix (entsel "\nChoisir le contour ferme ou la ligne inclinee de la main courante : "))
    (jhr-maincourante:poser-ecuyers-sur (car choix)))
  (princ))

(princ)
