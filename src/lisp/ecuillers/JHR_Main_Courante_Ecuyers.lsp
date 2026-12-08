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

(defun jhr-maincourante:copier-ecuyers (source placements / donnee origine fin avant copie issue
    entites emplacement point direction cible)
  (setq donnee (entget source))
  (cond
    ((not donnee) (princ "\nLe bloc modele des ecuyers n'est plus disponible."))
    ((/= 0 (logand 4 (cdr (assoc 70 (tblsearch "LAYER" (cdr (assoc 8 donnee)))))))
     (princ "\nLe calque du bloc modele des ecuyers est verrouille."))
    (placements
     (setq origine (trans (cdr (assoc 10 donnee)) source 1)
           fin (if (= 0 (getvar "COPYMODE")) (list "")))
     (foreach emplacement placements
       (if (not issue)
         (progn
           (setq point (car emplacement) direction (cadr emplacement) avant (entlast)
                 copie (vl-catch-all-apply 'command-s
                         (append (list "_.COPY" source "" "_non" origine "_non" point) fin)))
           (if (and (not (equal avant (entlast)))
                    (equal (cdr (assoc 0 (entget (entlast)))) "INSERT"))
             (setq entites (cons (entlast) entites))
             (setq issue T))
           (if (vl-catch-all-error-p copie) (setq issue T))
           (if (and (not issue) (not (equal (cadr direction) 0.0 1e-8)))
             (progn
               (setq cible (mapcar '+ point direction)
                     copie (vl-catch-all-apply 'command-s
                             (list "_.ROTATE" (car entites) "" "_non" point "_Reference"
                                   "_non" point "_non" (list (+ (car point) 1.0) (cadr point) (caddr point))
                                   "_Points" "_non" point "_non" cible)))
               (if (vl-catch-all-error-p copie) (setq issue T)))))))
     (if issue
       (progn
         (foreach copie entites (entdel copie))
         (princ "\nAutoCAD n'a pas pu positionner et orienter les ecuyers.")
         (setq entites nil)))))
  (reverse entites))

(defun jhr-maincourante:placer-ecuyers (settings p1 p2 / points maximum direction)
  (if settings
    (progn
      (setq points (jhr-maincourante:positions-ecuyers p1 p2 (cadr settings))
            maximum (if (caddr settings) (caddr settings) 0.0)
            direction (if (< (car p2) (car p1)) (mapcar '- p1 p2) (mapcar '- p2 p1)))
      (if (and points (> maximum 0.0) (> (- (distance p1 (car points)) maximum) 1e-8))
        (progn (princ "\nLe retrait maximal des ecuyers est incompatible avec cet entraxe sur la volee.") nil)
        (jhr-maincourante:copier-ecuyers (car settings)
          (mapcar '(lambda (p) (list p direction)) points))))))

;;; Les points et limites des commandes sont exprimes dans le SCU courant.
(defun jhr-maincourante:segments-contour-ecuyers (ent reference origine / data hauteur sommets resultat code point bulge reste)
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
          (setq point (list (cadr code) (caddr code) hauteur)
                point (if reference
                        (jhr-maincourante:point-bloc
                          (trans point (cdr (assoc 210 data)) 0) reference origine)
                        (trans point ent 1))
                bulge 0.0))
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

(defun jhr-maincourante:segments-ecuyers (ent)
  (jhr-maincourante:segments-contour-ecuyers ent nil nil))

(defun jhr-maincourante:point-rampant (bord x / a b t-local)
  (setq a (car bord) b (cadr bord) t-local (/ (- x (car a)) (- (car b) (car a))))
  (mapcar '(lambda (u v) (+ u (* t-local (- v u)))) a b))

(defun jhr-maincourante:dessous-contour-ecuyers (ent reference origine / data droits reste segment a b pente meilleure score
    autre pente-autre xg xd test y ya)
  (setq data (entget ent))
  (foreach segment (jhr-maincourante:segments-contour-ecuyers ent reference origine)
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

(defun jhr-maincourante:dessous-bloc-ecuyers (reference / nom def chemin ent donnees bord meilleur)
  (setq nom (cdr (assoc 2 (entget reference))))
  (if (and nom (wcmatch (strcase nom) "JHR_MAIN_COURANTE_VOLEE_*")
           (setq def (tblsearch "BLOCK" nom))
           (or (member "JHR-MAINCOURANTE:POINT-BLOC" (atoms-family 1))
               (and (setq chemin (findfile "JHR_Main_Courante.lsp"))
                    (progn (load chemin)
                           (member "JHR-MAINCOURANTE:POINT-BLOC" (atoms-family 1))))))
    (progn
      (setq ent (cdr (assoc -2 def)))
      (while (and ent (setq donnees (entget ent))
                  (not (equal (cdr (assoc 0 donnees)) "ENDBLK")))
        (if (and (equal (cdr (assoc 0 donnees)) "LWPOLYLINE")
                 (setq bord (jhr-maincourante:dessous-contour-ecuyers ent reference
                              (cdr (assoc 10 def))))
                 (or (null meilleur)
                     (> (distance (car bord) (cadr bord))
                        (distance (car meilleur) (cadr meilleur)))))
          (setq meilleur bord))
        (setq ent (entnext ent)))))
  meilleur)

(defun jhr-maincourante:dessous-ecuyers (ent)
  (if (equal (cdr (assoc 0 (entget ent))) "INSERT")
    (jhr-maincourante:dessous-bloc-ecuyers ent)
    (jhr-maincourante:dessous-contour-ecuyers ent nil nil)))

(defun jhr-maincourante:abscisse-verticale (choix / data segment a b p axe ratio distance2 meilleur borne)
  (setq data (entget (car choix)))
  (if (equal (cdr (assoc 0 data)) "XLINE")
    (progn
      (setq axe (trans (cdr (assoc 11 data)) 0 1 T))
      (if (and (equal (car axe) 0.0 1e-7) (equal (caddr axe) 0.0 1e-7))
        (setq borne (car (trans (cdr (assoc 10 data)) 0 1)))))
    (progn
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
                            (car a)))))))))
  borne)

(defun jhr-maincourante:limiter-ecuyers (bord x1 x2 / gauche droite)
  (setq gauche (max (caar bord) (min x1 x2)) droite (min (caadr bord) (max x1 x2)))
  (if (> (- droite gauche) 1e-7)
    (list (jhr-maincourante:point-rampant bord gauche)
          (jhr-maincourante:point-rampant bord droite))))

(defun jhr-maincourante:lire-bornes-ecuyers (premiere / seconde x1 x2 cote)
  ;; Les abscisses nil laissent libre le cote correspondant.
  (cond
    ((not premiere) (list nil nil))
    ((not (setq x1 (jhr-maincourante:abscisse-verticale premiere)))
     (princ "\nChoisir une droite, une ligne ou un segment de polyligne vertical.") nil)
    ((setq seconde (entsel "\nChoisir la seconde limite verticale <Une seule limite> : "))
     (if (and (setq x2 (jhr-maincourante:abscisse-verticale seconde)) (not (equal x1 x2 1e-7)))
       (list (min x1 x2) (max x1 x2))
       (progn (princ "\nChoisir une seconde limite verticale distincte.") nil)))
    (T
     (initget 1 "Gauche Droite")
     (setq cote (getkword "\nCote a conserver [Gauche/Droite] : "))
     (if (equal cote "Gauche") (list nil x1) (list x1 nil)))))

(defun jhr-maincourante:bornes-ecuyers ()
  (jhr-maincourante:lire-bornes-ecuyers
    (entsel "\nChoisir une limite verticale <Tout le rampant> : ")))

(defun jhr-maincourante:configurer-ecuyers (precedent / choix source entraxe bornes retraits defauts gauche droite)
  (setq choix (entsel "\nSelectionner le bloc modele d'ecuyer <Sans ecuyers> : "))
  (cond
    ((not choix) 'Sans)
    ((or (not (equal (cdr (assoc 0 (entget (car choix)))) "INSERT"))
         (member (car choix) jhr-maincourante:apercu))
     (princ "\nSelectionner le bloc modele, hors de l'apercu.") nil)
    (T
     (setq source (car choix))
     (initget 70)
     (setq entraxe (getdist "\nEntraxe maximal le long de la sous-face <800 mm> : "))
     (initget "Limites Sans")
     (setq bornes
        (if (equal (getkword "\nZone de pose [Limites/Sans] <Sans> : ") "Limites")
          (if (setq choix (entsel "\nCliquer la premiere limite verticale : "))
            (jhr-maincourante:lire-bornes-ecuyers choix))
          (list nil nil)))
     (if bornes
       (progn
         (setq defauts (cadddr precedent))
         (if (not (car bornes))
           (progn
             (setq gauche (if (car defauts) (car defauts) 150.0))
             (initget 68)
             (if (setq choix (getdist (strcat "\nRetrait au bout gauche <" (rtos gauche 2 2) " mm> : ")))
               (setq gauche choix))))
         (if (not (cadr bornes))
           (progn
             (setq droite (if (cadr defauts) (cadr defauts) 150.0))
             (initget 68)
             (if (setq choix (getdist (strcat "\nRetrait au bout droit <" (rtos droite 2 2) " mm> : ")))
               (setq droite choix))))
         (if (or gauche droite) (setq retraits (list gauche droite)))
         (list source (if entraxe entraxe 800.0) bornes retraits))))))

(defun jhr-maincourante:poser-ecuyers-configures (reglages p1 p2 / bord bornes zone longueur maximum intervalles)
  (setq bord (if (< (car p1) (car p2)) (list p1 p2) (list p2 p1))
        bornes (caddr reglages)
        zone (jhr-maincourante:limiter-ecuyers bord
               (if (car bornes) (car bornes) (caar bord))
               (if (cadr bornes) (cadr bornes) (caadr bord))))
  (if zone
    (progn
      (setq longueur (distance (car zone) (cadr zone))
            maximum (cadr reglages)
            intervalles (fix (/ longueur maximum)))
      (if (> longueur (* intervalles maximum)) (setq intervalles (1+ intervalles)))
      (jhr-maincourante:placer-ecuyers (list (car reglages) (/ longueur intervalles) 0.0)
        (car zone) (cadr zone)))
    'HorsZone))

(defun jhr-maincourante:distance-a-abscisse (courbe x minimum maximum / milieu p)
  ;; La sous-face de la main courante est continue et croissante en X.
  (repeat 44
    (setq milieu (* 0.5 (+ minimum maximum))
          p (trans (vlax-curve-getPointAtDist courbe milieu) 0 1))
    (if (< (car p) x) (setq minimum milieu) (setq maximum milieu)))
  (* 0.5 (+ minimum maximum)))

(defun jhr-maincourante:positions-sous-face (courbe reglages raccord-gauche raccord-droite
    / bornes retraits total x0 x1 debut fin utile nombre pas i distance-along p deriv placements)
  (setq bornes (caddr reglages) retraits (cadddr reglages)
        total (vlax-curve-getDistAtParam courbe (vlax-curve-getEndParam courbe))
        x0 (car (trans (vlax-curve-getStartPoint courbe) 0 1))
        x1 (car (trans (vlax-curve-getEndPoint courbe) 0 1)))
  (if (or (and (car bornes) (> (car bornes) x1))
          (and (cadr bornes) (< (cadr bornes) x0)))
    'HorsZone
    (progn
      (setq debut (if (and (car bornes) (> (car bornes) x0))
                    (jhr-maincourante:distance-a-abscisse courbe (car bornes) 0.0 total)
                    (if (and (not raccord-gauche) (car retraits)) (car retraits) 0.0))
            fin (if (and (cadr bornes) (< (cadr bornes) x1))
                  (jhr-maincourante:distance-a-abscisse courbe (cadr bornes) 0.0 total)
                  (- total (if (and (not raccord-droite) (cadr retraits)) (cadr retraits) 0.0)))
            utile (- fin debut))
      (cond
        ((< utile -1e-7) 'HorsZone)
        (T
         (setq utile (max utile 0.0) nombre (fix (/ utile (cadr reglages))))
         (if (> utile (+ (* nombre (cadr reglages)) 1e-8)) (setq nombre (1+ nombre)))
         (if (> nombre 9999)
           (progn (princ "\nTrop d'ecuyers : verifier l'entraxe et les unites.") nil)
           (progn
             (setq pas (if (> nombre 0) (/ utile nombre) 0.0) i 0)
             (repeat (1+ nombre)
               (setq distance-along (max 0.0 (min total (+ debut (* i pas))))
                     p (trans (vlax-curve-getPointAtDist courbe distance-along) 0 1)
                     deriv (trans (vlax-curve-getFirstDeriv courbe
                                    (vlax-curve-getParamAtDist courbe distance-along)) 0 1 T)
                     placements (cons (list p deriv) placements) i (1+ i)))
             (reverse placements))))))))

(defun jhr-maincourante:poser-ecuyers-sous-face (reglages courbe raccord-gauche raccord-droite / positions)
  (vl-load-com)
  (setq positions (jhr-maincourante:positions-sous-face courbe reglages raccord-gauche raccord-droite))
  (if (eq positions 'HorsZone) positions
    (jhr-maincourante:copier-ecuyers (car reglages) positions)))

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
  (if (setq choix (entsel "\nChoisir le bloc de volee, le contour ferme ou la ligne inclinee de la main courante : "))
    (jhr-maincourante:poser-ecuyers-sur (car choix)))
  (princ))

(princ)
