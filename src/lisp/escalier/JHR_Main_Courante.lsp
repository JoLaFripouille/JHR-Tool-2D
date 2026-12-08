;;; Main courante en elevation, dans le plan XY du SCU courant.
(defun jhr-maincourante:tan (a) (/ (sin a) (cos a)))

(defun jhr-maincourante:profil-decale (axe retrait rayon / p precedent suivant a b tour coupe bulge reste profil)
  ;; Les extremites sont coupees verticalement au droit des prolongements.
  (setq p (car axe) b (angle p (cadr axe))
        profil (list (list (list (car p) (+ (cadr p) (/ retrait (cos b)))) 0.0))
        precedent p reste (cdr axe))
  (while (cadr reste)
    (setq p (car reste) suivant (cadr reste)
          a (angle precedent p) b (angle p suivant) tour (- b a))
    (if rayon
      (progn
        (setq coupe (* rayon (abs (jhr-maincourante:tan (/ tour 2.0))))
              bulge (jhr-maincourante:tan (/ tour 4.0))
              profil (cons (list (polar (polar p a (- coupe)) (+ a (/ pi 2.0)) retrait) bulge) profil)
              profil (cons (list (polar (polar p b coupe) (+ b (/ pi 2.0)) retrait) 0.0) profil)))
      (setq profil (cons (list (polar p (+ (/ (+ a b) 2.0) (/ pi 2.0))
                             (/ retrait (cos (/ tour 2.0)))) 0.0) profil)))
    (setq precedent p reste (cdr reste)))
  (setq p (car reste) a (angle precedent p))
  (reverse (cons (list (list (car p) (+ (cadr p) (/ retrait (cos a)))) 0.0) profil)))

(defun jhr-maincourante:croissant (sommets / x suivant sommet ok)
  (setq x (caar (car sommets)) ok T)
  (foreach sommet (cdr sommets)
    (setq suivant (caar sommet) ok (and ok (> (- suivant x) 1e-7)) x suivant))
  ok)

(defun jhr-maincourante:retour (sommets / bulge sommet suite)
  (setq bulge 0.0)
  (foreach sommet sommets
    (setq suite (cons (list (car sommet) (- bulge)) suite) bulge (cadr sommet)))
  suite)

(defun jhr-maincourante:geometrie (bas haut hauteur-rampe hauteur-droite depassement taille epaisseur rayon marche allonges
    / recul denivele pente cosinus demi niveau-axe niveau-bas niveau-haut raccord-bas raccord-haut
      droit-bas droit-haut axe dessus dessous interne-haut interne-bas joints tangente decalage debut fin)
  (setq recul (abs (- (car haut) (car bas)))
        denivele (- (cadr haut) (cadr bas))
        pente (/ denivele recul)
        cosinus (/ 1.0 (sqrt (+ 1.0 (* pente pente))))
        demi (/ taille 2.0)
        niveau-axe (- hauteur-rampe (/ demi cosinus))
        niveau-bas (- hauteur-droite demi marche)
        niveau-haut (- hauteur-droite demi)
        raccord-bas (/ (- niveau-bas niveau-axe) pente)
        raccord-haut (+ recul (/ (- niveau-haut niveau-axe) pente))
        droit-bas (> (car depassement) 0.0)
        droit-haut (> (cadr depassement) 0.0)
        rayon (if (and rayon (or droit-bas droit-haut)) (+ rayon demi))
        tangente (if rayon (* rayon (jhr-maincourante:tan (/ (atan pente) 2.0))) 0.0)
        ;; Depuis le bord le plus court : dessus en bas, dessous en haut.
        decalage (if rayon 0.0 (* demi (jhr-maincourante:tan (/ (atan pente) 2.0))))
        debut (- raccord-bas tangente (car depassement) decalage)
        fin (+ raccord-haut tangente (cadr depassement) decalage))
  (if allonges
    (setq debut (- debut (car allonges)) fin (+ fin (cadr allonges))))
  (if (and (or (not droit-bas) (> (- raccord-bas debut) 1e-7))
           (or (not droit-haut) (> (- fin raccord-haut) 1e-7)))
    (setq axe
      (append (if droit-bas (list (list debut niveau-bas) (list raccord-bas niveau-bas))
                (list (list 0.0 niveau-axe)))
              (if droit-haut (list (list raccord-haut (+ niveau-haut denivele))
                                  (list fin (+ niveau-haut denivele)))
                (list (list recul (+ niveau-axe denivele)))))))
  (if axe
    (progn
      (setq dessus (jhr-maincourante:profil-decale axe demi rayon)
            dessous (jhr-maincourante:profil-decale axe (- demi) rayon))
      (if (and (jhr-maincourante:croissant dessus) (jhr-maincourante:croissant dessous))
        (progn
          (if epaisseur
            (setq interne-haut (jhr-maincourante:profil-decale axe (- demi epaisseur) rayon)
                  interne-bas (jhr-maincourante:profil-decale axe (- epaisseur demi) rayon)))
          (if (not rayon)
            (setq joints (append
                           (if droit-bas (list (list (cadr dessus) (list (caadr dessous) 0.0))))
                           (if droit-haut (list (list (cadr (reverse dessus))
                                                      (list (caadr (reverse dessous)) 0.0)))))))
          (list (append dessus (jhr-maincourante:retour dessous)) interne-haut interne-bas joints
            (list (if droit-bas (caar dessus))
                  (if droit-bas (caadr dessus))
                  (if droit-haut (caadr (reverse dessous)))
                  (if droit-haut (caar (reverse dessus))))
            (list (car (nth (if droit-bas (if rayon 2 1) 0) dessous))
                  (car (nth (- (length dessous) (if droit-haut (if rayon 3 2) 1)) dessous)))
            dessous))))))

(defun jhr-maincourante:polyligne (sommets fermee couche type bas sens / normale elevation codes sommet p)
  (setq normale (trans '(0.0 0.0 1.0) 1 0 T)
        elevation (caddr (trans bas 1 normale))
        codes (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") (cons 8 couche) (cons 6 type)
                    '(100 . "AcDbPolyline") (cons 90 (length sommets)) (cons 70 (if fermee 1 0))
                    (cons 38 elevation) (cons 210 normale)))
  (foreach sommet sommets
    (setq p (car sommet)
          p (trans (list (+ (car bas) (* sens (car p))) (+ (cadr bas) (cadr p)) (caddr bas)) 1 normale)
          codes (append codes (list (list 10 (car p) (cadr p)) (cons 42 (* sens (cadr sommet)))))))
  (if (entmake codes) (entlast)))

(defun jhr-maincourante:calque-cache (/ fichier couche)
  (if (and (not (tblsearch "LTYPE" "CACHE")) (setq fichier (findfile "acadiso.lin")))
    (vl-catch-all-apply 'command-s (list "_.-LINETYPE" "_Load" "CACHE" fichier "")))
  (if (tblsearch "LTYPE" "CACHE")
    (progn
      (if (not (tblsearch "LAYER" "CACHE"))
        (entmake '((0 . "LAYER") (100 . "AcDbSymbolTableRecord") (100 . "AcDbLayerTableRecord")
                   (2 . "CACHE") (70 . 0) (62 . 7) (6 . "CACHE"))))
      (setq couche (tblsearch "LAYER" "CACHE"))
      (and couche (= 0 (logand 4 (cdr (assoc 70 couche))))))))

(defun jhr-maincourante:effacer (entites / e)
  (foreach e entites (if (and e (entget e)) (entdel e))))

(defun jhr-maincourante:masque (contour arrondi bas sens / trace index nombre subdivisions i w p avant masque)
  (setq avant (entlast))
  (if arrondi
    (progn
      (vl-load-com)
      (setq nombre (cdr (assoc 90 (entget contour))) index 0)
      (repeat nombre
        (setq i 0 subdivisions 8)
        (repeat subdivisions
          (setq w (vlax-curve-getPointAtParam contour (+ index (/ i (float subdivisions))))
                p (trans w 0 1)
                trace (cons (list (list (* sens (- (car p) (car bas))) (- (cadr p) (cadr bas))) 0.0) trace)
                i (1+ i)))
        (setq index (1+ index)))
      (setq jhr-maincourante:limite (jhr-maincourante:polyligne (reverse trace) T (getvar "CLAYER") "BYLAYER" bas sens))))
  (if (or (not arrondi) jhr-maincourante:limite)
    (progn
      (command-s "_.WIPEOUT" "_Polyline" (if arrondi jhr-maincourante:limite contour) "_No")
      (setq masque (entlast))
      (jhr-maincourante:effacer (list jhr-maincourante:limite))
      (setq jhr-maincourante:limite nil)
      (if (and (not (equal avant masque)) (equal (cdr (assoc 0 (entget masque))) "WIPEOUT"))
        (progn
          (setq jhr-maincourante:apercu (cons masque jhr-maincourante:apercu))
          (command-s "_.DRAWORDER" masque "" "_Under" contour "")
          masque)))))

(defun jhr-maincourante:dessiner (bas haut geometrie epaisseur rayon masque
    / contour sens couche ok e sommets joints)
  (setq sens (if (> (car haut) (car bas)) 1.0 -1.0)
        couche (getvar "CLAYER"))
  (cond
    ((/= 0 (logand 4 (cdr (assoc 70 (tblsearch "LAYER" couche)))))
     (princ "\nLe calque courant est verrouille.") nil)
    ((and epaisseur (not (jhr-maincourante:calque-cache)))
     (princ "\nLe type de ligne CACHE est indisponible ou son calque est verrouille.") nil)
    (T
     (setq contour (jhr-maincourante:polyligne (car geometrie) T couche "BYLAYER" bas sens))
     (if contour
       (progn
         (setq jhr-maincourante:apercu (cons contour jhr-maincourante:apercu) ok T)
         (if masque (setq ok (jhr-maincourante:masque contour rayon bas sens)))
         (foreach sommets (cadddr geometrie)
           (if ok
             (if (setq e (jhr-maincourante:polyligne sommets nil couche "BYLAYER" bas sens))
               (setq jhr-maincourante:apercu (cons e jhr-maincourante:apercu))
               (setq ok nil))))
         (foreach sommets (list (cadr geometrie) (caddr geometrie))
           (if (and ok sommets)
             (if (setq e (jhr-maincourante:polyligne sommets nil "CACHE" "CACHE" bas sens))
               (setq jhr-maincourante:apercu (cons e jhr-maincourante:apercu))
               (setq ok nil))))
         ok)))))

(defun jhr-maincourante:distance (libelle defaut code / valeur)
  (initget code)
  (setq valeur (getdist (strcat "\n" libelle " <" (rtos defaut 2 2) " mm> : ")))
  (if valeur valeur defaut))

(defun jhr-maincourante:hauteur-marche (volee / hauteur)
  ;; Entre premier et dernier nez, il manque le premier intervalle depuis le sol.
  (setq hauteur (- (cadr (cadr volee)) (cadr (car volee))))
  (if (caddr volee) (caddr volee)
    (/ hauteur (max 1 (fix (+ 0.5 (/ hauteur 175.0)))))))

(defun jhr-maincourante:depassements-volee (volee depassements)
  ;; Le dialogue suit le X du dessin. Le profil se calcule du nez bas au nez haut.
  (if (> (jhr-maincourante:sens volee) 0.0) depassements (reverse depassements)))

(defun jhr-maincourante:profil-volee (volee rampe droit depassement visible epaisseur rayon allonges)
  (jhr-maincourante:geometrie (car volee) (cadr volee) rampe droit
    (jhr-maincourante:depassements-volee volee depassement) visible
    epaisseur rayon (jhr-maincourante:hauteur-marche volee) allonges))

(defun jhr-maincourante:tracer-volee (volee rampe droit depassement visible epaisseur rayon masque / geom)
  (setq geom (jhr-maincourante:profil-volee volee rampe droit depassement visible epaisseur rayon nil))
  (if geom
    (if (jhr-maincourante:dessiner (car volee) (cadr volee) geom epaisseur
          (and rayon (or (> (car depassement) 0.0) (> (cadr depassement) 0.0))) masque)
      geom)
    (progn (princ "\nLes raccords ne tiennent pas : verifier les hauteurs, le depassement ou le rayon.") nil)))

(defun jhr-maincourante:sens (volee)
  (if (> (caadr volee) (caar volee)) 1.0 -1.0))

(defun jhr-maincourante:en-place (volee point / bas)
  (setq bas (car volee))
  (list (+ (car bas) (* (jhr-maincourante:sens volee) (car point)))
        (+ (cadr bas) (cadr point)) (caddr bas)))

(defun jhr-maincourante:ordre (volees premiere-devant / indice devant derriere v)
  (setq indice 0)
  (foreach v volees
    (if (eq premiere-devant (= 0 (rem indice 2)))
      (setq devant (cons v devant))
      (setq derriere (cons v derriere)))
    (setq indice (1+ indice)))
  (append (reverse derriere) (reverse devant)))

(defun jhr-maincourante:demi-section (longueur hauteur rayon / demi conge)
  (setq demi (/ longueur 2.0) conge (- (jhr-maincourante:tan (/ pi 8.0))))
  (if (> rayon 1e-7)
    (list (list (list 0.0 0.0) 0.0)
      (list (list (- demi rayon) 0.0) conge)
      (list (list demi (- rayon)) 0.0)
      (list (list demi (+ (- hauteur) rayon)) conge)
      (list (list (- demi rayon) (- hauteur)) 0.0)
      (list (list 0.0 (- hauteur)) 0.0))
    (list (list (list 0.0 0.0) 0.0) (list (list demi 0.0) 0.0)
      (list (list demi (- hauteur)) 0.0) (list (list 0.0 (- hauteur)) 0.0))))

(defun jhr-maincourante:miroir-section (sommets / s)
  (mapcar '(lambda (s) (list (list (- (caar s)) (cadar s)) (- (cadr s)))) sommets))

(defun jhr-maincourante:cercle-cache (centre rayon normale)
  (if (entmake (list '(0 . "CIRCLE") '(100 . "AcDbEntity") '(8 . "CACHE") '(6 . "CACHE")
                  '(100 . "AcDbCircle") (cons 10 (trans centre 1 normale)) (cons 40 rayon) (cons 210 normale)))
    (entlast)))

(defun jhr-maincourante:embout (p sens famille forme largeur hauteur paroi conge masque cache-seul
    / rond plat h2 visible interieur autre o arrondi normal ok)
  (setq rond (and (equal famille "Tube") (equal forme "Rond"))
        plat (equal famille "Plat") h2 (/ hauteur 2.0)
        visible (if rond (list (list '(0.0 0.0) -1.0) (list (list 0.0 (- hauteur)) 0.0))
                  (jhr-maincourante:demi-section largeur hauteur (if plat 0.0 conge)))
        arrondi (or rond (and (not plat) (> conge 1e-7))))
  (setq ok T)
  (if (not cache-seul)
    (if (setq o (jhr-maincourante:polyligne visible masque (getvar "CLAYER") "BYLAYER" p sens))
      (progn
        (setq jhr-maincourante:apercu (cons o jhr-maincourante:apercu))
        (if masque (setq ok (jhr-maincourante:masque o arrondi p sens))))
      (setq ok nil)))
  (if ok
    (progn
      (setq autre (if plat
                    (list (list (list (/ largeur -2.0) 0.0) 0.0)
                          (list (list (/ largeur -2.0) (- hauteur)) 0.0))
                    (jhr-maincourante:miroir-section visible)))
      (if (setq o (jhr-maincourante:polyligne autre nil "CACHE" "CACHE" p sens))
        (setq jhr-maincourante:apercu (cons o jhr-maincourante:apercu))
        (setq ok nil))))
  (if (and ok (not plat))
    (progn
      (if rond
        (setq o (jhr-maincourante:cercle-cache (list (car p) (- (cadr p) h2) (caddr p))
                  (- h2 paroi) (trans '(0.0 0.0 1.0) 1 0 T)))
        (progn
          (setq interieur (jhr-maincourante:demi-section (- largeur (* 2.0 paroi))
                            (- hauteur (* 2.0 paroi)) (max 0.0 (- conge paroi)))
                autre (jhr-maincourante:retour (jhr-maincourante:miroir-section interieur))
                interieur (append interieur (cdr (reverse (cdr (reverse autre))))))
          (setq o (jhr-maincourante:polyligne interieur T "CACHE" "CACHE"
                    (list (car p) (- (cadr p) paroi) (caddr p)) sens))))
      (if o (setq jhr-maincourante:apercu (cons o jhr-maincourante:apercu)) (setq ok nil))))
  ok)

(defun jhr-maincourante:section-plat-cache (p sens largeur hauteur / e)
  ;; Les contours des deux droits donnent les trois bords visibles de la section.
  (if (setq e (jhr-maincourante:polyligne
       (list (list (list (- largeur) 0.0) 0.0)
             (list (list (- largeur) (- hauteur)) 0.0)) nil "CACHE" "CACHE" p sens))
    (setq jhr-maincourante:apercu (cons e jhr-maincourante:apercu))))

(defun jhr-maincourante:jonctions-palier (volees dessins minimum commune longueurs
    / a b meta-a meta-b p q debut-a debut-b sens origine reference longueur cle retenu jonctions)
  (while (cadr volees)
    (setq a (car volees) b (cadr volees)
          meta-a (nth 4 (cdr (assoc a dessins))) meta-b (nth 4 (cdr (assoc b dessins)))
          sens (jhr-maincourante:sens a))
    (if (and (caddr meta-a) (cadr meta-b) (/= sens (jhr-maincourante:sens b)))
      (progn
        (setq p (jhr-maincourante:en-place a (cadddr meta-a))
              debut-a (jhr-maincourante:en-place a (caddr meta-a))
              q (jhr-maincourante:en-place b (car meta-b))
              debut-b (jhr-maincourante:en-place b (cadr meta-b)))
        (if (and (equal (cadr p) (cadr q) 0.5) (equal (caddr p) (caddr q) 1e-7)
                 (>= (min (* sens (car p)) (* sens (car q)))
                     (max (* sens (car debut-a)) (* sens (car debut-b)))))
          (progn
            ;; Le depart de la cote est le plus avance des deux raccords rampant/droit.
            (setq origine (* sens (max (* sens (car debut-a)) (* sens (car debut-b))))
                  reference (list origine (cadr p) (caddr p))
                  cle (list (car a) (cadr a) (car b) (cadr b))
                  longueur (cdr (assoc cle longueurs))
                  longueur (max minimum
                    (cond (longueur longueur)
                          (commune commune)
                          (T (- (max (* sens (car p)) (* sens (car q))) (* sens origine)))))
                  retenu (list (+ origine (* sens longueur)) (cadr p) (caddr p)))
            (setq jonctions
              (cons (list a b retenu sens
                          (* sens (- (car retenu) (car p)))
                          (* sens (- (car retenu) (car q)))
                          reference cle)
                    jonctions))))))
    (setq volees (cdr volees)))
  (reverse jonctions))

(defun jhr-maincourante:allonges-palier (volee jonctions / jonction bas haut bas-raccorde haut-raccorde)
  (setq bas 0.0 haut 0.0)
  (foreach jonction jonctions
    (cond ((equal volee (car jonction)) (setq haut (nth 4 jonction) haut-raccorde T))
          ((equal volee (cadr jonction)) (setq bas (nth 5 jonction) bas-raccorde T))))
  (if (or bas-raccorde haut-raccorde) (list bas haut bas-raccorde haut-raccorde)))

(defun jhr-maincourante:ecuyers-volee (reglages volee geom allonges / pente dessous sens bas-raccorde haut-raccorde supports)
  (setq pente (nth 5 geom))
  (if (null (cadddr reglages))
    (jhr-maincourante:poser-ecuyers-configures reglages
      (jhr-maincourante:en-place volee (car pente))
      (jhr-maincourante:en-place volee (cadr pente)))
    (progn
      (setq dessous (nth 6 geom) sens (jhr-maincourante:sens volee)
            bas-raccorde (and allonges (nth 2 allonges))
            haut-raccorde (and allonges (nth 3 allonges)))
      (if bas-raccorde
        (setq dessous (vl-member-if '(lambda (sommet) (equal (car sommet) (car pente) 1e-8)) dessous)))
      (if haut-raccorde
        (setq dessous (jhr-maincourante:retour
          (vl-member-if '(lambda (sommet) (equal (car sommet) (cadr pente) 1e-8))
            (jhr-maincourante:retour dessous)))))
      (if (< sens 0.0) (setq dessous (jhr-maincourante:retour dessous)))
      (if (and (cdr dessous)
               (setq jhr-maincourante:limite
                 (jhr-maincourante:polyligne dessous nil (getvar "CLAYER") "BYLAYER" (car volee) sens)))
        (progn
          (setq supports (jhr-maincourante:poser-ecuyers-sous-face reglages jhr-maincourante:limite
                           (if (> sens 0.0) bas-raccorde haut-raccorde)
                           (if (> sens 0.0) haut-raccorde bas-raccorde)))
          (jhr-maincourante:effacer (list jhr-maincourante:limite))
          (setq jhr-maincourante:limite nil)
          supports)
        'HorsZone))))

(defun jhr-maincourante:choisir-jonction (jonctions / clic jonction debut fin x d meilleur choisie)
  (if (not (cdr jonctions))
    (car jonctions)
    (if (setq clic (getpoint "\nCliquer pres de la jonction de palier a regler : "))
      (progn
        (foreach jonction jonctions
          (setq debut (nth 6 jonction) fin (caddr jonction)
                x (max (min (car debut) (car fin)) (min (car clic) (max (car debut) (car fin))))
                d (distance clic (list x (cadr fin) (caddr fin))))
          (if (or (null meilleur) (< d meilleur))
            (setq meilleur d choisie jonction)))
        choisie))))

(defun jhr-maincourante:regler-longueur-jonction (jonctions minimum longueurs / jonction cle valeur ancien)
  (if (setq jonction (jhr-maincourante:choisir-jonction jonctions))
    (progn
      (setq cle (nth 7 jonction) ancien (assoc cle longueurs))
      (initget "Auto")
      (setq valeur (getreal (strcat "\nLongueur depuis le biais jusqu'au bout [Auto] (minimum "
                            (rtos minimum 2 2) " mm) <"
                            (rtos (distance (nth 6 jonction) (caddr jonction)) 2 2) " mm> : ")))
      (cond
        ((equal valeur "Auto") (setq longueurs (vl-remove ancien longueurs)))
        ((and valeur (< valeur minimum))
         (princ (strcat "\nLongueur minimale : " (rtos minimum 2 2) " mm.")))
        (valeur
         (setq longueurs (cons (cons cle valeur) (vl-remove ancien longueurs)))))))
  longueurs)

(defun jhr-maincourante:regler-longueurs-jonctions (jonctions minimum commune longueurs / valeur)
  (initget "Auto Une")
  (setq valeur (getreal (strcat "\nLongueur pour tous les raccords [Auto/Une] (minimum "
                        (rtos minimum 2 2) " mm) <"
                        (if commune (strcat (rtos (max minimum commune) 2 2) " mm") "Conserver") "> : ")))
  (cond
    ((equal valeur "Une")
     (setq longueurs (jhr-maincourante:regler-longueur-jonction jonctions minimum longueurs)))
    ((equal valeur "Auto") (setq commune nil longueurs nil))
    ((and valeur (< valeur minimum))
     (princ (strcat "\nLongueur minimale : " (rtos minimum 2 2) " mm.")))
    (valeur (setq commune valeur longueurs nil)))
  (list commune longueurs))

(defun jhr-maincourante:groupe-volee (volee)
  (vl-some '(lambda (groupe) (if (eq volee (car groupe)) groupe)) jhr-maincourante:groupes))

(defun jhr-maincourante:noter-objets (volee ancien / groupe apercu entites)
  (setq groupe (jhr-maincourante:groupe-volee volee) apercu jhr-maincourante:apercu)
  (while (and apercu (not (eq apercu ancien)))
    (setq entites (cons (car apercu) entites) apercu (cdr apercu)))
  (setq jhr-maincourante:groupes
    (if groupe (subst (append groupe entites) groupe jhr-maincourante:groupes)
      (cons (cons volee entites) jhr-maincourante:groupes))))

(defun jhr-maincourante:retours-palier (jonctions ordre famille forme largeur hauteur paroi conge masque
    / jonction p sens devant derriere volee ancien ok)
  (setq ok T)
  (foreach jonction jonctions
    (if ok
      (progn
        (setq p (caddr jonction) sens (cadddr jonction)
              derriere (car jonction) devant (cadr jonction))
        (if (not (member devant (member derriere ordre)))
          (setq devant derriere derriere (cadr jonction)))
        (foreach volee (list derriere devant)
          (if ok
            (progn
              (setq ancien jhr-maincourante:apercu
                    ok (if (equal famille "Plat")
                         (jhr-maincourante:section-plat-cache p sens largeur hauteur)
                         (jhr-maincourante:embout p sens famille forme largeur hauteur paroi conge masque
                           (eq volee derriere))))
              (if ok (jhr-maincourante:noter-objets volee ancien))))))))
  ok)

(defun jhr-maincourante:sur-calque-zero (entite / donnees calque)
  (setq donnees (entget entite) calque (assoc 8 donnees))
  (and calque
       (or (equal (cdr calque) "0")
           (entmod (subst '(8 . "0") calque donnees)))))

(defun jhr-maincourante:blocs-volees (ordre / volee entite entites sel indice nom ref resultat donnees insertion mode ok)
  (setq indice 1 mode (getvar "BLOCKCREATEMODE") ok T)
  (foreach volee ordre
    (if ok
      (progn
        (while (tblsearch "BLOCK" (setq nom (strcat "JHR_MAIN_COURANTE_VOLEE_" (itoa indice))))
          (setq indice (1+ indice)))
        (setq entites (cdr (jhr-maincourante:groupe-volee volee))
              sel (ssadd)
              ;; Seule la nouvelle geometrie herite du calque de la reference.
              ok (and entites (vl-every 'jhr-maincourante:sur-calque-zero entites)))
        (if ok
          (progn
            (foreach entite entites (ssadd entite sel))
            (setq resultat (vl-catch-all-apply 'command-s
              (list "_.-BLOCK" nom "_Mode" "_Convert" "_non" (car volee) sel "")))))
        (setq ref (entlast)
              donnees (if ref (entget ref))
              ok (and ok (not (vl-catch-all-error-p resultat))
                      (equal (cdr (assoc 0 donnees)) "INSERT")
                      (equal (cdr (assoc 2 donnees)) nom)))
        (if ok
          (progn
            (setq jhr-maincourante:apercu (cons ref jhr-maincourante:apercu)
                  insertion (cons 10 (trans (car volee) 1 (cdr (assoc 210 donnees)))))
            ;; -BLOCK Convert exprime parfois le point d'insertion dans le mauvais repere.
            (if (not (equal insertion (assoc 10 donnees) 1e-8))
              (progn (entmod (subst insertion (assoc 10 donnees) donnees)) (entupd ref))))))))
  (if mode (setvar "BLOCKCREATEMODE" mode))
  ok)

(defun jhr-maincourante:ecuyers-prets-p ()
  (and (member (type (vl-symbol-value 'jhr-maincourante:configurer-ecuyers)) '(SUBR USUBR))
       (member (type (vl-symbol-value 'jhr-maincourante:poser-ecuyers-configures)) '(SUBR USUBR))
       (member (type (vl-symbol-value 'jhr-maincourante:poser-ecuyers-sous-face)) '(SUBR USUBR))))

(defun jhr-maincourante:charger-ecuyers (/ fichier resultat)
  (if (and (not (jhr-maincourante:ecuyers-prets-p))
           (setq fichier (findfile "JHR_Main_Courante_Ecuyers.lsp")))
    (progn
      (setq resultat (vl-catch-all-apply 'load (list fichier)))
      (if (vl-catch-all-error-p resultat)
        (princ (strcat "\nEcuyers : " (vl-catch-all-error-message resultat))))))
  (jhr-maincourante:ecuyers-prets-p))

(defun jhr-maincourante:lire-marches (points / a b dx dy premier hauteur giron sens nb meilleur)
  ;; Les contremarches montent et les girons gardent le meme sens sur une volee.
  (while (cdr points)
    (setq a (car points) b (cadr points) points (cdr points)
          dx (- (car b) (car a)) dy (- (cadr b) (cadr a)))
    (cond
      ((and (equal dx 0.0 1e-7) (> dy 1e-7))
       (if (not giron)
         (setq premier b hauteur dy sens nil nb 0))
       (setq giron nil nb (1+ nb))
       (if (and (> nb 1) (or (null meilleur) (> nb (car meilleur))))
         (setq meilleur (list nb premier b hauteur))))
      ((and premier (not giron) (equal dy 0.0 1e-7) (> (abs dx) 1e-7)
            (or (null sens) (> (* sens dx) 0.0)))
       (setq giron T sens dx))
      ((not (and (equal dx 0.0 1e-7) (equal dy 0.0 1e-7)))
       (setq premier nil giron nil))))
  meilleur)

(defun jhr-maincourante:point-bloc (point reference origine / donnees angle c s decalage x y z)
  ;; La geometrie du bloc est exprimee avant la transformation de sa reference.
  (setq donnees (entget reference)
        angle (cdr (assoc 50 donnees))
        c (cos angle) s (sin angle)
        decalage (mapcar '- point origine)
        x (* (car decalage) (cdr (assoc 41 donnees)))
        y (* (cadr decalage) (cdr (assoc 42 donnees)))
        z (* (caddr decalage) (cdr (assoc 43 donnees))))
  (trans (mapcar '+ (cdr (assoc 10 donnees))
                 (list (- (* c x) (* s y)) (+ (* s x) (* c y)) z))
         reference 1))

(defun jhr-maincourante:nez-polyligne (entite reference origine / donnees elevation points entree retour code p)
  (setq donnees (entget entite)
        elevation (cdr (assoc 38 donnees)))
  (if (not (vl-some '(lambda (code) (and (= (car code) 42)
                                         (not (equal (cdr code) 0.0 1e-7)))) donnees))
    (progn
      (foreach code donnees
        (if (= (car code) 10)
          (progn
            (setq p (list (cadr code) (caddr code) (if elevation elevation 0.0)))
            (setq points (cons (if reference
                                 (jhr-maincourante:point-bloc (trans p (cdr (assoc 210 donnees)) 0)
                                   reference origine)
                                 (trans p entite 1))
                               points)))))
      (if (and points (vl-every '(lambda (p) (equal (caddr p) (caddar points) 1e-7)) points))
        (progn
          ;; Un contour libre peut commencer au milieu des marches. Dans un bloc
          ;; Cremaillere, le contour commence au pied et l'on ignore son retour de fermeture.
          (if (and (null reference) (= 1 (logand 1 (cdr (assoc 70 donnees)))))
            (setq points (append points points)))
          (setq entree (jhr-maincourante:lire-marches (reverse points))
                retour (jhr-maincourante:lire-marches points))
          (cdr (if (and retour (or (null entree) (> (car retour) (car entree))))
                 retour
                 entree)))))))

(defun jhr-maincourante:nom-volee-p (nom)
  (and (= 'STR (type nom)) (wcmatch (strcase nom) "JHR_VOLEE_BETON_#*")))

(defun jhr-maincourante:nom-effectif-bloc (nom / definition proprietaire donnees poignee)
  (if (= (substr nom 1 2) "*U")
    (progn
      (setq definition (tblobjname "BLOCK" nom)
            proprietaire (cdr (assoc 330 (entget definition)))
            donnees (assoc -3 (entget proprietaire '("AcDbBlockRepBTag")))
            poignee (cdr (assoc 1005 (cdadr donnees))))
      (if (and poignee (setq definition (handent poignee)))
        (cdr (assoc 2 (entget definition)))))
    nom))

(defun jhr-maincourante:nez-cremaillere (entite / donnees nom bloc membre type-membre nez)
  (setq donnees (entget entite))
  (cond
    ((equal (cdr (assoc 0 donnees)) "LWPOLYLINE")
     (jhr-maincourante:nez-polyligne entite nil nil))
    ((equal (cdr (assoc 0 donnees)) "INSERT")
     (setq nom (cdr (assoc 2 donnees)))
     ;; Lire la geometrie active en verifiant le nom de la definition d'origine.
     (if (and (jhr-maincourante:nom-volee-p (jhr-maincourante:nom-effectif-bloc nom))
              (setq bloc (tblsearch "BLOCK" nom)))
       (progn
         (setq membre (cdr (assoc -2 bloc)))
         (while (and membre (not nez)
                     (setq type-membre (cdr (assoc 0 (entget membre))))
                     (/= type-membre "ENDBLK"))
           (if (= type-membre "LWPOLYLINE")
             (setq nez (jhr-maincourante:nez-polyligne membre entite (cdr (assoc 10 bloc)))))
           (setq membre (entnext membre)))
         nez)))))


(defun jhr-maincourante:selection-cremailleres (/ sel i volee volees ignorees)
  (princ "\nSelectionner les cremailleres (polylignes ou blocs de volee) : ")
  (if (setq sel (ssget '((0 . "LWPOLYLINE,INSERT"))))
    (progn
      (setq i 0 ignorees 0)
      (repeat (sslength sel)
        (if (setq volee (jhr-maincourante:nez-cremaillere (ssname sel i)))
          (setq volees (cons volee volees))
          (setq ignorees (1+ ignorees)))
        (setq i (1+ i)))
      (if (> ignorees 0)
        (princ (strcat "\n" (itoa ignorees) " objet(s) sans suite de marches reconnue.")))
      (if volees
        (mapcar '(lambda (indice) (nth indice volees))
                (vl-sort-i volees '(lambda (a b) (< (cadar a) (cadar b)))))))))

(defun jhr-maincourante:section-memorisee (/ record famille forme largeur epaisseur paroi)
  (setq record (dictsearch (namedobjdict) "JHR_MAIN_COURANTE_SECTION")
        famille (cdr (assoc 1 record))
        forme (cdr (assoc 2 record))
        largeur (cdr (assoc 40 record))
        epaisseur (cdr (assoc 41 record))
        paroi (cdr (assoc 42 record)))
  (if (and (member famille '("Tube" "Plein" "Plat"))
           (member forme '("Rond" "Carre"))
           (numberp largeur) (> largeur 0.0)
           (numberp epaisseur) (> epaisseur 0.0)
           (numberp paroi) (> paroi 0.0)
           (or (not (equal famille "Tube")) (< (* 2.0 paroi) largeur)))
    (list famille forme largeur epaisseur paroi)))

(defun jhr-maincourante:memoriser-section (section / dictionnaire cle donnees ancien nouveau resultat)
  (setq dictionnaire (namedobjdict)
        cle "JHR_MAIN_COURANTE_SECTION"
        donnees (mapcar 'cons '(1 2 40 41 42) section))
  (cond
    ((equal section (jhr-maincourante:section-memorisee)) T)
    ((setq nouveau (entmakex (append '((0 . "XRECORD") (100 . "AcDbXrecord") (280 . 1)) donnees)))
     (setq ancien (dictremove dictionnaire cle)
           resultat (vl-catch-all-apply 'dictadd (list dictionnaire cle nouveau)))
     (if (and resultat (not (vl-catch-all-error-p resultat)))
       (progn (if (and ancien (entget ancien)) (entdel ancien)) T)
       (progn
         (if ancien (dictadd dictionnaire cle ancien))
         (entdel nouveau)
         nil)))))

(defun c:JHR_MAIN_COURANTE (/ *error* echo groupe bas haut inverse rampe droit depassement famille forme
    large epais visible paroi rayon masque choix valeur ok fini valide
    multiple saisie volees volee no-marche sol bas-sol retours premiere-devant dessins geom conge forme-retour ecuyers supports ecuyers-ok ecuyers-presents jonctions jonctions-possibles allonges epaisseur-tube longueur-commune longueurs-jonctions options menu
    ordre-volees ancien droits solbas-possible section-memorisee jhr-maincourante:apercu jhr-maincourante:limite jhr-maincourante:groupes)
  (defun *error* (message)
    (jhr-maincourante:effacer (cons jhr-maincourante:limite jhr-maincourante:apercu))
    (if echo (setvar "CMDECHO" echo))
    (if groupe (vl-catch-all-apply 'command-s (list "_.UNDO" "_End")))
    (if (and message (not (wcmatch (strcase message) "*CANCEL*,*QUIT*,*BREAK*,*ANNUL*")))
      (princ (strcat "\nMain courante : " message)))
    (redraw)
    (princ))
  (setq rampe 950.0 droit 1010.0 depassement (list 300.0 300.0) famille "Tube" forme "Rond" large 42.4 visible 42.4 paroi 2.0 premiere-devant T)
  (if (setq section-memorisee (jhr-maincourante:section-memorisee))
    (setq famille (nth 0 section-memorisee)
          forme (nth 1 section-memorisee)
          large (nth 2 section-memorisee)
          epais (nth 3 section-memorisee)
          paroi (nth 4 section-memorisee)
          visible (if (equal famille "Plat") epais large)))
  (initget "Simple Multiple Automatique")
  (setq choix (getkword "\nMains courantes [Simple/Multiple/Automatique] <Simple> : "))
  (if (equal choix "Automatique")
    (if (setq volees (jhr-maincourante:selection-cremailleres))
      (progn
        (setq echo (getvar "CMDECHO") volees (reverse volees))
        (setvar "CMDECHO" 0)
        (if (= 1 (logand 11 (getvar "UNDOCTL")))
          (progn (command-s "_.UNDO" "_Begin") (setq groupe T)))))
    (progn
      (setq multiple (equal choix "Multiple") saisie T)
      (while (and saisie (setq bas (getpoint "\nPremier nez de marche <Terminer> : ")))
        (if (setq haut (getpoint bas "\nDernier nez de marche : "))
          (progn
            (if (> (cadr bas) (cadr haut)) (setq inverse bas bas haut haut inverse))
            (cond
              ((or (equal (car bas) (car haut) 1e-7) (equal (cadr bas) (cadr haut) 1e-7)
                   (not (equal (caddr bas) (caddr haut) 1e-7)))
               (princ "\nChoisir deux nez a des niveaux differents et dans le meme plan."))
              (T
               (if (null echo)
                 (progn
                   (setq echo (getvar "CMDECHO"))
                   (setvar "CMDECHO" 0)
                   (if (= 1 (logand 11 (getvar "UNDOCTL")))
                     (progn (command-s "_.UNDO" "_Begin") (setq groupe T)))))
               (setq volee (list bas haut) volees (cons volee volees) saisie multiple)
               (if multiple
                 (progn
                   (jhr-maincourante:tracer-volee volee rampe droit depassement visible paroi rayon masque)
                   (command-s "_.REGEN"))))))
          (setq saisie nil)))))
  (if volees
    (progn
      (setq volees (reverse volees))
      (while (not fini)
        (jhr-maincourante:effacer jhr-maincourante:apercu)
        (setq jhr-maincourante:apercu nil jhr-maincourante:groupes nil
              ok T ecuyers-ok T ecuyers-presents nil
              ordre-volees (jhr-maincourante:ordre volees premiere-devant)
              droits (or (> (car depassement) 0.0) (> (cadr depassement) 0.0))
              solbas-possible (vl-some
                '(lambda (v) (> (car (jhr-maincourante:depassements-volee v depassement)) 0.0)) volees))
        (cond
          ((and (equal famille "Tube") (>= (* 2.0 paroi) visible))
           (princ "\nLa paroi doit etre inferieure a la moitie de la section.")
           (setq ok nil))
          (T
           (setq epaisseur-tube (if (equal famille "Tube") paroi)
                 dessins (mapcar '(lambda (v) (cons v (jhr-maincourante:profil-volee v rampe droit
                               depassement visible epaisseur-tube rayon nil))) volees)
                 jonctions-possibles (if (and (cdr volees) droits (member famille '("Tube" "Plat")))
                                      (jhr-maincourante:jonctions-palier volees dessins large longueur-commune longueurs-jonctions))
                 jonctions (if retours jonctions-possibles))
           (if (and retours (not jonctions))
             (princ "\nAucun raccord de palier : deux droits opposes doivent se recouvrir a la meme hauteur."))
           (foreach volee ordre-volees
             (setq ancien jhr-maincourante:apercu
                   allonges (jhr-maincourante:allonges-palier volee jonctions)
                   geom (if allonges
                          (jhr-maincourante:profil-volee volee rampe droit depassement visible
                            epaisseur-tube rayon allonges)
                          (cdr (assoc volee dessins))))
             (if (and geom (jhr-maincourante:dessiner (car volee) (cadr volee) geom epaisseur-tube
                            (and rayon droits) masque))
               (progn
                 (if ecuyers
                   (progn
                     (setq supports (jhr-maincourante:ecuyers-volee ecuyers volee geom allonges))
                     (cond
                       ((eq supports 'HorsZone) nil)
                       (supports (setq ecuyers-presents T
                                       jhr-maincourante:apercu (append supports jhr-maincourante:apercu)))
                       (T (setq ecuyers-ok nil)))))
                 (jhr-maincourante:noter-objets volee ancien))
               (progn
                 (if (not geom)
                   (princ "\nLes raccords ne tiennent pas : verifier les hauteurs, le depassement ou le rayon."))
                 (setq ok nil))))
           (if (and ok ecuyers ecuyers-ok (not ecuyers-presents))
             (progn
               (princ "\nLes limites et retraits ne laissent aucune zone de pose pour les ecuyers.")
               (setq ecuyers-ok nil)))
           (if (and ok jonctions)
             (if (jhr-maincourante:calque-cache)
               (progn
                 (setq forme-retour (if (equal famille "Plat") "Rectangle" forme))
                 (setq ok (jhr-maincourante:retours-palier jonctions ordre-volees famille forme-retour large
                            visible paroi (min (* 0.49 visible) (if conge conge paroi)) masque)))
               (progn (princ "\nLe type de ligne CACHE est indisponible ou son calque est verrouille.") (setq ok nil))))
           (if (not ok)
             (progn (jhr-maincourante:effacer jhr-maincourante:apercu) (setq jhr-maincourante:apercu nil)))))
         (command-s "_.REGEN")
         (princ (strcat "\n" famille " " (if (equal famille "Plat") (strcat (rtos large 2 2) " x " (rtos epais 2 2))
                      (strcat forme " " (rtos large 2 2)))
                  (if (equal famille "Tube") (strcat " x " (rtos paroi 2 2)) "") " mm"
                  " | Hauteur MC rampant " (rtos rampe 2 2)
                  (if droits (strcat " | Hauteur MC au droit " (rtos droit 2 2)
                                    " | Droits gauche " (rtos (car depassement) 2 2)
                                    " droite " (rtos (cadr depassement) 2 2) " | "
                                    (if rayon "Coude" "Onglet")) "")
                  " | Masque " (if masque "oui" "non") (if jonctions-possibles (strcat " | Retours " (if retours "oui" "non")) "")
                  (if ecuyers " | Ecuyers" "")))
         (setq options "Valider Section DEpassement RAmpe Masque Ecuyers Annuler"
               menu "Valider/Section/DEpassement/RAmpe/Masque/Ecuyers/Annuler")
         (if droits
           (setq options (strcat options " DRoit") menu (strcat menu "/DRoit")))
         (if solbas-possible
           (setq options (strcat options " SOlbas") menu (strcat menu "/SOlbas")))
         (if (cdr volees)
           (setq options (strcat options " Ordre") menu (strcat menu "/Ordre")))
         (cond
           (jonctions-possibles
            (setq options (strcat options " Jonction REtour") menu (strcat menu "/Jonction")))
           (droits
            (setq options (strcat options " Coude") menu (strcat menu "/Coude"))))
         (if jonctions
           (setq options (strcat options " LongueurJonction") menu (strcat menu "/LongueurJonction")))
         (initget options)
         (setq choix (getkword (strcat "\nApercu [" menu "] <Valider> : ")))
         (cond
           ((or (null choix) (equal choix "Valider"))
            (cond
              ((not (and ok ecuyers-ok)) (princ "\nCorriger les reglages avant de valider."))
              ((jhr-maincourante:blocs-volees ordre-volees) (setq valide T fini T))
              (T (princ "\nAutoCAD n'a pas pu creer les blocs. Apercu restaure."))))
           ((equal choix "Annuler") (setq fini T))
           ((and choix (equal (strcase choix) "RAMPE"))
            (setq rampe (jhr-maincourante:distance "Hauteur MC rampant (du nez au dessus de la main courante)" rampe 70)))
           ((and choix (equal (strcase choix) "DROIT"))
            (setq droit (jhr-maincourante:distance "Hauteur MC au droit (du sol fini au dessus de la main courante)" droit 70)))
           ((and choix (equal (strcase choix) "DEPASSEMENT"))
            (setq depassement
              (list (jhr-maincourante:distance "Depassement minimal a gauche depuis le raccord (0 = sans droit)"
                       (car depassement) 68)
                    (jhr-maincourante:distance "Depassement minimal a droite depuis le raccord (0 = sans droit)"
                       (cadr depassement) 68))))
           ((equal (strcase choix) "SOLBAS")
            (setq no-marche 1)
            (if (cdr volees)
              (progn
                (initget 6)
                (setq valeur (getint (strcat "\nNumero de volee (1 a " (itoa (length volees)) ") <1> : ")))
                (if valeur (setq no-marche valeur))))
            (setq volee (if (<= no-marche (length volees)) (nth (1- no-marche) volees)))
            (cond
              ((not volee) (princ "\nCe numero de volee est absent."))
              ((<= (car (jhr-maincourante:depassements-volee volee depassement)) 0.0)
               (princ "\nCette volee n'a pas de droit bas."))
              (T
                (setq bas-sol (car volee))
                (initget "Auto")
                (setq sol (getpoint bas-sol "\nCliquer le sol fini au depart de la volee ou [Auto] : "))
                (cond
                  ((equal sol "Auto") (setq volees (subst (list bas-sol (cadr volee)) volee volees)))
                  ((and sol (<= (cadr sol) (cadr bas-sol)) (equal (caddr sol) (caddr bas-sol) 1e-7))
                   (setq volees (subst (list bas-sol (cadr volee) (- (cadr bas-sol) (cadr sol))) volee volees)))
                  (sol (princ "\nLe sol bas doit etre au niveau du premier nez ou plus bas, dans le meme plan."))))))
           ((equal choix "Ecuyers")
            (if (jhr-maincourante:charger-ecuyers)
              (progn
                (setq valeur (jhr-maincourante:configurer-ecuyers ecuyers))
                (cond ((eq valeur 'Sans) (setq ecuyers nil))
                      (valeur (setq ecuyers valeur))))
              (princ "\nLe module des ecuyers n'a pas pu etre charge.")))
           ((equal choix "Ordre")
            (initget "Premiere Seconde")
            (if (setq valeur (getkword (strcat "\nVolee devant [Premiere/Seconde] <"
                  (if premiere-devant "Premiere" "Seconde") "> : ")))
              (setq premiere-devant (equal valeur "Premiere"))))
           ((equal choix "Masque") (setq masque (not masque)))
           ((equal choix "LongueurJonction")
            (setq valeur (jhr-maincourante:regler-longueurs-jonctions
                           jonctions large longueur-commune longueurs-jonctions)
                  longueur-commune (car valeur)
                  longueurs-jonctions (cadr valeur)))
           ((member (strcase choix) '("COUDE" "JONCTION" "RETOUR"))
            (setq valeur
              (cond
                ((equal choix "Coude")
                 (initget "Onglet Coude")
                 (getkword (strcat "\nRaccord rampant-droit [Onglet/Coude] <" (if rayon "Coude" "Onglet") "> : ")))
                ((equal choix "Jonction")
                 (initget "Onglet Coude Palier")
                 (getkword (strcat "\nJonction [Onglet/Coude/Palier] <" (if rayon "Coude" "Onglet") "> : ")))
                (T "Palier")))
            (cond
              ((equal valeur "Onglet") (setq rayon nil))
              ((equal valeur "Coude")
               (setq rayon (jhr-maincourante:distance "Rayon interieur du coude" (if rayon rayon visible) 70)))
              ((equal valeur "Palier")
               (if jonctions-possibles
                 (progn
                   (setq retours (not retours))
                   (if (and retours (equal famille "Tube") (equal forme "Carre"))
                     (setq conge (jhr-maincourante:distance "Rayon exterieur du conge du tube carre" (if conge conge paroi) 70))))
                 (princ "\nLe raccord de palier demande deux volees, des droits et une section tube ou plat.")))))
           ((equal choix "Section")
            (initget "Tube PLEin Plat")
            (if (setq valeur (getkword (strcat "\nSection [Tube/PLEin/Plat] <" famille "> : ")))
              (setq famille (if (equal valeur "PLEin") "Plein" valeur)))
            (if (equal famille "Plat")
              (progn
                (setq large (jhr-maincourante:distance "Largeur du plat" large 70)
                      epais (jhr-maincourante:distance "Epaisseur du plat" (if epais epais 8.0) 70)
                      visible epais))
              (progn
                (initget "Rond Carre")
                (if (setq valeur (getkword (strcat "\nForme [Rond/Carre] <" forme "> : "))) (setq forme valeur))
                (setq large (jhr-maincourante:distance (if (equal forme "Rond") "Diametre" "Cote du carre") large 70)
                      visible large)
                (if (equal famille "Tube")
                  (setq paroi (jhr-maincourante:distance "Epaisseur de la paroi" paroi 70))))))))
      (if valide
        (progn
          (princ (strcat "\n" (itoa (length volees)) " main(s) courante(s) creee(s)."))
          (setq jhr-maincourante:apercu nil
                valeur (vl-catch-all-apply 'jhr-maincourante:memoriser-section
                         (list (list famille forme large (if epais epais 8.0) paroi))))
          (if (or (vl-catch-all-error-p valeur) (not valeur))
            (princ "\nLa section n'a pas pu etre memorisee dans ce dessin."))))))
  (*error* nil)
  (princ))

(princ)
