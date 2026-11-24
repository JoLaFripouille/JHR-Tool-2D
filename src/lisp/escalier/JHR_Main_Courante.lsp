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

(defun jhr-maincourante:geometrie (bas haut hauteur-rampe hauteur-droite depassement taille epaisseur rayon depuis-nez marche
    / recul pente cosinus demi niveau-axe niveau-bas niveau-haut raccord-bas raccord-haut axe dessus dessous interne-haut interne-bas joints tangente debut fin)
  (setq recul (abs (- (car haut) (car bas)))
        pente (/ (- (cadr haut) (cadr bas)) recul)
        cosinus (/ 1.0 (sqrt (+ 1.0 (* pente pente))))
        demi (/ taille 2.0)
        niveau-axe (- hauteur-rampe (/ demi cosinus))
        niveau-bas (- hauteur-droite demi marche)
        niveau-haut (- hauteur-droite demi)
        raccord-bas (/ (- niveau-bas niveau-axe) pente)
        raccord-haut (+ recul (/ (- niveau-haut niveau-axe) pente))
        rayon (if (and rayon (> depassement 0.0)) (+ rayon demi))
        tangente (if rayon (* rayon (jhr-maincourante:tan (/ (atan pente) 2.0))) 0.0)
        debut (if depuis-nez (- depassement) (- raccord-bas tangente depassement))
        fin (if depuis-nez (+ recul depassement) (+ raccord-haut tangente depassement)))
  (if (> depassement 0.0)
    (if (and (> (- raccord-bas debut) 1e-7) (> (- fin raccord-haut) 1e-7))
      (setq axe (list (list debut niveau-bas)
                      (list raccord-bas niveau-bas)
                      (list raccord-haut (+ niveau-haut (- (cadr haut) (cadr bas))))
                      (list fin (+ niveau-haut (- (cadr haut) (cadr bas)))))))
    (setq axe (list (list 0.0 niveau-axe) (list recul (+ niveau-axe (- (cadr haut) (cadr bas)))))))
  (if axe
    (progn
      (setq dessus (jhr-maincourante:profil-decale axe demi rayon)
            dessous (jhr-maincourante:profil-decale axe (- demi) rayon))
      (if (and (jhr-maincourante:croissant dessus) (jhr-maincourante:croissant dessous))
        (progn
          (if epaisseur
            (setq interne-haut (jhr-maincourante:profil-decale axe (- demi epaisseur) rayon)
                  interne-bas (jhr-maincourante:profil-decale axe (- epaisseur demi) rayon)))
          (if (and (not rayon) (> depassement 0.0))
            (setq joints (list (list (cadr dessus) (list (caadr dessous) 0.0))
                               (list (caddr dessus) (list (caaddr dessous) 0.0)))))
          (list (append dessus (jhr-maincourante:retour dessous)) interne-haut interne-bas joints
            (if (> depassement 0.0)
              (list (caar dessus) (caadr dessus) (caadr (reverse dessus)) (caar (reverse dessus))))
            (cond
              (rayon (list (car (nth 2 dessous)) (car (nth 3 dessous))))
              ((> depassement 0.0) (list (caadr dessous) (caaddr dessous)))
              (T (list (caar dessous) (caar (reverse dessous)))))))))))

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

(defun jhr-maincourante:tracer-volee (volee rampe droit depassement visible epaisseur rayon depuis-nez masque / geom)
  (setq geom (jhr-maincourante:geometrie (car volee) (cadr volee) rampe droit depassement visible
               epaisseur rayon depuis-nez (jhr-maincourante:hauteur-marche volee)))
  (if geom
    (if (jhr-maincourante:dessiner (car volee) (cadr volee) geom epaisseur
          (and rayon (> depassement 0.0)) masque)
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

(defun jhr-maincourante:embout (p sens famille forme largeur hauteur paroi conge masque
    / rond plat h2 visible interieur autre o arrondi normal ok)
  (setq rond (and (equal famille "Tube") (equal forme "Rond"))
        plat (equal famille "Plat") h2 (/ hauteur 2.0)
        visible (if rond (list (list '(0.0 0.0) -1.0) (list (list 0.0 (- hauteur)) 0.0))
                  (jhr-maincourante:demi-section largeur hauteur (if plat 0.0 conge)))
        arrondi (or rond (and (not plat) (> conge 1e-7))))
  (if (setq o (jhr-maincourante:polyligne visible masque (getvar "CLAYER") "BYLAYER" p sens))
    (progn
      (setq jhr-maincourante:apercu (cons o jhr-maincourante:apercu) ok T)
      (if masque (setq ok (jhr-maincourante:masque o arrondi p sens)))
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
      ok)))

(defun jhr-maincourante:retours-palier (volees dessins famille forme largeur hauteur paroi conge masque
    / vus a b meta-a meta-b p q debut-a debut-b sens retenu faits ok)
  (setq faits 0 ok T)
  (while (and ok (cadr volees))
    (setq a (car volees) b (cadr volees)
          meta-a (nth 4 (cdr (assoc a dessins))) meta-b (nth 4 (cdr (assoc b dessins)))
          sens (jhr-maincourante:sens a))
    (if (and meta-a meta-b (/= sens (jhr-maincourante:sens b)))
      (progn
        (setq p (jhr-maincourante:en-place a (cadddr meta-a))
              debut-a (jhr-maincourante:en-place a (caddr meta-a))
              q (jhr-maincourante:en-place b (car meta-b))
              debut-b (jhr-maincourante:en-place b (cadr meta-b)))
        (if (and (equal (cadr p) (cadr q) 0.5) (equal (caddr p) (caddr q) 1e-7)
                 (>= (min (* sens (car p)) (* sens (car q)))
                     (max (* sens (car debut-a)) (* sens (car debut-b)))))
          (progn
            (setq retenu (if (> (* sens (car q)) (* sens (car p))) q p))
            (if (jhr-maincourante:embout retenu sens famille forme largeur hauteur paroi conge masque)
              (setq faits (1+ faits))
              (setq ok nil))))))
    (setq volees (cdr volees)))
  (if ok
    (progn
      (if (= faits 0) (princ "\nAucun retour : il faut deux droits opposes qui se recouvrent a la meme hauteur."))
      faits)))

(defun jhr-maincourante:charger-ecuyers (/ fichier)
  (or (member "C:JHR_ECUYERS_MAIN_COURANTE" (atoms-family 1))
    (and (setq fichier (findfile "JHR_Main_Courante_Ecuyers.lsp"))
         (progn (load fichier) (member "C:JHR_ECUYERS_MAIN_COURANTE" (atoms-family 1))))))

(defun c:JHR_MAIN_COURANTE (/ *error* echo groupe bas haut inverse rampe droit depassement famille forme
    large epais visible paroi rayon masque depuis-nez choix valeur ok fini valide
    multiple saisie volees volee no-marche sol bas-sol retours premiere-devant dessins geom conge forme-retour largeur-retour ecuyers supports points
    jhr-maincourante:apercu jhr-maincourante:limite)
  (defun *error* (message)
    (jhr-maincourante:effacer (cons jhr-maincourante:limite jhr-maincourante:apercu))
    (if echo (setvar "CMDECHO" echo))
    (if groupe (vl-catch-all-apply 'command-s (list "_.UNDO" "_End")))
    (if (and message (not (wcmatch (strcase message) "*CANCEL*,*QUIT*,*BREAK*,*ANNUL*")))
      (princ (strcat "\nMain courante : " message)))
    (redraw)
    (princ))
  (setq rampe 950.0 droit 1010.0 depassement 300.0 famille "Tube" forme "Rond" large 42.4 visible 42.4 paroi 2.0 premiere-devant T)
  (initget "Simple Multiple")
  (setq multiple (equal (getkword "\nMains courantes [Simple/Multiple] <Simple> : ") "Multiple")
        saisie T)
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
               (jhr-maincourante:tracer-volee volee rampe droit depassement visible paroi rayon depuis-nez masque)
               (command-s "_.REGEN"))))))
      (setq saisie nil)))
  (if volees
    (progn
      (setq volees (reverse volees))
      (while (not fini)
        (jhr-maincourante:effacer jhr-maincourante:apercu)
        (setq jhr-maincourante:apercu nil ok T)
        (cond
          ((and (equal famille "Tube") (>= (* 2.0 paroi) visible))
           (princ "\nLa paroi doit etre inferieure a la moitie de la section.")
           (setq ok nil))
          (T
           (setq dessins nil)
           (foreach volee (jhr-maincourante:ordre volees premiere-devant)
             (if (setq geom (jhr-maincourante:tracer-volee volee rampe droit depassement visible
                               (if (equal famille "Tube") paroi) rayon depuis-nez masque))
               (progn
                 (setq dessins (cons (cons volee geom) dessins))
                 (if ecuyers
                   (progn
                     (setq points (nth 5 geom)
                           supports (jhr-maincourante:placer-ecuyers ecuyers
                                      (jhr-maincourante:en-place volee (car points))
                                      (jhr-maincourante:en-place volee (cadr points))))
                     (if supports
                       (setq jhr-maincourante:apercu (append supports jhr-maincourante:apercu))
                       (setq ok nil)))))
               (setq ok nil)))
           (if (and ok retours (cdr volees) (> depassement 0.0) (member famille '("Tube" "Plat")))
             (if (jhr-maincourante:calque-cache)
               (progn
                 (setq largeur-retour (if (equal famille "Plat") (if (= visible large) epais large) large)
                       forme-retour (if (equal famille "Plat") "Rectangle" forme))
                 (setq ok (jhr-maincourante:retours-palier volees dessins famille forme-retour largeur-retour
                            visible paroi (min (* 0.49 visible) (if conge conge paroi)) masque)))
               (progn (princ "\nLe type de ligne CACHE est indisponible ou son calque est verrouille.") (setq ok nil))))
           (if (not ok)
             (progn (jhr-maincourante:effacer jhr-maincourante:apercu) (setq jhr-maincourante:apercu nil)))))
         (command-s "_.REGEN")
         (princ (strcat "\n" famille " " (if (equal famille "Plat") (strcat (rtos large 2 2) " x " (rtos epais 2 2))
                      (strcat forme " " (rtos large 2 2)))
                  (if (equal famille "Tube") (strcat " x " (rtos paroi 2 2)) "") " mm"
                  " | Rampe " (rtos rampe 2 2) " | Droit " (rtos droit 2 2) (if depuis-nez " | Depuis les nez " " | Droits ") (rtos depassement 2 2)
                  " | " (if rayon "Coude" "Onglet") " | Masque " (if masque "oui" "non") " | Retours " (if retours "oui" "non") (if ecuyers " | Ecuyers" "")))
         (initget "Valider Section DEpassement RAmpe DRoit Solbas Jonction Masque REtour Ordre Ecuyers Annuler")
         (setq choix (getkword "\nApercu [Valider/Section/DEpassement/RAmpe/DRoit/Solbas/Jonction/Masque/REtour/Ordre/Ecuyers/Annuler] <Valider> : "))
         (cond
           ((or (null choix) (equal choix "Valider"))
            (if ok (setq valide T fini T) (princ "\nCorriger les reglages avant de valider.")))
           ((equal choix "Annuler") (setq fini T))
           ((and choix (equal (strcase choix) "RAMPE"))
            (setq rampe (jhr-maincourante:distance "Hauteur au-dessus du nez en rampant" rampe 70)))
           ((and choix (equal (strcase choix) "DROIT"))
            (setq droit (jhr-maincourante:distance "Hauteur au-dessus du sol du palier en partie droite" droit 70)))
           ((and choix (equal (strcase choix) "DEPASSEMENT"))
            (initget "Nez Raccord")
            (if (setq valeur (getkword (strcat "\nMesurer depuis [Nez/Raccord] <" (if depuis-nez "Nez" "Raccord") "> : ")))
              (setq depuis-nez (equal valeur "Nez")))
            (setq depassement (jhr-maincourante:distance
              (if depuis-nez "Depassement horizontal de chaque nez (0 = sans droit)"
                             "Longueur de chaque partie droite (0 = sans droit)") depassement 68)))
           ((equal choix "Solbas")
            (setq no-marche 1)
            (if (cdr volees)
              (progn
                (initget 6)
                (setq valeur (getint (strcat "\nNumero de volee (1 a " (itoa (length volees)) ") <1> : ")))
                (if valeur (setq no-marche valeur))))
            (if (setq volee (nth (1- no-marche) volees))
              (progn
                (setq bas-sol (car volee))
                (initget "Auto")
                (setq sol (getpoint bas-sol "\nCliquer le sol fini au depart de la volee ou [Auto] : "))
                (cond
                  ((equal sol "Auto") (setq volees (subst (list bas-sol (cadr volee)) volee volees)))
                  ((and sol (<= (cadr sol) (cadr bas-sol)) (equal (caddr sol) (caddr bas-sol) 1e-7))
                   (setq volees (subst (list bas-sol (cadr volee) (- (cadr bas-sol) (cadr sol))) volee volees)))
                  (sol (princ "\nLe sol bas doit etre au niveau du premier nez ou plus bas, dans le meme plan."))))
              (princ "\nCe numero de volee est absent.")))
           ((equal choix "Ecuyers")
            (if (jhr-maincourante:charger-ecuyers)
              (progn
                (setq valeur (jhr-maincourante:choisir-ecuyers))
                (if (and valeur (member (car valeur) jhr-maincourante:apercu))
                  (princ "\nSelectionner le bloc modele, hors de l'apercu.")
                  (setq ecuyers valeur)))
              (princ "\nLe module des ecuyers est introuvable.")))
           ((equal choix "Ordre")
            (initget "Premiere Seconde")
            (if (setq valeur (getkword (strcat "\nVolee devant [Premiere/Seconde] <"
                  (if premiere-devant "Premiere" "Seconde") "> : ")))
              (setq premiere-devant (equal valeur "Premiere"))))
           ((and choix (equal (strcase choix) "RETOUR"))
            (if (and (cdr volees) (> depassement 0.0) (member famille '("Tube" "Plat")))
              (progn
                (setq retours (not retours))
                (if (and retours (equal famille "Tube") (equal forme "Carre"))
                  (setq conge (jhr-maincourante:distance "Rayon exterieur du conge du tube carre" (if conge conge paroi) 70))))
              (princ "\nLe retour demande deux volees, des droits et une section tube ou plat.")))
           ((equal choix "Masque") (setq masque (not masque)))
           ((equal choix "Jonction")
            (initget "Onglet Coude")
            (setq valeur (getkword (strcat "\nJonction [Onglet/Coude] <" (if rayon "Coude" "Onglet") "> : ")))
            (cond ((equal valeur "Onglet") (setq rayon nil))
                  ((equal valeur "Coude") (setq rayon (jhr-maincourante:distance "Rayon interieur du coude" (if rayon rayon visible) 70)))))
           ((equal choix "Section")
            (initget "Tube Plein Plat")
            (if (setq valeur (getkword (strcat "\nSection [Tube/Plein/Plat] <" famille "> : ")))
              (setq famille valeur))
            (if (equal famille "Plat")
              (progn
                (setq large (jhr-maincourante:distance "Largeur du plat" large 70)
                      epais (jhr-maincourante:distance "Epaisseur du plat" (if epais epais 8.0) 70))
                (initget "Chant Aplat")
                (setq visible (if (equal (getkword "\nOrientation [Chant/Aplat] <Chant> : ") "Aplat") epais large)))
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
          (setq jhr-maincourante:apercu nil)))))
  (*error* nil)
  (princ))

(princ)
