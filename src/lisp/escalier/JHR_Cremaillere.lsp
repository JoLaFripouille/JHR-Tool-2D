;;; Trace de l'elevation d'une volee droite. Les points sont lus dans le SCU.
(defun jhr-cremaillere:profil (bas haut hauteurs / x0 y0 z dx dy giron h i points)
  (setq x0 (car bas)
        y0 (cadr bas)
        z (caddr bas)
        dx (- (car haut) x0)
        dy (- (cadr haut) y0)
        giron (/ dx (float (1- hauteurs)))
        h (/ dy (float hauteurs))
        i 1
        points (list bas))
  ;; Le nez du palier haut termine la derniere contremarche.
  (repeat (1- hauteurs)
    (setq points
      (cons (list (+ x0 (* i giron)) (+ y0 (* i h)) z)
        (cons (list (+ x0 (* (1- i) giron)) (+ y0 (* i h)) z) points))
      i (1+ i)))
  (reverse (cons haut points)))

(defun jhr-cremaillere:polyligne (points fermee / normale sommet donnees)
  (setq normale (trans '(0.0 0.0 1.0) 1 0 T)
        sommet (trans (car points) 1 normale)
        donnees
        (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") (cons 8 (getvar "CLAYER"))
              '(100 . "AcDbPolyline") (cons 90 (length points)) (cons 70 (if fermee 1 0))
              (cons 38 (caddr sommet)) (cons 210 normale)))
  (if (entmake (append donnees
        (mapcar '(lambda (p / sommet)
          (setq sommet (trans p 1 normale))
          (list 10 (car sommet) (cadr sommet))) points)))
    (entlast)))

(defun jhr-cremaillere:creer (bas haut hauteurs)
  (jhr-cremaillere:polyligne (jhr-cremaillere:profil bas haut hauteurs) nil))

(defun jhr-cremaillere:blondel (denivele recul hauteurs)
  (+ (/ (* 2.0 denivele) hauteurs) (/ recul (float (1- hauteurs)))))

(defun jhr-cremaillere:hauteurs-blondel (denivele recul / cible base meilleur candidat ecart meilleur-ecart)
  (setq cible 630.0
        base (max 2 (fix (/ (+ (* 2.0 denivele) recul) cible)))
        meilleur base
        meilleur-ecart (abs (- (jhr-cremaillere:blondel denivele recul base) cible)))
  ;; Le Blondel decroit avec n. Le seuil est entre (2H+R)/cible et cette valeur + 1.
  (foreach candidat (list (1+ base) (+ base 2))
    (setq ecart (abs (- (jhr-cremaillere:blondel denivele recul candidat) cible)))
    (if (< ecart meilleur-ecart)
      (setq meilleur candidat meilleur-ecart ecart)))
  meilleur)

(defun jhr-cremaillere:diagnostic (blondel / limite ecart direction)
  (setq limite (max 600.0 (min 640.0 blondel))
        ecart (- limite blondel))
  (if (equal ecart 0.0 1e-8)
    (princ (strcat "\nBlondel : " (rtos blondel 2 2)
      " mm, dans le repere 600 a 640 mm. Ecart a la cible de 630 mm : "
      (rtos (abs (- blondel 630.0)) 2 2) " mm."))
    (progn
      (setq direction (if (> ecart 0.0) "augmenter" "reduire"))
      (princ (strcat "\nBlondel : " (rtos blondel 2 2) " mm, "
        (rtos (abs ecart) 2 2) " mm "
        (if (> ecart 0.0) "sous le minimum de 600 mm." "au-dessus du maximum de 640 mm.")))
      (princ (strcat "\nPour atteindre " (rtos limite 2 0) " mm a nombre de hauteurs fixe :"
        "\n  Giron conserve : " direction " la hauteur de " (rtos (/ (abs ecart) 2.0) 2 2) " mm par marche."
        "\n  Hauteur conservee : " direction " le giron de " (rtos (abs ecart) 2 2) " mm par marche."))))
  (princ))

(defun jhr-cremaillere:contour-beton (bas haut n epaisseur epaisseur-palier arrivee-palier longueur
    / profil recul pente sens distance debut fin y-bas y-haut x-bas z x-fin points propres p invalide)
  (setq profil (jhr-cremaillere:profil bas haut n)
        x-bas (car bas) z (caddr bas)
        sens (if (> (car haut) x-bas) 1.0 -1.0)
        recul (abs (- (car haut) x-bas))
        x-fin (+ (car haut) (* sens longueur)))
  (if (> longueur 0.0)
    (setq profil (append profil (list (list x-fin (cadr haut) z)))))
  (setq points profil)
  (if epaisseur
    (progn
      ;; La ligne des angles rentrants part du pied de la premiere contremarche.
      (setq pente (/ (* (- (cadr haut) (cadr bas)) (1- n)) (* recul n))
            distance (* epaisseur (sqrt (+ 1.0 (* pente pente))))
            debut (max 0.0 (/ (- distance (if arrivee-palier epaisseur-palier 0.0)) pente))
            fin (if (> longueur 0.0)
                  (/ (+ (- (cadr haut) (cadr bas)) distance (- epaisseur-palier)) pente)
                  recul))
      (if (>= debut recul) (setq debut 0.0))
      (setq invalide (or (<= fin (+ debut 1e-8)) (> fin (+ recul longueur 1e-8))))
      (setq y-bas (+ (cadr bas) (* pente debut) (- distance))
            y-haut (+ (cadr bas) (* pente fin) (- distance))
            points (append points
              (list (list x-fin y-haut z)
                    (list (+ x-bas (* sens fin)) y-haut z)
                    (list (+ x-bas (* sens debut)) y-bas z)
                    (list x-bas y-bas z))))))
  (foreach p points
    (if (not (equal p (car propres) 1e-8)) (setq propres (cons p propres))))
  (if (equal (car propres) (car points) 1e-8) (setq propres (cdr propres)))
  (if (not invalide) (reverse propres)))

(defun jhr-cremaillere:contour-palier (haut sens longueur epaisseur / x-fin y-bas z)
  (setq x-fin (+ (car haut) (* sens longueur))
        y-bas (- (cadr haut) epaisseur)
        z (caddr haut))
  (list haut (list x-fin (cadr haut) z)
        (list x-fin y-bas z) (list (car haut) y-bas z)))

(defun jhr-cremaillere:volees-beton (niveaux gauche droite epaisseur epaisseur-palier premier-avant
    / bas haut suivant debut sens longueur palier-bas recul hauteur n profil avant arriere)
  (setq bas (car niveaux) debut bas niveaux (cdr niveaux))
  (while niveaux
    (setq haut (car niveaux) suivant (cadr niveaux)
          sens (if (> (car haut) (car bas)) 1.0 -1.0)
          longueur (if suivant (if (> sens 0.0) droite gauche) 0.0)
          recul (* sens (- (car haut) (car debut)))
          hauteur (- (cadr haut) (cadr debut)))
    (if (<= recul 1e-8)
      (progn (princ "\nUn palier prend tout le recul de la volee suivante.")
             (setq avant nil arriere nil niveaux nil))
      (progn
        (setq n (max 2 (fix (+ 0.5 (/ hauteur 175.0))))
              profil (jhr-cremaillere:contour-beton debut haut n epaisseur epaisseur-palier palier-bas longueur))
        (if profil
          (progn
            (setq profil (list profil premier-avant
                           (if (and epaisseur (> longueur 0.0))
                             (jhr-cremaillere:contour-palier haut sens longueur epaisseur-palier)))
                  palier-bas (> longueur 0.0) debut haut)
            (if premier-avant (setq avant (cons profil avant)) (setq arriere (cons profil arriere)))
            (if (and suivant (> (* sens (- (car suivant) (car haut))) 0.0))
              (setq debut (list (+ (car haut) (* sens longueur)) (cadr haut) (caddr haut))))
            (setq bas haut niveaux (cdr niveaux) premier-avant (not premier-avant)))
          (progn (princ "\nLa sous-face ne rejoint pas la dalle dans la longueur de palier indiquee.")
                 (setq avant nil arriere nil niveaux nil))))))
  ;; Le premier plan doit etre trace apres le fond.
  (append (reverse arriere) (reverse avant)))

(defun jhr-cremaillere:nouvelle-finition (type contour / avant objet)
  (setq avant (entlast))
  (if (equal type "WIPEOUT")
    (command-s "_.WIPEOUT" "_Polyline" contour "_No")
    (command-s "_.-HATCH" "_Properties" "ANSI31" (getvar "HPSCALE") 0.0 "_Select" contour "" ""))
  (setq objet (entlast))
  (if (and (not (equal avant objet)) (equal (cdr (assoc 0 (entget objet))) type))
    (progn
      (setq jhr-cremaillere:apercu (cons objet jhr-cremaillere:apercu))
      (if (equal type "WIPEOUT") (command-s "_.DRAWORDER" objet "" "_Under" contour ""))
      objet)))

(defun jhr-cremaillere:hachurer-palier (points / contour association hachure)
  (if (setq contour (jhr-cremaillere:polyligne points T))
    (progn
      (setq jhr-cremaillere:apercu (cons contour jhr-cremaillere:apercu)
            association (getvar "HPASSOC"))
      ;; Le contour de la coupe est deja dans la volee. Ne garder que la hachure.
      (setvar "HPASSOC" 0)
      (setq hachure (jhr-cremaillere:nouvelle-finition "HATCH" contour))
      (setvar "HPASSOC" association)
      (entdel contour)
      (setq jhr-cremaillere:apercu (vl-remove contour jhr-cremaillere:apercu))
      hachure)))

(defun jhr-cremaillere:effacer-apercu (entites / e)
  (foreach e entites (if (entget e) (entdel e))))

(defun jhr-cremaillere:dessiner-apercu (vols epaisseur finition hachures / masque vol contour ok)
  (jhr-cremaillere:effacer-apercu jhr-cremaillere:apercu)
  (setq jhr-cremaillere:apercu nil masque (member finition '("Masque" "LesDeux")) ok T)
  (foreach vol vols
    (if ok
      (if (setq contour (jhr-cremaillere:polyligne (car vol) epaisseur))
        (progn
          (setq jhr-cremaillere:apercu (cons contour jhr-cremaillere:apercu))
          (if (and epaisseur masque (cadr vol))
            (setq ok (jhr-cremaillere:nouvelle-finition "WIPEOUT" contour)))
          (if (and epaisseur ok (member finition '("Hachures" "LesDeux")))
            ;; Une volee hachuree comprend deja son palier de sortie.
            (cond
              ((or (equal hachures "Toutes")
                   (equal hachures (if (cadr vol) "Avant" "Arriere")))
               (setq ok (jhr-cremaillere:nouvelle-finition "HATCH" contour)))
              ((caddr vol)
               (setq ok (jhr-cremaillere:hachurer-palier (caddr vol)))))))
        (setq ok nil))))
  (if (not ok)
    (progn
      (jhr-cremaillere:effacer-apercu jhr-cremaillere:apercu)
      (setq jhr-cremaillere:apercu nil)
      (princ "\nAutoCAD n'a pas pu creer cette finition.")))
  (command-s "_.REGEN")
  ok)

(defun jhr-cremaillere:regler-beton (niveaux / gauche droite epaisseur dalle premier finition
    hachures vols ok choix valeur termine accepte options menu)
  (setq gauche 0.0 droite 0.0 epaisseur 150.0 dalle 150.0 premier T
        finition "Contour" hachures "Avant")
  (while (not termine)
    (setq vols (jhr-cremaillere:volees-beton niveaux gauche droite epaisseur dalle premier)
          ok (and vols (jhr-cremaillere:dessiner-apercu vols epaisseur finition hachures))
          options "Valider Annuler Paillasse Depart"
          menu "Valider/Annuler/Paillasse/Depart")
    (princ (strcat "\nPaillasse : " (if epaisseur (strcat (rtos epaisseur 2 2) " mm") "sans")
                   " | Premiere volee : " (if premier "avant" "arriere")))
    (if (cddr niveaux)
      (progn
        (setq options (strcat options " Gauche DRoite DAlle") menu (strcat menu "/Gauche/DRoite/DAlle"))
        (princ (strcat " | Paliers gauche " (rtos gauche 2 2) " et droite " (rtos droite 2 2)
                       " mm | Dalle " (rtos dalle 2 2) " mm"))))
    (if epaisseur
      (setq options (strcat options " Contour Hachures Masque LesDeux")
            menu (strcat menu "/Contour/Hachures/Masque/LesDeux")))
    (initget options)
    (setq choix (getkword (strcat "\nApercu [" menu "] <Valider> : "))
          choix (if choix (strcase choix) "VALIDER"))
    (cond
      ((equal choix "VALIDER")
       (if ok
         (setq accepte T termine T)
         (princ "\nCorriger les reglages avant de valider.")))
      ((equal choix "ANNULER") (setq termine T))
      ((equal choix "GAUCHE")
       (initget 68)
       (if (setq valeur (getdist (strcat "\nLongueur des paliers a gauche <" (rtos gauche 2 2) " mm> : ")))
         (setq gauche valeur)))
      ((equal choix "DROITE")
       (initget 68)
       (if (setq valeur (getdist (strcat "\nLongueur des paliers a droite <" (rtos droite 2 2) " mm> : ")))
         (setq droite valeur)))
      ((equal choix "DALLE")
       (initget 70)
       (if (setq valeur (getdist (strcat "\nEpaisseur verticale des dalles de palier <" (rtos dalle 2 2) " mm> : ")))
         (setq dalle valeur)))
      ((equal choix "PAILLASSE")
       (initget 70 "Sans")
       (setq valeur (getdist (strcat "\nRetrait perpendiculaire ou [Sans] <"
         (if epaisseur (strcat (rtos epaisseur 2 2) " mm") "Sans") "> : ")))
       (cond ((equal valeur "Sans") (setq epaisseur nil))
             (valeur (setq epaisseur valeur))))
      ((equal choix "DEPART")
       (initget "Avant Arriere")
       (if (setq valeur (getkword (strcat "\nPremiere volee [Avant/Arriere] <"
         (if premier "Avant" "Arriere") "> : ")))
         (setq premier (equal valeur "Avant"))))
      (T
       (setq finition (cond ((equal choix "HACHURES") "Hachures")
                            ((equal choix "MASQUE") "Masque")
                            ((equal choix "LESDEUX") "LesDeux")
                            (T "Contour")))
       (if (member finition '("Hachures" "LesDeux"))
         (progn
           (initget "Avant Arriere Toutes")
           (if (setq valeur (getkword (strcat "\nHachurer les volees [Avant/Arriere/Toutes] <" hachures "> : ")))
             (setq hachures valeur)))))))
  (if accepte (princ (strcat "\n" (itoa (length vols)) " volee(s) beton creee(s).")))
  accepte)

(defun jhr-cremaillere:mode-beton (/ *error* dernier suivant niveaux hauteur contour apercu-valide variables groupe jhr-cremaillere:apercu)
  (defun *error* (message / paire)
    (if (and (not apercu-valide) jhr-cremaillere:apercu)
      (progn
        (jhr-cremaillere:effacer-apercu jhr-cremaillere:apercu)
        (redraw)))
    (foreach paire variables
      (if (not (equal (cdr paire) (getvar (car paire))))
        (vl-catch-all-apply 'setvar (list (car paire) (cdr paire)))))
    (if groupe (vl-catch-all-apply 'command-s (list "_.UNDO" "_End")))
    (if (and message (not (wcmatch (strcase message) "*CANCEL*,*QUIT*,*BREAK*,*ANNUL*")))
      (princ (strcat "\nCremaillere beton : " message)))
    (princ))
  (if (setq dernier (getpoint "\nPied de la premiere contremarche : "))
    (progn
      (setq niveaux (list dernier))
      (while (setq suivant (getpoint dernier "\nCliquer le nez de la volee suivante, ou Entree apres la derniere : "))
        (if (and (> (- (cadr suivant) (cadr dernier)) 1e-8)
                 (not (equal (car suivant) (car dernier) 1e-8))
                 (equal (caddr suivant) (caddr dernier) 1e-8))
          (progn
            (if (null variables)
              (progn
                (setq variables (mapcar '(lambda (s) (cons s (getvar s))) '("CMDECHO" "HPNAME" "HPSCALE" "HPANG" "HPASSOC")))
                (setvar "CMDECHO" 0)
                (if (= 1 (logand 11 (getvar "UNDOCTL")))
                  (progn (command-s "_.UNDO" "_Begin") (setq groupe T)))))
            (if (= 0 (logand 4 (cdr (assoc 70 (tblsearch "LAYER" (getvar "CLAYER"))))))
              (progn
                (setq hauteur (- (cadr suivant) (cadr dernier))
                      contour (jhr-cremaillere:creer dernier suivant (max 2 (fix (+ 0.5 (/ hauteur 175.0))))))
                (if contour
                  (progn
                    (setq jhr-cremaillere:apercu (cons contour jhr-cremaillere:apercu))
                    (redraw contour 1)))))
            (setq niveaux (cons suivant niveaux) dernier suivant))
          (princ "\nChoisir un point plus haut, decale horizontalement et dans le meme plan.")))
      (if (cdr niveaux)
        (if (= 0 (logand 4 (cdr (assoc 70 (tblsearch "LAYER" (getvar "CLAYER"))))))
          (setq apercu-valide (jhr-cremaillere:regler-beton (reverse niveaux)))
          (princ "\nLe calque courant est verrouille.")))))
  (*error* nil)
  (princ))

(defun c:JHR_CREMAILLERE (/ choix optimiser hauteurs bas haut inverse denivele recul)
  (initget "Beton Nombre BLondel")
  (setq choix (getpoint "\nPied de la premiere contremarche ou [Beton/Nombre/BLondel] : "))
  (cond
    ((equal choix "Beton")
     (jhr-cremaillere:mode-beton)
     (setq choix nil))
    ((and (eq (type choix) (quote STR)) (equal (strcase choix) "BLONDEL"))
     (setq optimiser T choix (getpoint "\nPied de la premiere contremarche : ")))
    ((equal choix "Nombre")
     (initget 6)
     (setq hauteurs (getint "\nNombre de hauteurs (2 ou plus) <Auto> : "))
     (if (equal hauteurs 1)
       (progn (princ "\nUne volee exige au moins deux hauteurs.") (setq choix nil))
       (setq choix (getpoint "\nPied de la premiere contremarche : ")))))
  (if (and choix (setq haut (getpoint choix "\nNez de la derniere marche : ")))
    (progn
      (setq bas choix)
      (if (> (cadr bas) (cadr haut))
        (setq inverse bas bas haut haut inverse))
      (setq denivele (- (cadr haut) (cadr bas))
            recul (abs (- (car haut) (car bas))))
      (cond
        ((or (equal denivele 0.0 1e-8) (equal recul 0.0 1e-8))
         (princ "\nLes points doivent definir une hauteur et un recul."))
        ((not (equal (caddr bas) (caddr haut) 1e-8))
         (princ "\nLes deux points doivent etre dans le meme plan du SCU."))
        (T
         (if (null hauteurs)
           (setq hauteurs
             (if optimiser
               (jhr-cremaillere:hauteurs-blondel denivele recul)
               (max 2 (fix (+ 0.5 (/ denivele 175.0)))))))
         (if (jhr-cremaillere:creer bas haut hauteurs)
           (progn
             (princ (strcat "\nCremaillere : " (itoa hauteurs) " hauteurs de "
               (rtos (/ denivele hauteurs) 2 2) " mm, "
               (itoa (1- hauteurs)) " girons de " (rtos (/ recul (1- hauteurs)) 2 2) " mm."))
             (jhr-cremaillere:diagnostic (jhr-cremaillere:blondel denivele recul hauteurs)))
           (princ "\nCreation impossible sur le calque courant."))))))
  (princ))

(princ)
