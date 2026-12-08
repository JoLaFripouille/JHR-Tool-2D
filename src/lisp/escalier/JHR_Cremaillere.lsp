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

(defun jhr-cremaillere:contour-beton (bas haut n epaisseur epaisseur-palier arrivee-palier longueur longueur-depart
    / profil recul pente sens distance debut fin y-bas y-haut x-bas z x-fin x-depart bout-depart points propres p invalide)
  (setq profil (jhr-cremaillere:profil bas haut n)
        x-bas (car bas) z (caddr bas)
        sens (if (> (car haut) x-bas) 1.0 -1.0)
        recul (abs (- (car haut) x-bas))
        x-fin (+ (car haut) (* sens longueur))
        x-depart (- x-bas (* sens longueur-depart))
        bout-depart (if (> longueur-depart 0.0) (list x-depart (cadr bas) z)))
  (if (> longueur 0.0)
    (setq profil (append profil (list (list x-fin (cadr haut) z)))))
  (setq points (if (and bout-depart (null epaisseur)) (cons bout-depart profil) profil))
  (if epaisseur
    (progn
      ;; La ligne des angles rentrants part du pied de la premiere contremarche.
      (setq pente (/ (* (- (cadr haut) (cadr bas)) (1- n)) (* recul n))
            distance (* epaisseur (sqrt (+ 1.0 (* pente pente))))
            debut (if bout-depart
                    (/ (- distance epaisseur-palier) pente)
                    (max 0.0 (/ (- distance (if arrivee-palier epaisseur-palier 0.0)) pente)))
            fin (if (> longueur 0.0)
                  (/ (+ (- (cadr haut) (cadr bas)) distance (- epaisseur-palier)) pente)
                  recul))
      (if (and (null bout-depart) (>= debut recul)) (setq debut 0.0))
      (setq invalide (or (<= fin (+ debut 1e-8)) (> fin (+ recul longueur 1e-8))
                         (< debut (- (+ longueur-depart 1e-8)))))
      (setq y-bas (+ (cadr bas) (* pente debut) (- distance))
            y-haut (+ (cadr bas) (* pente fin) (- distance))
            points (append points
              (list (list x-fin y-haut z)
                    (list (+ x-bas (* sens fin)) y-haut z)
                    (list (+ x-bas (* sens debut)) y-bas z)
                    (list x-depart y-bas z))
              (if bout-depart (list bout-depart))))))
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

(defun jhr-cremaillere:volees-beton (niveaux gauche droite epaisseur epaisseur-palier premier-avant longueur-depart
    / bas haut suivant debut sens longueur palier-bas dalle-depart recul hauteur n profil avant arriere)
  (setq bas (car niveaux) debut bas niveaux (cdr niveaux))
  (while niveaux
    (setq haut (car niveaux) suivant (cadr niveaux)
          sens (if (> (car haut) (car bas)) 1.0 -1.0)
          longueur (if (> sens 0.0) droite gauche)
          recul (* sens (- (car haut) (car debut)))
          hauteur (- (cadr haut) (cadr debut)))
    (if (<= recul 1e-8)
      (progn (princ "\nUn palier prend tout le recul de la volee suivante.")
             (setq avant nil arriere nil niveaux nil))
      (progn
        (setq n (max 2 (fix (+ 0.5 (/ hauteur 175.0))))
              profil (jhr-cremaillere:contour-beton debut haut n epaisseur epaisseur-palier palier-bas longueur longueur-depart)
              dalle-depart (if (> longueur-depart 0.0)
                             (jhr-cremaillere:contour-palier debut (- sens) longueur-depart (if epaisseur epaisseur-palier 0.0))))
        (if profil
          (progn
            (setq profil (list profil premier-avant
                           (if (> longueur 0.0)
                             (jhr-cremaillere:contour-palier haut sens longueur (if epaisseur epaisseur-palier 0.0)))
                           dalle-depart)
                  palier-bas (> longueur 0.0) debut haut longueur-depart 0.0)
            (if premier-avant (setq avant (cons profil avant)) (setq arriere (cons profil arriere)))
            (if (and suivant (> (* sens (- (car suivant) (car haut))) 0.0))
              (setq debut (list (+ (car haut) (* sens longueur)) (cadr haut) (caddr haut))))
            (setq bas haut niveaux (cdr niveaux) premier-avant (not premier-avant)))
          (progn (princ "\nLa sous-face ne rejoint pas la dalle dans la longueur de palier indiquee.")
                 (setq avant nil arriere nil niveaux nil))))))
  ;; Le premier plan doit etre trace apres le fond.
  (append (reverse arriere) (reverse avant)))

(defun jhr-cremaillere:reprendre-motif (hachure contour modele / source base prefixe motif code couleurs fond)
  (setq source (entget modele) base (entget hachure)
        fond (assoc -3 (entget modele '("HATCHBACKGROUNDCOLOR")))
        couleurs (vl-remove-if-not '(lambda (code) (member (car code) '(62 420 430 440))) source)
        motif (member (assoc 75 source) source))
  ;; Garder la boucle et les references de la hachure creee par AutoCAD.
  (while (and base (/= (caar base) 75))
    (setq code (car base))
    (cond
      ((equal code '(100 . "AcDbHatch"))
       (setq prefixe (cons code (append (reverse couleurs) prefixe))))
      ((= (car code) 8) (setq prefixe (cons (assoc 8 (entget contour)) prefixe)))
      ((member (car code) '(2 70)) (setq prefixe (cons (assoc (car code) source) prefixe)))
      ((not (member (car code) '(62 420 430 440))) (setq prefixe (cons code prefixe))))
    (setq base (cdr base)))
  (setq code nil)
  (while (and motif (not (member (caar motif) '(98 450))))
    (if (/= (caar motif) 47) (setq code (cons (car motif) code)))
    (setq motif (cdr motif)))
  (entmod (append (reverse prefixe) (reverse code) (list '(98 . 0))
    (if (assoc 450 source) (member (assoc 450 source) source))
    (if fond (list fond)))))

(defun jhr-cremaillere:nouvelle-finition (type contour modele / avant objet)
  (setq avant (entlast))
  (if (equal type "WIPEOUT")
    (command-s "_.WIPEOUT" "_Polyline" contour "_No")
    (progn
      (setvar "HPASSOC" 1)
      (command-s "_.-HATCH" "_Properties" "ANSI31" (getvar "HPSCALE") 0.0 "_Select" contour "" "")))
  (setq objet (entlast))
  (if (and objet (not (equal avant objet)) (equal (cdr (assoc 0 (entget objet))) type))
    (progn
      (setq jhr-cremaillere:apercu (cons objet jhr-cremaillere:apercu))
      (if (equal type "WIPEOUT")
        (progn (command-s "_.DRAWORDER" objet "" "_Under" contour "") objet)
        (if (and (= 1 (cdr (assoc 71 (entget objet))))
                 (or (null modele) (jhr-cremaillere:reprendre-motif objet contour modele)))
          (progn (command-s "_.DRAWORDER" objet "" "_Front") objet))))))

(defun jhr-cremaillere:hachurer-palier (points modele / contour)
  (if (setq contour (jhr-cremaillere:polyligne points T))
    (progn
      (setq jhr-cremaillere:apercu (cons contour jhr-cremaillere:apercu))
      (jhr-cremaillere:nouvelle-finition "HATCH" contour modele))))

(defun jhr-cremaillere:effacer-apercu (entites / e)
  (foreach e entites (if (entget e) (entdel e))))

(defun jhr-cremaillere:cote-masque (finition hachures)
  (cond
    ((equal finition "Masque") "Avant")
    ((and (equal finition "LesDeux") (equal hachures "Avant")) "Arriere")
    ((and (equal finition "LesDeux") (equal hachures "Arriere")) "Avant")))

(defun jhr-cremaillere:dessiner-apercu (vols epaisseur finition hachures modele / masque vol cote contour ok ancien nouveaux entites palier)
  (jhr-cremaillere:effacer-apercu jhr-cremaillere:apercu)
  (setq jhr-cremaillere:apercu nil jhr-cremaillere:groupes nil
        masque (jhr-cremaillere:cote-masque finition hachures) ok T)
  (foreach vol vols
    (setq ancien jhr-cremaillere:apercu)
    (if ok
      (if (setq contour (jhr-cremaillere:polyligne (car vol) epaisseur))
        (progn
          (setq jhr-cremaillere:apercu (cons contour jhr-cremaillere:apercu)
                cote (if (cadr vol) "Avant" "Arriere"))
          (if (and epaisseur (equal masque cote))
            (setq ok (jhr-cremaillere:nouvelle-finition "WIPEOUT" contour nil)))
          (if (and epaisseur ok (member finition '("Hachures" "LesDeux")))
            ;; Une volee hachuree comprend deja ses paliers.
            (if (equal hachures cote)
              (setq ok (jhr-cremaillere:nouvelle-finition "HATCH" contour modele))
              (foreach palier (cddr vol)
                (if (and ok palier)
                  (setq ok (jhr-cremaillere:hachurer-palier palier modele)))))))
        (setq ok nil)))
    (if ok
      (progn
        (setq nouveaux jhr-cremaillere:apercu entites nil)
        (while (not (eq nouveaux ancien))
          (setq entites (cons (car nouveaux) entites) nouveaux (cdr nouveaux)))
        (setq jhr-cremaillere:groupes
          (cons (list (caar vol) (caddr vol) entites (car vol) (cadddr vol)) jhr-cremaillere:groupes)))))
  (if (not ok)
    (progn
      (jhr-cremaillere:effacer-apercu jhr-cremaillere:apercu)
      (setq jhr-cremaillere:apercu nil jhr-cremaillere:groupes nil)
      (princ "\nAutoCAD n'a pas pu creer cette finition.")))
  (command-s "_.REGEN")
  ok)

(defun jhr-cremaillere:zoom-apercu (/ contours entite)
  (setq contours (ssadd))
  (foreach entite jhr-cremaillere:apercu
    (if (equal (cdr (assoc 0 (entget entite))) "LWPOLYLINE")
      (ssadd entite contours)))
  (if (> (sslength contours) 0)
    (vl-catch-all-apply 'command-s (list "_.ZOOM" "_Object" contours ""))))

(defun jhr-cremaillere:etirement-palier (base palier nom / centre debut fin etiquette marge a b objets parametre)
  (setq centre (- (* 0.5 (+ (cadar palier) (cadr (caddr palier)))) (cadr base))
        debut (list (- (caar palier) (car base)) centre 0.0)
        fin (list (- (caadr palier) (car base)) centre 0.0)
        marge (min 10.0 (* 0.1 (distance debut fin)))
        etiquette (list (* 0.5 (+ (car debut) (car fin)))
                        (+ (- (cadar palier) (cadr base)) 50.0) 0.0)
        a (list (- (car fin) marge) (- (cadr (caddr palier)) (cadr base) marge) 0.0)
        b (list (+ (car fin) marge) (+ (- (cadar palier) (cadr base)) marge) 0.0))
  (command "_.BPARAMETER" "_Linear" "_Name" nom "_Label" nom
           "_non" debut "_non" fin "_non" etiquette 1)
  (setq parametre (entlast))
  (if (= 0 (logand 3 (getvar "CMDACTIVE")))
    (progn
      (command "_.ZOOM" "_Window" "_non" (list (- (min (car debut) (car fin)) 100.0) (- (cadr a) 100.0))
               "_non" (list (+ (max (car debut) (car fin)) 100.0) (+ (cadr etiquette) 150.0)))
      (if (setq objets (ssget "_C" a b '((0 . "LWPOLYLINE,HATCH,WIPEOUT"))))
        (progn
          (command "_.BACTION" (list parametre etiquette) "_Stretch" "_Second" "_non" a "_non" b objets "")
          (if (= 0 (logand 3 (getvar "CMDACTIVE")))
            (list parametre etiquette)))))))

(defun jhr-cremaillere:coin (point marge)
  (list (+ (car point) marge) (+ (cadr point) marge) 0.0))

(defun jhr-cremaillere:objets-etirement (contour finitions masque / objets indice entite donnees boucle)
  (setq objets (ssadd contour) indice 0)
  (if finitions
    (repeat (sslength finitions)
      (setq entite (ssname finitions indice) donnees (entget entite) indice (1+ indice))
      (cond
        ((equal (cdr (assoc 0 donnees)) "HATCH")
         (setq boucle (member (assoc 97 donnees) donnees))
         (if (equal contour (cdr (cadr boucle))) (ssadd entite objets)))
        ((and masque (equal (cdr (assoc 0 donnees)) "WIPEOUT"))
         (ssadd entite objets)))))
  objets)

(defun jhr-cremaillere:action-dalle (parametre etiquette a b objets position facteur decalage)
  (command "_.BACTION" (list parametre etiquette) "_Stretch" "_Second" "_non" a "_non" b objets "")
  (if (= 1 (logand 1 (getvar "CMDACTIVE")))
    (progn
      (if facteur (command "_Multiplier" facteur))
      (if decalage (command "_Offset" decalage))
      (command "_non" position)
      (= 0 (logand 1 (getvar "CMDACTIVE"))))))

(defun jhr-cremaillere:etirement-dalle (base palier profil longueur nom / dessous pied raccord biais hauteur
    debut fin nez-x etiquette marge min-x max-x contours finitions principal dalle nombre i e n parametre
    facteur decalage pente-verticale)
  (setq hauteur (- (cadar palier) (cadr (caddr palier)))
        dessous (vl-member-if '(lambda (p) (equal p (caddr palier) 1e-7)) profil))
  (if (caddr dessous) (setq pente-verticale (- (cadr (cadr dessous)) (cadr (caddr dessous)))))
  (if (and (> hauteur 1e-7) pente-verticale (> (abs pente-verticale) 1e-7))
    (progn
      (setq pied (mapcar '- (car dessous) base)
            raccord (mapcar '- (cadr dessous) base)
            biais (mapcar '- (caddr dessous) base)
            marge (min 2.0 (* 0.2 (abs (- (car pied) (car raccord)))) (* 0.2 hauteur))
            debut (mapcar '- (cadr palier) base)
            fin pied
            nez-x (- (caar palier) (car base))
            etiquette (list (+ (car fin) (if (< (car fin) nez-x) -40.0 40.0))
                            (* 0.5 (+ (cadr debut) (cadr fin))) 0.0)
            min-x (min (car pied) (car raccord) nez-x)
            max-x (max (car pied) (car raccord) nez-x))
      (if (> marge 1e-6)
        (progn
          (command "_.ZOOM" "_Window" "_non" (list (- min-x 120.0) (- (cadr pied) 120.0) 0.0)
                   "_non" (list (+ max-x 120.0) (+ (cadr debut) 120.0) 0.0))
          (setq contours (ssget "_C" (jhr-cremaillere:coin pied (- marge))
                                   (jhr-cremaillere:coin pied marge) '((0 . "LWPOLYLINE")))
                finitions (ssget "_C" (list (- min-x 10.0) (- (cadr pied) 10.0) 0.0)
                                    (list (+ max-x 10.0) (+ (cadr debut) 10.0) 0.0)
                                    '((0 . "HATCH,WIPEOUT")))
                nombre 0 i 0)
          (if contours
            (repeat (sslength contours)
              (setq e (ssname contours i) n (cdr (assoc 90 (entget e))) i (1+ i))
              (if (> n nombre) (setq dalle principal principal e nombre n) (setq dalle e))))
          (if principal
            (progn
              (setq principal (jhr-cremaillere:objets-etirement principal finitions T))
              (if dalle (setq dalle (jhr-cremaillere:objets-etirement dalle finitions nil)))
              (setvar "BACTIONBARMODE" 0)
              (command "_.BPARAMETER" "_Linear" "_Name" nom "_Label" nom
                       "_non" debut "_non" fin "_non" etiquette 1)
              (setq parametre (entlast)
                    facteur (/ (distance raccord biais) (abs pente-verticale))
                    decalage (angtos (- (if (> pente-verticale 0.0) (angle raccord biais)
                                          (angle biais raccord)) (* pi 1.5)) 0 12))
              ;; Le raccord suit la sous-face biaise pendant que les deux chants restent verticaux.
              (and
                (jhr-cremaillere:action-dalle parametre etiquette
                  (jhr-cremaillere:coin pied (- marge)) (jhr-cremaillere:coin pied marge)
                  principal (jhr-cremaillere:coin pied -40.0) nil nil)
                (jhr-cremaillere:action-dalle parametre etiquette
                  (jhr-cremaillere:coin raccord (- marge)) (jhr-cremaillere:coin raccord marge)
                  principal (jhr-cremaillere:coin raccord -40.0) facteur decalage)
                (or (null dalle)
                    (jhr-cremaillere:action-dalle parametre etiquette
                      (list (- (min (car pied) nez-x) marge) (- (cadr pied) marge) 0.0)
                      (list (+ (max (car pied) nez-x) marge) (+ (cadr pied) marge) 0.0)
                      dalle (jhr-cremaillere:coin pied -80.0) nil nil))
                (progn
                  (setvar "BACTIONBARMODE" 1)
                  (command "_.BACTION" longueur "_Move" "_Second" (ssadd parametre) "")
                  (= 0 (logand 3 (getvar "CMDACTIVE"))))))))))))

(defun jhr-cremaillere:parametrer-palier (base palier profil longueur-nom epaisseur-nom epaisseur / longueur)
  (if palier
    (and (setq longueur (jhr-cremaillere:etirement-palier base palier longueur-nom))
         (or (null epaisseur)
             (jhr-cremaillere:etirement-dalle base palier profil longueur epaisseur-nom)))
    T))

(defun jhr-cremaillere:bloc-dynamique (nom base palier profil palier-depart / barres epaisseur reference relancer resultat ok)
  (setq barres (getvar "BACTIONBARMODE")
        reference (if palier palier palier-depart)
        epaisseur (> (- (cadar reference) (cadr (caddr reference))) 1e-7)
        relancer (and (equal 0 (getvar "BLOCKEDITOR")) (equal 0 (getvar "BLOCKEDITLOCK"))))
  (while relancer
    (setvar "BACTIONBARMODE" 1)
    (setq resultat
      (vl-catch-all-apply
        '(lambda ()
          (command "_.-BEDIT" nom)
          (and (= 1 (getvar "BLOCKEDITOR"))
               (jhr-cremaillere:parametrer-palier base palier profil
                 "Longueur du palier" "Epaisseur dalle" epaisseur)
               (jhr-cremaillere:parametrer-palier base palier-depart (if palier-depart (reverse profil))
                 "Longueur palier bas" "Epaisseur dalle bas" epaisseur)))))
    (setq ok (and (not (vl-catch-all-error-p resultat)) resultat))
    (while (/= 0 (logand 3 (getvar "CMDACTIVE"))) (command))
    (if (= 1 (getvar "BLOCKEDITOR"))
      (command "_.BCLOSE" (if ok "_Save" "_Discard")))
    ;; L'editeur doit garder les deux parametres dans la meme session jusqu'a leur liaison.
    ;; Si cette liaison echoue, recreer uniquement le reglage de longueur.
    (setq relancer (and epaisseur (not ok) (= 0 (getvar "BLOCKEDITOR"))))
    (if relancer
      (progn
        (setq epaisseur nil)
        (princ "\nPoignee d'epaisseur indisponible pour ce raccord."))))
  (if barres (setvar "BACTIONBARMODE" barres))
  (and ok (= 0 (getvar "BLOCKEDITOR"))))

(defun jhr-cremaillere:sur-calque-zero (entite / donnees calque)
  (setq donnees (entget entite) calque (assoc 8 donnees))
  (and calque
       (or (equal (cdr calque) "0")
           (entmod (subst '(8 . "0") calque donnees)))))

(defun jhr-cremaillere:blocs-volees (/ groupe entite entites sel indice nom ref resultat ok donnees insertion)
  (setq indice 1 ok T)
  (foreach groupe (reverse jhr-cremaillere:groupes)
    (if ok
      (progn
        (while (tblsearch "BLOCK" (setq nom (strcat "JHR_VOLEE_BETON_" (itoa indice))))
          (setq indice (1+ indice)))
        (setq entites (caddr groupe)
              sel (ssadd)
              ;; La reference reste sur le calque courant, ses composants sur 0.
              ok (and entites (vl-every 'jhr-cremaillere:sur-calque-zero entites)))
        (if ok
          (progn
            (foreach entite entites (ssadd entite sel))
            (setq resultat (vl-catch-all-apply 'command-s
              (list "_.-BLOCK" nom "_Mode" "_Convert" "_non" (car groupe) sel "")))))
        (setq ref (entlast)
              ok (and ok (not (vl-catch-all-error-p resultat)) ref
                      (equal (cdr (assoc 0 (entget ref))) "INSERT")
                      (equal (cdr (assoc 2 (entget ref))) nom)))
        (if ok
          (progn
            (setq jhr-cremaillere:apercu (cons ref jhr-cremaillere:apercu)
                  donnees (entget ref)
                  insertion (cons 10 (trans (car groupe) 1 (cdr (assoc 210 donnees)))))
            (if (not (equal insertion (assoc 10 donnees) 1e-8))
              (progn (entmod (subst insertion (assoc 10 donnees) donnees)) (entupd ref)))
            (if (and (or (cadr groupe) (nth 4 groupe))
                     (not (jhr-cremaillere:bloc-dynamique nom (car groupe) (cadr groupe) (cadddr groupe) (nth 4 groupe))))
              (princ "\nPalier conserve sans poignee dynamique.")))))))
  ok)

(defun jhr-cremaillere:regler-beton (niveaux / gauche droite epaisseur dalle premier finition
    hachures vols ok choix valeur termine accepte options menu modele modele-precedent motif-en-essai masque
    unique depart-gauche longueur-depart montrer-gauche montrer-droite)
  (setq gauche 0.0 droite 0.0 epaisseur 150.0 dalle 150.0 premier T
        finition "Contour" hachures "Avant"
        unique (null (cddr niveaux))
        depart-gauche (and unique (> (caadr niveaux) (caar niveaux))))
  (while (not termine)
    (if unique (setq hachures (if premier "Avant" "Arriere")))
    (setq longueur-depart (if unique (if depart-gauche gauche droite) 0.0)
          montrer-gauche (or (null unique) (null depart-gauche) (> longueur-depart 0.0))
          montrer-droite (or (null unique) depart-gauche (> longueur-depart 0.0))
          vols (jhr-cremaillere:volees-beton niveaux gauche droite epaisseur dalle premier longueur-depart)
          ok (and vols (jhr-cremaillere:dessiner-apercu vols epaisseur finition hachures modele))
          options "Valider Annuler Paillasse Depart"
          menu "Valider/Annuler/Paillasse/Depart")
    (if motif-en-essai
      (progn
        (setq motif-en-essai nil)
        (if ok
          (jhr-cremaillere:zoom-apercu)
          (progn
            (setq modele modele-precedent
                  ok (and vols (jhr-cremaillere:dessiner-apercu vols epaisseur finition hachures modele)))
            (princ "\nLe motif choisi n'a pas pu etre repris. Motif precedent conserve.")))))
    (princ (strcat "\nPaillasse : " (if epaisseur (strcat (rtos epaisseur 2 2) " mm") "sans")
                   " | Premiere volee : " (if premier "avant" "arriere")))
    (if montrer-gauche
      (progn (setq options (strcat options " Gauche") menu (strcat menu "/Gauche"))
             (princ (strcat " | Palier gauche " (rtos gauche 2 2) " mm"))))
    (if montrer-droite
      (progn (setq options (strcat options " DRoite") menu (strcat menu "/DRoite"))
             (princ (strcat " | Palier droite " (rtos droite 2 2) " mm"))))
    (if (and unique (equal longueur-depart 0.0 1e-8))
      (setq options (strcat options " AJouterPalierDepart") menu (strcat menu "/AJouter palier de depart")))
    (setq options (strcat options " Epaisseur DAlle") menu (strcat menu "/Epaisseur dalle"))
    (princ (strcat " | Epaisseur dalle " (rtos dalle 2 2) " mm"))
    (if epaisseur
      (progn
        (setq options (strcat options " Contour Hachures Masque")
              menu (strcat menu "/Contour/Hachures/Masque")
              masque (jhr-cremaillere:cote-masque finition hachures))
        (if masque (princ (strcat " | Masque : " (strcase masque T))))
        (if (member finition '("Hachures" "LesDeux"))
          (progn
            (setq options (strcat options " MOtif") menu (strcat menu "/MOtif"))
            (princ (strcat " | Hachures : " (if unique "volee entiere" hachures)))
            (if modele (princ (strcat " | Motif " (cdr (assoc 2 (entget modele))))))))))
    (initget options)
    (setq choix (getkword (strcat "\nApercu [" menu "] <Valider> : "))
          choix (if choix (strcase choix) "VALIDER"))
    (cond
      ((equal choix "VALIDER")
       (if ok
         (if (jhr-cremaillere:blocs-volees)
           (setq accepte T termine T)
           (princ "\nAutoCAD n'a pas pu creer les blocs. Apercu restaure."))
         (princ "\nCorriger les reglages avant de valider.")))
      ((equal choix "ANNULER") (setq termine T))
      ((equal choix "AJOUTERPALIERDEPART")
       (initget 68)
       (if (setq valeur (getdist (strcat "\nLongueur du palier de depart a "
                          (if depart-gauche "gauche" "droite") " (0 = sans palier) : ")))
         (if depart-gauche (setq gauche valeur) (setq droite valeur))))
      ((equal choix "GAUCHE")
       (initget 68)
       (if (setq valeur (getdist (strcat "\nLongueur des paliers a gauche <" (rtos gauche 2 2) " mm> : ")))
         (setq gauche valeur)))
      ((equal choix "DROITE")
       (initget 68)
       (if (setq valeur (getdist (strcat "\nLongueur des paliers a droite <" (rtos droite 2 2) " mm> : ")))
         (setq droite valeur)))
      ((member choix '("EPAISSEUR" "DALLE"))
       (initget 70)
       (if (setq valeur (getdist (strcat "\nEpaisseur verticale des dalles de palier <" (rtos dalle 2 2) " mm> : ")))
         (setq dalle valeur)))
      ((equal choix "MOTIF")
       (setq valeur (entsel "\nSelectionner une hachure du dessin <Motif par defaut> : "))
       (cond
         ((null valeur) (setq modele nil))
         ((and (not (member (car valeur) jhr-cremaillere:apercu))
               (equal (cdr (assoc 0 (entget (car valeur)))) "HATCH"))
          (setq modele-precedent modele modele (car valeur) motif-en-essai T))
         (T (princ "\nSelectionner une hachure existante hors de l'apercu."))))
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
       (setq finition
         (cond
           ((equal choix "HACHURES")
            (if (member finition '("Masque" "LesDeux")) "LesDeux" "Hachures"))
           ((equal choix "MASQUE")
            (cond
              ((equal finition "Hachures") "LesDeux")
              ((equal finition "LesDeux") "Hachures")
              ((equal finition "Masque") "Contour")
              (T "Masque")))
           (T "Contour")))
       (if (and (equal choix "HACHURES") (not unique))
         (progn
           (initget "AVant ARriere")
           (if (setq valeur (getkword (strcat "\nHachurer les volees [AVant/ARriere] <" hachures "> : ")))
             (setq hachures (if (= (strcase valeur) "AVANT") "Avant" "Arriere"))))))))
  (if accepte (princ (strcat "\n" (itoa (length vols)) " volee(s) beton creee(s).")))
  accepte)

(defun jhr-cremaillere:mode-beton (/ *error* dernier suivant niveaux hauteur contour apercu-valide variables groupe jhr-cremaillere:apercu jhr-cremaillere:groupes)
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
                (setq variables (mapcar '(lambda (s) (cons s (getvar s))) '("CMDECHO" "HPNAME" "HPSCALE" "HPANG" "HPASSOC" "BLOCKCREATEMODE")))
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
