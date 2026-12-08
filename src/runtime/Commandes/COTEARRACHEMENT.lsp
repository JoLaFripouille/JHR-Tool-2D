;;; JHR COTEARRACHEMENT v4 - distance longitudinale en unites du dessin.
(vl-load-com)
(defun jhr-ca-dot (a b) (apply '+ (mapcar '* a b)))
(defun jhr-ca-target (e dist / ed typ p q normal u len ang old start delta)
  (setq ed (entget e) typ (logand 7 (cdr (assoc 70 ed)))
        p (cdr (assoc 13 ed)) q (cdr (assoc 14 ed))
        normal (cdr (assoc 210 ed)))
  (if (null normal) (setq normal '(0.0 0.0 1.0)))
  (if (and (member typ '(0 1)) p q
           (< (abs (car normal)) 1e-8) (< (abs (cadr normal)) 1e-8))
    (progn
      (if (= typ 0)
        (progn
          (setq ang (cond ((cdr (assoc 50 ed))) (0.0)))
          (setq u (trans (list (cos ang) (sin ang) 0.0) e 0 T)))
        (setq u (mapcar '- q p)))
      (setq len (sqrt (jhr-ca-dot u u)))
      (if (> len 1e-8)
        (progn
          (setq u (mapcar '(lambda (x) (/ x len)) u))
          ;; Depart a gauche ; pour une verticale, en bas (repere general).
          (if (or (< (car u) -1e-8)
                  (and (< (abs (car u)) 1e-8) (< (cadr u) 0.0)))
            (setq u (mapcar '- u)))
          (setq start (min (jhr-ca-dot p u) (jhr-ca-dot q u))
                old (vlax-get (vlax-ename->vla-object e) 'TextPosition)
                delta (- (+ start dist) (jhr-ca-dot old u)))
          ;; Translation parallele uniquement : ecart perpendiculaire conserve.
          (mapcar '+ old (mapcar '(lambda (x) (* x delta)) u)))))))
(defun c:COTEARRACHEMENT (/ *error* doc ss dist i e obj layer target opened
                          snapshots snap changed locked unsupported)
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)))
  (defun *error* (msg)
    (foreach snap snapshots
      (vl-catch-all-apply 'entmod (list (cadr snap)))
      (vl-catch-all-apply 'entupd (list (car snap))))
    (if opened (vl-catch-all-apply 'vla-EndUndoMark (list doc)))
    (if msg (princ (strcat "\nCOTEARRACHEMENT interrompu : " msg)))
    (princ))
  (setq ss (ssget "_I" '((0 . "DIMENSION"))))
  (if (null ss)
    (progn (princ "\nSelectionnez une ou plusieurs cotes : ")
           (setq ss (ssget '((0 . "DIMENSION"))))))
  (if ss
    (progn
      (if (null *jhr-ca-distance*) (setq *jhr-ca-distance* 10.0))
      (initget 4)
      (setq dist (getdist (strcat "\nDistance du depart au centre du texte <"
                                 (rtos *jhr-ca-distance* 2 2) "> : ")))
      (if (null dist) (setq dist *jhr-ca-distance*))
      (setq *jhr-ca-distance* dist i 0 changed 0 locked 0 unsupported 0)
      (vla-StartUndoMark doc) (setq opened T)
      (repeat (sslength ss)
        (setq e (ssname ss i) i (1+ i) obj (vlax-ename->vla-object e)
              layer (vla-Item (vla-get-Layers doc) (vla-get-Layer obj)))
        (cond
          ((= (vla-get-Lock layer) :vlax-true) (setq locked (1+ locked)))
          ((not (setq target (jhr-ca-target e dist)))
           (setq unsupported (1+ unsupported)))
          (T
           (setq snapshots (cons (list e (entget e '("*"))) snapshots))
           (vla-put-TextMovement obj 2)
           (vla-put-TextPosition obj (vlax-3d-point target))
           (vla-Update obj)
           (setq changed (1+ changed)))))
      (vla-Regen doc 1)
      (vla-EndUndoMark doc) (setq opened nil snapshots nil)
      (princ (strcat "\n" (itoa changed) " texte(s) deplace(s). ANNULER en une fois."))
      (if (> locked 0) (princ (strcat "\n" (itoa locked) " cote(s) sur calque verrouille.")))
      (if (> unsupported 0)
        (princ (strcat "\n" (itoa unsupported) " cote(s) non lineaire(s) ou hors plan XY ignoree(s).")))))
  (princ))
(princ "\nCommande chargee : COTEARRACHEMENT v4 - distance depuis le depart.")
(princ)
