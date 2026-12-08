;;; ESPACEXY - JHR - AutoCAD Windows / Advance Steel
;;; X/Y du SCG (repere general). Chaque entite selectionnee est un objet.
;;; Ajouter : +d a chacun des intervalles existants.
;;; Egaliser : meme espace libre d entre les boites englobantes.
;;; L'objet le plus a gauche/en bas reste fixe. Aucun changement d'echelle.
(vl-load-com)

(defun jhr-sp-box (obj / lo hi)
  (vla-GetBoundingBox obj 'lo 'hi)
  (list (vlax-safearray->list lo) (vlax-safearray->list hi)))

(defun jhr-sp-rows (objects ax / rows i box)
  (setq rows nil i 0)
  (foreach obj objects
    (setq box (jhr-sp-box obj))
    (setq rows (cons (list obj (nth ax (car box)) (nth ax (cadr box)) i) rows)
          i (1+ i)))
  ;; Tie breaker preserves all objects with coincident bounds in vl-sort.
  (vl-sort rows
    '(lambda (a b)
       (if (= (cadr a) (cadr b))
         (< (nth 3 a) (nth 3 b))
         (< (cadr a) (cadr b))))))

(defun jhr-sp-plan (rows mode amount / i previous shift result row)
  (setq i 0 result nil previous nil)
  (foreach row rows
    (setq shift
      (cond ((= i 0) 0.0)
            ((= mode "Ajouter") (* i amount))
            (t (- (+ previous amount) (cadr row)))))
    (setq result (cons (list (car row) shift) result)
          previous (+ (caddr row) shift)
          i (1+ i)))
  (reverse result))

(defun jhr-sp-move (obj ax amount)
  (vla-Move obj (vlax-3d-point '(0 0 0))
    (vlax-3d-point (if (= ax 0) (list amount 0 0) (list 0 amount 0)))))

(defun c:ESPACEXY (/ *error* doc ss ax key mode amount objects obj i bad result
                       rows plan step done undo-open rollback-failed layer)
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)) done nil undo-open nil)
  (defun *error* (msg / step result)
    ;; Reverse only moves successfully completed by this command.
    (setq rollback-failed nil)
    (foreach step done
      (setq result (vl-catch-all-apply 'jhr-sp-move
                     (list (car step) ax (- (cadr step)))))
      (if (vl-catch-all-error-p result) (setq rollback-failed T)))
    (if undo-open (progn (vla-EndUndoMark doc) (setq undo-open nil)))
    (if rollback-failed
      (princ "\nRestauration incomplete : utilisez ANNULER pour revenir avant ESPACEXY.")
      (if done (princ "\nDeplacements annules.")))
    (if (and msg (not (wcmatch (strcase msg) "*CANCEL*,*QUIT*,*BREAK*,*ANNUL*")))
      (princ (strcat "\nESPACEXY : " msg)))
    (princ))
  (princ "\nESPACEXY : axes X/Y du repere general (SCG).")
  (setq ss (ssget "_I"))
  (if (null ss) (progn (princ "\nSelectionnez les objets a espacer : ") (setq ss (ssget))))
  (cond
    ((null ss) (princ "\nAucune selection."))
    ((< (sslength ss) 2) (princ "\nSelectionnez au moins deux objets."))
    (t
      (initget "X Y")
      (setq key (getkword "\nDirection [X/Y] <X> : ") ax (if (= key "Y") 1 0))
      (initget "Ajouter Egaliser")
      (setq mode (getkword "\nEspacement [Ajouter/Egaliser] <Ajouter> : "))
      (if (null mode) (setq mode "Ajouter"))
      (initget 4)
      (setq amount (getdist
        (if (= mode "Ajouter")
          "\nDistance a ajouter a CHAQUE intervalle : "
          "\nEspace libre identique entre les objets : ")))
      (if amount
        (progn
          (setq objects nil i 0 bad nil)
          ;; Preflight the entire selection before moving anything.
          (repeat (sslength ss)
            (setq obj (vlax-ename->vla-object (ssname ss i)) i (1+ i)
                  layer (vla-item (vla-get-Layers doc) (vla-get-Layer obj)))
            (cond
              ((= (vla-get-Lock layer) :vlax-true)
               (setq bad "Un objet est sur un calque verrouille. Aucun objet deplace."))
              ((not (vlax-method-applicable-p obj 'Move))
               (setq bad "Un objet ne peut pas etre deplace. Aucun objet deplace."))
              (t
               (setq result (vl-catch-all-apply 'jhr-sp-box (list obj)))
               (if (vl-catch-all-error-p result)
                 (setq bad "Un objet n'a pas de contour mesurable. Aucun objet deplace.")
                 (setq objects (cons obj objects))))))
          (if bad (princ (strcat "\n" bad))
            (progn
              (setq rows (jhr-sp-rows (reverse objects) ax)
                    plan (jhr-sp-plan rows mode amount))
              (vla-StartUndoMark doc) (setq undo-open T)
              (foreach step plan
                (if (not (equal (cadr step) 0.0 1e-10))
                  (progn (jhr-sp-move (car step) ax (cadr step))
                         (setq done (cons step done)))))
              (vla-Regen doc 1)
              (vla-EndUndoMark doc) (setq undo-open nil)
              (princ (strcat "\nTermine : " (itoa (length done))
                " objet(s) deplace(s). Premier objet fixe. ANNULER en une fois."))
              (setq done nil)))))))
  (princ))
(princ "\nCommande chargee : ESPACEXY")
(princ)
