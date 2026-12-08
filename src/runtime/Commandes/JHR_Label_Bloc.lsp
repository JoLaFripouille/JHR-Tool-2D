;;; JHR_Label_Bloc.lsp - AutoCAD Windows / AutoLISP
;;; Commandes : LBLOC et LABELBLOC.
;;; Selection imbriquee : choisir le niveau dans une liste, puis placer MLEADER.
;;; Le texte est une copie du nom au moment de la creation (pas un champ lie).
;;; Blocs dynamiques : EffectiveName, et non le nom anonyme *Uxxx.

(vl-load-com)

(defun jlb:block-name (entity / object)
  (setq object (vlax-ename->vla-object entity))
  (if (vlax-property-available-p object 'EffectiveName)
    (vla-get-EffectiveName object)
    (vla-get-Name object)))

(defun jlb:literal (value / i char result)
  ;; Protege les caracteres de controle MTEXT contenus dans un nom de bloc.
  (setq i 1 result "")
  (repeat (strlen value)
    (setq char (substr value i 1)
          result (strcat result (if (member char '("\\" "{" "}")) "\\" "") char)
          i (1+ i)))
  result)

(defun jlb:insert-p (entity)
  (and entity (= (type entity) 'ENAME)
       (= "INSERT" (cdr (assoc 0 (entget entity))))))

(defun jlb:chain (pick / entity owner path result e)
  ;; NENTSELP donne les contenants du plus profond au plus exterieur.
  ;; On affiche le chemin inverse : bloc principal, puis sous-blocs.
  (if pick
    (progn
      (setq entity (car pick) path (reverse (nth 3 pick)))
      (if (= "ATTRIB" (cdr (assoc 0 (entget entity))))
        (setq owner (cdr (assoc 330 (entget entity)))))
      (foreach e (append path (if owner (list owner)) (list entity))
        (if (and (jlb:insert-p e) (not (member e result)))
          (setq result (append result (list e)))))))
  result)

(defun jlb:has-nested (entity / child found)
  ;; Lire la definition active, y compris celle d'une reference dynamique.
  (setq child (tblobjname "BLOCK" (cdr (assoc 2 (entget entity)))))
  (while (and (not found) (setq child (entnext child))
              (/= "ENDBLK" (cdr (assoc 0 (entget child)))))
    (if (jlb:insert-p child) (setq found T)))
  found)

(defun jlb:pickfirst-chain (selection / entity record descriptor point hit chain)
  (if (and selection (= (sslength selection) 1))
    (progn
      (setq entity (ssname selection 0)
            record (car (ssnamex selection 0))
            descriptor (nth 3 record))
      ;; Une selection par clic conserve parfois le point exact ; une fenetre non.
      (if (and (= 1 (car record)) (listp descriptor)
               (listp (setq point (cadr descriptor)))
               (= 3 (length point)) (numberp (car point)))
        (progn
          (setq hit (vl-catch-all-apply 'nentselp (list "" (trans point 0 1))))
          (if (not (vl-catch-all-error-p hit))
            (progn (setq chain (jlb:chain hit))
              (if (/= entity (car chain)) (setq chain nil))))))
      (if (and (not chain) (not (jlb:has-nested entity)))
        (setq chain (list entity)))
      (if (not chain)
        (princ "\nCliquez dans le bloc sur la piece precise a nommer."))))
  chain)

(defun jlb:rows (chain / result index e)
  (setq index 0)
  (foreach e chain
    (setq result
      (append result
        (list (strcat (itoa (1+ index)) ". "
          (if (= index 0) "Bloc principal : "
            (strcat "Sous-bloc niveau " (itoa index) " : "))
          (jlb:block-name e)))))
    (setq index (1+ index)))
  result)

(defun jlb:dialog-file (/ path file)
  (setq path (vl-filename-mktemp "JHR_Label_Bloc_" nil ".dcl")
        file (open path "w"))
  (write-line
    "jlb_choice : dialog { label = \"Nom du bloc pour le label\"; : text { label = \"Choisissez le bloc principal ou la piece imbriquee cliquee.\"; } : list_box { key = \"names\"; width = 72; height = 12; multiple_select = false; allow_accept = true; } ok_cancel; }"
    file)
  (close file)
  path)

(defun jlb:dialog-run (id rows / picked status)
  (if (new_dialog "jlb_choice" id)
    (progn
      (start_list "names") (mapcar 'add_list rows) (end_list)
      ;; Proposer par defaut le bloc le plus proche de la geometrie cliquee.
      (setq picked (1- (length rows)))
      (set_tile "names" (itoa picked))
      (action_tile "names" "(setq picked (atoi $value)) (if (= $reason 4) (done_dialog 1))")
      (action_tile "accept" "(done_dialog 1)")
      (action_tile "cancel" "(done_dialog 0)")
      (setq status (start_dialog))
      (if (= status 1) picked))
    'jlb:unavailable))

(defun jlb:choose (chain / rows path id result number row)
  (if (= 1 (length chain))
    (car chain)
    (progn
      (setq rows (jlb:rows chain) path (jlb:dialog-file)
            id (load_dialog path))
      (setq result (if (and id (> id 0))
        (vl-catch-all-apply 'jlb:dialog-run (list id rows))
        'jlb:unavailable))
      ;; Une erreur entre new_dialog et start_dialog ne doit pas laisser le parent bloque.
      (if (vl-catch-all-error-p result) (term_dialog))
      (if (and id (> id 0)) (unload_dialog id))
      (vl-file-delete path)
      ;; Repli sans dialogue : la commande reste utilisable dans la console.
      (if (or (eq result 'jlb:unavailable) (vl-catch-all-error-p result))
        (progn
          (foreach row rows (princ (strcat "\n" row)))
          (setq number 0)
          (while (or (< number 1) (> number (length chain)))
            (initget 6)
            (setq number (getint (strcat "\nNumero du bloc <"
              (itoa (length chain)) "> : ")))
            (if (not number) (setq number (length chain))))
          (setq result (1- number))))
      (if (numberp result) (nth result chain)))))

(defun jlb:select-block (/ selection chain pick)
  (setq selection (ssget "_I" '((0 . "INSERT")))
        chain (jlb:pickfirst-chain selection))
  (sssetfirst nil nil)
  (while (and (not chain)
              (setq pick (nentselp "\nCliquez le bloc ou une piece dans le bloc <annuler> : ")))
    (setq chain (jlb:chain pick))
    (if (not chain) (princ "\nCet objet n'appartient pas a un bloc.")))
  (if chain (jlb:choose chain)))

(defun jlb:place (label style testpoints / before entity object)
  ;; Deux points : pointe du repere et position du texte.
  ;; L'option est propre a la commande ; la definition du style n'est pas modifiee.
  (setq before (entlast))
  (command "_.MLEADER" "_Options" "_Maxpoints" 2 "_Exit")
  (if (= 0 (vla-get-DrawMLeaderOrderType style))
    (if testpoints
      (command "_non" (cadr testpoints) (jlb:literal label) "_non" (car testpoints))
      (command pause (jlb:literal label) pause))
    (if testpoints
      (command "_non" (car testpoints) "_non" (cadr testpoints) (jlb:literal label))
      (command pause pause (jlb:literal label))))
  (setq entity (entlast))
  (if (and entity (/= entity before)
           (= "MULTILEADER" (cdr (assoc 0 (entget entity)))))
    (progn
      (setq object (vlax-ename->vla-object entity))
      (vla-put-TextString object (jlb:literal label))
      (vla-put-Color object 256)
      (vla-put-Lineweight object -1)
      (vla-Update object)
      entity)))

(defun c:LBLOC (/ *error* entity label doc style echo undo repere)
  (defun *error* (message)
    (if echo (setvar "CMDECHO" echo))
    (if undo (vl-catch-all-apply 'vla-EndUndoMark (list doc)))
    (if (and message
             (not (wcmatch (strcase message) "*CANCEL*,*QUIT*,*BREAK*,*ANNUL*")))
      (princ (strcat "\nLBLOC : " message)))
    (princ))
  (if (setq entity (jlb:select-block))
    (progn
      (setq label (jlb:block-name entity)
            doc (vla-get-ActiveDocument (vlax-get-acad-object))
            style (vla-Item (vla-Item (vla-get-Dictionaries doc) "ACAD_MLEADERSTYLE")
                            (getvar "CMLEADERSTYLE")))
      (if (/= 2 (vla-get-ContentType style))
        (princ "\nChoisissez un style de ligne de repere avec contenu Texte multiligne, puis relancez LBLOC.")
        (progn
          (sssetfirst nil nil)
          (setq echo (getvar "CMDECHO"))
          (vla-StartUndoMark doc)
          (setq undo T)
          ;; Conserve les invites normales et l'apercu interactif de MLEADER.
          (setvar "CMDECHO" 1)
          (princ (strcat "\nNom du bloc : " label "\nPlacez votre ligne de repere."))
          (setq repere (jlb:place label style nil))
          (setvar "CMDECHO" echo)
          (vla-EndUndoMark doc)
          (setq undo nil)
          (if repere (princ (strcat "\nLabel cree : " label)))))))
  (princ))

(defun c:LABELBLOC () (c:LBLOC))
(princ "\nJHR_Label_Bloc charge. Commande : LBLOC (ou LABELBLOC).")
(princ)
