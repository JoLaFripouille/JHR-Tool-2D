(vl-load-com)

(defun DDC:Offset (objet distance / precedent resultat nouvel)
  ;; Renvoie l'entité créée, ou nil si le décalage échoue.
  (setq precedent (entlast))
  (setq resultat
    (vl-catch-all-apply 'vla-Offset (list objet distance))
  )
  (if (vl-catch-all-error-p resultat)
    nil
    (progn
      (setq nouvel (entlast))
      (if (eq precedent nouvel) nil nouvel)
    )
  )
)

(defun c:DDC ( / distance defaut supprimer selection choix objet decal1 decal2 nb)
  (setq defaut (getvar "USERR1"))
  (initget 6)
  (if (and (numberp defaut) (> defaut 0.0))
    (setq distance
      (getdist
        (strcat
          "\nÉcart TOTAL entre les deux nouveaux contours <"
          (rtos defaut 2 2)
          "> : "
        )
      )
    )
    (setq distance (getdist "\nÉcart TOTAL entre les deux nouveaux contours : "))
  )

  (if (and (null distance) (numberp defaut) (> defaut 0.0))
    (setq distance defaut)
  )

  (if (or (null distance) (<= distance 0.0))
    (prompt "\nCommande annulée : indiquez une distance totale positive.")
    (progn
      (setvar "USERR1" distance)
      (initget "Oui Non")
      (setq supprimer
        (getkword
          "\nSupprimer l'objet d'origine après deux décalages réussis ? [Oui/Non] <Non> : "
        )
      )
      (if (null supprimer) (setq supprimer "Non"))

      (setq selection (ssadd)
            nb 0)
      (prompt
        "\nSélectionnez les objets à décaler. Appuyez sur Entrée pour terminer."
      )
      (while (setq choix (entsel "\nObjet à décaler : "))
        (setq objet
          (vl-catch-all-apply
            'vlax-ename->vla-object
            (list (car choix))
          )
        )
        (if (vl-catch-all-error-p objet)
          (prompt "\nObjet non pris en charge par le décalage.")
          (progn
            (setq decal1 (DDC:Offset objet (/ distance 2.0)))
            (if decal1
              (progn
                (setq decal2 (DDC:Offset objet (- (/ distance 2.0))))
                (if decal2
                  (progn
                    (ssadd decal1 selection)
                    (ssadd decal2 selection)
                    (setq nb (1+ nb))
                    (if (= supprimer "Oui")
                      (entdel (car choix))
                    )
                  )
                  (progn
                    ;; Ne conserve pas un seul des deux contours demandés.
                    (entdel decal1)
                    (prompt
                      "\nSecond décalage impossible ; l'objet d'origine est conservé."
                    )
                  )
                )
              )
              (prompt
                "\nDécalage impossible. Choisissez une ligne, polyligne, arc ou courbe décalable."
              )
            )
          )
        )
      )

      (if (> nb 0)
        (progn
          (sssetfirst nil selection)
          (prompt
            (strcat
              "\nTerminé : "
              (itoa nb)
              " objet(s) traité(s), soit "
              (itoa (* nb 2))
              " contour(s) créé(s) et sélectionné(s)."
            )
          )
        )
        (prompt "\nAucun objet n'a été décalé.")
      )
    )
  )
  (princ)
)