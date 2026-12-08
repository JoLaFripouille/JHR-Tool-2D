;;; Preview only: 45-degree strokes clipped to the supplied stringer loops.
;;; spacing is the perpendicular pitch in drawing millimetres (normally 6).
;;; No host access and no drawing edits, including when loading this file.
(defun e2dha:segments (polygons spacing / result loop values step low high level
    previous point av bv ratio x hits index pair first second)
  (setq result nil)
  (if (and (numberp spacing) (> spacing 0.0))
    (progn
      (setq step (* spacing (sqrt 2.0)))
      (foreach loop polygons
        (if (>= (length loop) 3)
          (progn
            (setq values (mapcar '(lambda (p) (- (cadr p) (car p))) loop)
              low (apply 'min values) high (apply 'max values))
            ;; Bound malformed/tiny pitch inputs; never start an enormous loop.
            (if (<= (/ (- high low) step) 4096.0)
              (progn
                (setq level (* (fix (/ low step)) step))
                (if (< level low) (setq level (+ level step)))
                (while (<= level high)
                  (setq hits nil index 0 previous (car (reverse loop)))
                  (foreach point loop
                    (setq av (- (cadr previous) (car previous))
                      bv (- (cadr point) (car point)))
                    ;; Half-open edge crossing: lower included, upper excluded.
                    (if (or (and (<= av level) (< level bv))
                            (and (<= bv level) (< level av)))
                      (progn
                        (setq ratio (/ (- level av) (- bv av))
                          x (+ (car previous) (* ratio (- (car point) (car previous)))))
                        (setq hits (append hits (list (list x index))))))
                    (setq previous point index (1+ index)))
                  ;; Tie-break by edge index to retain tangent multiplicity:
                  ;; vl-sort must not discard equal-x crossings as duplicates.
                  (setq hits (vl-sort hits '(lambda (a b)
                    (if (= (car a) (car b)) (< (cadr a) (cadr b)) (< (car a) (car b))))))
                  (while (>= (length hits) 2)
                    (setq first (car (car hits)) second (car (cadr hits))
                      hits (cdr (cdr hits)))
                    (if (> (- second first) 0.0000001)
                      (setq result (cons (list first (+ first level)
                        second (+ second level) 9) result))))
                  (setq level (+ level step))))))))))
  (reverse result))
