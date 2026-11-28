;;; =========================================================================
;;; File:        FlatZ.lsp
;;; Command:     FlatZ
;;; Description: Sets the Z coordinate of insertion/point group-code 10 on all entities
;;;              in the drawing to 0.0.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

(defun c:FlatZ ()
  (vl-load-com)
  (setq ss (ssget "_X"))
  (if ss
    (progn
      (setq i 0)
      (repeat (sslength ss)
        (setq ent (ssname ss i))
        (setq elist (entget ent))
        (setq newlist '())
        (foreach x elist
          (if (and (eq (car x) 10) ; Point
                   (listp (cdr x)))
            (setq x (cons 10 (list (car (cdr x)) (cadr (cdr x)) 0.0)))
          )
          (setq newlist (cons x newlist))
        )
        (entmod (reverse newlist))
        (setq i (1+ i))
      )
      (princ "\nEntities flattened to Z=0.")
    )
    (princ "\nNo entities selected.")
  )
  (princ)
)
