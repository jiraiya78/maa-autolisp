;;; =========================================================================
;;; File:        SelectSimilarView.lsp
;;; Command:     SSW
;;; Description: Runs SELECTSIMILAR on a selection, then keeps only matches whose
;;;              insertion points fall inside a picked polyline boundary.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

(defun c:SSW (/ filter ss1 ss2 ss3 add i e ent obj BP)
  (vl-load-com)
  (setvar 'cmdecho 0)
  (setq filter (if (eq (getvar 'CVPORT) 1)
                 (list (cons 410 (getvar 'CTAB)))
                 '((410 . "Model")(0 . "INSERT"))
               )
  )
  (princ "\nSelect objects to select similar: ")
  (if (and (setq ss1 (ssget filter)
		 ent (car (entsel "\nSelect Polyline: "))
	   )
      )
    (if (vlax-method-applicable-p (setq obj (vlax-ename->vla-object ent)) 'intersectwith)
        (progn (command "_.selectsimilar" ss1 "")
           (if (setq ss3 (ssget "_I" filter))
               (progn (sssetfirst nil nil)
                    (setq add (ssadd))
                    (repeat (setq i (sslength ss3))
                        (setq BP (cdr (assoc 10 (entget (setq e (ssname ss3 (setq i (1- i))))))))
                      	(if (LM:PointInside-p (trans BP 1 0) obj) (setq add (ssadd e add)))
                    )
                    (sssetfirst nil add)
               )
           )
        )
        (princ "\nInvalid Object selected.")
    )
  )
  (setvar 'cmdecho 1)
  (princ)
)
(defun LM:PointInside-p ( pt obj / lst ray )
   (setq lst
       (vlax-invoke
           (setq ray
               (vla-addray
                   (vla-objectidtoobject (vla-get-document obj) (vla-get-ownerid obj))
                   (vlax-3D-point pt)
                   (vlax-3D-point (mapcar '+ pt '(1.0 0.0 0.0)))
               )
           )
           'intersectwith obj acextendnone
       )
   )
   (vla-delete ray)
   (= 1 (logand 1 (length lst)))
)