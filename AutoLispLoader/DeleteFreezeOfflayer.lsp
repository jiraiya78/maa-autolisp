;;; =========================================================================
;;; File:        DeleteFreezeOfflayer.lsp
;;; Command:     frzlaydel
;;; Description: Deletes objects on frozen or off layers (excluding 0, Defpoints, and
;;;              xref layers), then purges the drawing.
;;; Author:      RJP
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

(defun c:frzlaydel (/ d er fl n n2)
  ;; RJP » 2020-08-05
  (mapcar 'set '(er n n2) '(0 0 0))
  ;; Get frozen and off layers
  (vlax-for lay	(vla-get-layers (setq d (vla-get-activedocument (vlax-get-acad-object))))
    (and (not (wcmatch (strcase (vla-get-name lay)) "*|*,0,DEFPOINTS"))
	 (or (= -1 (vlax-get lay 'freeze)) (= 0 (vlax-get lay 'layeron)))
	 (setq fl (cons (vla-get-name lay) fl))
	 (vlax-put lay 'lock 0)
    )
  )
  (if fl
    (progn (vlax-for b1	(vla-get-blocks d)
	     ;; If it's not an xref
	     (if (= 0 (vlax-get b1 'isxref))
	       (vlax-for b2 b1
		 (if (vl-position (vla-get-layer b2) fl)
		   (if (vl-catch-all-error-p (vl-catch-all-apply 'vla-delete (list b2)))
		     (setq er (1+ er))
		     (setq n (1+ n))
		   )
		   (setq n2 (1+ n2))
		 )
	       )
	     )
	   )
	   (repeat 3 (vla-purgeall d))
	   (princ (strcat (itoa er)
			  " errors deleting objects...\n"
			  (itoa n)
			  " objects were deleted, "
			  (itoa n2)
			  " objects were ignored."
		  )
	   )
    )
    (princ (strcat "\nNo eligible layers found."))
  )
  (princ)
)
