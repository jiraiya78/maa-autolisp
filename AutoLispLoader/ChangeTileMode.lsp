;;; =========================================================================
;;; File:        ChangeTileMode.lsp
;;; Command:     CS
;;; Description: Toggles between model space and the current layout
;;;              paper space by switching TILEMODE.
;;; Author:      M. Azri Afifi
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

(defun c:CS ()
  (cond (
	(and (=
	     (getvar "TILEMODE") 0)
             (= (getvar "CVPORT") 1))
           	 ;; If layout tab and paper space
           	(command "_tilemode" "1")
	 	(prompt "--> Changed to Model View <--")
	 (princ)
       	)
      	(T ;; model space so do this
		(command "_tilemode" "0")
	 	(prompt "--> Changed to Layout View <--")
	 (princ)
       	)
	) ; end cond
)
