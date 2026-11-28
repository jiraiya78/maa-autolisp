;;; =========================================================================
;;; File:        UCSWorldPlan.lsp
;;; Command:     ucss, usave, ures
;;; Description: Sets UCS to World with plan view, saves UCS named after the
;;;              drawing, and restores a previously saved UCS.
;;; Author:      MOHD AZRI
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

(defun C:ucss (/)
  (vl-load-com)
  ;; Set UCS to World and adjust the plan view
  (command "_.UCS" "_W")
  (command "_.PLAN" "_Current")
  (princ "\nUCS set to World and plan adjusted.")
  (princ)
)

(defun C:usave (/ dwgName)
  (vl-load-com)
  ;; Get the current drawing filename (without path and extension)
  (setq dwgName (vl-filename-base (getvar "DWGNAME")))
  
  ;; Delete the UCS with the same name if it exists
  (if (tblsearch "UCS" dwgName)
    (command "_.UCS" "_NA" "_D" dwgName)
  )
  
  ;; Save the current UCS with the drawing filename as the name
  (command "_.UCS" "_NA" "_S" dwgName)
  (princ (strcat "\nUCS '" dwgName "' has been saved (overwritten if it already existed)."))
  (princ)
)

(defun C:ures (/ dwgName)
  (vl-load-com)
  ;; Get the current drawing filename (without path and extension)
  (setq dwgName (vl-filename-base (getvar "DWGNAME")))
  ;; Restore the UCS with the drawing filename as the name
  (command "_.UCS" "_NA" "_R" dwgName)
  (command "_.PLAN" "_Current")
  (princ (strcat "\nUCS '" dwgName "' has been restored and plan adjusted."))
  (princ)
)