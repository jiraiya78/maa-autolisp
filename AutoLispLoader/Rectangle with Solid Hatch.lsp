;;; =========================================================================
;;; File:        Rectangle with Solid Hatch.lsp
;;; Command:     res
;;; Description: Draws a rectangle and fills it with a 50% transparent solid hatch.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================
(defun c:res (/ e r)
 (setq e (entlast))
 (command "_.rectang" "\\" "\\")
 (if (/= e (setq r (entlast)))
   (command "_.-hatch" "S" r "" "P" "SOLID" "TRANSPARENCY" 50 "")
 )
 (princ)
)