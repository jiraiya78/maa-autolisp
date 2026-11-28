;;; =========================================================================
;;; File:        Rectangle with Revision Cloud.LSP
;;; Command:     rev
;;; Description: Draws a rectangle and converts it into a revision cloud.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================
(defun c:rev (/ e r)
 (setq e (entlast))
 (command "_.rectang" "\\" "\\")
 (if (/= e (setq r (entlast)))
   (command "_.revcloud" "o" r "n")
 )
 (princ)
)