;;; =========================================================================
;;; File:        closewithoutsave.LSP
;;; Command:     QQ
;;; Description: Closes the current drawing without saving changes.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

(defun c:QQ ()
 (command "_.close" "_Y")
  (princ)
)