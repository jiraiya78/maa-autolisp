;;; =========================================================================
;;; File:        Rectangle with Wipeout.lsp
;;; Command:     rew
;;; Description: Draws a rectangle, creates a wipeout from it, and sends the
;;;              wipeout to the back of the draw order.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================
(defun c:rew (/ e r e2 r2)
 (setq e (entlast))
 (command "_.rectang" "\\" "\\")
 (if (/= e (setq r (entlast)))
		;(setq e2 (entlast))
	 (command "_.wipeout" "p" r "")
 )
(if (/= e2 (setq r2 (entlast)))
		(command "._draworder" r2 "" "b")
 )
	
 (princ)
)