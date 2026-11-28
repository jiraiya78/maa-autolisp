;;; =========================================================================
;;; File:        bringto.LSP
;;; Command:     BF, BB
;;; Description: Bring selected objects to front (BF) or send them
;;;              to back (BB) using DRAWORDER.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

;Bring-to-front "One method"
(defun c:bf( / ss)
(princ "\nSelect object to bring to front: ")
(setq ss (ssget))
(command "._draworder" ss "" "f")
(princ))


;Bring-to-Back "One method"
(defun c:bB( / ss)
(princ "\nSelect object to bring to BACK: ")
(setq ss (ssget))
(command "._draworder" ss "" "B")
(princ))