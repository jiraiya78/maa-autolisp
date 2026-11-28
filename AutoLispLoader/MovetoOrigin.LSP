;;; =========================================================================
;;; File:        MovetoOrigin.LSP
;;; Command:     ori
;;; Description: Moves selected objects from a picked base point to the origin (0,0,0).
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================
(defun c:ori ()
	(setq ss (ssget "_I"))
	(command "move" (getpoint "\nSelect a point: ") "0,0,0")
	)