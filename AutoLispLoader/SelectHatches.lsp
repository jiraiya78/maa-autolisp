;;; =========================================================================
;;; File:        SelectHatches.lsp
;;; Command:     selhat, seldim
;;; Description: Selects all hatches (selhat) or all dimensions (seldim) in the drawing.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================
(defun c:selhat (/ sset)
(ssget "X" (list (cons 0 "HATCH")))
(setq sset (ssget "P"))
(sssetfirst sset sset)
(princ)
)

(defun c:seldim (/ sset)
(ssget "X" (list (cons 0 "DIMENSION")))
(setq sset (ssget "P"))
(sssetfirst sset sset)
(princ)
)