;;; =========================================================================
;;; File:        QuickArrayPath.lsp
;;; Command:     ARR
;;; Description: Creates a path array from pre-selected objects along a picked
;;;              path using a user-specified distance between items.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================
(defun c:ARR (/ ss)
(setq ss (ssget "_I"))
(if ss
	(command "arraypath" (entsel "Select a path for the array") "" "" "" "F" (getdist "\Enter distance between items: ") "" "")
	(alert "Select block/element first.")
)
)