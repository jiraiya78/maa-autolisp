;;; =========================================================================
;;; File:        ezXclip.lsp
;;; Command:     xc
;;; Description: Quick XCLIP helper: select a block or xref and a polyline boundary to
;;;              clip the reference.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

(defun c:xc (/ ss)

	(setq ss (entsel "\nSelect Block or Xref: "))
	(if ss
    (progn
			(setq bnd (entsel "\nSelect Polyline for boundary: "))

			(if bnd
        (progn
					(command "xclip" ss "" "N" "S" bnd "" "")
 				)
        (princ "\nNo polyline selected.")
      )
    )
    (princ "\nNo object selected.")
		)
)
