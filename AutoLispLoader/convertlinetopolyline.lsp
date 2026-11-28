;;; =========================================================================
;;; File:        convertlinetopolyline.lsp
;;; Command:     cpl
;;; Description: Converts the current pickfirst selection of lines/arcs
;;;              to a polyline via PEDIT Multiple.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

(defun c:cpl ( / b)
  (setq b (last (ssgetfirst)))
  (if b
    (if (zerop (getvar "peditaccept"))
       (vl-cmdf "._pedit" "_M" b "" "_Y" "")
       (vl-cmdf "._pedit" "_M" b "")
    )
  )    
)