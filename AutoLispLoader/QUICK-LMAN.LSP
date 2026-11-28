;;; =========================================================================
;;; File:        QUICK-LMAN.LSP
;;; Command:     LMS, LMR
;;; Description: Saves (LMS) or restores (LMR) a temporary layer state named $TEMP.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================
(DEFUN C:LMS () 
  (IF (layerstate-has "$TEMP") (layerstate-delete "$TEMP"))
  (COMMAND "-LAYER" "A" "S" "$TEMP" "" "" "") 
  (graphscr)
  (princ)
)    ;; ACAD2008

(DEFUN C:LMR () 
  (IF (layerstate-has "$TEMP") 
    (COMMAND "-LAYER" "A" "R" "$TEMP" "" "") (princ "Not found!!! ")
  ) (princ)
)    ;; ACAD2008