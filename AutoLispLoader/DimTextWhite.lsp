;;; =========================================================================
;;; File:        DimTextWhite.lsp
;;; Command:     DIMTXT7
;;; Description: Sets dimension text color to 7 (white/black) on all dimstyles and all
;;;              dimension entities in the drawing.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

(vl-load-com)

(defun c:DIMTXT7 ( / doc blks styles style blk ent count )
  (setq doc (vla-get-activedocument (vlax-get-acad-object)))
  (setq blks (vla-get-blocks doc))
  (setq styles (vla-get-dimstyles doc))
  (setq count 0)
  
  (vla-startundomark doc)
  
  ;; Step 1: Update all Dimension Styles in the drawing so DIMCLRT = 7 (White/Black)
  (vlax-for style styles
    (vl-catch-all-apply 'vla-put-TextColor (list style 7))
  )
  
  ;; Step 2: Traverse all Block Definitions (includes Model Space, Paper Space, & Nested Blocks)
  (vlax-for blk blks
    ;; Ignore external references
    (if (= (vlax-get-property blk 'IsXRef) :vlax-false)
      (vlax-for ent blk
        ;; Check if entity is a dimension
        (if (wcmatch (vla-get-ObjectName ent) "*Dimension")
          (progn
            ;; Reset top-level entity color override to ByBlock/ByLayer if it was overriding the text
            (if (vlax-property-available-p ent 'Color)
              (vl-catch-all-apply 'vla-put-Color (list ent 256)) ; 256 = ByLayer
            )
            
            ;; Force Dimension Text Color property to 7
            (if (vlax-property-available-p ent 'TextColor)
              (vl-catch-all-apply 'vla-put-TextColor (list ent 7))
            )
            
            (setq count (1+ count))
          )
        )
      )
    )
  )
  
  ;; Step 3: Force update of drawing graphics
  (vla-regen doc acAllViewports)
  (vla-endundomark doc)
  
  (princ (strcat "\nDone: Successfully updated text color to 7 for " (itoa count) " dimension(s) and DimStyles."))
  (princ)
)

(princ "\nType DIMTXT7 to run the command.")
(princ)
