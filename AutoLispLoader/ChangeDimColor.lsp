;;; =========================================================================
;;; File:        ChangeDimColor.lsp
;;; Command:     CHDIMCOL
;;; Description: Changes dimension text color inside blocks and nested
;;;              blocks for all blocks or a selected block definition.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

(vl-load-com)

(defun c:CHDIMCOL ( / doc blks mode col count sel entObj blkName processed-blocks process-block-def )
  (setq doc (vla-get-activedocument (vlax-get-acad-object)))
  (setq blks (vla-get-blocks doc))
  
  ;; Start Undo Group
  (vla-StartUndoMark doc)
  
  ;; Prompt 1: Choose scope (All vs Select)
  (initget "All Select")
  (setq mode (getkword "\nChoose scope [All blocks/Select block] <All>: "))
  (if (null mode) (setq mode "All"))
  
  ;; Prompt 2: Choose ACI color code (1-255, default = 7)
  (initget 6) ; Prevents 0 and negative numbers
  (setq col (getint "\nEnter dimension text color code (1-255) <7>: "))
  (if (null col)
    (setq col 7)
  )
  
  (setq count 0)
  
  ;; Helper Function: Recursively process a block definition and any sub-blocks inside it
  (defun process-block-def (blk-def / subEnt subBlkName subDef)
    (if (and blk-def (not (member (vla-get-Name blk-def) processed-blocks)))
      (progn
        ;; Track processed block definitions to avoid redundant/infinite loops
        (setq processed-blocks (cons (vla-get-Name blk-def) processed-blocks))
        
        ;; Iterate through all entities in the block definition
        (vlax-for subEnt blk-def
          ;; Update dimension text color if property exists
          (if (vlax-property-available-p subEnt 'TextColor)
            (progn
              (vlax-put-property subEnt 'TextColor col)
              (setq count (1+ count))
            )
          )
          
          ;; If a nested block is found inside, recursively process its block definition
          (if (= (vla-get-ObjectName subEnt) "AcDbBlockReference")
            (progn
              (setq subBlkName 
                (if (vlax-property-available-p subEnt 'EffectiveName)
                  (vla-get-EffectiveName subEnt)
                  (vla-get-Name subEnt)
                )
              )
              (if (not (vl-catch-all-error-p 
                         (setq subDef (vl-catch-all-apply 'vla-item (list blks subBlkName)))))
                (process-block-def subDef)
              )
            )
          )
        )
      )
    )
  )

  ;; Mode Execution
  (cond
    ;; Mode A: Process ALL blocks in the drawing
    ((= mode "All")
     (vlax-for blk blks
       ;; Skip Xrefs
       (if (= (vla-get-IsXRef blk) :vlax-false)
         (vlax-for ent blk
           (if (vlax-property-available-p ent 'TextColor)
             (progn
               (vlax-put-property ent 'TextColor col)
               (setq count (1+ count))
             )
           )
         )
       )
     )
    )
    
    ;; Mode B: Process ONLY the SELECTED block (and its nested blocks)
    ((= mode "Select")
     (setq sel (car (entsel "\nSelect a block reference: ")))
     (if sel
       (progn
         (setq entObj (vlax-ename->vla-object sel))
         (if (= (vla-get-ObjectName entObj) "AcDbBlockReference")
           (progn
             (setq blkName 
               (if (vlax-property-available-p entObj 'EffectiveName)
                 (vla-get-EffectiveName entObj)
                 (vla-get-Name entObj)
               )
             )
             (setq processed-blocks nil)
             
             ;; Process the primary block definition + sub-blocks
             (process-block-def (vla-item blks blkName))
             
             ;; If dynamic block instance, also process its unique anonymous definition
             (if (/= (vla-get-Name entObj) blkName)
               (process-block-def (vla-item blks (vla-get-Name entObj)))
             )
           )
           (princ "\nSelected object is not a block reference.")
         )
       )
       (princ "\nNo object selected.")
     )
    )
  )
  
  ;; Regenerate viewports to display changes
  (vla-regen doc acAllViewports)
  
  ;; End Undo Group
  (vla-EndUndoMark doc)
  
  ;; Summary Output
  (if (> count 0)
    (princ (strcat "\nSuccess: Updated " (itoa count) " dimension text color(s) to color " (itoa col) "."))
    (princ "\nNo dimension objects modified.")
  )
  (princ)
)

(princ "\nType CHDIMCOL to execute the command.")
(princ)