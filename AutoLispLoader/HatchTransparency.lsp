;;; =========================================================================
;;; File:        HatchTransparency.lsp
;;; Command:     HatchTrans
;;; Description: Sets transparency (0-90) on all hatch objects in the drawing, including
;;;              hatches inside blocks and nested blocks.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

(defun c:HatchTrans ( / d tval )
  (vl-load-com)


  ;; Prompt user for transparency value (0 = opaque, 90 = very transparent)
  (setq tval (getint "\nEnter hatch transparency (0-90): "))
  
  
  ;; Get the active document
  (setq d (vla-get-activedocument (vlax-get-acad-object)))

  ;; Iterate through all blocks in the drawing
  (vlax-for b (vla-get-blocks d)
    ;; Skip external references (XREFs)
    (if (= :vlax-false (vla-get-isxref b))
      (vlax-for o b
        ;; Check if the object is a hatch and is write-enabled
        (if (and (= "AcDbHatch" (vla-get-objectname o))
                 (vlax-write-enabled-p o))
         ; (vla-delete o) ;; Delete the hatch
		  (vla-put-entitytransparency o tval);; Here Transparency is 60%
        )
      )
    )
  )

  ;; Regenerate the drawing to reflect changes
  (vla-regen d acAllViewports)

  (princ (strcat "\nAll hatches transparency have been changed to " (itoa tval) ", including those inside blocks and nested blocks."))
  (princ)
)
