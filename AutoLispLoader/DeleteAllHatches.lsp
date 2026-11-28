;;; =========================================================================
;;; File:        DeleteAllHatches.lsp
;;; Command:     DelAllHatches
;;; Description: Deletes all hatch objects in the drawing, including hatches inside
;;;              blocks and nested blocks (skips Xrefs).
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

(defun c:DelAllHatches ( / d )
  (vl-load-com)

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
          (vla-delete o) ;; Delete the hatch
        )
      )
    )
  )

  ;; Regenerate the drawing to reflect changes
  (vla-regen d acAllViewports)

  (princ "\nAll hatches deleted, including those inside blocks and nested blocks.")
  (princ)
)
