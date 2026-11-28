;;; =========================================================================
;;; File:        Nuclear Explode.lsp
;;; Command:     NuclearTotal
;;; Description: Fully explodes/binds content, forces Layer 0 and ByLayer properties,
;;;              flattens Z, then purges and audits the drawing.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================
(defun c:NuclearTotal ( / doc layouts col ss flatten-z)
  (vl-load-com)
  (setq doc (vla-get-activedocument (vlax-get-acad-object)))
  (setq layouts (vla-get-layouts doc))
  
  (setq col (getstring "\nEnter target color number [Default 7]: "))
  (if (= col "") (setq col "7"))

  (princ "\nInitializing total drawing neutralization...")

  ;; 1. Prepare Layers: Turn ON, Thaw, and Unlock everything
  (command "-layer" "on" "*" "unlock" "*" "thaw" "*" "")

  ;; 2. Bind all Xrefs (Insert style)
  (command "-xref" "bind" "*")

  ;; 3. Combined Explosion and Property Strip
  ;; We iterate through every "Block" (which includes Layouts and Model Space)
  (vlax-for lay (vla-get-blocks doc)
    (setq explode t)
    (while explode
      (setq explode nil)
      (vlax-for obj lay
        (if (vlax-write-enabled-p obj)
          (progn
            ;; Force properties to Layer 0 and Bylayer immediately
            (vl-catch-all-apply 'vla-put-layer (list obj "0"))
            (vl-catch-all-apply 'vla-put-color (list obj 256)) ; 256 = Bylayer
            (vl-catch-all-apply 'vla-put-linetype (list obj "Bylayer"))
            (vl-catch-all-apply 'vla-put-lineweight (list obj -1)) ; -1 = Bylayer
            
            ;; Explode if it's a block
            (if (= "AcDbBlockReference" (vla-get-objectname obj))
              (if (not (vl-catch-all-error-p (vl-catch-all-apply 'vla-explode (list obj))))
                (progn
                  (vla-delete obj)
                  (setq explode t)
                )
              )
            )
          )
        )
      )
    )
  )

  ;; 4. Flatten Z-coordinates
  ;; Note: This still uses the command line 'move' trick which requires space switching.
  ;; We loop through spaces to ensure flattening happens everywhere.
  (princ "\nFlattening all spaces...")
  (setq curTab (getvar "CTAB"))
  (foreach tab (layoutlist)
    (setvar "CTAB" tab)
    (if (setq ss (ssget "_X" (list (cons 410 tab))))
      (progn
        (command "_.move" ss "" "0,0,0" "0,0,1e99")
        (command "_.move" ss "" "0,0,0" "0,0,-1e99")
      )
    )
  )
  ;; Flatten Model Space
  (setvar "CTAB" "Model")
  (if (setq ss (ssget "_X" '((410 . "Model"))))
    (progn
      (command "_.move" ss "" "0,0,0" "0,0,1e99")
      (command "_.move" ss "" "0,0,0" "0,0,-1e99")
    )
  )
  (setvar "CTAB" curTab)

  ;; 5. Final Layer Color & Cleanup
  (command "-layer" "color" col "0" "")
  (repeat 3 (command "_.purge" "all" "*" "no"))
  (command "_.audit" "y")

  (princ (strcat "\nAll objects in all spaces moved to Layer 0, color " col ", and flattened."))
  (princ)
)