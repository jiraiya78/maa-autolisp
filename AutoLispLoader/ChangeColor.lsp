;;; =========================================================================
;;; File:        ChangeColor.lsp
;;; Command:     ChgEntColor
;;; Description: Changes an entity's color by ACI index, temporarily
;;;              unlocking its layer if needed, then regenerating.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

(defun c:ChgEntColor ( / ent entData layerName layEnt layData dxf70 wasLocked newColor coreFunction errorStatus )
  
  ;; Define the core logic inside a local function for error trapping
  (setq coreFunction
    (function
      (lambda ()
        ;; 1. Prompt user to select an entity
        (setq ent (car (entsel "\nSelect entity to change color: ")))
        
        (if ent
          (progn
            ;; 2. Prompt user for the new color index
            (setq newColor (getint "\nEnter new color index (1-255, 0 for ByBlock, 256 for ByLayer): "))
            
            (if (and newColor (>= newColor 0) (<= newColor 256))
              (progn
                ;; Get entity data and layer name
                (setq entData (entget ent))
                (setq layerName (cdr (assoc 8 entData)))
                
                ;; Get the actual layer entity name for database modification
                (setq layEnt (tblobjname "LAYER" layerName))
                
                (if layEnt
                  (progn
                    (setq layData (entget layEnt))
                    (setq dxf70 (cdr (assoc 70 layData)))
                    
                    ;; Check if layer is locked (Bit 4 -> value 4)
                    (setq wasLocked (= (logand dxf70 4) 4))
                    
                    ;; If locked, unlock it temporarily
                    (if wasLocked
                      (entmod (subst (cons 70 (- dxf70 4)) (assoc 70 layData) layData))
                    )
                    
                    ;; Update entity color (DXF group 62)
                    (if (assoc 62 entData)
                      (setq entData (subst (cons 62 newColor) (assoc 62 entData) entData))
                      (setq entData (append entData (list (cons 62 newColor))))
                    )
                    
                    ;; Apply entity modification
                    (entmod entData)
                    (entupd ent)
                    
                    ;; Relock layer if it was originally locked
                    (if wasLocked
                      (progn
                        (setq layData (entget layEnt)) ; refresh layer data
                        (setq dxf70 (cdr (assoc 70 layData)))
                        (entmod (subst (cons 70 (+ dxf70 4)) (assoc 70 layData) layData))
                      )
                    )
                  )
                )
                
                ;; Force drawing update
                (command "_.regen")
                
                (princ (strcat "\nSuccessfully changed entity color to " (itoa newColor) "."))
              )
              (princ "\nError: Invalid color index entered.")
            )
          )
          (princ "\nNo entity selected.")
        )
      )
    )
  )

  ;; Execute the core logic safely with error and exception cleanup protection
  (setq errorStatus (vl-catch-all-apply coreFunction))
  
  ;; If an exception occurred, ensure layer is safely relocked if it was left unlocked
  (if (vl-catch-all-error-p errorStatus)
    (progn
      (if (and layEnt wasLocked)
        (progn
          (setq layData (entget layEnt))
          (setq dxf70 (cdr (assoc 70 layData)))
          ;; Check if it's currently unlocked (bit 4 is missing) and relock it
          (if (= (logand dxf70 4) 0)
            (entmod (subst (cons 70 (+ dxf70 4)) (assoc 70 layData) layData))
          )
        )
      )
      (princ (strcat "\nError encountered: " (vl-catch-all-error-message errorStatus)))
    )
  )
  
  (princ)
)

(princ "\nType **ChgEntColor** to run the command.")
(princ)