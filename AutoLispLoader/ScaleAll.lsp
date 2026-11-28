;;; =========================================================================
;;; File:        ScaleAll.lsp
;;; Command:     ScaleAllAndLTS
;;; Description: Globally scales all drawing geometry from a base point and updates
;;;              object linetype scales accordingly.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================
(defun c:ScaleAllAndLTS ( / acDoc layers layerList ss scalePoint scaleFactor i ent entData oldLTS newLTS )
  (vl-load-com)
  (graphscr)
  
  (setq acDoc (vla-get-ActiveDocument (vlax-get-acad-object)))
  (setq layers (vla-get-Layers acDoc))
  (setq layerList nil)
  
  ;; 1. Get scale parameters first
  (setq scalePoint (getpoint "\nSpecify base point for global scaling: "))
  (if scalePoint
    (setq scaleFactor (getreal "\nSpecify scale factor: "))
  )
  
  (if (and scalePoint scaleFactor (/= scaleFactor 0.0))
    (progn
      ;; Start Undo Group
      (vla-StartUndoMark acDoc)
      
      ;; 2. Record and unlock layers
      (vlax-for ly layers
        ;; Store the layer name and its lock status (T if locked, nil if unlocked)
        (setq layerList (cons (cons (vla-get-Name ly) (vla-get-Lock ly)) layerList))
        ;; Unlock it
        (vla-put-Lock ly :vlax-false)
      )
      
      ;; 3. Select EVERY object in the drawing (including locked/invisible layers)
      (setq ss (ssget "_X" '((0 . "~VIEWPORT")))) ; Excludes paper space viewports to avoid breaking layouts
      
      (if ss
        (progn
          ;; 4. Scale all geometry
          (command "_.scale" ss "" scalePoint scaleFactor)
          
          ;; 5. Update individual Linetype Scales
          (setq i 0)
          (while (< i (sslength ss))
            (setq ent (ssname ss i))
            (setq entData (entget ent))
            
            ;; Calculate new LTS
            (if (setq oldLTS (cdr (assoc 48 entData)))
              (setq newLTS (* oldLTS scaleFactor))
              (setq newLTS scaleFactor)
            )
            
            ;; Apply DXF 48 modifier
            (if (assoc 48 entData)
              (setq entData (subst (cons 48 newLTS) (assoc 48 entData) entData))
              (setq entData (append entData (list (cons 48 newLTS))))
            )
            
            (entmod entData)
            (entupd ent)
            (setq i (1+ i))
          )
          (prompt (strcat "\nScaled " (itoa (sslength ss)) " objects globally."))
        )
        (prompt "\nDrawing is empty.")
      )
      
      ;; 6. Restore original layer states
      (foreach lyState layerList
        (setq ly (vla-Item layers (car lyState)))
        (vla-put-Lock ly (cdr lyState))
      )
      
      ;; End Undo Group
      (vla-EndUndoMark acDoc)
    )
    (prompt "\nInvalid inputs. Action cancelled.")
  )
  (princ)
)

(prompt "\nType 'ScaleAllAndLTS' to run.")
(princ)