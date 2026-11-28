;;; =========================================================================
;;; File:        Circular Wipeout.lsp
;;; Command:     CW
;;; Description: Converts a selected circle into a 64-sided wipeout
;;;              and sends it to the back of the draw order.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

(defun c:CW (/ ent en data center radius layers pnts i ang pt wipeout)
  (vl-load-com)
  (setvar "CMDECHO" 0)
  
  ;; 1. Prompt user to select a circle
  (setq ent (entsel "\nSelect a circle to convert to a wipeout: "))
  
  (if ent
    (progn
      (setq en (car ent)
            data (entget en))
      
      ;; Verify if the selected object is actually a circle
      (if (= (cdr (assoc 0 data)) "CIRCLE")
        (progn
          ;; 2. Get the circle's properties
          (setq center (cdr (assoc 10 data))
                radius (cdr (assoc 40 data))
                layers (cdr (assoc 8 data)))
          
          ;; 3. Generate points for a 64-sided polygon to mimic a circle
          (setq pnts '()
                i 0)
          (repeat 64
            (setq ang (* i (/ (* 2.0 pi) 64.0))
                  pt (polar center ang radius)
                  pnts (cons pt pnts)
                  i (1+ i))
          )
          
          ;; 4. Run the WIPEOUT command using the generated points
          (command "._wipeout")
          (foreach pt pnts
            (command pt)
          )
          (command "") ; Close the wipeout polyline boundary
          
          ;; 5. Optional: Delete the original circle?
          ;; Uncomment the line below if you want the original circle to disappear.
          ;; (entdel en)
          
          ;; 6. Send the wipeout to the back so text/lines stay on top
          (setq wipeout (entlast))
          (command "._draworder" wipeout "" "_B")
          
          (princ "\nCircle wipeout created successfully!")
        )
        (princ "\nError: Object selected is not a circle.")
      )
    )
    (princ "\nNo object selected.")
  )
  
  (setvar "CMDECHO" 1)
  (princ)
)