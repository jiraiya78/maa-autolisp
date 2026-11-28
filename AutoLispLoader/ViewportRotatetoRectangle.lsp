;;; =========================================================================
;;; File:        ViewportRotatetoRectangle.lsp
;;; Command:     VPROT
;;; Description: Rotates and frames an active layout viewport to align with a
;;;              picked boundary rectangle's orientation.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

(defun c:VPROT ( / *error* oldcmd olducsfollow ent p_origin p_xaxis ang pts ucs_pts x_coords y_coords ucs_p1 ucs_p2 )

  ;; Error handler to safely restore settings
  (defun *error* (msg)
    (if oldcmd (setvar "CMDECHO" oldcmd))
    (if olducsfollow (setvar "UCSFOLLOW" olducsfollow))
    (if (not (member msg '("Function cancelled" "quit / exit abort")))
      (princ (strcat "\nError: " msg))
    )
    (vla-endundomark (vla-get-activedocument (vlax-get-acad-object)))
    (princ)
  )

  ;; Start Undo block and save system variables
  (vla-startundomark (vla-get-activedocument (vlax-get-acad-object)))
  (setq oldcmd (getvar "CMDECHO"))
  (setvar "CMDECHO" 0)

  ;; 1. Verify environment: Must be run inside an active viewport
  (if (= (getvar "TILEMODE") 1)
    (progn
      (alert "This command must be run inside a Layout Viewport (Paper Space).")
      (exit)
    )
  )
  (if (= (getvar "CVPORT") 1)
    (progn
      (alert "Please double-click inside a layout viewport to activate it before running this command.")
      (exit)
    )
  )

  ;; 2. Select the rectangle
  (princ "\nSelect the boundary rectangle: ")
  (while (not ent)
    (setq ent (car (entsel)))
    (cond
      ((not ent)
       (exit)
      )
      ((not (= (cdr (assoc 0 (entget ent))) "LWPOLYLINE"))
       (princ "\nSelected object is not a polyline. Please select a rectangle: ")
       (setq ent nil)
      )
    )
  )

  ;; 3. Prompt user for orientation points
  (setvar "OSMODE" 1) ;; Force Endpoint snap
  
  (setq p_origin (getpoint "\nClick the bottom-left corner of the rectangle (UCS Origin): "))
  (if (not p_origin) (exit))
  
  (setq p_xaxis (getpoint p_origin "\nClick the bottom-right corner of the rectangle (X-Axis direction): "))
  (if (not p_xaxis) (exit))
  
  (setvar "OSMODE" 0) ;; Turn off osnap

  ;; Calculate the precise mathematical angle between the two selected points
  (setq ang (angle p_origin p_xaxis))

  ;; Temporary disable UCSFOLLOW to prevent automatic zooming out
  (setq olducsfollow (getvar "UCSFOLLOW"))
  (setvar "UCSFOLLOW" 0)

  ;; 4. Establish the new UCS safely
  (command "_.ucs" "_world")
  (command "_.ucs" "_new" p_origin)
  (command "_.ucs" "_z" (/ (* ang 180.0) pi)) ;; Converts LISP radians to AutoCAD degrees

  ;; 5. Rotate the viewport view to match the new UCS (Plan view)
  (command "_.plan" "_current")

  ;; 6. Extract the actual physical vertices of the polyline
  (setq pts (mapcar 'cdr (vl-remove-if-not '(lambda (x) (= (car x) 10)) (entget ent))))

  ;; 7. FIX: Double-translate the points. 
  ;; Convert from Entity OCS to World (0), and then immediately from World to the Active Custom UCS (1).
  (setq ucs_pts 
    (mapcar 
      '(lambda (p) 
         (trans (trans (list (car p) (cadr p) 0.0) ent 0) 0 1)
      ) 
      pts
    )
  )

  ;; 8. Find the true tight limits relative to the new visual layout screen orientation
  (setq x_coords (mapcar 'car ucs_pts)
        y_coords (mapcar 'cadr ucs_pts)
  )
  (setq ucs_p1 (list (apply 'min x_coords) (apply 'min y_coords) 0.0)
        ucs_p2 (list (apply 'max x_coords) (apply 'max y_coords) 0.0)
  )

  ;; 9. Zoom Window tightly using the correctly translated current space coordinates
  (command "_.zoom" "_window" ucs_p1 ucs_p2)

  ;; Restore system variables
  (setvar "UCSFOLLOW" olducsfollow)
  (setvar "CMDECHO" oldcmd)
  (vla-endundomark (vla-get-activedocument (vlax-get-acad-object)))
  (princ "\nViewport aligned and tightly framed successfully.")
  (princ)
)