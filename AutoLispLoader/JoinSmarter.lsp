;;; =========================================================================
;;; File:        JoinSmarter.lsp
;;; Command:     JoinFuzz
;;; Description: Flattens selected lines, arcs, and polylines to Z=0, then joins them
;;;              while bridging gaps up to a user-defined fuzz distance.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

(defun c:JoinFuzz ( / ss fuzz i ent edata p1 p2 ctr )
  (vl-load-com)
  (princ "\n--- Join with Error Margin & Flatten (Lines, Arcs & Polylines) ---")
  
  ;; 1. Get user input for the error margin (fuzz distance)
  (initget 6) ; Prevents 0 or negative numbers
  (setq fuzz (getdist "\nEnter maximum gap distance to bridge (error margin): "))
  (if (not fuzz) (setq fuzz 0.001)) ; Default fallback if user presses Enter
  
  ;; 2. Select lines, polylines, and arcs
  (princ "\nSelect lines, arcs, and polylines to join: ")
  (setq ss (ssget '((0 . "LINE,ARC,LWPOLYLINE,POLYLINE"))))
  
  (if ss
    (progn
      ;; ActiveDocument undo grouping so you can undo the whole operation in one shot
      (vla-StartUndoMark (vla-get-ActiveDocument (vlax-get-acad-object)))
      
      (princ "\nFlattening elements to zero plane...")
      (setq i 0)
      (while (< i (sslength ss))
        (setq ent (ssname ss i))
        (setq edata (entget ent))
        
        (cond
          ;; A. Process standard LINEs
          ((= (cdr (assoc 0 edata)) "LINE")
            (setq p1 (cdr (assoc 10 edata))
                  p2 (cdr (assoc 11 edata)))
            ;; Force Z to 0 for both start and end points
            (setq edata (subst (cons 10 (list (car p1) (cadr p1) 0.0)) (assoc 10 edata) edata))
            (setq edata (subst (cons 11 (list (car p2) (cadr p2) 0.0)) (assoc 11 edata) edata))
            (entmod edata)
          )
          
          ;; B. Process ARCs (Flattening center point Z-coordinate)
          ((= (cdr (assoc 0 edata)) "ARC")
            (setq ctr (cdr (assoc 10 edata)))
            ;; Force center point Z to 0
            (setq edata (subst (cons 10 (list (car ctr) (cadr ctr) 0.0)) (assoc 10 edata) edata))
            (entmod edata)
          )
          
          ;; C. Process LWPOLYLINEs / POLYLINEs
          (t
            ;; For modern lightweight polylines, elevation is a single property
            (if (assoc 38 edata)
              (setq edata (subst (cons 38 0.0) (assoc 38 edata) edata))
              (setq edata (append edata (list (cons 38 0.0))))
            )
            (entmod edata)
            ;; Force flat properties via Visual LISP if 3D polyline variations exist
            (vl-catch-all-apply 'vla-put-elevation (list (vlax-ename->vla-object ent) 0.0))
          )
        )
        (setq i (1+ i))
      )
      
      ;; 3. Use the PEDIT command to join everything using the fuzz distance
      (princ "\nJoining elements...")
      ;; Turn off command echoing to keep the command line clean
      (setvar "CMDECHO" 0)
      
      ;; Ensure AutoCAD is set to automatically convert lines/arcs to polylines during PEDIT
      (setvar "PEDITACCEPT" 1)
      
      ;; Execute the PEDIT join command using the fuzzy distance provided
      (command "_.pedit" "_M" ss "" "_J" fuzz "")
      
      (setvar "CMDECHO" 1)
      (vla-EndUndoMark (vla-get-ActiveDocument (vlax-get-acad-object)))
      (princ (strcat "\nSuccess: Elements flattened and joined with a " (rtos fuzz) " error margin."))
    )
    (princ "\nNo valid elements selected.")
  )
  (princ)
)

(princ "\nType JOINFUZZ to run the routine.")
(princ)
