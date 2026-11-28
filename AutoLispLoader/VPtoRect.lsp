;;; =========================================================================
;;; File:        VPtoRect.lsp
;;; Command:     VPToRect
;;; Description: Draws a closed model-space rectangle matching the view extents
;;;              of the currently active layout viewport.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

(defun c:VPToRect (/ vCenter vHeight vAspect vWidth p1 p2)
  (vl-load-com)
  
  ;; 1. Check if we are in a Layout Viewport
  (if (and (= (getvar "TILEMODE") 0) 
           (> (getvar "CVPORT") 1))
    (progn
      ;; 2. Get Viewport view data
      (setq vCenter (getvar "VIEWCTR")     ; Center of the view in Model Space
            vHeight (getvar "VIEWSIZE")    ; Height of the view
            vScreen (getvar "SCREENSIZE")  ; Pixel dimensions to get aspect ratio
            vAspect (/ (car vScreen) (cadr vScreen))
            vWidth  (* vHeight vAspect)
      )

      ;; 3. Calculate the corner points
      (setq p1 (list (- (car vCenter) (/ vWidth 2)) 
                     (- (cadr vCenter) (/ vHeight 2)) 0.0)
            p2 (list (+ (car vCenter) (/ vWidth 2)) 
                     (+ (cadr vCenter) (/ vHeight 2)) 0.0)
      )

      ;; 4. Draw the rectangle (closed polyline) in Model Space
      (entmake
        (list
          '(0 . "LWPOLYLINE")
          '(100 . "AcDbEntity")
          '(100 . "AcDbPolyline")
          '(90 . 4)      ; Number of vertices
          '(70 . 1)      ; 1 = Closed
          (cons 10 (list (car p1) (cadr p1)))
          (cons 10 (list (car p2) (cadr p1)))
          (cons 10 (list (car p2) (cadr p2)))
          (cons 10 (list (car p1) (cadr p2)))
        )
      )
      (princ "\nRectangle created in Model Space matching the Viewport view.")
    )
    (princ "\nError: You must be inside an active Layout Viewport (Floating Model Space).")
  )
  (princ)
)