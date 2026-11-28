;;; =========================================================================
;;; File:        RectangleInViewport.lsp
;;; Command:     VBR
;;; Description: Draws a closed polyline rectangle around the active view or
;;;              viewport border, accounting for view twist.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================
(defun c:VBR ( / vc vh ss aspect tw cx cy cz halfW halfH pts )
  (vl-load-com)
  
  ;; Get current view parameters (works in Model tab, Paper Space, or inside an active Viewport)
  (setq vc (getvar "VIEWCTR")
        vh (getvar "VIEWSIZE")
        ss (getvar "SCREENSIZE")
        aspect (/ (car ss) (cadr ss))
        halfH (/ vh 2.0)
        halfW (* halfH aspect)
        tw (- (getvar "VIEWTWIST"))
        cx (car vc)
        cy (cadr vc)
        cz (if (caddr vc) (caddr vc) 0.0))
  
  ;; Calculate 4 corners relative to view center, rotated by VIEWTWIST
  (setq pts (mapcar
              '(lambda (p)
                 (list (+ cx (- (* (car p) (cos tw)) (* (cadr p) (sin tw))))
                       (+ cy (+ (* (car p) (sin tw)) (* (cadr p) (cos tw))))
                       cz))
              (list (list (- halfW) (- halfH))
                    (list    halfW  (- halfH))
                    (list    halfW     halfH)
                    (list (- halfW)    halfH))))

  ;; Draw closed polyline around the active view boundary
  (command "_.PLINE"
           "_non" (nth 0 pts)
           "_non" (nth 1 pts)
           "_non" (nth 2 pts)
           "_non" (nth 3 pts)
           "_c")

  (princ "\nRectangle drawn around active view border.")
  (princ)
)
(princ "\nType VBR to execute viewport rectangle command.")
(princ)