;;; =========================================================================
;;; File:        SelectNonContinous.LSP
;;; Command:     SelectNonCont
;;; Description: Selects lines and curves whose object or ByLayer linetype is not
;;;              Continuous.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================
(defun c:SelectNonCont (/ layerName layerData layList layerFilter ss)
  (setq layList "")

  ;; 1. Collect all layers that are NOT Continuous
  (setq layerData (tblnext "LAYER" T))
  (while layerData
    (setq layerName (cdr (assoc 2 layerData)))
    (if (/= (strcase (cdr (assoc 6 layerData))) "CONTINUOUS")
      (setq layList (strcat layList layerName ","))
    )
    (setq layerData (tblnext "LAYER"))
  )

  ;; Clean the trailing comma from the layer list
  (if (> (strlen layList) 0)
    (setq layerFilter (substr layList 1 (1- (strlen layList))))
    (setq layerFilter "")
  )

  ;; 2. Selection Set logic
  ;; Added: ELLIPSE, SPLINE
  ;; Rectangles are covered by LWPOLYLINE
  (setq ss (ssget "_X" 
    (list
      '(0 . "LINE,LWPOLYLINE,CIRCLE,ARC,ELLIPSE,SPLINE") 
      '(-4 . "<OR")
        ;; Scenario A: Explicit linetype is assigned and it's NOT Continuous or ByLayer
        '(-4 . "<AND")
          '(6 . "~*ONTINUOUS") 
          '(6 . "~BYLAYER")
        '(-4 . "AND>")
        
        ;; Scenario B: Object is ByLayer (or default) and the layer is non-continuous
        '(-4 . "<AND")
          '(-4 . "<OR") 
            '(6 . "ByLayer") 
            '(-4 . "<NOT") '(6 . "*") '(-4 . "NOT>") 
          '(-4 . "OR>")
          (cons 8 layerFilter)
        '(-4 . "AND>")
      '(-4 . "OR>")
    )
  ))

  ;; 3. Final Output
  (if ss
    (progn
      (sssetfirst nil ss)
      (princ (strcat "\nSuccess! Selected " (itoa (sslength ss)) " non-continuous objects."))
    )
    (princ "\nNo matching non-continuous objects found.")
  )
  (princ)
)