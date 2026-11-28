;;; =========================================================================
;;; File:        SelectSimilarColor.LSP
;;; Command:     SSC
;;; Description: Selects all LINE/LWPOLYLINE/POLYLINE entities that match the color
;;;              of a picked reference line or polyline.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

(defun c:SSC (/ ent elist col filter ss)
  (princ "\nSelect a Line or PLine to match color: ")
  
  (if (setq ent (car (entsel)))
    (progn
      (setq elist (entget ent))
      
      ;; Get color: If DXF 62 is missing, it's ByLayer (256)
      (setq col (cond ((cdr (assoc 62 elist))) (256)))

      ;; The Filter: Corrected syntax for logical operators
      (setq filter 
        (list 
          '(-4 . "<AND")
            '(-4 . "<OR")
              '(0 . "LINE")
              '(0 . "LWPOLYLINE")
              '(0 . "POLYLINE")
            '(-4 . "OR>")
            (cons 62 col)
          '(-4 . "AND>")
        )
      )

      (setq ss (ssget "X" filter))

      (if ss
        (progn
          (sssetfirst nil ss)
          (princ (strcat "\nSelected " (itoa (sslength ss)) " objects with color " (itoa col) "."))
        )
        (princ "\nNo matching objects found.")
      )
    )
    (princ "\nNothing selected.")
  )
  (princ)
)