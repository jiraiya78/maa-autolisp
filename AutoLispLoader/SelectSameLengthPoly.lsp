;;; =========================================================================
;;; File:        SelectSameLengthPoly.lsp
;;; Command:     SameLengthPoly
;;; Description: Selects all polylines in the drawing that match the length of a
;;;              picked polyline (open or closed).
;;; Author:      Mohd Azri
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================
(defun c:SameLengthPoly ( / ss1 ent len tol all i ent2 len2 matchList entData isPolyline )
  (vl-load-com)

  (setq tol 0.0001) ; Tolerance for comparing lengths

  ;; Ask user to select a polyline
  (prompt "\nSelect a polyline (open or closed): ")
  (setq ent (car (entsel)))
  (if (and ent
           (wcmatch (cdr (assoc 0 (entget ent))) "LWPOLYLINE,POLYLINE"))
    (progn
      (setq len (vlax-curve-getDistAtParam ent (vlax-curve-getEndParam ent)))

      ;; Get all polylines in the drawing
      (setq all (ssget "X" '((0 . "LWPOLYLINE,POLYLINE"))))
      (setq matchList (ssadd))

      (if all
        (progn
          (setq i 0)
          (while (< i (sslength all))
            (setq ent2 (ssname all i))
            (setq entData (entget ent2))
            (setq isPolyline (wcmatch (cdr (assoc 0 entData)) "LWPOLYLINE,POLYLINE"))

            (if (and isPolyline (/= ent2 ent))
              (progn
                ;; Try getting length; skip if not valid
                (if (vlax-curve-isClosed ent2) ; handles closed polylines
                  (setq len2 (vlax-curve-getDistAtParam ent2 (vlax-curve-getEndParam ent2)))
                  (setq len2 (vlax-curve-getDistAtParam ent2 (vlax-curve-getEndParam ent2)))
                )

                (if (< (abs (- len len2)) tol)
                  (ssadd ent2 matchList)
                )
              )
            )
            (setq i (1+ i))
          )

          ;; Show results
          (if (> (sslength matchList) 0)
            (progn
              (prompt (strcat "\nFound " (itoa (sslength matchList)) " polylines with matching length."))
              (sssetfirst nil matchList)
            )
            (prompt "\nNo matching polylines found.")
          )
        )
      )
    )
    (prompt "\nPlease select a valid polyline.")
  )
  (princ)
)
