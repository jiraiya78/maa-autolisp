;;; =========================================================================
;;; File:        SelectSimilarLine.lsp
;;; Command:     SDF
;;; Description: Selects LINE, ARC, POLYLINE, and LWPOLYLINE entities that match the
;;;              layer, color, and linetype of a picked reference entity.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

(defun c:SDF ( / ent data type lay col ltype all ss i ent2 data2 )

  ;; Prompt for a reference entity
  (setq ent (car (entsel "\nSelect an entity (LINE, ARC, POLYLINE, LWPOLYLINE): ")))

  (if ent
    (progn
      (setq data (entget ent))
      (setq types (cdr (assoc 0 data)))

      ;; Check if selected type is supported
      (if (member types '("LINE" "ARC" "POLYLINE" "LWPOLYLINE"))
        (progn
          ;; Extract properties to match
          (setq lay   (cdr (assoc 8  data)))  ; Layer
          (setq col   (cdr (assoc 62 data)))  ; Color (256 = ByLayer)
          (setq ltype (cdr (assoc 6  data)))  ; Linetype ("BYLAYER", "CONTINUOUS", etc.)

          ;; Get all supported entities
          (setq all (ssget "X" '((0 . "LINE,ARC,POLYLINE,LWPOLYLINE"))))
          (setq ss (ssadd))

          (if all
            (progn
              (setq i 0)
              (while (< i (sslength all))
                (setq ent2 (ssname all i))
                (setq data2 (entget ent2))
                (if (and
                      (= (cdr (assoc 8 data2)) lay)
                      (= (cdr (assoc 62 data2)) col)
                      (= (cdr (assoc 6 data2)) ltype)
                    )
                  (ssadd ent2 ss)
                )
                (setq i (1+ i))
              )

              ;; Report result
              (if (> (sslength ss) 0)
                (progn
                  (princ (strcat "\nFound " (itoa (sslength ss)) " matching object(s)."))
                  (sssetfirst nil ss)
                )
                (princ "\nNo matching entities found.")
              )
            )
            (princ "\nNo LINE, ARC or POLYLINE entities found in drawing.")
          )
        )
        (princ "\nSelected entity is not LINE, ARC, or POLYLINE.")
      )
    )
    (princ "\nNothing selected.")
  )
  (princ)
)
