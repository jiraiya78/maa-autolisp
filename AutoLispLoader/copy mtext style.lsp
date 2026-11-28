;;; =========================================================================
;;; File:        copy mtext style.lsp
;;; Command:     CMGET, CMSET
;;; Description: Copies MText style, height, and width factor to a temp file (CMGET)
;;;              and applies that formatting to target MText in any drawing (CMSET).
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

(defun c:CMGET ( / ent dxf str pos p2 filePath fileID styleVal heightVal widthVal )
  (vl-load-com)
  (princ "\n--- Copy MText Formatting (Cross-Drawing) ---")
  
  (setq ent (car (entsel "\nSelect source MText: ")))
  
  (if ent
    (progn
      (setq dxf (entget ent))
      (if (= (cdr (assoc 0 dxf)) "MTEXT")
        (progn
          ;; Extract standard properties
          (setq styleVal  (cdr (assoc 7 dxf)))   ; Text Style name
          (setq heightVal (cdr (assoc 40 dxf)))  ; Text Height
          
          ;; Extract manual width factor from MText content string (\W formatting code)
          (setq str (cdr (assoc 1 dxf)))
          (setq widthVal 1.0) ; Default width factor if no override exists
          
          (setq pos (vl-string-search "\\W" (strcase str)))
          (if pos
            (progn
              (setq str (substr str (+ pos 3)))
              (setq p2 (vl-string-search ";" str))
              (if p2
                (setq widthVal (atof (substr str 1 p2)))
              )
            )
          )
          
          ;; Determine Temp File Path (%TEMP%\MTextFormatData.txt)
          (setq filePath (strcat (getvar "TEMPPREFIX") "MTextFormatData.txt"))
          
          ;; Write values to file
          (setq fileID (open filePath "w"))
          (if fileID
            (progn
              (write-line styleVal fileID)
              (write-line (rtos heightVal 2 8) fileID)
              (write-line (rtos widthVal 2 8) fileID)
              (close fileID)
              
              (princ "\nMText formatting stored successfully to temp file!")
              (princ (strcat "\n  Style: " styleVal))
              (princ (strcat "\n  Height: " (rtos heightVal 2 4)))
              (princ (strcat "\n  Width Factor (Manual Override): " (rtos widthVal 2 4)))
            )
            (princ "\nError: Could not write to temp file.")
          )
        )
        (princ "\nError: Selected entity is not an MText object.")
      )
    )
    (princ "\nNo entity selected.")
  )
  (princ)
)

(defun c:CMSET ( / ss i ent obj dxf str pos p2 filePath fileID styleVal heightVal widthVal *error* )
  (vl-load-com)
  
  ;; Determine Temp File Path
  (setq filePath (strcat (getvar "TEMPPREFIX") "MTextFormatData.txt"))
  
  ;; Check if temp file exists
  (if (not (findfile filePath))
    (progn
      (princ "\nError: No MText formatting has been copied yet. Run CMGET first.")
      (exit)
    )
  )

  ;; Read values from temp file
  (setq fileID (open filePath "r"))
  (setq styleVal  (read-line fileID))
  (setq heightVal (atof (read-line fileID)))
  (setq widthVal  (atof (read-line fileID)))
  (close fileID)

  ;; Local error handler
  (defun *error* (msg)
    (vla-endundomark (vla-get-activedocument (vlax-get-acad-object)))
    (if msg (princ (strcat "\nError: " msg)))
    (princ)
  )

  (princ "\n--- Apply Stored MText Formatting ---")
  (princ (strcat "\nApplying -> Style: " styleVal 
                 " | Height: " (rtos heightVal 2 4) 
                 " | Width Factor: " (rtos widthVal 2 4)))

  ;; Select target MText objects
  (setq ss (ssget "_:L" '((0 . "MTEXT"))))
  
  (if ss
    (progn
      (vla-startundomark (vla-get-activedocument (vlax-get-acad-object)))
      
      ;; Loop through selected MText entities
      (setq i 0)
      (while (< i (sslength ss))
        (setq ent (ssname ss i))
        (setq obj (vlax-ename->vla-object ent))
        
        ;; Apply Style Name and Height via ActiveX
        ;; Note: If the text style doesn't exist in the target drawing, style application might fail or default.
        (vl-catch-all-apply 'vla-put-StyleName (list obj styleVal))
        (vl-catch-all-apply 'vla-put-Height    (list obj heightVal))
        
        ;; Update text content string: strip existing \W code and prepend new one
        (setq dxf (entget ent))
        (setq str (cdr (assoc 1 dxf)))
        
        ;; Remove existing \W...; formatting code if present to prevent stacking
        (setq pos (vl-string-search "\\W" (strcase str)))
        (if pos
          (progn
            (setq p2 (vl-string-search ";" (substr str (+ pos 1))))
            (if p2
              (setq str (strcat (substr str 1 pos) (substr str (+ pos p2 2))))
            )
          )
        )
        
        ;; Prepend the new width factor inline formatting code (e.g. \W0.75;)
        (setq str (strcat "\\W" (rtos widthVal 2 4) ";" str))
        
        ;; Update entity DXF with modified string
        (setq dxf (subst (cons 1 str) (assoc 1 dxf) dxf))
        (entmod dxf)
        (vla-update obj)
        
        (setq i (1+ i))
      )
      
      (vla-endundomark (vla-get-activedocument (vlax-get-acad-object)))
      (princ (strcat "\nSuccessfully updated " (itoa (sslength ss)) " MText object(s)."))
    )
    (princ "\nNo MText objects selected.")
  )
  (princ)
)

(princ "\nLoaded Cross-Drawing MText Tools: Type CMGET to copy, CMSET to apply in any drawing.")
(princ)
