;;; =========================================================================
;;; File:        SelectNumbers.lsp
;;; Command:     SelectNumbers
;;; Description: Selects TEXT/MTEXT objects whose content is purely numeric
;;;              (allows decimals and negatives).
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================
(defun c:SelectNumbers ( / ss i ent str cleanStr match sslen)
  (princ "\nSelecting all text containing numbers only...")
  
  ;; 1. Select all TEXT and MTEXT in the drawing
  (setq ss (ssget "X" '((0 . "TEXT,MTEXT"))))
  
  (if ss
    (progn
      ;; Create an empty selection set to store our matches
      (setq match (ssadd))
      (setq sslen (sslength ss))
      (setq i 0)
      
      ;; 2. Loop through each text object
      (while (< i sslen)
        (setq ent (ssname ss i))
        (setq str (cdr (assoc 1 (entget ent))))
        
        ;; If it's MTEXT, strip out basic formatting codes (like \A1; or color codes)
        ;; to get the raw text string
        (while (wcmatch str "*\\*;*")
          (setq str (substr str (+ 2 (vl-string-search ";" str))))
        )
        
        ;; Remove any trailing spaces for accuracy
        (setq cleanStr (vl-string-trim " " str))
        
        ;; 3. Check if the string is purely a number 
        ;; Allows negative numbers (-5) and decimals (5.5)
        (if (wcmatch cleanStr "~*[~0-9.-]*")
          ;; Extra check to make sure it's not just a lonely period or hyphen
          (if (and (/= cleanStr ".") (/= cleanStr "-") (/= cleanStr ""))
            (ssadd ent match)
          )
        )
        (setq i (1+ i))
      )
      
      ;; 4. Highlight and select the matching text objects
      (if (> (sslength match) 0)
        (progn
          (sssetfirst nil match)
          (princ (strcat "\nSuccess! " (itoa (sslength match)) " numeric text object(s) selected."))
        )
        (princ "\nNo purely numeric text found.")
      )
    )
    (princ "\nNo text objects found in the drawing.")
  )
  (princ)
)

;; Shortcut command notification in the console
(princ "\nType 'SelectNumbers' to run the routine.")
(princ)