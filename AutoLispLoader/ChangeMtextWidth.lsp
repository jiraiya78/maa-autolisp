;;; =========================================================================
;;; File:        ChangeMtextWidth.lsp
;;; Command:     CHMTEXTWIDTH
;;; Description: Forces a new width factor on selected MTEXT by stripping
;;;              existing \W overrides and applying a fresh width code.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

(defun c:CHMTEXTWIDTH ( / ss width i ent obj str cleanStr widthStr newStr )
  (vl-load-com)
  (princ "\n--- Force MText Width Factor Change ---")
  
  ;; 1. Get the desired width factor
  (setq width (getreal "\nEnter new MText width factor (e.g., 0.8 or 1.0): "))
  
  (if width
    (progn
      (princ "\nSelect MText objects to modify: ")
      (setq ss (ssget '((0 . "MTEXT"))))
      
      (if ss
        (progn
          (setq i 0)
          (setq widthStr (strcat "\\W" (rtos width 2 2) ";"))
          
          (while (< i (sslength ss))
            (setq ent (ssname ss i)
                  obj (vlax-ename->vla-object ent)
                  str (vla-get-TextString obj))
            
            ;; 2. STRIP EXISTING WIDTH CODES
            ;; This regex-like loop removes any existing \W...; or {\W...;} overrides
            (setq cleanStr str)
            (while (wcmatch cleanStr "*\\W#*;*")
              ;; This locates and removes the stubborn internal width formatting
              (setq cleanStr (vl-string-subst "" (substr cleanStr (1+ (vl-string-search "\\W" cleanStr)) (+ 3 (vl-string-search ";" cleanStr))) cleanStr))
            )
            
            ;; Clean up any leftover random brackets caused by stripping
            (if (and (wcmatch cleanStr "{*}") (not (wcmatch cleanStr "*{* *;*")))
              (setq cleanStr (substr cleanStr 2 (- (strlen cleanStr) 2)))
            )
            
            ;; 3. APPLY NEW WIDTH FACTOR
            ;; We wrap the cleaned text cleanly with the new user-defined width
            (setq newStr (strcat "{" widthStr cleanStr "}"))
            
            ;; 4. FORCE UPDATE
            (vla-put-TextString obj newStr)
            (vla-update obj)
            
            (setq i (1+ i))
          )
          (vla-regen (vla-get-ActiveDocument (vlax-get-acad-object)) acActiveViewport)
          (princ (strcat "\nSuccessfully forced update on " (itoa (sslength ss)) " MText object(s)."))
        )
        (princ "\nNo MText objects selected.")
      )
    )
  )
  (princ)
)
(princ "\nType CHMTEXTWIDTH to run.")
(princ)