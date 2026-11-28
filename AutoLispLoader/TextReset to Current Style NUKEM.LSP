;;; =========================================================================
;;; File:        TextReset to Current Style NUKEM.LSP
;;; Command:     NUKEM
;;; Description: Deep-cleans Text/MText formatting, forces current text style,
;;;              resets width/color, flattens Z, and handles locked layers.
;;; Author:      MOHD AZRI WITH GEMINI 3
;;; Version:     6.0
;;; Date:        28-11-2026
;;; =========================================================================

(defun c:NUKEM (/ style doc space i count opt ss mToggle tToggle)
  (vl-load-com)
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)))
  (setq style (getvar "TEXTSTYLE"))
  (setq count 0)

  ;; --- USER SETTINGS ---
  (initget "Yes No")
  (setq mToggle (getkword "\nReset MTEXT width box to 0 (wrapped)? [Yes/No] <No>: "))
  (if (null mToggle) (setq mToggle "No"))

  (initget "Yes No")
  (setq tToggle (getkword "\nReset TEXT width ratio to 1.0 (standard)? [Yes/No] <Yes>: "))
  (if (null tToggle) (setq tToggle "Yes"))
  ;; ---------------------

  (princ (strcat "\n--- NUKEM ACTIVE (Target Style: " style ") ---"))
  
  (initget "All")
  (setq opt (getkword "\nSelect [All] text or press Enter to pick manually: "))

  (if (= opt "All")
    (progn
      (princ "\nScanning Database...")
      (vlax-for obj (vla-get-ModelSpace doc)
        (if (member (vla-get-ObjectName obj) '("AcDbText" "AcDbMText"))
          (if (Nuke-Object obj style mToggle tToggle) (setq count (1+ count)))
        )
      )
      (if (/= (getvar "CVPORT") 1)
        (vlax-for obj (vla-get-PaperSpace doc)
          (if (member (vla-get-ObjectName obj) '("AcDbText" "AcDbMText"))
            (if (Nuke-Object obj style mToggle tToggle) (setq count (1+ count)))
          )
        )
      )
    )
    (if (setq ss (ssget '((0 . "MTEXT,TEXT"))))
      (progn
        (setq i (sslength ss))
        (while (>= (setq i (1- i)) 0)
          (setq obj (vlax-ename->vla-object (ssname ss i)))
          (if (Nuke-Object obj style mToggle tToggle) (setq count (1+ count)))
        )
      )
    )
  )
  (princ (strcat "\nSuccess: " (itoa count) " objects NUKED."))
  (princ)
)

;; -----------------------------------------------------------------------------
;; Sub-Function: Nuke-Object (With Width Logic)
;; -----------------------------------------------------------------------------
(defun Nuke-Object (obj style mToggle tToggle / str clean pt lay-obj)
  (setq lay-obj (vla-item (vla-get-Layers (vla-get-ActiveDocument (vlax-get-acad-object))) (vla-get-Layer obj)))
  
  (if (= (vla-get-Lock lay-obj) :vlax-false)
    (if (not (vl-catch-all-error-p
        (vl-catch-all-apply
          '(lambda ()
            ;; 1. Clean String
            (setq str (vla-get-TextString obj))
            (setq clean (SuperSmartClean str))
            (vla-put-TextString obj clean)

            ;; 2. Force Style and Color
            (vla-put-StyleName obj style)
            (vla-put-Color obj 256)

            ;; 3. Width Handling
            (cond 
              ;; Handle MText Width (Width of the bounding box)
              ((and (= (vla-get-ObjectName obj) "AcDbMText") (= mToggle "Yes"))
               (vla-put-Width obj 0.0))
              
              ;; Handle Text Width (Width ratio/scale factor)
              ((and (= (vla-get-ObjectName obj) "AcDbText") (= tToggle "Yes"))
               (vla-put-ScaleFactor obj 1.0))
            )

            ;; 4. Flatten Z
            (setq pt (vlax-safearray->list (vlax-variant-value (vla-get-InsertionPoint obj))))
            (vla-put-InsertionPoint obj (vlax-3d-point (list (car pt) (cadr pt) 0.0)))
            
            (vla-update obj)
          )
        )))
      t nil
    )
    nil
  )
)

;; -----------------------------------------------------------------------------
;; Sub-Function: SuperSmartClean
;; -----------------------------------------------------------------------------
(defun SuperSmartClean (str / regex)
  (setq regex (vlax-get-or-create-object "VBScript.RegExp"))
  (vlax-put-property regex "IgnoreCase" :vlax-true)
  (vlax-put-property regex "Global" :vlax-true)
  (vlax-put-property regex "Pattern" "\\\\([fFhHkKqQwWcC][^;]*?;|[sS][^;]*?;|[T][^;]*?;|[A][^;]*?;|[pP][^;]*?;)|[{}]")
  (setq str (vlax-invoke-method regex "Replace" str ""))
  (vlax-release-object regex)
  str
)

(princ "\nNUKEM loaded. Type 'NUKEM' to start.")
(princ)