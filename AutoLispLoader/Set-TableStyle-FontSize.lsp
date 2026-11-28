;;; =========================================================================
;;; File:        Set-TableStyle-FontSize.lsp
;;; Command:     tabsize
;;; Description: Updates the current table style font size and cell margins for
;;;              title, header, and data rows.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

(vl-load-com)
(defun c:tabsize ( / acadObj doc dicts dictObj tableStyle fontSize margin old-error old-cmd)
  ;; Store old error handler and command settings
  (setq old-error *error*
        old-cmd *cmd-echo*)
  
  ;; Set local error handler and turn off command echo
  (setq *error* c:test-error
        *cmd-echo* 0)
  
  (cond
    ;; Get AutoCAD objects
    ((null (setq acadObj (vlax-get-acad-object)))
     (prompt "\nError getting AutoCAD object."))
    
    ((null (setq doc (vla-get-ActiveDocument acadObj)))
     (prompt "\nError getting active document."))
    
    (t
     ;; Get current table style
     (setq current_style (getvar "CMATTABLESTYLE"))
     (if current_style
         (princ (strcat "\nCurrent table style: " current_style))
         (princ "\nNo current table style detected, using Standard")
     )
     
     ;; Get user inputs
     (cond
       ((null (setq fontSize (getreal "\nEnter the desired font size: ")))
        (prompt "\nCancelled."))
       
       ((null (setq margin (getreal "\nEnter the desired margin size: ")))
        (prompt "\nCancelled."))
       
       (t
        ;; Process table style updates
        (setq dicts (vla-get-Dictionaries doc))
        (setq dictObj (vl-catch-all-apply 'vla-Item (list dicts "acad_tablestyle")))
        
        (if (and dictObj (not (vl-catch-all-error-p dictObj)))
          (progn
            (setq tableStyle (if current_style
                                (vl-catch-all-apply 'vla-Item (list dictObj current_style))
                                (vl-catch-all-apply 'vla-Item (list dictObj "Standard"))
            ))
            
            (if (and tableStyle (not (vl-catch-all-error-p tableStyle)))
              (progn
                (vla-SetTextHeight tableStyle acTitleRow fontSize)
                (vla-SetTextHeight tableStyle acHeaderRow fontSize)
                (vla-SetTextHeight tableStyle acDataRow fontSize)
                (vla-put-HorzCellMargin tableStyle margin)
                (vla-put-VertCellMargin tableStyle margin)
                (princ (strcat "\nTable style updated with font size: " 
                              (rtos fontSize 2 2) " and margin: " (rtos margin 2 2)))
              )
              (princ "\nError: Table style does not exist in acad_tablestyle dictionary.")
            )
          )
          (princ "\nError: Unable to access the TableStyle dictionary.")
        )
       )
     )
    )
  )
  
  ;; Restore old error handler and command settings
  (setq *error* old-error
        *cmd-echo* old-cmd)
  (princ)
)

;; Error handler
(defun c:test-error ( msg / )
  ;; Restore old error handler and command settings
  (if (/= "Function cancelled" msg)
    (princ (strcat "\nError: " msg))
  )
  (setq *error* old-error
        *cmd-echo* old-cmd)
  (princ)
)