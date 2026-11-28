;;; =========================================================================
;;; File:        ReplaceBlock2.lsp
;;; Command:     RBLK
;;; Description: Replaces selected block inserts with another block chosen by
;;;              on-screen pick or by typing the block name.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================
(defun c:RBLK ( / *error* ssTarget inputChoice srcName scaleVal 
                   entSource srcData i entTarget tgtData tgtLayer tgtPos tgtRot)
  
  ;; Error handler to enable clean exit
  (defun *error* (msg)
    (if (and msg (not (member msg '("Function cancelled" "quit / exit abort"))))
      (princ (strcat "\nError: " msg))
    )
    (vla-endundomark (vla-get-activedocument (vlax-get-acad-object)))
    (princ)
  )

  (vl-load-com)
  (vla-startundomark (vla-get-activedocument (vlax-get-acad-object)))

  ;; Step 1: Prompt user to select block(s) to be REPLACED
  (princ "\nSelect block(s) to be REPLACED: ")
  (if (setq ssTarget (ssget '((0 . "INSERT"))))
    (progn
      
      ;; Step 2: Get Source Block Name (Select on screen or Type Name)
      (initget "Name")
      (setq inputChoice (getkword "\nSelect replacement block on screen or [Name to key-in] <Select>: "))

      (if (= inputChoice "Name")
        ;; Option A: User types the block name
        (progn
          (setq srcName (getstring T "\nEnter exact replacement block name: "))
          (if (not (tblsearch "BLOCK" srcName))
            (progn
              (princ (strcat "\nError: Block \"" srcName "\" does not exist in drawing."))
              (setq srcName nil)
            )
          )
        )
        ;; Option B: User selects block on screen
        (progn
          (princ "\nSelect the NEW (source) block on screen: ")
          (if (setq entSource (car (entsel)))
            (progn
              (setq srcData (entget entSource))
              (if (= (cdr (assoc 0 srcData)) "INSERT")
                (setq srcName (cdr (assoc 2 srcData)))
                (princ "\nSelected object is not a block.")
              )
            )
          )
        )
      )

      ;; Proceed if a valid block name was established
      (if srcName
        (progn
          ;; Step 3: Prompt user for Uniform Scale Factor (Default = 1.0)
          (setq scaleVal (getreal "\nEnter scale for new block <1.0>: "))
          (if (null scaleVal) 
            (setq scaleVal 1.0) ; Default to 1.0 if user presses Enter
          )

          (setq i 0)
          ;; Loop through each selected block to replace
          (repeat (sslength ssTarget)
            (setq entTarget (ssname ssTarget i)
                  tgtData   (entget entTarget))

            ;; Extract properties from target block
            (setq tgtLayer (cdr (assoc 8 tgtData))
                  tgtPos   (cdr (assoc 10 tgtData))
                  tgtRot   (cdr (assoc 50 tgtData)))

            ;; Delete original block
            (entdel entTarget)

            ;; Insert new block with specified uniform scale
            (entmake
              (list
                '(0 . "INSERT")
                (cons 2 srcName)      ; Source block name
                (cons 8 tgtLayer)     ; Original layer
                (cons 10 tgtPos)      ; Original insertion point
                (cons 41 scaleVal)    ; Uniform X scale
                (cons 42 scaleVal)    ; Uniform Y scale
                (cons 43 scaleVal)    ; Uniform Z scale
                (cons 50 tgtRot)      ; Original rotation angle
              )
            )

            (setq i (1+ i))
          )
          (princ (strcat "\nSuccessfully replaced " (itoa i) " block(s) with scale " (rtos scaleVal 2 4) "."))
        )
      )
    )
    (princ "\nNo blocks selected to replace.")
  )

  (vla-endundomark (vla-get-activedocument (vlax-get-acad-object)))
  (princ)
)

(princ "\nType 'RBLK' in the command line to run the block replacement routine.")
(princ)