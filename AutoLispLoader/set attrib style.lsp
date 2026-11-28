;;; =========================================================================
;;; File:        set attrib style.lsp
;;; Command:     CHATTSTYLE, CHATT, STYLELIST
;;; Description: Changes text style and width factor of a picked attribute tag across
;;;              all open drawings; STYLELIST lists available text styles.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

(defun c:CHATTSTYLE ( / sel ent ed old-style old-width new-style tmp-w acadApp docs doc activeDoc targetTag styleExists srcStyle arr modelSpace layout block att st )
  (setvar "CMDECHO" 0)

  ;; Initialize global memory variables if not already set
  (if (not *chatt-style*) (setq *chatt-style* ""))
  (if (not *chatt-width*) (setq *chatt-width* 1.0))

  (setq sel (nentsel "\nSelect an attribute to restyle: "))
  (cond
    ((null sel)
     (princ "\nNothing selected."))

    ((/= (cdr (assoc 0 (setq ed (entget (setq ent (car sel)))))) "ATTRIB")
     (princ "\nThat object is not an attribute. Pick directly on the attribute text."))

    (t
     (setq old-style (cdr (assoc 7 ed)))
     (setq old-width (cdr (assoc 41 ed)))
     (if (not old-width) (setq old-width 1.0))

     ;; Capture tag to find matching attributes across drawings
     (setq targetTag (cdr (assoc 2 ed)))
     
     ;; If global style is empty, default to the attribute's current style
     (if (= *chatt-style* "")
       (setq *chatt-style* old-style))

     ;; Prompt for Text Style (remembering last used)
     (initget 128)
     (setq new-style (getstring T (strcat "\nNew text style <" *chatt-style* ">: ")))
     (cond
       ((and new-style (/= new-style ""))
        (setq *chatt-style* new-style)))

     ;; Validate text style existence in current drawing first
     (cond
       ((not (tblsearch "STYLE" *chatt-style*))
        (princ (strcat "\nText style \"" *chatt-style* "\" does not exist in current drawing.")))

       (t
        ;; Prompt for Width Factor (default to 1.0 initially, remembering last used)
        (initget 6) ; Disallow zero and negative values
        (setq tmp-w (getreal (strcat "\nNew width factor <" (rtos *chatt-width* 2 2) ">: ")))
        (if tmp-w
          (setq *chatt-width* tmp-w))

        ;; --- Process All Open Drawings via ActiveX ---
        (vl-load-com)
        (setq acadApp (vlax-get-acad-object))
        (setq docs (vla-get-Documents acadApp))
        (setq activeDoc (vla-get-ActiveDocument acadApp))

        (vlax-for doc docs
          ;; Check if the target style exists in this specific document's TextStyles collection
          (setq styleExists nil)
          (vlax-for st (vla-get-TextStyles doc)
            (if (= (strcase (vla-get-Name st)) (strcase *chatt-style*))
              (setq styleExists T)
            )
          )

          ;; If style does not exist in target drawing, copy it from the active document automatically
          (if (not styleExists)
            (progn
              (vl-catch-all-apply
                '(lambda ()
                   (setq srcStyle (vla-Item (vla-get-TextStyles activeDoc) *chatt-style*))
                   (setq arr (vlax-make-safearray vlax-vbObject '(0 . 0)))
                   (vlax-safearray-put-element arr 0 srcStyle)
                   (vla-CopyObjects activeDoc arr (vla-get-TextStyles doc))
                   (setq styleExists T)
                   (princ (strcat "\nCopied text style \"" *chatt-style* "\" into drawing [" (vla-get-Name doc) "]."))
                 )
              )
            )
          )

          (if styleExists
            (progn
              ;; Process Model Space
              (vlax-for modelSpace (vla-get-ModelSpace doc)
                (if (= (vla-get-ObjectName modelSpace) "AcDbBlockReference")
                  (if (= (vla-get-HasAttributes modelSpace) :vlax-true)
                    (foreach att (vlax-invoke modelSpace 'GetAttributes)
                      (if (= (strcase (vla-get-TagString att)) (strcase targetTag))
                        (progn
                          (vla-put-StyleName att *chatt-style*)
                          (vla-put-ScaleFactor att *chatt-width*)
                        )
                      )
                    )
                  )
                )
              )
              ;; Process Paper Space layouts
              (vlax-for layout (vla-get-Layouts doc)
                (vlax-for block (vla-get-Block layout)
                  (if (= (vla-get-ObjectName block) "AcDbBlockReference")
                    (if (= (vla-get-HasAttributes block) :vlax-true)
                      (foreach att (vlax-invoke block 'GetAttributes)
                        (if (= (strcase (vla-get-TagString att)) (strcase targetTag))
                          (progn
                            (vla-put-StyleName att *chatt-style*)
                            (vla-put-ScaleFactor att *chatt-width*)
                          )
                        )
                      )
                    )
                  )
                )
              )
              ;; Regen the open drawing
              (vla-Regen doc acAllViewports)
            )
            ;; Else: style could not be found or copied
            (princ (strcat "\nSkipped drawing [" (vla-get-Name doc) "] - style \"" *chatt-style* "\" could not be copied."))
          )
        )

        (princ (strcat "\nFinished processing open drawings for attribute tag \"" targetTag 
                       "\" -> Style: \"" *chatt-style* 
                       "\", Width Factor: " (rtos *chatt-width* 2 2)))))))

  (setvar "CMDECHO" 1)
  (princ))

;;; Optional shortcut alias
(defun c:CHATT () (c:CHATTSTYLE))

;;; Optional: list available text styles on the command line
(defun c:STYLELIST ( / d n)
  (setq d (tblnext "STYLE" T) n 0)
  (princ "\nText styles in drawing:")
  (while d
    (setq n (1+ n))
    (princ (strcat "\n  " (cdr (assoc 2 d))))
    (setq d (tblnext "STYLE")))
  (princ (strcat "\n" (itoa n) " style(s)."))
  (princ))

(princ "\nLoaded. Type CHATTSTYLE (or CHATT) to update matching attributes across all open drawings with automatic style copying.")
(princ)