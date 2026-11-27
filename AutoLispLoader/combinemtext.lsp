;;; =========================================================================
;;; File:        combinemtext.lsp
;;; Command:     combinemtext
;;; Description: Combines multiple selected MTEXT entities into a single MTEXT
;;;              object. Entities are sorted top-to-bottom by their insertion
;;;              Y coordinate, and their text is joined with paragraph breaks
;;;              (\P). The top-most entity retains its properties and receives
;;;              the combined text; all other selected MTEXT objects are deleted.
;;;              Works within a single undo group and restores CMDECHO on exit.
;;; Version:     1.0
;;; Date:        12-11-2026
;;; =========================================================================


(defun c:CombineMText ( / *error* old-cmdecho ss i ent pt lst sortedEnts obj textString firstObj)
  ;; Local error handler to safely restore system variables
  (defun *error* (msg)
    (if old-cmdecho (setvar "CMDECHO" old-cmdecho))
    (vla-endundomark (vla-get-activedocument (vlax-get-acad-object)))
    (if (and msg (not (wcmatch (strcat "*" msg "*") "*Cancel*,*Quit*")))
      (princ (strcat "\nError: " msg))
    )
    (princ)
  )

  ;; Save state and start undo mark
  (setq old-cmdecho (getvar "CMDECHO"))
  (setvar "CMDECHO" 0)
  (vla-startundomark (vla-get-activedocument (vlax-get-acad-object)))

  ;; Prompt user to select MTEXT entities
  (princ "\nSelect MTEXT objects to combine:")
  (setq ss (ssget '((0 . "MTEXT"))))

  (if (and ss (> (sslength ss) 1))
    (progn
      (setq lst '())
      (setq i 0)
      
      ;; Gather entities and their Y insertion coordinates
      (while (< i (sslength ss))
        (setq ent (ssname ss i))
        (setq pt (cdr (assoc 10 (entget ent))))
        (setq lst (cons (list ent (cadr pt)) lst))
        (setq i (1+ i))
      )
      
      ;; Sort entities from top to bottom (highest Y coordinate to lowest Y)
      (setq sortedEnts (vl-sort lst '(lambda (a b) (> (cadr a) (cadr b)))))
      
      (setq combinedText "")
      (setq i 0)
      
      ;; Build combined text string in correct top-to-bottom order
      (foreach item sortedEnts
        (setq ent (car item))
        (setq obj (vlax-ename->vla-object ent))
        (setq textString (vla-get-TextString obj))
        
        (if (= i 0)
          (setq firstObj obj
                combinedText textString)
          (setq combinedText (strcat combinedText "\\P" textString))
        )
        (setq i (1+ i))
      )
      
      ;; Update the top-most MTEXT entity with the combined string
      (vla-put-TextString firstObj combinedText)
      
      ;; Delete the remaining source MTEXT entities
      (foreach item (cdr sortedEnts)
        (vla-delete (vlax-ename->vla-object (car item)))
      )
      
      (princ (strcat "\nSuccessfully combined " (itoa (sslength ss)) " MTEXT entities from top to bottom."))
    )
    (princ "\nAt least 2 MTEXT objects must be selected.")
  )

  ;; Restore settings and cleanup
  (vla-endundomark (vla-get-activedocument (vlax-get-acad-object)))
  (setvar "CMDECHO" old-cmdecho)
  (princ)
)

(princ "\nType COMBINEMENTEXT to run.")
(princ)