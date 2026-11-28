;;; =========================================================================
;;; File:        RenameLayer.lsp
;;; Command:     RNL
;;; Description: Renames the layer of a selected object to a user-specified new name.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================
(defun C:RNL (/ *error* getent doc ent ss old new cmde)

  (defun *error* (errmsg)
    (if (not (wcmatch errmsg "Function cancelled,quit / exit abort,console break"))
      (princ (strcat "\nError: " errmsg))
    )
    (if ent (redraw ent 4)) ; un-highlight
    (vla-endundomark doc)
    (princ)
  )

  (defun getent ()
    (while (not ent)
      (setq ent (car (entsel "\nSelect object to rename its layer: ")))
    )
  )

  (setq doc (vla-get-activedocument (vlax-get-acad-object)))
  (vla-startundomark doc)

  ;; Selection filtering
  (while
    (not
      (and
        (cond
          ( (and
              (setq ss (ssget "_I")) ; pre-selected object
              (= (sslength ss) 1)   ; ensure strictly single selection
            )
            (setq ent (ssname ss 0))
          )
          ( (ssget "_I") ; multiple pre-selected objects
            (sssetfirst nil) ; clear selection
            (getent) ; prompt single select
          )
          ((getent)) ; single user selection
        )
        (setq old (cdr (assoc 8 (entget ent))))
      )
    )
    (setq ent nil)
    (prompt "\nInvalid selection. Try again.")
  )

  (sssetfirst nil) ; un-select
  (redraw ent 3)   ; highlight target object

  (prompt (strcat "\nCurrent layer: " old))
  (prompt "\nEdit layer name in Text Editor [do not use Full Editor].")
  (princ)

  ;; Lee Mac / Kent Cooper Lisped dialog input loop
  (while
    (not
      (and
        (setq new (lisped old)) ; pre-populates input box with 'old' layer name and selects all
        (setq new (vl-string-trim " " new))
        (/= new "")
        (or (= (strcase new) (strcase old)) (not (tblsearch "layer" new)))
      )
    )
    (alert
      (cond
        ((= new "") "Empty string or only space(s) not allowed.\nYou must supply a layer name.")
        ((/= (strcase new) (strcase old)) (strcat "Layer \"" new "\" already exists."))
      )
    )
  )

  ;; Rename execution
  (if (/= (strcase new) (strcase old))
    (progn
      (setq cmde (getvar 'cmdecho))
      (setvar 'cmdecho 0)
      (command "._-LAYER" "_R" old new "")
      (setvar 'cmdecho cmde)
      (prompt (strcat "\nLayer \"" old "\" renamed to \"" new "\"."))
    )
    (prompt (strcat "\nLayer name \"" old "\" retained."))
  )

  (redraw ent 4) ; un-highlight
  (vla-endundomark doc)
  (princ)
)

(vl-load-com)
(prompt "\nType RNL to Rename Object Layer.")
(princ)