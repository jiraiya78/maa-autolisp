;;; =========================================================================
;;; File:        deletesolid.lsp
;;; Command:     DelSolids
;;; Description: Deletes all SOLID and 3DSOLID entities in the drawing within a single
;;;              undo group.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

(vl-load-com)

(defun c:DelSolids ( / *error* doc ss idx ename cnt old_cmdecho undo_open )

  (defun *error* ( msg )
    (if old_cmdecho (setvar "CMDECHO" old_cmdecho))
    (if (and undo_open doc)
      (vla-endundomark doc)
    )
    (if (and msg (not (wcmatch (strcase msg) "*CANCEL*,*EXIT*,*QUIT*")))
      (princ (strcat "\nError: " msg))
    )
    (princ)
  )

  (setq doc (vla-get-activedocument (vlax-get-acad-object)))
  (setq old_cmdecho (getvar "CMDECHO"))
  (setvar "CMDECHO" 0)

  (vla-startundomark doc)
  (setq undo_open T)

  ;; Use "SOLID" for 2D solids only, "3DSOLID" for 3D solids only,
  ;; or "SOLID,3DSOLID" to delete both.
  (setq ss (ssget "_X" '((0 . "SOLID,3DSOLID"))))

  (if ss
    (progn
      (setq idx 0
            cnt (sslength ss))
      (repeat cnt
        (setq ename (ssname ss idx))
        (if (and ename (entget ename))
          (vla-delete (vlax-ename->vla-object ename))
        )
        (setq idx (1+ idx))
      )
      (princ (strcat "\nDeleted " (itoa cnt) " solid object(s)."))
    )
    (princ "\nNo SOLID or 3DSOLID objects found in the drawing.")
  )

  (vla-endundomark doc)
  (setq undo_open nil)
  (setvar "CMDECHO" old_cmdecho)
  (princ)
)

(princ "\nLoaded DELSOLIDS. Type DELSOLIDS to run.")
(princ)
