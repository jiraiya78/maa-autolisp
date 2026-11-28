;;; =========================================================================
;;; File:        Delete Bad Page Setup.lsp
;;; Command:     deletebadps
;;; Description: Deletes a named plot configuration (page setup) from the current
;;;              drawing after prompting for its name.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

(defun c:deletebadps ()
  (vl-load-com)
  (or *acadobj* (setq *acadobj* (vlax-get-acad-object)))
  (or *doc* (setq *doc* (vla-get-ActiveDocument *acadobj*)))
  (setq pc (vla-get-PlotConfigurations *doc*))

  ;; Replace this with the name of the invalid page setup
	(setq badname (getstring T "\nEnter the name of the invalid page setup to delete: "))
  ;(setq badname "INVALID_SETUP")

  (if (vl-catch-all-error-p
        (vl-catch-all-apply 'vla-item (list pc badname))
      )
    (princ (strcat "\nPage setup \"" badname "\" not found."))
    (progn
      (vla-delete (vla-item pc badname))
      (princ (strcat "\nDeleted page setup: " badname))
    )
  )
  (princ)
)
