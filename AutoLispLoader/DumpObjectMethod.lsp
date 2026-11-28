;;; =========================================================================
;;; File:        DumpObjectMethod.lsp
;;; Command:     VDumpIt, DumpIt
;;; Description: Dumps VLA methods/properties (VDumpIt) or DXF group codes (DumpIt) for
;;;              selected entities to the text screen.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

(defun C:VDumpIt (/ ent)
  (while (setq ent (car (entsel "\nSelect Entity to Dump")))
    (vlax-Dump-Object (vlax-Ename->Vla-Object ent) t)
  )
  (textscr)
  (princ)
)
;;----------------------------------------------------------------------------;;
;; Dump all DXF Group Data             
(defun C:DumpIt (/ ent)
  (while (setq ent (car (entsel "\nSelect Entity to Dump")))
    (mapcar 'print (entget ent '( "*")))
  )
  (textscr)
  (princ)
)
