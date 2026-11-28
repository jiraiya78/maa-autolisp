;;; =========================================================================
;;; File:        SelectText.lsp
;;; Command:     stt
;;; Description: Selects TEXT/MTEXT on the current layout whose content matches a
;;;              search pattern (default Area*,*m2).
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

(defun C:stt (/ SS txt)
  (setq txt (getstring "\nSearch Text for Terms: ")) ;hit enter for defult options.
  (if (eq txt "")
    (setq txt "Area*,*m2") ;set defult search options here
  )
  (if (setq SS (ssget "_X" (list '(0 . "*TEXT") (cons 1 txt) (cons 410 (getvar 'ctab)))))
    (sssetfirst nil ss)
    (prompt (strcat "\nText doesn't contain " txt))
  )
  (princ)
)