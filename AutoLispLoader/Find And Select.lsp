;;; =========================================================================
;;; File:        Find And Select.lsp
;;; Command:     FSC
;;; Description: Finds and grips TEXT/MTEXT on the current layout whose content contains
;;;              a user-entered full or partial string.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

(defun C:FSC (/ str ss) ; = Find String(s) by Content
  (setq str (getstring "\nYour [full or partial] string content to search for: "))
  (if (setq ss (ssget "_I" (list (cons 0 "*TEXT") (cons 1 (strcat "*" str "*")) (cons 410 (getvar 'ctab)))))
    (sssetfirst nil ss); select/highlight/grip
  ); if
); defun
