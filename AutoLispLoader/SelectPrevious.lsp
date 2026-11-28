;;; =========================================================================
;;; File:        SelectPrevious.lsp
;;; Command:     SR
;;; Description: Re-selects the previous selection set (P) and grips the objects.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================
(defun c:SR (/ ss)
  (setq ss (ssget "_p"))
  (sssetfirst nil ss)
  (princ)
)