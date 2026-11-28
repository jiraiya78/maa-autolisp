;;; =========================================================================
;;; File:        Reverse Layer Lock.lsp
;;; Command:     revlock
;;; Description: Toggles the lock state of every layer (locked becomes unlocked and vice versa).
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================
(defun c:revlock (/ l)
(vlax-for l (vla-get-layers (vla-get-activedocument (vlax-get-acad-object)))
 (vla-put-lock l (if (vl-position (vla-get-lock l) '(:vlax-true)) :vlax-false :vlax-true )
 )
)
(c:cs)(c:cs)
(princ)
)(vl-load-com)