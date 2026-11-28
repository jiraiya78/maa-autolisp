;;; =========================================================================
;;; File:        Goto.lsp
;;; Command:     goto
;;; Description: Switches to a layout tab by entering its tab-order number.
;;; Author:      Alan H
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

(defun C:goto (/ x alllayouts laynum num)

  (setq num (getint "\nEnter tab number"))
  (setq	alllayouts
	 (vla-get-Layouts
	   (vla-get-activedocument (vlax-get-acad-object))
	 )
  )
  (SETQ LAYNUM 0)
  (vlax-for x alllayouts
    (Setq laynum (+ 1 laynum))
  )					;total number of layouts

  (if (> num laynum)
    (setq num (- laynum 1))
  )
  (vlax-for lay	alllayouts
    (if	(= num (vla-get-taborder lay))
      (setvar "ctab" (vla-get-name lay))
    )					; if
  )					; for
)					; defun
