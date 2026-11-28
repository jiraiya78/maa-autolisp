;;; =========================================================================
;;; File:        ucsx90.lsp
;;; Command:     UCSX90, UX
;;; Description: Toggles UCS between World and a 90-degree rotation about the
;;;              X-axis; UX is a short alias.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

(defun c:UCSX90 ()
  ;; Turn off command echoing for a cleaner command line
  (setvar "CMDECHO" 0)
  
  (if (or (not *ucs-temp-state*) (= *ucs-temp-state* "WORLD"))
    ;; If it's normal (or first run), rotate UCS 90 degrees around X
    (progn
      (command "_.UCS" "_X" "90")
      (setq *ucs-temp-state* "ROTATED")
      (princ "\nUCS rotated 90 degrees around X-axis.")
    )
    ;; Otherwise, restore UCS back to World standard
    (progn
      (command "_.UCS" "_World")
      (setq *ucs-temp-state* "WORLD")
      (princ "\nUCS restored to World.")
    )
  )
  
  (setvar "CMDECHO" 1)
  (princ) ; Quiet exit
)

;; Optional alias: Type "UX" to run the command quickly
(defun c:UX () (c:UCSX90))