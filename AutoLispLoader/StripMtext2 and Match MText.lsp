;;; =========================================================================
;;; File:        StripMtext2 and Match MText.lsp
;;; Command:     STRIPM, MATCHM
;;; Description: STRIPM cleans MText formatting via regex; MATCHM copies format
;;;              properties from a source MText to destination MText objects.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

(defun c:STRIPM (/ ss i ent data str)
  (if (setq ss (ssget '((0 . "MTEXT"))))
    (progn
      (setq i 0)
      (repeat (sslength ss)
        (setq ent (ssname ss i)
              data (entget ent)
              str (cdr (assoc 1 data)))
        
        ;; Use Regex to strip formatting codes
        (setq str (StripMTextCodes str))
        
        (entmod (subst (cons 1 str) (assoc 1 data) data))
        (setq i (1+ i))
      )
      (princ (strcat "\nCleaned " (itoa i) " MText objects."))
    )
  )
  (princ)
)

;; Helper function using VBScript Regex for cleaning
(defun StripMTextCodes (str / regex)
  (setq regex (vlax-get-or-create-object "VBScript.RegExp"))
  (vlax-put-property regex "IgnoreCase" :vlax-true)
  (vlax-put-property regex "Global" :vlax-true)
  ;; Pattern to find MText formatting tags
  (vlax-put-property regex "Pattern" "\\\\(\\\\|[\\\\[{]|\\|[;]|[a-zA-Z].*?;|P|S.*?|U[+].*?;|[^;]*?;)|[{}]")
  (setq str (vlax-invoke-method regex "Replace" str ""))
  (vlax-release-object regex)
  str
)

(defun c:MATCHM (/ src src_data dest ss i dest_data)
  (setq src (car (entsel "\nSelect Source MText (format to copy): ")))
  (if (and src (= (cdr (assoc 0 (entget src))) "MTEXT"))
    (progn
      (setq src_data (entget src))
      (princ "\nSelect destination MText objects: ")
      (if (setq ss (ssget '((0 . "MTEXT"))))
        (progn
          (setq i 0)
          (repeat (sslength ss)
            (setq dest (ssname ss i)
                  dest_data (entget dest))
            ;; Update Height (40), Layer (8), and Style (7)
            (setq dest_data (subst (assoc 40 src_data) (assoc 40 dest_data) dest_data))
            (setq dest_data (subst (assoc 8 src_data) (assoc 8 dest_data) dest_data))
            (setq dest_data (subst (assoc 7 src_data) (assoc 7 dest_data) dest_data))
            (entmod dest_data)
            (setq i (1+ i))
          )
        )
      )
    )
    (princ "\nError: Source must be MText.")
  )
  (princ)
)