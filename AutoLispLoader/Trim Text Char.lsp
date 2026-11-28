;;; =========================================================================
;;; File:        Trim Text Char.lsp
;;; Command:     TrimT
;;; Description: Trims a specified number of characters from the start or end of
;;;              selected TEXT and MTEXT objects.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

(defun c:TrimT ( / ss trimDir charCount i ent ename etype txt newTxt)
  (prompt "\nSelect TEXT or MTEXT objects to trim: ")
  (setq ss (ssget '((0 . "TEXT,MTEXT"))))

  (if ss
    (progn
      ;; Ask whether to trim from start or end
      (initget "Start End")
      (setq trimDir (getkword "\nTrim from [Start/End]? <Start>: "))
      (if (null trimDir) (setq trimDir "Start"))

      ;; Ask how many characters to trim
      (setq charCount (getint "\nEnter number of characters to trim: "))
      (if (and charCount (> charCount 0))
        (progn
          (setq i 0)
          (while (< i (sslength ss))
            (setq ename (ssname ss i))
            (setq ent (entget ename))
            (setq etype (cdr (assoc 0 ent)))
            (cond
              ((or (equal etype "TEXT") (equal etype "MTEXT"))
               (setq txt (cdr (assoc 1 ent)))
               (if (>= (strlen txt) charCount)
                 (setq newTxt
                   (if (equal trimDir "Start")
                     (substr txt (+ 1 charCount))
                     (substr txt 1 (- (strlen txt) charCount))
                   )
                 )
                 (setq newTxt "") ; if text shorter than trim count
               )
               ;; update entity
               (entmod (subst (cons 1 newTxt) (assoc 1 ent) ent))
               (entupd ename)
              )
            )
            (setq i (1+ i))
          )
          (princ "\nText trimming completed.")
        )
        (prompt "\nInvalid character count.")
      )
    )
    (prompt "\nNo valid TEXT or MTEXT selected.")
  )
  (princ)
)
