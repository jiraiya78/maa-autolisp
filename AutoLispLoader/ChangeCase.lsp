;;; =========================================================================
;;; File:        ChangeCase.lsp
;;; Command:     TCASE
;;; Description: Converts selected TEXT, MTEXT, or block attributes
;;;              to uppercase or lowercase.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

(defun c:TCASE (/ ss i ename elist txt val typ)
  (princ "\nSelect Text, MText, or Attributes to change case: ")
  
  ;; Get selection set of text objects
  (if (setq ss (ssget '((0 . "TEXT,MTEXT,INSERT"))))
    (progn
      (initget "Upper Lower")
      (setq typ (getkword "\nConvert to [Upper/Lower] <Upper>: "))
      (if (null typ) (setq typ "Upper"))

      (setq i 0)
      (repeat (sslength ss)
        (setq ename (ssname ss i))
        (setq elist (entget ename))
        
        ;; Handle Block Attributes
        (if (= (cdr (assoc 0 elist)) "INSERT")
          (progn
            (setq ename (entnext ename))
            (while (and ename (= (cdr (assoc 0 (entget ename))) "ATTRIB"))
              (process-text ename typ)
              (setq ename (entnext ename))
            )
          )
          ;; Handle standard Text and MText
          (process-text ename typ)
        )
        (setq i (1+ i))
      )
      (princ (strcat "\nSuccessfully updated " (itoa i) " objects."))
    )
    (princ "\nNo valid text objects selected.")
  )
  (princ)
)

;; Helper function to modify the entity
(defun process-text (en t-type / el v)
  (setq el (entget en))
  (setq v (cdr (assoc 1 el)))
  (if (= t-type "Upper")
    (setq v (strcase v))
    (setq v (strcase v t))
  )
  (entmod (subst (cons 1 v) (assoc 1 el) el))
  (entupd en)
)