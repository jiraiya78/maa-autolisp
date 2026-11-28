;;; =========================================================================
;;; File:        Flat.LSP
;;; Command:     flat
;;; Description: Flattens all non-xref block entities to elevation 0 by moving them
;;;              through extreme Z offsets.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

(defun c:flat ( / doc org )
   (setq doc (vla-get-activedocument (vlax-get-acad-object))
         org (vlax-3D-point 0 0 0)
   )
   (vlax-for blk (vla-get-blocks doc)
       (if (= :vlax-false (vla-get-isxref blk))
           (vlax-for obj blk
               (if (vlax-write-enabled-p obj)
                   (foreach elv '(1e99 -1e99) (vla-move obj org (vlax-3D-point 0 0 elv)))
               )
           )
       )
   )
   (vla-regen doc acallviewports)
   (prompt "\n--> Flattening Process Completed <--")
   (princ)
)
(vl-load-com) 
(prompt "\n======================================")
(prompt "\n|| Flat LISP by unknown             ||")
(prompt "\n======================================")
(prompt "\n--> Type FLAT to start.")
(princ)
