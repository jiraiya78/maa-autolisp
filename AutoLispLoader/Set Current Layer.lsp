;;; =========================================================================
;;; File:        Set Current Layer.lsp
;;; Command:     CD
;;; Description: Sets the current layer from a selection when all selected objects
;;;              share one layer; refuses if multiple layers are selected.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

(defun c:CD (/ ss ent laylist)
  (setq ss (ssget "_I")) ; use pre-selection if available
  (if (not ss)
    (setq ss (ssget)) ; prompt for selection if none
  )

  (if ss
    (progn
      (setq laylist '())
      (repeat (sslength ss)
        (setq ent (ssname ss 0))
        (ssdel ent ss) ; remove processed entity
        (setq lay (cdr (assoc 8 (entget ent)))) ; get layer name
        (if (not (member lay laylist))
          (setq laylist (cons lay laylist))
        )
      )

      (cond
        ((= (length laylist) 1)
         (command "_.LAYER" "_Set" (car laylist) "") ; set as current layer
         (princ (strcat "\nLayer \"" (car laylist) "\" set as current."))
        )
        (T
         (princ "\nSelected objects are on multiple layers. No change made.")
        )
      )
    )
    (princ "\nNo selection made.")
  )
  (princ)
)
