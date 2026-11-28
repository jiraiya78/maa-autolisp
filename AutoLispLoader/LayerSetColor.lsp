;;; =========================================================================
;;; File:        LayerSetColor.lsp
;;; Command:     setc
;;; Description: Changes the layer color when all selected objects share the same layer;
;;;              prompts for an ACI color number (1-255).
;;; Author:      Mohd Azri
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

(defun c:setc ( / ss i obj layerName color allSameLayer)
  (setq ss (ssget)) ; Get selection set

  (if ss
    (progn
      (setq i 0
            obj (ssname ss 0)
            layerName (cdr (assoc 8 (entget obj)))
            allSameLayer T
      )

      (while (and allSameLayer (< i (sslength ss)))
        (setq obj (ssname ss i))
        (if (/= (cdr (assoc 8 (entget obj))) layerName)
          (setq allSameLayer nil)
        )
        (setq i (1+ i))
      )

      (if allSameLayer
        (progn
          (setq color (getint "\nEnter new color number for the layer (1-255): "))
          (if (and color (>= color 1) (<= color 255))
            (progn
              (command "_.LAYER" "_C" color layerName "") ; Set color
              (princ (strcat "\nLayer \"" layerName "\" color set to " (itoa color) "."))
            )
            (princ "\nInvalid color number.")
          )
        )
        (princ "\nSelected objects are not on the same layer.")
      )
    )
    (princ "\nNo objects selected.")
  )
  (princ)
)
