;;; =========================================================================
;;; File:        Create New Layer.lsp
;;; Command:     CreateNewLayer
;;; Description: Prompts for a layer name and color (1-255), creates the layer if it
;;;              does not exist, and sets it as the current layer.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

(defun c:CreateNewLayer ( / layName colorCode layData)
  ;; Prompt for layer name
  (setq layName (getstring "\nEnter new layer name: "))

  ;; Prompt for color code (must be a number between 1 and 255)
  (setq colorCode (getint "\nEnter color number (1-255): "))

  ;; Validate color code range
  (if (and (>= colorCode 1) (<= colorCode 255))
    (progn
      ;; Check if layer exists
      (if (tblsearch "LAYER" layName)
        (progn
          (prompt (strcat "\nLayer \"" layName "\" already exists."))
          ;; Still set as current if it exists
          (setvar 'clayer layName)
          (prompt (strcat "\nLayer \"" layName "\" is now the current layer."))
        )
        (progn
          ;; Create layer definition
          (setq layData (entmakex
            (list
              (cons 0 "LAYER")
              (cons 100 "AcDbSymbolTableRecord")
              (cons 100 "AcDbLayerTableRecord")
              (cons 2 layName)
              (cons 70 0)
              (cons 62 colorCode) ; Color
              (cons 6 "Continuous") ; Linetype
            )
          ))

          ;; Confirm creation and set current layer
          (if layData
            (progn
              (prompt (strcat "\nLayer \"" layName "\" created with color " (itoa colorCode) "."))
              (setvar 'clayer layName)
              (prompt (strcat "\nLayer \"" layName "\" is now the current layer."))
            )
            (prompt "\nError: Layer creation failed.")
          )
        )
      )
    )
    (prompt "\nInvalid color number. Must be between 1 and 255.")
  )

  (princ)
)
