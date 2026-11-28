;;; =========================================================================
;;; File:        LayerState.lsp
;;; Command:     SAVE-TEMP-LAYERSTATE, RESTORE-TEMP-LAYERSTATE, LSS, LSR
;;; Description: Saves or restores a drawing-named temporary layer state (exported to
;;;              %TEMP%); aliases LSS and LSR.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

;; ====================================================================
;; Command 1: SAVE-TEMP-LAYERSTATE
;; Saves the current layer state using the drawing name + "_TEMP"
;; ====================================================================
(defun c:SAVE-TEMP-LAYERSTATE ( / dwgName stateName exportPath tempDir)
  (vl-load-com)
  
  ;; Get current drawing name without extension
  (setq dwgName (vl-filename-base (getvar "DWGNAME")))
  (setq stateName (strcat dwgName "_TEMP"))
  
  ;; Get temp folder path and build full file path for exported state
  (setq tempDir (getenv "TEMP"))
  (setq exportPath (strcat tempDir "\\" stateName ".las"))
  
  ;; Delete existing layer state of same name if present, then save current state
  (if (layerstate-has stateName)
    (layerstate-delete stateName)
  )
  
  ;; Save state with all layer properties (mask 255 = all layer properties)
  (if (layerstate-save stateName 255 nil)
    (progn
      ;; Export to temp disk file so it persists across sessions
      (layerstate-export stateName exportPath)
      (princ (strcat "\n[SUCCESS] Layer state saved as '" stateName "' to " exportPath))
    )
    (princ "\n[ERROR] Failed to save layer state.")
  )
  (princ)
)

;; ====================================================================
;; Command 2: RESTORE-TEMP-LAYERSTATE
;; Restores the temporary layer state associated with the drawing name
;; ====================================================================
(defun c:RESTORE-TEMP-LAYERSTATE ( / dwgName stateName exportPath tempDir)
  (vl-load-com)
  
  ;; Get current drawing name without extension
  (setq dwgName (vl-filename-base (getvar "DWGNAME")))
  (setq stateName (strcat dwgName "_TEMP"))
  
  ;; Get temp folder path
  (setq tempDir (getenv "TEMP"))
  (setq exportPath (strcat tempDir "\\" stateName ".las"))
  
  ;; Check if layer state exists in drawing or in temp file
  (cond
    ;; Case 1: Layer state is already inside the current drawing session
    ((layerstate-has stateName)
     (layerstate-restore stateName nil) ; Passed 'nil' for current viewport/modelspace
     (command-s "_.REGEN")
     (princ (strcat "\n[SUCCESS] Layer state '" stateName "' restored from drawing.")))
    
    ;; Case 2: Layer state file exists on disk (e.g. after reopening drawing)
    ((findfile exportPath)
     (layerstate-import exportPath 1) ; Passed '1' to allow overwriting existing definitions
     (layerstate-restore stateName nil) ; Passed 'nil' for current viewport/modelspace
     (command-s "_.REGEN")
     (princ (strcat "\n[SUCCESS] Layer state imported and restored from " exportPath)))
    
    ;; Case 3: No layer state found
    (t
     (princ (strcat "\n[WARNING] No temporary layer state found for '" dwgName "'.")))
  )
  (princ)
)

;; Optional short command aliases
(defun c:LSS () (c:SAVE-TEMP-LAYERSTATE))
(defun c:LSR () (c:RESTORE-TEMP-LAYERSTATE))
