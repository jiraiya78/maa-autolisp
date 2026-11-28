;;; =========================================================================
;;; File:        QuickBlock.lsp
;;; Command:     QUICKBLOCK
;;; Description: Creates a named block from a selection via DCL dialog, with
;;;              optional redefine of an existing block definition.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================
(vl-load-com)

;; Main Command Function
(defun c:QUICKBLOCK ( / *error* ss pnt blkName reDef dclId tempPath cmdecho_bak)

  ;; -------------------------------------------------------------------
  ;; Local Error Handler
  ;; -------------------------------------------------------------------
  (defun *error* (msg)
    (if (and msg (not (wmember (strcase msg) '("FUNCTION CANCELLED" "QUIT / EXIT ABORT" "CANCEL"))))
      (princ (strcat "\nError: " msg))
      (princ "\nCommand cancelled.")
    )
    (if cmdecho_bak (setvar "CMDECHO" cmdecho_bak))
    (if (and tempPath (findfile tempPath))
      (vl-file-delete tempPath)
    )
    (vla-EndUndoMark (vla-get-ActiveDocument (vlax-get-acad-object)))
    (princ)
  )

  ;; -------------------------------------------------------------------
  ;; Helper Function: Write and display inline DCL dialog
  ;; -------------------------------------------------------------------
  (defun get-block-name-dcl ( / fname file id res inputName)
    (setq fname (vl-filename-mktemp "QuickBlock" nil ".dcl"))
    (setq tempPath fname)
    
    (setq file (open fname "w"))
    (write-line "quickblock_dialog : dialog {" file)
    (write-line "  label = \"Quick Block Creation\";" file)
    (write-line "  spacer;" file)
    (write-line "  : edit_box {" file)
    (write-line "    label = \"Block Name:\";" file)
    (write-line "    key = \"eb_name\";" file)
    (write-line "    edit_width = 30;" file)
    (write-line "    auto_select = true;" file)
    (write-line "  }" file)
    (write-line "  spacer;" file)
    (write-line "  : row {" file)
    (write-line "    : button {" file)
    (write-line "      label = \"OK\";" file)
    (write-line "      key = \"accept\";" file)
    (write-line "      is_default = true;" file)
    (write-line "      width = 12;" file)
    (write-line "      fixed_width = true;" file)
    (write-line "    }" file)
    (write-line "    : button {" file)
    (write-line "      label = \"Cancel\";" file)
    (write-line "      key = \"cancel\";" file)
    (write-line "      is_cancel = true;" file)
    (write-line "      width = 12;" file)
    (write-line "      fixed_width = true;" file)
    (write-line "    }" file)
    (write-line "  }" file)
    (write-line "}" file)
    (close file)

    (setq id (load_dialog fname))
    (if (not (new_dialog "quickblock_dialog" id))
      (progn
        (unload_dialog id)
        (if (findfile fname) (vl-file-delete fname))
        (exit)
      )
    )

    ;; Force keyboard focus & cursor into the edit box (Mode 2)
    (mode_tile "eb_name" 2)

    ;; Key actions:
    ;; Binding "eb_name" ensures hitting ENTER inside the input box triggers OK
    (action_tile "eb_name" "(setq inputName $value) (done_dialog 1)")
    (action_tile "accept"  "(setq inputName (get_tile \"eb_name\")) (done_dialog 1)")
    (action_tile "cancel"  "(done_dialog 0)")

    (setq res (start_dialog))
    (unload_dialog id)
    (if (findfile fname) (vl-file-delete fname))

    (if (= res 1)
      (vl-string-trim " \t" inputName)
      nil
    )
  )

  ;; -------------------------------------------------------------------
  ;; Command Body
  ;; -------------------------------------------------------------------
  (vla-StartUndoMark (vla-get-ActiveDocument (vlax-get-acad-object)))

  ;; 1. User selects entities
  (prompt "\nSelect objects to convert into block: ")
  (setq ss (ssget))
  (if (not ss)
    (progn
      (princ "\nNo objects selected.")
      (exit)
    )
  )

  ;; 2. Select Insertion Base Point
  (setq pnt (getpoint "\nSpecify block base point: "))
  (if (not pnt) (exit))

  ;; 3. Get Block Name via inline DCL
  (setq blkName (get-block-name-dcl))
  (if (or (null blkName) (= blkName ""))
    (progn
      (princ "\nNo valid block name provided.")
      (exit)
    )
  )

  ;; 4. Check if Block Name already exists
  (setq reDef "Y")
  (if (tblsearch "BLOCK" blkName)
    (progn
      (initget "Yes No")
      (setq reDef (getkword (strcat "\nBlock \"" blkName "\" already exists. Redefine it? [Yes/No] <No>: ")))
      (if (or (null reDef) (= reDef "No"))
        (progn
          (princ "\nOperation cancelled.")
          (exit)
        )
      )
    )
  )

  ;; 5. Create / Redefine Block
  (setq cmdecho_bak (getvar "CMDECHO"))
  (setvar "CMDECHO" 0)

  (if (= reDef "Yes")
    (command "-BLOCK" blkName "Y" pnt ss "")
    (command "-BLOCK" blkName pnt ss "")
  )

  ;; Insert block back at base point
  (command "-INSERT" blkName pnt 1 1 0)

  (setvar "CMDECHO" cmdecho_bak)
  (vla-EndUndoMark (vla-get-ActiveDocument (vlax-get-acad-object)))
  
  (princ (strcat "\nSuccessfully created block: " blkName))
  (princ)
)

(princ "\nType QUICKBLOCK to run.")
(princ)