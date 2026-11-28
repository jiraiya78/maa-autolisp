;;; =========================================================================
;;; File:        BlockAndEntitiesColor.lsp
;;; Command:     CBEC
;;; Description: Changes colors of selected entities and block contents,
;;;              with nested-block scope and optional ByBlock content mode.
;;; Version:     1.7
;;; Date:        28-11-2026
;;; =========================================================================

(vl-load-com)

(if (not *BCC_Color*)    (setq *BCC_Color*    "7"))
(if (not *BCC_Target*)   (setq *BCC_Target*   "1"))   ;; 1 = nested, 0 = selection only
(if (not *BCC_ByBlock*)  (setq *BCC_ByBlock*  "0"))   ;; 1 = block contents -> ByBlock

;; ---------------------------------------------------------------- DCL swatch
(defun _BCC_UpdateColorTile (clr / x y)
  (setq x (dimx_tile "ib_color") y (dimy_tile "ib_color"))
  (if (and x y clr)
    (progn (start_image "ib_color") (fill_image 0 0 x y (atoi clr)) (end_image))
  )
)

;; ---------------------------------------------------------------- Color picker
(defun _BCC_SelectColor ( / newColor )
  (setq newColor (acad_colordlg (atoi *BCC_Color*)))
  (cond
    ((null newColor) (princ "\nColor selection canceled."))
    ((or (= newColor 0) (= newColor 256))
     (alert "Invalid Selection: Color cannot be 'ByLayer' or 'ByBlock'.\nPlease select a standard color (1-255).")
     (_BCC_UpdateColorTile *BCC_Color*))
    (t (setq *BCC_Color* (itoa newColor))
       (_BCC_UpdateColorTile *BCC_Color*))
  )
)

;; ---------------------------------------------------------------- Inline DCL
(defun _BCC_GenerateDCL ( / path f )
  (setq path (strcat (getvar "TEMPPREFIX") "BlockColorChanger.dcl"))
  (setq f (open path "w"))
  (write-line "BlockColorDlg : dialog { label = \"Change Entity & Block Colors Pro\";" f)
  (write-line "  : boxed_column { label = \"Target Color Selection\";" f)
  (write-line "    : row {" f)
  (write-line "      : text { label = \"Select New Color:\"; width = 18; }" f)
  (write-line "      : image_button { key = \"ib_color\"; width = 8; height = 1.2; color = 7; }" f)
  (write-line "    }" f)
  (write-line "  }" f)
  (write-line "  : boxed_column { label = \"Operation Scope (For Blocks)\";" f)
  (write-line "    : radio_button { key = \"rb_all\";  label = \"Change Selected Blocks AND their Nested Sub-Blocks\"; }" f)
  (write-line "    : radio_button { key = \"rb_root\"; label = \"Change Selected Items/References Only\"; }" f)
  (write-line "  }" f)
  (write-line "  : boxed_column { label = \"Block Contents Mode\";" f)
  (write-line "    : toggle { key = \"cb_byblock\"; label = \"Set entities INSIDE blocks to ByBlock (inherit reference color)\"; }" f)
  (write-line "  }" f)
  (write-line "  spacer;" f)
  (write-line "  : row {" f)
  (write-line "    : button { key = \"accept\"; label = \"Proceed to Select...\"; is_default = true; fixed_width = true; width = 18; }" f)
  (write-line "    : button { key = \"cancel\"; label = \"Cancel\"; is_cancel = true; fixed_width = true; width = 12; }" f)
  (write-line "  }" f)
  (write-line "}" f)
  (close f)
  path
)

;; ---------------------------------------------------------------- AcCmColor factory
(defun _BCC_AcCmColor (clr / ver acm)
  (setq ver (substr (getvar "ACADVER") 1 2))
  (setq acm (vl-catch-all-apply 'vlax-create-object
              (list (strcat "AutoCAD.AcCmColor." ver))))
  (if (or (null acm) (vl-catch-all-error-p acm))
    nil
    (progn
      (cond
        ((= clr 0)   (vla-SetColorMethod acm 193))
        ((= clr 256) (vla-SetColorMethod acm 192))
        (t           (vla-SetColorMethod acm 195)
                     (vla-put-ColorIndex acm clr)))
      acm)
  )
)

;; ---------------------------------------------------------------- \C stripping
(defun _BCC_StripColorCodes (str / res i len)
  (setq res "" i 1 len (strlen str))
  (while (<= i len)
    (if (and (<= (+ i 1) len)
             (wcmatch (strcase (substr str i 2)) "\\C"))
      (progn
        (setq i (+ i 2))
        (while (and (<= i len) (/= (substr str i 1) ";"))
          (setq i (1+ i)))
        (setq i (1+ i)))
      (progn
        (setq res (strcat res (substr str i 1)))
        (setq i (1+ i))))
  )
  res
)

(defun _BCC_StripColorOverrides (obj / txt newtxt)
  (setq txt (vl-catch-all-apply 'vla-get-TextString (list obj)))
  (if (and txt (= (type txt) 'STR) (vl-string-search "\\" txt))
    (progn
      (setq newtxt (_BCC_StripColorCodes txt))
      (if (and newtxt (/= newtxt txt))
        (vl-catch-all-apply 'vla-put-TextString (list obj newtxt))
      )
    )
  )
)

;; ---------------------------------------------------------------- Universal color apply
(defun _BCC_ApplyColor (obj clr / oName acm ename)
  (if obj
    (progn
      (setq oName (vla-get-ObjectName obj))
      (setq ename (vlax-vla-object->ename obj))
      (cond

        ;; --- MLeader ---
        ((= oName "AcDbMLeader")
         (vl-catch-all-apply 'vla-put-color (list obj clr))
         (setq acm (_BCC_AcCmColor 0))
         (if acm
           (progn
             (vl-catch-all-apply 'vla-put-LeaderLineColor (list obj acm))
             (vl-catch-all-apply 'vla-put-TextColor       (list obj acm))
             (vlax-release-object acm)))
         (_BCC_StripColorOverrides obj)
        )

        ;; --- Dimensions & Legacy Leaders ---
        ((or (= oName "AcDbLeader") (wcmatch oName "AcDb*Dimension*"))
         (vl-catch-all-apply 'vla-put-color (list obj clr))
         ;; Use safe command call without bad quoting
         (if ename
           (vl-catch-all-apply
             'eval
             (list '(command "_.dimoverride" "DIMCLRD" 0 "DIMCLRE" 0 "DIMCLRT" 0 "" ename ""))
           )
         )
        )

        ;; --- Plain MText ---
        ((= oName "AcDbMText")
         (vl-catch-all-apply 'vla-put-color (list obj clr))
         (_BCC_StripColorOverrides obj)
        )

        ;; --- Everything else ---
        (t (vl-catch-all-apply 'vla-put-color (list obj clr)))
      )
    )
  )
  obj
)

;; ---------------------------------------------------------------- Block-def walker
(defun _BCC_ProcessBlockDef (blkName targetColor visited / blkObj subObj subName upperName)
  (setq upperName (strcase blkName))
  (if (not (member upperName visited))
    (progn
      (setq visited (cons upperName visited))
      (if (not (vl-catch-all-error-p
                 (vl-catch-all-apply 'vla-item (list (vla-get-blocks *doc*) blkName))))
        (progn
          (setq blkObj (vla-item (vla-get-blocks *doc*) blkName))
          (vlax-for subObj blkObj
            (if (vlax-write-enabled-p subObj)
              (progn
                (_BCC_ApplyColor subObj targetColor)
                (if (= (vla-get-ObjectName subObj) "AcDbBlockReference")
                  (progn
                    (setq subName (vla-get-EffectiveName subObj))
                    (setq visited (_BCC_ProcessBlockDef subName targetColor visited))
                  )
                )
              )
            )
          )
        )
      )
    )
  )
  visited
)

;; ---------------------------------------------------------------- Executor
(defun _BCC_ExecuteChanges (ss / targetColor contentsColor processNested byblock
                              i ent vlaObj oName bName)
  (setq targetColor   (atoi *BCC_Color*))
  (setq byblock       (= *BCC_ByBlock* "1"))
  (setq contentsColor (if byblock 0 targetColor))
  (setq processNested (= *BCC_Target* "1"))
  (setq *doc* (vla-get-activedocument (vlax-get-acad-object)))

  (vla-StartUndoMark *doc*)

  (setq i 0)
  (while (< i (sslength ss))
    (setq ent    (ssname ss i))
    (setq vlaObj (vlax-ename->vla-object ent))
    (setq oName  (vla-get-ObjectName vlaObj))

    (_BCC_ApplyColor vlaObj targetColor)

    (if (= oName "AcDbBlockReference")
      (progn
        (if (= (vla-get-HasAttributes vlaObj) :vlax-true)
          (foreach att (vlax-invoke vlaObj 'GetAttributes)
            (_BCC_ApplyColor att targetColor)))

        (if processNested
          (progn
            (setq bName (vla-get-EffectiveName vlaObj))
            (_BCC_ProcessBlockDef bName contentsColor nil)))
      )
    )
    (setq i (1+ i))
  )

  (vla-EndUndoMark *doc*)
  (vla-Regen *doc* acActiveViewport)
  (princ
    (strcat "\nUpdated selected entities/blocks. Reference color: " *BCC_Color*
            (if byblock ", block contents set to ByBlock (0)." ".")))
)

;; ---------------------------------------------------------------- Command
(defun c:CBEC ( / dclPath dclId dlgResult ss )
  (setq dclPath (_BCC_GenerateDCL))
  (setq dclId (load_dialog dclPath))
  (if (not (new_dialog "BlockColorDlg" dclId))
    (progn (princ "\nError loading DCL dialog.") (exit))
  )

  (_BCC_UpdateColorTile *BCC_Color*)
  (set_tile "rb_all"      (if (= *BCC_Target*  "1") "1" "0"))
  (set_tile "rb_root"     (if (= *BCC_Target*  "0") "1" "0"))
  (set_tile "cb_byblock"  *BCC_ByBlock*)

  (action_tile "ib_color"   "(_BCC_SelectColor)")
  (action_tile "rb_all"     "(setq *BCC_Target* \"1\")")
  (action_tile "rb_root"    "(setq *BCC_Target* \"0\")")
  (action_tile "cb_byblock" "(setq *BCC_ByBlock* $value)")
  (action_tile "accept"     "(done_dialog 1)")
  (action_tile "cancel"     "(done_dialog 0)")

  (setq dlgResult (start_dialog))
  (unload_dialog dclId)
  (vl-file-delete dclPath)

  (if (= dlgResult 1)
    (progn
      (princ "\nSelect entities (Blocks, Lines, Text, MText, Leaders, Dimensions): ")
      (setq ss (ssget))
      (if ss
        (_BCC_ExecuteChanges ss)
        (princ "\nNo entities selected.")
      )
    )
    (princ "\nOperation cancelled.")
  )
  (princ)
)

(princ "\nLoaded Entity & Block Color Changer v1.7. Type CBEC to run.")
(princ)