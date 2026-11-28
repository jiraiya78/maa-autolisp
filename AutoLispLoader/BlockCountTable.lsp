;;; =========================================================================
;;; File:        BlockCountTable.lsp
;;; Command:     BLKTABLE
;;; Description: Generates a table of selected blocks with preview, name,
;;;              and quantity; groups dynamic blocks; optional CSV export.
;;; Version:     1.3
;;; Date:        28-11-2026
;;; =========================================================================

===

(vl-load-com)

(defun BLKTABLE:GetEffectiveName (ent / obj result)
  (setq obj (vlax-ename->vla-object ent))
  (if (vlax-property-available-p obj 'EffectiveName)
    (progn
      (setq result
        (vl-catch-all-apply
          'vla-get-EffectiveName
          (list obj)
        )
      )
      (if (vl-catch-all-error-p result)
        (cdr (assoc 2 (entget ent)))
        result
      )
    )
    (cdr (assoc 2 (entget ent)))
  )
)

(defun c:BLKTABLE
  ( / *error* old-osm old-cmd old-clayer
       ss i ent bname key data lst sorted item
       pt scale row-h tbl-obj
       acadobj doc spc blk-def result
       blk-name blk-count row-y
       preview-size name-w qty-w
       tbl-pt txt-h r c
       sel-flag kw csv-ans csv-file fh dwg-path dwg-dir dwg-base
       undo-started )

  ;; --------------------------------------------------------------------------
  ;; Error handler
  ;; --------------------------------------------------------------------------
  (defun *error* (msg)
    (if (and undo-started doc)
      (progn
        (vl-catch-all-apply 'vla-EndUndoMark (list doc))
        (setq undo-started nil)
      )
    )
    (if old-osm (setvar "OSMODE" old-osm))
    (if old-cmd (setvar "CMDECHO" old-cmd))
    (if old-clayer (setvar "CLAYER" old-clayer))
    (if (and msg
             (not (wcmatch (strcase msg) "*CANCEL*,*QUIT*,*BREAK*")))
      (princ (strcat "\nError: " msg))
    )
    (princ)
  )

  ;; --------------------------------------------------------------------------
  ;; Save state
  ;; --------------------------------------------------------------------------
  (setq old-osm    (getvar "OSMODE")
        old-cmd    (getvar "CMDECHO")
        old-clayer (getvar "CLAYER")
        undo-started nil
        doc nil)
  (setvar "CMDECHO" 0)

  ;; --------------------------------------------------------------------------
  ;; Remembered scale
  ;; --------------------------------------------------------------------------
  (if (or (not *BLKTABLE-SCALE*) (not (numberp *BLKTABLE-SCALE*))
          (<= *BLKTABLE-SCALE* 0.0))
    (setq *BLKTABLE-SCALE* 1.0)
  )
  (setq scale *BLKTABLE-SCALE*)

  ;; --------------------------------------------------------------------------
  ;; Optional scale change, then select blocks
  ;; --------------------------------------------------------------------------
  (setq sel-flag T)
  (while sel-flag
    (initget "S")
    (setq kw
      (getkword
        (strcat
          "\nSelect blocks to list [Scale="
          (rtos scale 2 3)
          " / S to change] <continue>: "
        )
      )
    )
    (if (= kw "S")
      (progn
        (setq result
          (getreal
            (strcat "\nTable scale factor <" (rtos scale 2 3) ">: ")
          )
        )
        (if (and result (> result 0.0))
          (setq scale result
                *BLKTABLE-SCALE* result)
          (setq scale *BLKTABLE-SCALE*)
        )
      )
      (setq sel-flag nil)
    )
  )

  (princ "\nSelect blocks to list: ")
  (setq ss (ssget '((0 . "INSERT"))))

  (if (not ss)
    (princ "\nNo blocks selected.")
    (progn
      ;; ----------------------------------------------------------------------
      ;; Tally by effective block name. Each item is:
      ;; (UPPERCASE-KEY ORIGINAL-NAME COUNT)
      ;; ----------------------------------------------------------------------
      (setq i 0
            lst nil)

      (repeat (sslength ss)
        (setq ent   (ssname ss i)
              bname (BLKTABLE:GetEffectiveName ent)
              key   (strcase bname)
              data  (assoc key lst))

        (if data
          (setq lst
            (subst
              (list key (cadr data) (1+ (caddr data)))
              data
              lst
            )
          )
          (setq lst (cons (list key bname 1) lst))
        )
        (setq i (1+ i))
      )

      ;; Sort alphabetically by case-insensitive key
      (setq sorted
        (vl-sort lst
          '(lambda (a b) (< (car a) (car b)))
        )
      )

      ;; ----------------------------------------------------------------------
      ;; Prompt for insertion point
      ;; ----------------------------------------------------------------------
      (setq pt (getpoint "\nPick table insertion point (top-left): "))

      (if pt
        (progn
          ;; ------------------------------------------------------------------
          ;; Set up drawing and start undo group
          ;; ------------------------------------------------------------------
          (setq acadobj (vlax-get-acad-object)
                doc     (vla-get-ActiveDocument acadobj)
                spc     (vla-get-ModelSpace doc))

          (vla-StartUndoMark doc)
          (setq undo-started T)

          ;; Dimensions in drawing units
          (setq preview-size (* 8.0 scale)
                name-w       (* 40.0 scale)
                qty-w        (* 15.0 scale)
                row-h        (* 10.0 scale)
                txt-h        (* 3.0 scale)
                tbl-pt       (vlax-3d-point pt))

          ;; Create table: one header row plus one row per block type
          (setq tbl-obj
            (vla-AddTable
              spc
              tbl-pt
              (1+ (length sorted))
              3
              row-h
              name-w
            )
          )
          (vla-put-RegenerateTableSuppressed tbl-obj :vlax-true)

          ;; Column widths
          (vla-SetColumnWidth tbl-obj 0 preview-size)
          (vla-SetColumnWidth tbl-obj 1 name-w)
          (vla-SetColumnWidth tbl-obj 2 qty-w)

          ;; Text height and alignment for every cell
          (setq r 0)
          (repeat (1+ (length sorted))
            (setq c 0)
            (repeat 3
              (vla-SetCellTextHeight tbl-obj r c txt-h)
              (vla-SetCellAlignment tbl-obj r c acMiddleCenter)
              (setq c (1+ c))
            )
            (setq r (1+ r))
          )

          ;; Header row
          (vla-SetText tbl-obj 0 0 "Block")
          (vla-SetText tbl-obj 0 1 "Name")
          (vla-SetText tbl-obj 0 2 "Qty")

          ;; ------------------------------------------------------------------
          ;; Data rows: use native block table cells
          ;; ------------------------------------------------------------------
          (setq row-y 1)
          (foreach item sorted
            (setq blk-name  (cadr item)
                  blk-count (caddr item))

            (vla-SetText tbl-obj row-y 1 blk-name)
            (vla-SetText tbl-obj row-y 2 (itoa blk-count))

            ;; Get the block definition by its effective name
            (setq blk-def
              (vl-catch-all-apply
                'vla-Item
                (list (vla-get-Blocks doc) blk-name)
              )
            )

            (if (vl-catch-all-error-p blk-def)
              (princ
                (strcat "\nBlock definition not found: " blk-name)
              )
              (progn
                ;; Set the table cell's block reference.
                ;; AutoFit is enabled so the block is fitted to the cell.
                (setq result
                  (vl-catch-all-apply
                    'vla-SetBlockTableRecordId
                    (list
                      tbl-obj
                      row-y
                      0
                      (vla-get-ObjectID blk-def)
                      :vlax-true
                    )
                  )
                )
                (if (vl-catch-all-error-p result)
                  (princ
                    (strcat
                      "\nCould not set block preview for: "
                      blk-name
                      ". This AutoCAD version may not support block table cells."
                    )
                  )
                )
              )
            )

            (setq row-y (1+ row-y))
          )

          ;; Finish table regeneration and undo group
          (vla-put-RegenerateTableSuppressed tbl-obj :vlax-false)
          (vla-Update tbl-obj)
          (vla-EndUndoMark doc)
          (setq undo-started nil)

          (princ
            (strcat
              "\nTable created with "
              (itoa (length sorted))
              " block type(s)."
            )
          )

          ;; ------------------------------------------------------------------
          ;; Optional CSV export
          ;; ------------------------------------------------------------------
          (initget "Yes No")
          (setq csv-ans
            (getkword "\nExport as CSV? [Yes/No] <No>: ")
          )

          (if (= csv-ans "Yes")
            (progn
              (setq dwg-path
                (strcat (getvar "DWGPREFIX") (getvar "DWGNAME"))
              )

              (if (and dwg-path
                       (not
                         (wcmatch
                           (strcase (getvar "DWGNAME"))
                           "DRAWING*.DWG"
                         )
                       )
                       (findfile dwg-path))
                (setq dwg-dir  (getvar "DWGPREFIX")
                      dwg-base (vl-filename-base (getvar "DWGNAME"))
                      csv-file (strcat dwg-dir dwg-base ".csv"))
                (setq csv-file
                  (getfiled "Save CSV" "BlockCount.csv" "csv" 1)
                )
              )

              (if csv-file
                (progn
                  (setq fh (open csv-file "w"))
                  (if fh
                    (progn
                      (write-line "Block Name,Qty" fh)
                      (foreach item sorted
                        (write-line
                          (strcat
                            "\""
                            (vl-string-subst "\"\"" "\"" (cadr item))
                            "\","
                            (itoa (caddr item))
                          )
                          fh
                        )
                      )
                      (close fh)
                      (setq fh nil)
                      (princ (strcat "\nCSV written: " csv-file))
                      (startapp
                        "explorer.exe"
                        (strcat "/select,\"" csv-file "\"")
                      )
                    )
                    (princ "\nCould not open CSV file for writing.")
                  )
                )
              )
            )
          )
        )
        (princ "\nTable creation cancelled.")
      )
    )
  )

  ;; Restore system variables
  (if old-osm (setvar "OSMODE" old-osm))
  (if old-cmd (setvar "CMDECHO" old-cmd))
  (if old-clayer (setvar "CLAYER" old-clayer))
  (princ)
)

(princ "\nBLKTABLE loaded. Type BLKTABLE to run.")
(princ)
