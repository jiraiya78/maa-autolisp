;;; =========================================================================
;;; File:        ForceDetachXref.lsp
;;; Command:     FDX
;;; Description: Lists DWG xrefs, images, PDFs, DWFs, and DGNs in a multi-select dialog,
;;;              then force-erases instances and detaches them.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

(vl-load-com)

(defun c:FDX ( / doc refList selectedRefs item)
  (setq doc (vla-get-activedocument (vlax-get-acad-object)))

  ;; 1. Fetch all external references (DWG, Images, PDFs, DWFs, DGNs)
  (setq refList (get-all-references doc))

  (if (not refList)
    (prompt "\n[FDX] No external references found in current drawing.")
    (progn
      ;; 2. Display DCL dialog
      (setq selectedRefs (show-ref-dcl refList))

      ;; 3. Process selected references
      (if selectedRefs
        (progn
          (vla-startundomark doc)
          (setvar "CMDECHO" 0)
          
          (foreach item selectedRefs
            ;; item format: ("DISPLAY_STRING" "TYPE" "NAME")
            (force-detach-ref (cadr item) (caddr item) doc)
          )
          
          (vla-endundomark doc)
          (setvar "CMDECHO" 1)
          (prompt (strcat "\n[FDX] Processed " (itoa (length selectedRefs)) " reference(s)."))
        )
        (prompt "\n[FDX] Operation cancelled or no references selected.")
      )
    )
  )
  (princ)
)

;;; -------------------------------------------------------------------- ;;;
;;; Helper: Gather ALL External References (DWGs, Images, Underlays)    ;;;
;;; -------------------------------------------------------------------- ;;;
(defun get-all-references (doc / lst dwgs imgs pdfs dwfs dgns item)
  ;; 1. DWG Xrefs
  (vlax-for blk (vla-get-blocks doc)
    (if (and (= (vla-get-isxref blk) :vlax-true)
             (= (vla-get-islayout blk) :vlax-false))
      (setq dwgs (cons (vla-get-name blk) dwgs))
    )
  )

  ;; 2. Raster Images (JPG, PNG, TIF, BMP, etc.)
  (setq imgs (get-dict-entries "ACAD_IMAGE_DICT"))

  ;; 3. PDF Underlays
  (setq pdfs (get-dict-entries "ACAD_PDFDEFINITIONS"))

  ;; 4. DWF Underlays
  (setq dwfs (get-dict-entries "ACAD_DWFDEFINITIONS"))

  ;; 5. DGN Underlays
  (setq dgns (get-dict-entries "ACAD_DGNDEFINITIONS"))

  ;; Format into structured list: (("DISPLAY_NAME" "TYPE" "ACTUAL_NAME") ...)
  (foreach item dwgs (setq lst (cons (list (strcat "[DWG]   " item) "DWG" item) lst)))
  (foreach item imgs (setq lst (cons (list (strcat "[IMAGE] " item) "IMAGE" item) lst)))
  (foreach item pdfs (setq lst (cons (list (strcat "[PDF]   " item) "PDF" item) lst)))
  (foreach item dwfs (setq lst (cons (list (strcat "[DWF]   " item) "DWF" item) lst)))
  (foreach item dgns (setq lst (cons (list (strcat "[DGN]   " item) "DGN" item) lst)))

  ;; Sort alphabetically by display name
  (if lst
    (vl-sort lst '(lambda (a b) (< (car a) (car b))))
    nil
  )
)

;;; -------------------------------------------------------------------- ;;;
;;; Helper: Extract Reference Names from Dictionary                      ;;;
;;; -------------------------------------------------------------------- ;;;
(defun get-dict-entries (dictName / dict item lst)
  (if (setq dict (dictsearch (namedobjdict) dictName))
    (foreach item dict
      (if (= (car item) 3)
        (setq lst (cons (cdr item) lst))
      )
    )
  )
  lst
)

;;; -------------------------------------------------------------------- ;;;
;;; Helper: Inline DCL Creation & Multi-Selection Handler                ;;;
;;; -------------------------------------------------------------------- ;;;
(defun show-ref-dcl (ref-list / dcl-file file dcl-id result sel-str i all-str display-names)
  (setq display-names (mapcar 'car ref-list))

  ;; Build string of all indices for 'Select All'
  (setq i 0 all-str "")
  (repeat (length display-names)
    (setq all-str (strcat all-str (itoa i) " ")
          i (1+ i))
  )
  (setq all-str (vl-string-trim " " all-str))

  ;; Create temporary DCL file
  (setq dcl-file (vl-filename-mktemp "ref_select.dcl"))
  (setq file (open dcl-file "w"))

  ;; Write DCL Code
  (write-line "ref_picker_dlg : dialog {" file)
  (write-line "  label = \"Force Detach External References\";" file)
  (write-line "  : column {" file)
  (write-line "    : list_box {" file)
  (write-line "      key = \"ref_list\";" file)
  (write-line "      label = \"Select Reference(s) to Delete & Detach:\";" file)
  (write-line "      multiple_select = true;" file)
  (write-line "      width = 52;" file)
  (write-line "      height = 15;" file)
  (write-line "    }" file)
  (write-line "    : row {" file)
  (write-line "      : button { key = \"btn_all\"; label = \"Select All\"; width = 12; }" file)
  (write-line "      : button { key = \"btn_none\"; label = \"Clear All\"; width = 12; }" file)
  (write-line "    }" file)
  (write-line "  }" file)
  (write-line "  spacer;" file)
  (write-line "  ok_cancel;" file)
  (write-line "}" file)
  (close file)

  ;; Display Dialog
  (setq dcl-id (load_dialog dcl-file))
  (if (new_dialog "ref_picker_dlg" dcl-id)
    (progn
      (start_list "ref_list")
      (mapcar 'add_list display-names)
      (end_list)

      (action_tile "btn_all" "(set_tile \"ref_list\" all-str)")
      (action_tile "btn_none" "(set_tile \"ref_list\" \"\")")
      (action_tile "accept" "(setq sel-str (get_tile \"ref_list\")) (done_dialog 1)")
      (action_tile "cancel" "(done_dialog 0)")

      (setq result (start_dialog))
      (unload_dialog dcl-id)
    )
  )

  ;; Delete temp file
  (if (findfile dcl-file) (vl-file-delete dcl-file))

  ;; Return list of selected reference sublists
  (if (and (= result 1) sel-str (/= sel-str ""))
    (mapcar '(lambda (idx) (nth idx ref-list)) (read (strcat "(" sel-str ")")))
    nil
  )
)

;;; -------------------------------------------------------------------- ;;;
;;; Helper: Force Delete Placed Instances & Detach Reference Definition  ;;;
;;; -------------------------------------------------------------------- ;;;
(defun force-detach-ref (type refName doc / lockedLayers layer ss i obj entType)
  ;; 1. Temporarily unlock all locked layers
  (vlax-for layer (vla-get-layers doc)
    (if (= (vla-get-lock layer) :vlax-true)
      (progn
        (setq lockedLayers (cons layer lockedLayers))
        (vla-put-lock layer :vlax-false)
      )
    )
  )

  ;; 2. Find and erase placed drawing instances based on reference type
  (cond
    ;; --- DWG External Reference ---
    ((= type "DWG")
     (if (setq ss (ssget "X" (list '(0 . "INSERT") (cons 2 refName))))
       (repeat (setq i (sslength ss))
         (setq obj (vlax-ename->vla-object (ssname ss (setq i (1- i)))))
         (vl-catch-all-apply 'vla-delete (list obj))
       )
     )
     (vl-cmdf "._-XREF" "_Detach" refName)
    )

    ;; --- Raster Image (JPG, PNG, TIF, BMP) ---
    ((= type "IMAGE")
     (if (setq ss (ssget "X" '((0 . "IMAGE"))))
       (repeat (setq i (sslength ss))
         (setq obj (vlax-ename->vla-object (ssname ss (setq i (1- i)))))
         (if (and (not (vl-catch-all-error-p (vl-catch-all-apply 'vla-get-Name (list obj))))
                  (= (strcase (vla-get-Name obj)) (strcase refName)))
           (vl-catch-all-apply 'vla-delete (list obj))
         )
       )
     )
     (vl-cmdf "._-IMAGE" "_Detach" refName)
    )

    ;; --- PDF / DWF / DGN Underlays ---
    ((member type '("PDF" "DWF" "DGN"))
     (setq entType (strcat type "UNDERLAY"))
     (if (setq ss (ssget "X" (list (cons 0 entType))))
       (repeat (setq i (sslength ss))
         (setq obj (vlax-ename->vla-object (ssname ss (setq i (1- i)))))
         (if (and (not (vl-catch-all-error-p (vl-catch-all-apply 'vla-get-Name (list obj))))
                  (= (strcase (vla-get-Name obj)) (strcase refName)))
           (vl-catch-all-apply 'vla-delete (list obj))
         )
       )
     )
     (cond
       ((= type "PDF") (vl-cmdf "._-PDF" "_Detach" refName))
       ((= type "DWF") (vl-cmdf "._-DWF" "_Detach" refName))
       ((= type "DGN") (vl-cmdf "._-DGN" "_Detach" refName))
     )
    )
  )

  (prompt (strcat "\n[FDX] Force detached [" type "]: " refName))

  ;; 3. Restore locked layers
  (foreach layer lockedLayers
    (vla-put-lock layer :vlax-true)
  )
)

(princ "\nLoaded. Type 'FDX' to force delete and detach external references.")
(princ)
