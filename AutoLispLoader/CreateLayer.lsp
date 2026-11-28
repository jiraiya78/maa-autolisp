;;; =========================================================================
;;; File:        CreateLayer.lsp
;;; Command:     clay
;;; Description: Creates service layers from a predefined data list via a DCL dialog,
;;;              with linetype loading and auto-recovery (VLA/entmake).
;;; Author:      M. Azri Afifi
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

;; ----------------------------------------------------------
;; 1. PASTE YOUR EXCEL DATA LIST HERE
;; Format: (Group LayerName Color Linetype Lineweight Plot)
;; ----------------------------------------------------------
(setq *APP:LayerData*
  '(
("COMMON"	"0-TitleBlock"	7	Continuous	-3	1	)
("COMMON"	"0-LayoutBlock"	8	"Continuous"	-3	1	)
("COMMON"	"Defpoint"	86	"Continuous"	-3	0	)
						
("COMMON ELECTRICAL"	"0-ES-Text"	3	"Continuous"	-3	1	)
("COMMON ELECTRICAL"	"0-ES-Text-Legend"	7	"Continuous"	-3	1	)
("COMMON ELECTRICAL"	"0-ES-Schematic"	3	"Continuous"	-3	1	)
("COMMON ELECTRICAL"	"0-ES-StandardDetails"	3	"Continuous"	-3	1	)
("COMMON ELECTRICAL"	"0-ES-AreaCalculation"	5	"Continuous"	-3	1	)
						
("LIGHTING"	"0-ES-Lighting"	1	"Continuous"	-3	1	)
("LIGHTING"	"0-ES-LightingCircuit"	130	"Continuous"	-3	1	)
("LIGHTING"	"0-ES-Text"	7	"Continuous"	-3	1	)
						
("POWER"	"0-ES-Power"	5	"Continuous"	-3	1	)
("POWER"	"0-ES-PowerCircuit"	130	"Continuous"	-3	1	)
("POWER"	"0-ES-Switchboard"	5	"Continuous"	-3	1	)
("POWER"	"0-ES-Text"	7	"Continuous"	-3	1	)
						
("TELCO"	"0-ES-Tel"	3	"Continuous"	-3	1	)
("TELCO"	"0-ES-TelTrunking"	40	"Continuous"	-3	1	)
("TELCO"	"0-ES-Text"	7	"Continuous"	-3	1	)
						
("SINGLE LINE DIAGRAM"	"0-ES-SingleLineDiagram"	1	"Continuous"	-3	1	)
("SINGLE LINE DIAGRAM"	"0-ES-SingleLineDiagramText"	7	"Continuous"	-3	1	)
						
("External lighting"	"0-ES-StreetLighting"	240	"Continuous"	-3	1	)
("External lighting"	"0-ES-StreetLightingText"	7	"Continuous"	-3	1	)
("External lighting"	"0-ES-StreetLightingCable"	240	"Continuous"	-3	1	)
("External lighting"	"0-ES-StreetLightingSubmainCable"	240	"Continuous"	-3	1	)
("External lighting"	"0-ES-StreetLightingFeederPillar"	240	"Continuous"	-3	1	)
						
("TNB Reticulation"	"0-ES-TNB-400A"	130	"DASHDOT"	-3	1	)
("TNB Reticulation"	"0-ES-TNB-800A"	10	"CENTER2"	-3	1	)
("TNB Reticulation"	"0-ES-TNB-FP"	240	"Continuous"	-3	1	)
("TNB Reticulation"	"0-ES-TNB-TEXT"	7	"Continuous"	-3	1	)
						
("CCTV"	"AVE-CCTV"	5	"Continuous"	-3	1	)
("CCTV"	"AVE-CCTV-TEXT"	7	"Continuous"	-3	1	)

   )
)

(defun c:clay (/ dcl_file file_handle dcl_id status groups grp_list cur_grp_items selected_indices sel_str idx item lname success attempts ltype)
  (vl-load-com)

  ;; --------------------------------------------------------
  ;; 1. Process & Group Layer Data
  ;; --------------------------------------------------------
  (setq groups '())
  (foreach item *APP:LayerData*
    (setq grp (car item))
    (if (not (assoc grp groups))
      (setq groups (append groups (list (cons grp (list item)))))
      (setq groups (mapcar '(lambda (g)
                              (if (equal (car g) grp)
                                (cons grp (append (cdr g) (list item)))
                                g))
                           groups))
    )
  )
  
  (setq grp_list (mapcar 'car groups))

  ;; --------------------------------------------------------
  ;; 2. Create Compact Inline DCL
  ;; --------------------------------------------------------
  (setq dcl_file (vl-filename-mktemp "compact_layer_creator.dcl"))
  (setq file_handle (open dcl_file "w"))

  (write-line "compact_layer_creator : dialog {" file_handle)
  (write-line "  label = \"Service Layer Creator\";" file_handle)
  (write-line "  : column {" file_handle)
  
  ;; Category Selector Dropdown
  (write-line "    : popup_list {" file_handle)
  (write-line "      label = \"Select Service Group:\";" file_handle)
  (write-line "      key = \"pop_groups\";" file_handle)
  (write-line "      width = 35;" file_handle)
  (write-line "    }" file_handle)

  ;; Scrollable Layer Listbox
  (write-line "    : boxed_column {" file_handle)
  (write-line "      label = \"Layers in Selected Group (Ctrl / Shift to Multi-Select)\";" file_handle)
  (write-line "      : list_box {" file_handle)
  (write-line "        key = \"lst_layers\";" file_handle)
  (write-line "        height = 10;" file_handle)
  (write-line "        width = 45;" file_handle)
  (write-line "        multiple_select = true;" file_handle)
  (write-line "      }" file_handle)
  
  ;; Quick Selection Buttons
  (write-line "      : row {" file_handle)
  (write-line "        : button { key = \"btn_grp_all\"; label = \"Select Group\"; }" file_handle)
  (write-line "        : button { key = \"btn_grp_none\"; label = \"Clear Group\"; }" file_handle)
  (write-line "      }" file_handle)
  (write-line "    }" file_handle)

  (write-line "    ok_cancel;" file_handle)
  (write-line "  }" file_handle)
  (write-line "}" file_handle)
  (close file_handle)

  ;; --------------------------------------------------------
  ;; 3. Dialog Control & Callbacks
  ;; --------------------------------------------------------
  (setq dcl_id (load_dialog dcl_file))
  (if (not (new_dialog "compact_layer_creator" dcl_id))
    (progn (princ "\nError loading DCL.") (exit))
  )

  ;; Populate Group Dropdown
  (start_list "pop_groups")
  (mapcar 'add_list grp_list)
  (end_list)

  ;; Helper to Update Listbox when Dropdown changes
  (defun update_layer_list (grp_idx)
    (setq cur_grp_items (cdr (nth grp_idx groups)))
    (start_list "lst_layers")
    (mapcar '(lambda (x) (add_list (nth 1 x))) cur_grp_items)
    (end_list)
    (set_group_selection "ALL")
  )

  (defun set_group_selection (mode)
    (setq idx 0 sel_str "")
    (if (equal mode "ALL")
      (progn
        (repeat (length cur_grp_items)
          (setq sel_str (strcat sel_str (itoa idx) " "))
          (setq idx (1+ idx))
        )
        (set_tile "lst_layers" sel_str)
      )
      (set_tile "lst_layers" "")
    )
  )

  (update_layer_list 0)

  (action_tile "pop_groups" "(update_layer_list (atoi $value))")
  (action_tile "btn_grp_all" "(set_group_selection \"ALL\")")
  (action_tile "btn_grp_none" "(set_group_selection \"NONE\")")

  (action_tile "accept"
    "(progn
       (setq sel_str (get_tile \"lst_layers\"))
       (done_dialog 1)
     )"
  )
  (action_tile "cancel" "(done_dialog 0)")

  (setq status (start_dialog))
  (unload_dialog dcl_id)
  (vl-file-delete dcl_file)

  ;; --------------------------------------------------------
  ;; 4. Build Layers with Pre-check, Linetype Loading & Retry
  ;; --------------------------------------------------------
  (if (and (= status 1) (/= sel_str ""))
    (progn
      (setq selected_indices (read (strcat "(" sel_str ")")))
      (foreach i selected_indices
        (setq item (nth i cur_grp_items))
        (setq lname (nth 1 item))
        (setq ltype (vl-string-trim "\"" (vl-prin1-to-string (nth 3 item))))
        
        ;; Ensure linetype is loaded into drawing before creating layer
        (if (not (tblsearch "LTYPE" ltype))
          (vl-catch-all-apply 'vla-load (list (vla-get-Linetypes (vla-get-ActiveDocument (vlax-get-acad-object))) ltype "acad.lin"))
        )

        (setq success nil)
        (setq attempts 0)
        
        ;; Attempt creation and verify via tblsearch, looping up to 5 times
        (while (and (not success) (< attempts 5))
          (Safe:CreateLayer lname (nth 2 item) ltype (nth 4 item) (nth 5 item))
          (if (tblsearch "LAYER" lname)
            (setq success T)
            (setq attempts (1+ attempts))
          )
        )
        
        (if success
          (princ (strcat "\nCreated/Updated: " lname))
          (princ (strcat "\nError: Failed to create layer: " lname))
        )
      )
      (princ "\nLayer creation complete.")
    )
    (princ "\nNo layers created or cancelled.")
  )
  (princ)
)

;; Bulletproof Layer Creator Function using ActiveX/VLA + Entmake fallback
(defun Safe:CreateLayer ( name color ltype lnwt plot / acadDoc layers layerObj entData )
  (setq acadDoc (vla-get-ActiveDocument (vlax-get-acad-object)))
  (setq layers (vla-get-Layers acadDoc))
  
  ;; Try via ActiveX first (most reliable across versions)
  (if (vl-catch-all-error-p
        (vl-catch-all-apply 'vla-item (list layers name))
      )
    (progn
      (setq layerObj (vl-catch-all-apply 'vla-add (list layers name)))
      (if (not (vl-catch-all-error-p layerObj))
        (progn
          (vl-catch-all-apply 'vla-put-Color (list layerObj color))
          (vl-catch-all-apply 'vla-put-Linetype (list layerObj (if (tblsearch "LTYPE" ltype) ltype "Continuous")))
          (vl-catch-all-apply 'vla-put-Lineweight (list layerObj lnwt))
          (vl-catch-all-apply 'vla-put-PlotStyleName (list layerObj "Normal"))
          (vl-catch-all-apply 'vla-put-Plottable (list layerObj (if (= plot 1) :vlax-true :vlax-false)))
        )
      )
    )
    ;; If layer exists, update properties via entmod
    (progn
      (setq entData
        (list
          '(000 . "LAYER")
          '(100 . "AcDbSymbolTableRecord")
          '(100 . "AcDbLayerTableRecord")
          (cons 002 name)
          (cons 006 (if (tblsearch "LTYPE" ltype) ltype "Continuous"))
          (cons 062 color)
          (cons 290 plot)
          (cons 370 lnwt)
        )
      )
      (entmod (cons (cons -1 (tblobjname "LAYER" name)) entData))
    )
  )
)
