;;; =========================================================================
;;; File:        BatchXrefReplacer.lsp
;;; Command:     BatchXrefReplacer
;;; Description: Batch replaces and renames Xref definitions in closed
;;;              drawings using ObjectDBX, with progress feedback (v6.4).
;;; Author:      Mohd Azri
;;; Version:     6.4
;;; Date:        28-11-2026
;;; =========================================================================

(defun c:BatchXrefReplacer (/ *error* dcl_id temp_dcl fn action drawings_to_process 
                              selected_indices current_dwg old_name new_path folder 
                              new_blk_name target_files b_start temp_f first_idx x_list
                              total_files current_idx progress_pct)
  (vl-load-com)
  
  ;; --- Session Memory Initialization ---
  (if (or (not *BatchXref_LastFolder*) (= *BatchXref_LastFolder* ""))
    (setq *BatchXref_LastFolder* (getvar "MYDOCUMENTS"))
  )

  (defun *error* (msg)
    ;; Clean up progress bar on error
    (if acet-ui-progress-done (acet-ui-progress-done))
    (if (and dcl_id (> dcl_id 0)) (unload_dialog dcl_id))
    (if (and temp_dcl (findfile temp_dcl)) (vl-file-delete temp_dcl))
    (if (not (wcmatch (strcase msg t) "*break,*cancel*,*exit*"))
      (princ (strcat "\n[ERROR] " msg))
    )
    (princ)
  )

  ;; --- Create Inline DCL ---
  (setq temp_dcl (vl-filename-mktemp "batchxref.dcl"))
  (setq fn (open temp_dcl "w"))
  (write-line "batch_xref : dialog { label = \"Batch Xref Replacer v6.4\"; width = 95;" fn)
  (write-line "  : row {" fn)
    (write-line "    : column { label = \"1. Drawing List (Hold Ctrl/Shift to multi-select)\";" fn)
    (write-line "      : list_box { key = \"file_list\"; width = 60; height = 15; multiple_select = true; }" fn)
    (write-line "      : button { key = \"btn_add\"; label = \"Load Folder (Select any file)...\"; }" fn)
    (write-line "    }" fn)
    (write-line "    : column { label = \"2. Xref Settings\";" fn)
    (write-line "      : text { label = \"Target Xref Name:\"; }" fn)
    (write-line "      : edit_box { key = \"old_xref\"; edit_width = 30; }" fn)
    (write-line "      : button { key = \"btn_scan\"; label = \"Scan Highlighted for Xrefs...\"; }" fn)
    (write-line "      : spacer { height = 1; }" fn)
    (write-line "      : text { label = \"Replacement File:\"; }" fn)
    (write-line "      : edit_box { key = \"new_xref\"; edit_width = 30; }" fn)
    (write-line "      : button { key = \"btn_pick_new\"; label = \"Browse New File...\"; }" fn)
    (write-line "    }" fn)
  (write-line "  }" fn)
  (write-line "  : text { key = \"status_msg\"; label = \"Status: Ready\"; }" fn) 
  (write-line "  : row { : spacer { width = 40; } : button { key = \"btn_exec\"; label = \"EXECUTE BATCH\"; is_default = true; width = 20; } : button { key = \"cancel\"; label = \"Close\"; is_cancel = true; } }" fn)
  (write-line "}" fn)
  (write-line "xref_selector : dialog { label = \"Select Xref\"; : list_box { key = \"xref_list\"; width = 50; height = 10; } : row { : button { key = \"btn_sel_ok\"; label = \"OK\"; is_default = true; } : button { key = \"cancel\"; label = \"Cancel\"; is_cancel = true; } } }" fn)
  (close fn)

  (setq dcl_id (load_dialog temp_dcl))

  (setq action 2) 
  (while (>= action 2)
    (if (not (new_dialog "batch_xref" dcl_id)) (exit))
    
    (if (and drawings_to_process (> (length drawings_to_process) 0))
      (progn 
        (start_list "file_list") 
        (mapcar 'add_list (mapcar 'vl-filename-base drawings_to_process)) 
        (end_list)
        (set_tile "status_msg" (strcat "Status: " (itoa (length drawings_to_process)) " files loaded. Use Ctrl/Shift to pick specific drawings."))
      )
    )
    
    (if old_name (set_tile "old_xref" old_name))
    (if new_path (set_tile "new_xref" new_path))
    (if selected_indices (set_tile "file_list" selected_indices))

    (action_tile "btn_add" "(done_dialog 2)") 
    (action_tile "btn_scan" "(setq selected_indices (get_tile \"file_list\")) (done_dialog 3)") 
    (action_tile "btn_pick_new" "(setq selected_indices (get_tile \"file_list\")) (done_dialog 4)")
    (action_tile "btn_exec" "(setq selected_indices (get_tile \"file_list\") old_name (get_tile \"old_xref\") new_path (get_tile \"new_xref\")) (done_dialog 1)")

    (setq action (start_dialog))

    (cond
      ((= action 2) ;; --- Load Folder ---
       (setq b_start (if (and *BatchXref_LastFolder* (/= *BatchXref_LastFolder* "")) 
                         (strcat *BatchXref_LastFolder* "\\") 
                         ""
                     ))
       (setq temp_f (getfiled "Select any drawing" b_start "dwg" 0))
       (if temp_f 
         (progn
           (setq folder (vl-filename-directory temp_f))
           (setq *BatchXref_LastFolder* folder)
           (setq drawings_to_process (vl-directory-files folder "*.dwg" 1))
           (if drawings_to_process
             (setq drawings_to_process (mapcar '(lambda (x) (strcat folder "\\" x)) drawings_to_process))
           )
         )
       )
      )
      
      ((= action 3) ;; --- Scan ---
       (if (and selected_indices (/= selected_indices ""))
         (progn
           (setq first_idx (car (read (strcat "(" selected_indices ")"))))
           (if (and drawings_to_process (setq current_dwg (nth first_idx drawings_to_process)))
             (progn
               (setq x_list (get_xrefs_from_dwg current_dwg))
               (if x_list
                 (if (new_dialog "xref_selector" dcl_id)
                   (progn
                     (start_list "xref_list") (mapcar 'add_list x_list) (end_list)
                     (action_tile "btn_sel_ok" "(setq old_name (nth (atoi (get_tile \"xref_list\")) x_list)) (done_dialog 5)")
                     (start_dialog)
                   )
                 )
                 (alert "No Xrefs found in this file.")
               )
             )
           )
         )
         (alert "Please select a drawing in the list first.")
       )
      )

      ((= action 4) ;; --- Replacement ---
       (setq b_start (if (and *BatchXref_LastFolder* (/= *BatchXref_LastFolder* "")) 
                         (strcat *BatchXref_LastFolder* "\\") 
                         ""
                     ))
       (setq temp_f (getfiled "Select Replacement Xref" b_start "dwg" 0))
       (if temp_f (setq new_path temp_f))
      )
    )
  )

  ;; --- Final Execution ---
  (if (= action 1)
    (progn
      (setq target_files nil)
      (if (and selected_indices (/= selected_indices ""))
        (foreach i (read (strcat "(" selected_indices ")"))
          (setq target_files (cons (nth i drawings_to_process) target_files))
        )
      )
      
      ;; Re-reverse so files process in top-down order
      (setq target_files (reverse target_files))

      (if (and target_files old_name new_path (/= old_name "") (/= new_path ""))
        (progn
          (setq new_blk_name (vl-filename-base new_path))
          (setq total_files (length target_files))
          (setq current_idx 0)

          ;; Initialize Express Tools Progress Bar if available
          (if acet-ui-progress-init 
            (acet-ui-progress-init "Processing Xrefs..." total_files)
          )

          (foreach dwg target_files
            (setq current_idx (1+ current_idx))
            
            ;; Update Progress Bar / Status
            (if acet-ui-progress-init
              (acet-ui-progress-safe current_idx)
              (progn
                (setq progress_pct (fix (* (/ (float current_idx) total_files) 100)))
                (princ (strcat "\rProcessing [" (itoa current_idx) "/" (itoa total_files) "] (" (itoa progress_pct) "%) - " (vl-filename-base dwg)))
              )
            )

            (process_drawing dwg old_name new_path new_blk_name)
          )

          ;; Close Progress Bar
          (if acet-ui-progress-done (acet-ui-progress-done))

          (alert (strcat "Process Complete!\n\n" (itoa total_files) " drawing(s) updated."))
        )
        (alert "Batch cancelled. Ensure drawings are selected and Xref names are filled.")
      )
    )
  )

  ;; Clean up DCL dialogs
  (if (and dcl_id (> dcl_id 0)) (unload_dialog dcl_id))
  (if (and temp_dcl (findfile temp_dcl)) (vl-file-delete temp_dcl))
  (princ)
)

(defun get_xrefs_from_dwg (dwg_path / dbx names)
  (setq dbx (vlax-create-object (strcat "ObjectDBX.AxDbDocument." (substr (getvar "ACADVER") 1 2))))
  (if (not (vl-catch-all-error-p (vl-catch-all-apply 'vla-open (list dbx dwg_path))))
    (vlax-for blk (vla-get-blocks dbx)
      (if (= (vla-get-isXref blk) :vlax-true) (setq names (cons (vla-get-name blk) names)))
    )
  )
  (vlax-release-object dbx)
  (if names (acad_strlsort names) nil)
)

(defun process_drawing (dwg_path old_name new_path new_blk_name / dbx)
  (setq dbx (vlax-create-object (strcat "ObjectDBX.AxDbDocument." (substr (getvar "ACADVER") 1 2))))
  (if (not (vl-catch-all-error-p (vl-catch-all-apply 'vla-open (list dbx dwg_path))))
    (progn
      (vlax-for blk (vla-get-blocks dbx)
        (if (and (= (vla-get-isXref blk) :vlax-true) (wcmatch (strcase (vla-get-name blk)) (strcase old_name)))
          (progn 
            (vla-put-path blk new_path) 
            (vl-catch-all-apply 'vla-put-name (list blk new_blk_name))
          )
        )
      )
      (vla-saveas dbx dwg_path)
    )
  )
  (vlax-release-object dbx)
)