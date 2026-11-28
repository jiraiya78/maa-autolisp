;;; =========================================================================
;;; File:        PageSetupMAA1.0.lsp
;;; Command:     psu, maa_pagesetups
;;; Description: Dialog to apply, import, and manage page setups across layouts
;;;              with template support and last-path memory (MAA enhanced).
;;; Author:      Copyright© Charles Alan Butler; Modified by Mohd Azri
;;; Version:     1.8.2
;;; Date:        28-11-2026
;;; =========================================================================
(defun c:psu () (c:maa_pagesetups)) ; command short cut

(defun c:maa_pagesetups (/ lst *tablist *listarray_pagesetup vlayouts dclfile dcl# action str
                     do_dialog *template_file *listarray_templatesetups
                     ;; Local functions
                     init_dcl_main init_dcl_import getselecteditems main_dcl_routine
                     get_template_page_setups get_dwg_page_setups putpagesetup pagesetups_help
                     create_dclpgsetup getpagesetups lastFilePath
                     show_options_dialog load_template_setups
                     copy_template_to_drawing remove_page_setup gettemplatesetuplist)
  (vl-load-com)

  ;;-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-
  ;;  INIT SETUP
  ;;-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-

  ;; Define path for storing options
  (setq options_file (strcat (getenv "TEMP") "\\maa_pagesetupmanager_options.txt"))

	  ;; Ensure the "C:\\temp\\" directory exists
	(if (not (vl-file-directory-p "C:\\temp\\")) 
	  (vl-mkdir "C:\\temp\\")
	)
	
  ;; Load template file path from options
  ;;--------------------------------------------- 
  (defun load_options ()
    (setq *template_file nil) ;; Initialize to nil first
    (if (findfile options_file)
      (if (setq fh (open options_file "r"))
        (progn
          (setq *template_file (read-line fh))
          (close fh)
          ;; Verify the template file exists
          (if (and *template_file 
                   (> (strlen *template_file) 0)
                   (findfile *template_file))
            *template_file
            (setq *template_file nil)
          )
        )
      )
    )
    *template_file ;; Always return the template file path or nil
  );end load_options

  ;; Save options to file
   ;;--------------------------------------------- 
  (defun save_options (template_path)
    (if (setq fh (open options_file "w"))
      (progn
        (write-line template_path fh)
        (close fh)
        T
      )
    )
  )

  ;;-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-
  ;;  FUNCTION FOR OPTION DIALOG BOX
  ;;-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-

  ;; Show options dialog
  (defun show_options_dialog (/ dcl_id template_path)
		
    (if (not (new_dialog "options_dialog" dcl#)) (exit))
		
	;; Ensure we have a string or empty string for set_tile
	(set_tile "template_path" 	
	  (if (and *template_file (> (strlen *template_file) 0))
		*template_file "")
	)

	; when user click browse button
	(action_tile "browse" 
			"(setq result_browse (browse_template))
			 (if result_browse (set_tile \"template_path\" result_browse))")
		   
	;when user click ok button, save the template file location
	(action_tile "ok_option"
		"(setq *template_file (get_tile \"template_path\"))
			(if (> (strlen *template_file) 0)
					(save_options *template_file)
					(setq *template_file nil)
			)
			(gettemplatesetuplist)
			(alert \"Please restart LISP for the template list to make changes.\")
			(done_dialog 1)")
			
	;close dialog when user click cancel		
	(action_tile "cancel" "(done_dialog 0)")
		
	;show the dialog	
	(start_dialog)
  ); end show_options_dialog

  ;;-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-
  ;;  OTHER FUNCTIONS
  ;;-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-

	;Returns a list of all page setups in the given document
	(defun getpagesetups (doc / slist)
			
			;Iterate thru the 'doc' file for Page Setup and return the list to symbol 'itm'. run each line after that.
			(vlax-for itm (vla-get-PlotConfigurations doc)
			
				;construct a list of Page Setup Available in the File from symbol 'itm'
				(setq slist (cons (vla-get-name itm) slist))
				
			);end vlax-for
		  
	)
  
  ; ;;-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-
  ; ;; Create list of all pagesetups in template drawing
  ; ;;-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-
  
  (defun gettemplatesetuplist (  / *acad* odbx oVer filespec slist)

  ;; Set the DWG file path (edit this path to your file)
  (setq filespec *template_file)

  ;; Get AutoCAD application object
  (or *acad* (setq *acad* (vlax-get-acad-object)))

  ;; Determine AutoCAD version (for correct ObjectDBX interface)
  (setq oVer (substr (getvar "acadver") 1 2))

  ;; Get ObjectDBX Document object
  (setq odbx
    (if (< (atoi oVer) 16)
      (vla-getinterfaceobject *acad* "ObjectDBX.AxDbDocument")
      (vla-getinterfaceobject *acad* (strcat "ObjectDBX.AxDbDocument." oVer))
    )
  )

  ;; Open the external DWG file invisibly
	(if (and filespec (> (strlen filespec) 0) (findfile filespec))
	  (vla-open odbx filespec)
	  (prompt "\nError: Invalid template DWG file path.")
	)

  ;; Initialize list
  (setq listarray_templatesetups '())

  ;; Collect Page Setup names
  (vlax-for itm (vla-get-PlotConfigurations odbx)
    (setq listarray_templatesetups (cons (vla-get-name itm) listarray_templatesetups))
	
  )
  
	(setq listarray_templatesetups (acad_strlsort listarray_templatesetups))

); end gettemplatesetuplist

  ; ;;-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-
  ; ;; browse template and return file path and page setup list
  ; ;;-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-

  (defun browse_template (/ odbxBrowse template_file_in_browse pcfgs filespecBrowse file_obj newfilename tempFilePath lastFilePath)

	  ;; Define the path to the temporary file to store the last directory
	  (setq tempFilePath (strcat (getenv "TEMP") "\\lastFilePath.txt"))

	  ;; Retrieve the last file path from the temporary file, or use a default path
	  (if (and (findfile tempFilePath)
			   (setq fileHandle (open tempFilePath "r"))
			   (setq lastFilePath (read-line fileHandle)))
		(progn
		  (close fileHandle)
		  ;; Ensure the path ends with a backslash
		  (if (/= (substr lastFilePath (strlen lastFilePath) 1) "\\")
			(setq lastFilePath (strcat lastFilePath "\\")))
		)
		(setq lastFilePath "C:\\") ;; Default path if no temp file exists
	  )

	  ;; Prompt the user to select a file
	  (if 
		(and
			(or *acad* (setq *acad* (vlax-get-acad-object)))
			(setq odbxBrowse (if (< (atoi (setq oVer (substr (getvar "acadver") 1 2))) 16)
						 (vla-getinterfaceobject *acad* "ObjectDBX.AxDbDocument")
						 (vla-getinterfaceobject *acad* (strcat "ObjectDBX.AxDbDocument." oVer))
					   )
			)
			
			;User to select a drawing file for page setups import
			(setq filespecBrowse (getfiled "Select a File to import page setups" lastFilePath "dw*" 4))
		)
		
		(progn
		  ;; Update the last file path
		  (setq lastFilePath (vl-filename-directory filespecBrowse))

		  ;; Save the last file path to the temporary file
		  (if (setq fileHandle (open tempFilePath "w"))
			(progn
			  (write-line lastFilePath fileHandle)
			  (close fileHandle)
			)
			(prompt "\nError: Unable to write to the temporary file.")
		  )

			;;
			;; Open the drawing the user picked & Create list of all pagesetups
			;; defined in the selected drawing
			;;
		  (cond
			;;--------------------------------------------- 
			((not (vl-catch-all-error-p
					(setq file_obj (vl-catch-all-apply 'vla-open (list odbxBrowse filespecBrowse)))
				  )
			 )
			 ;; Target file is open
			 (or (setq listarray_browse (acad_strlsort (getpagesetups odbxBrowse)))
				 (setq listarray_browse "")
			 )
			)
			;;---------------------------------------------- 
			((and ; Copy file to same folder or copy file to C:\ 
				(not
				 (and
				   (setq newfilename
						  (strcat (vl-filename-directory filespecBrowse) "\\"
								  "CopyOf-" (vl-filename-base filespecBrowse) ".dwg"))
				   (vl-file-copy filespecBrowse newfilename)
				 )
				)
				(not
				 (and
				   (setq newfilename
						  (strcat (vl-filename-directory filespecBrowse) "C:\\"
								  "CopyOf-" (vl-filename-base filespecBrowse) ".dwg"))
				   (vl-file-copy filespecBrowse newfilename)
				 )
				)
				)
				;; Attempts to copy target file failed
				(alert "** ERROR **  File cannot be copied.")
			)
			;; Got the copy, try to open it
			((not (vl-catch-all-error-p
					(setq file_obj (vl-catch-all-apply 'vla-open (list odbxBrowse newfilename)))
				  ))
				(prompt "\nFile in use, Copy of the file created.")
			 
				;; Got it open, so get page setups
				(or (setq listarray_browse (acad_strlsort (getpagesetups odbxBrowse)))
				 (setq listarray_browse "")
				)
		  
			)
			;; If you are here, the copy file failed to open
			((alert "** ERROR2 **  File cannot be opened."))
		  )
			 
		  (and odbxBrowse
			   (not (vlax-object-released-p odbxBrowse))
			   (vlax-release-object odbxBrowse)
		  )
		  
		  (and newfilename
			   (if (vl-file-delete newfilename)
				 (prompt "\nCopy of the file deleted.\n")
				 (prompt (strcat "\nCould not delete " newfilename "\n"))
			   )
		  )

		)
	  )

	  ;; Return the file name & path with a list of plot style names or nil
	  (if listarray_browse 
		(list filespecBrowse listarray_browse)
	  )

	(setq testcontentps (list filespecBrowse listarray_browse))
	  
	(cond
			
		;check if no plotstyle in list
		((= (cadr testcontentps) "")
			(alert "No Plot Styles in the drawing.")
;			(done_dialog)
			nil
		)
		
		;check if browse path is nil
		((null testcontentps)
			(princ "\nlistarray_browse is nil")
			nil
		)
		
		; else 
		(t 
			(princ "\nlistarray_browse is OK")
			(princ filespecBrowse)
		;	(done_dialog 1)
			filespecBrowse
		);t
	);cond

);end browse_template

  ;;-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-
  ;;  DCL SETUPS
  ;;-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-
  
  ;; Setup DCL for layout tabs
  (defun init_dcl_main ( / vlayouts)
  
	  ;; Get all layouts
	  (setq *layouts nil)
	  (vlax-for layout (vla-get-layouts *doc*)
		(setq *layouts (cons (vla-get-name layout) *layouts))
	  )
	  (setq *layouts (vl-remove "Model" (reverse *layouts)))
	  
	  ;; Start the TEMPLATE list box
	  (start_list "list_templates")
		(mapcar 'add_list listarray_templatesetups)
	  (end_list)
	  ;(set_tile "list_templates" "0")
	  
		;;  disable copy button if no page setups in drawing
		(if (= (get_tile "list_templates") "")
		  (mode_tile "copy_to_drawing" 1)
		)
	  
	;; Start the list box for PAGE SETUP
	(start_list "list_drawing_pagesetups")
		(mapcar 'add_list *listarray_drawing_pagesetups)
	(end_list)
	;(set_tile "list_drawing_pagesetups" "0")
	
	;;  disable copy button if no page setups in drawing
	(if (= (get_tile "list_drawing_pagesetups") "")
		(mode_tile "delete" 1)
	)
		
	(if (not selectedtemplate_index)(setq selectedtemplate_index "0"))
	(if (not selectedpagesetup_index)(setq selectedpagesetup_index "0"))
	
	;; Start the list box for LAYOUTS
	(start_list "list_layouts")
		(mapcar 'add_list *layouts)
	(end_list)
	(set_tile "list_layouts" "0")
	
	  ;; Disable APPLY button if no page setups exist
	  (if (= (get_tile "list_drawing_pagesetups") "")
		(mode_tile "apply" 1) ;1 is disable
	  )

	  ;; Default checkbox state
	  (or *checkbox_applytoalltabs (setq *checkbox_applytoalltabs "0"))
	  (set_tile "checkbox_applytoalltabs" *checkbox_applytoalltabs)
	  (mode_tile "list_layouts" (atoi *checkbox_applytoalltabs))  


	  ;; Action tiles
	  (action_tile "checkbox_applytoalltabs" 	"(mode_tile \"list_layouts\" (atoi $value))")
	  (action_tile "apply" 					"(main_dcl_routine 1)")
	  (action_tile "import" 				"(main_dcl_routine 2)")
	  (action_tile "copy_to_drawing" 		"(main_dcl_routine 3)")
	  (action_tile "delete"					"(main_dcl_routine 5)")
	  (action_tile "help" 					"(pagesetups_help)")
	  (action_tile "options" 				"(show_options_dialog)")
	  (action_tile "cancel" 				"(main_dcl_routine 0)")
	  (action_tile "list_templates"			"(setq selectedtemplate_index $value) 
												(if (= $value \"\")
											   (mode_tile \"copy_to_drawing\" 1)
											   (mode_tile \"copy_to_drawing\" 0)
											 )")
	  (action_tile "list_drawing_pagesetups"	"(setq selectedpagesetup_index $value)
												(if (= $value \"\")
											   (mode_tile \"apply\" 1)
											   (mode_tile \"apply\" 0)
											 )
											 (if (= $value \"\")
											   (mode_tile \"delete\" 1)
											   (mode_tile \"delete\" 0)
											 )")
)

  ;;-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-
  ;;  setup dcl for imports
  ;;-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-
  
  (defun init_dcl_import (list_import / vlayouts)
  
    ;;  ***  start the List box  ***  
    (start_list "list_import_pagesetup")
		(mapcar 'add_list list_import)
    (end_list)
    (set_tile "list_import_pagesetup" "0")
	
	; default start is unchecked
    (or *checkbox_applytoalltabs (setq *checkbox_applytoalltabs  "0")) 
    (set_tile "checkbox_applytoalltabs" *checkbox_applytoalltabs)
    (mode_tile "list_layouts" (atoi *checkbox_applytoalltabs))

    ;;  disable if no page setups in drawing
    (if (= (get_tile "list_import_pagesetup") "")
      (mode_tile "import2dwg" 1)
    )

    ;; (action_tile "checkbox_applytoalltabs" "(mode_tile \"list_import\" (atoi $value))")
    (action_tile "import2dwg" "(main_dcl_routine 4)")
    (action_tile "cancel" "(main_dcl_routine 0)")
  )

  ;;-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-
  ;;  setup dcl for options
  ;;-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-
  
  
    (defun init_dcl_option (/ dcl_id template_path)
		
		;; Ensure we have a string or empty string for set_tile
		(set_tile "template_path" 
		  (if (and *template_file (> (strlen *template_file) 0))
			*template_file "")
		)

		; when user click browse button and done select a file
		(action_tile "browse"
			  "(setq browse_path (getfiled \"Select Template File\" \"\" \"dwg\" 2))
			   (if browse_path (set_tile \"template_path\" browse_path))")
			   
		;when user click ok button, save the template file location
		(action_tile "ok_option"
			"(setq *template_file (get_tile \"template_path\"))
				(if (> (strlen *template_file) 0)
						(save_options *template_file)
						(setq *template_file nil)
				)
				(gettemplatesetuplist)")
				
		;close dialog when user click cancel		
		(action_tile "cancel" "(main_dcl_routine 0)")
		
  ); end show_options_dialog
  
  ;;-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-
  ;;  return a list of selected items in imported page setup in drawing
  ;;-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-

  (defun getSelectedItems   (tilename AllItemsList / indexes) 
    (if (setq indexes (get_tile tilename)) 
      (mapcar '(lambda (n) (nth n AllItemsList)) (read (strcat "(" indexes ")"))) 
    ) 
  )

 ;;-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-
  ;;  DCL Exit routine
  ;;  returns exit flag
   ;;-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-
   
	(defun main_dcl_routine (exit:flag)
	
	  (setq *checkbox_applytoalltabs (get_tile "checkbox_applytoalltabs")) ; Always get this value
	  
	  (cond
		
		; Do when user click Import button in main DCL
		((= exit:flag 2) 
		 (princ)
		 ;(done_dialog exit:flag)
		)
		
		;do when click copy
		((and (= exit:flag 3)
			;get selected template
			(/= (get_tile "list_templates") "")
			(setq *listarray_pagesetup_template (nth (atoi (get_tile "list_drawing_pagesetups")) listarray_templatesetups)	)
		 )
		)
		
		; Do when user click Import button in Import DCL
		((and (= exit:flag 4) 
			(/= (get_tile "list_import_pagesetup") ""))
			(setq *listarray_import_pagesetup (getselecteditems "list_import_pagesetup" (cadr dwg_import_pagesetup)))
		)
		
		;do when user click option button
		((and (= exit:flag 6)
			(princ)
		))

		;do when user click browse
		((and (= exit:flag 7)
			(princ "\nExit flag 7")
			(princ)
		))
	  
	  	;get selected item of layout
		(	(and 
				(not (zerop exit:flag))
				(/= (get_tile "list_drawing_pagesetups") "")
			)
			(setq 	*listarray_pagesetup (nth (atoi (get_tile "list_drawing_pagesetups")) *listarray_drawing_pagesetups)
					*tablist   (getselecteditems "list_layouts" *layouts)
			)
		)
		
	  );end cond
	  
	 (done_dialog exit:flag)
	
	);end main_dcl_routine

  ;;-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-
  ;;  CAB 03/07/2006
  ;;  Function to allow the user to select a drawing file from which
  ;;  a list of the Page Setup Names is extracted
  ;;  if the file is in use a copy is created for use & then deleted.
  ;;
  ;;  Returns the list of (dwg_name (Setup_names)) or nil
  ;;-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-
	 
  (defun get_dwg_page_setups (/ odbx listarray_pagesetupfromimport pcfgs filespec file_obj newfilename tempFilePath lastFilePath)

	  ;; Define the path to the temporary file to store the last directory
	  (setq tempFilePath (strcat (getenv "TEMP") "\\lastFilePath.txt"))

	  ;; Retrieve the last file path from the temporary file, or use a default path
	  (if (and (findfile tempFilePath)
			   (setq fileHandle (open tempFilePath "r"))
			   (setq lastFilePath (read-line fileHandle)))
		(progn
		  (close fileHandle)
		  ;; Ensure the path ends with a backslash
		  (if (/= (substr lastFilePath (strlen lastFilePath) 1) "\\")
			(setq lastFilePath (strcat lastFilePath "\\")))
		)
		(setq lastFilePath "C:\\") ;; Default path if no temp file exists
	  )

	  ;; Prompt the user to select a file
	  (if 
		(and
			(or *acad* (setq *acad* (vlax-get-acad-object)))
			(setq odbx (if (< (atoi (setq oVer (substr (getvar "acadver") 1 2))) 16)
						 (vla-getinterfaceobject *acad* "ObjectDBX.AxDbDocument")
						 (vla-getinterfaceobject *acad* (strcat "ObjectDBX.AxDbDocument." oVer))
					   )
			)
			
			;User to select a drawing file for page setups import
			(setq filespec (getfiled "Select a File to import page setups" lastFilePath "dw*" 4))
		)
		
		(progn
		  ;; Update the last file path
		  (setq lastFilePath (vl-filename-directory filespec))

		  ;; Save the last file path to the temporary file
		  (if (setq fileHandle (open tempFilePath "w"))
			(progn
			  (write-line lastFilePath fileHandle)
			  (close fileHandle)
			)
			(prompt "\nError: Unable to write to the temporary file.")
		  )

			;;
			;; Open the drawing the user picked & Create list of all pagesetups
			;; defined in the selected drawing
			;;
		  (cond
			;;--------------------------------------------- 
			((not (vl-catch-all-error-p
					(setq file_obj (vl-catch-all-apply 'vla-open (list odbx filespec)))
				  )
			 )
			 ;; Target file is open
			 (or (setq listarray_pagesetupfromimport (acad_strlsort (getpagesetups odbx)))
				 (setq listarray_pagesetupfromimport "")
			 )
			)
			;;---------------------------------------------- 
			((and ; Copy file to same folder or copy file to C:\ 
				(not
				 (and
				   (setq newfilename
						  (strcat (vl-filename-directory filespec) "\\"
								  "CopyOf-" (vl-filename-base filespec) ".dwg"))
				   (vl-file-copy filespec newfilename)
				 )
				)
				(not
				 (and
				   (setq newfilename
						  (strcat (vl-filename-directory filespec) "C:\\"
								  "CopyOf-" (vl-filename-base filespec) ".dwg"))
				   (vl-file-copy filespec newfilename)
				 )
				)
				)
				;; Attempts to copy target file failed
				(alert "** ERROR **  File cannot be copied.")
			)
			;; Got the copy, try to open it
			((not (vl-catch-all-error-p
					(setq file_obj (vl-catch-all-apply 'vla-open (list odbx newfilename)))
				  ))
				(prompt "\nFile in use, Copy of the file created.")
			 
				;; Got it open, so get page setups
				(or (setq listarray_pagesetupfromimport (acad_strlsort (getpagesetups odbx)))
				 (setq listarray_pagesetupfromimport "")
				)
		  
			)
			;; If you are here, the copy file failed to open
			((alert "** ERROR2 **  File cannot be opened."))
		  )
			 
		  (and odbx
			   (not (vlax-object-released-p odbx))
			   (vlax-release-object odbx)
		  )
		  
		  (and newfilename
			   (if (vl-file-delete newfilename)
				 (prompt "\nCopy of the file deleted.\n")
				 (prompt (strcat "\nCould not delete " newfilename "\n"))
			   )
		  )

		)
	  )

	  ;; Return the file name & path with a list of plot style names or nil
	  (if listarray_pagesetupfromimport 
		(list filespec listarray_pagesetupfromimport)
	  )
);end get_dwg_page_setups

  ;;-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-
  ;;  Function to allow the user to select TEMPLATE drawing file from which
  ;;  a defined in the options.
  ;;  if the file is in use a copy is created for use & then deleted.
  ;;
  ;;  Returns the list of (dwg_name (Setup_names)) or nil
  ;;-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-
  
  (defun get_template_page_setups (/ odbxTemplate listarray_templatesetups pcfgs filespecTemplate file_objTemplate newfilenameTemplate template_file lastFilePath)

	  ;; Prompt the user to select a file
	  (if 
		(and
			(or *acad* (setq *acad* (vlax-get-acad-object)))
			(setq odbxTemplate (if (< (atoi (setq oVer (substr (getvar "acadver") 1 2))) 16)
						 (vla-getinterfaceobject *acad* "ObjectDBX.AxDbDocument")
						 (vla-getinterfaceobject *acad* (strcat "ObjectDBX.AxDbDocument." oVer))
					   )
			)
			
			;User to select a drawing file for page setups import
			(setq filespecTemplate *template_file)
		)
		
		(progn

		  (cond
			;;--------------------------------------------- 
			((not (vl-catch-all-error-p
					(setq file_objTemplate (vl-catch-all-apply 'vla-open (list odbxTemplate filespecTemplate)))
				  )
			 )
			 ;; Target file is open
			 (or (setq listarray_templatesetups (acad_strlsort (getpagesetups odbxTemplate)))
				 (setq listarray_templatesetups "")
			 )
			)
			;;---------------------------------------------- 
			((and ; Copy file to same folder or copy file to C:\ 
				(not
				 (and
				   (setq newfilenameTemplate
						  (strcat (vl-filename-directory filespecTemplate) "\\"
								  "CopyOf-" (vl-filename-base filespecTemplate) ".dwg"))
				   (vl-file-copy filespecTemplate newfilenameTemplate)
				 )
				)
				(not
				 (and
				   (setq newfilenameTemplate
						  (strcat (vl-filename-directory filespecTemplate) "C:\\"
								  "CopyOf-" (vl-filename-base filespecTemplate) ".dwg"))
				   (vl-file-copy filespecTemplate newfilenameTemplate)
				 )
				)
				)
				;; Attempts to copy target file failed
				(alert "** ERROR **  File cannot be copied.")
			)
			;; Got the copy, try to open it
			((not (vl-catch-all-error-p
					(setq file_objTemplate (vl-catch-all-apply 'vla-open (list odbxTemplate newfilenameTemplate)))
				  ))
				(prompt "\nFile in use, Copy of the file created.")
			 
				;; Got it open, so get page setups
				(or (setq listarray_templatesetups (acad_strlsort (getpagesetups odbxTemplate)))
				 (setq listarray_templatesetups "")
				)
		  
			)
			;; If you are here, the copy file failed to open
			((alert "** ERROR2 **  File cannot be opened."))
		  )
			 
		  (and odbxTemplate
			   (not (vlax-object-released-p odbxTemplate))
			   (vlax-release-object odbxTemplate)
		  )
		  
		  (and newfilenameTemplate
			   (if (vl-file-delete newfilenameTemplate)
				 (prompt "\nCopy of the file deleted.\n")
				 (prompt (strcat "\nCould not delete " newfilenameTemplate "\n"))
			   )
		  )

		);end progn
	  );end if

	  ;; Return the file name & path with a list of plot style names or nil
	  (if listarray_templatesetups 
		(list filespecTemplate listarray_templatesetups)
	  )
	  
	 ; (princ "\nThis is the TEMPLATE page setup list: ")
	 ; (princ listarray_templatesetups)
	 ; (mapcar 'type listarray_templatesetups)
	  
);end get_template_page_setups

 ;;-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-

  ; Jason Piercey . May 16th, 2003
  ; assign a pagesetup to a layout
  ; [layout] - string, layout name
  ; [setup] - string, pagesetup to assign
  ; return: T or nil
  (defun putpagesetup (layout setup / layouts plots)
    (defun item-p (collection item)
      (if
        (not
          (vl-catch-all-error-p
            (vl-catch-all-apply
              '(lambda () (setq item (vla-item collection item)))
            )
          )
        )
         item
      )
    )
    (and
      (or *acad* (setq *acad* (vlax-get-acad-object)))
      (or *doc* (setq *doc* (vla-get-activedocument *acad*)))
      (setq layouts (vla-get-layouts *doc*))
      (setq plots (vla-get-plotconfigurations *doc*))
      (setq layout (item-p layouts layout))
      (setq setup (item-p plots setup))
      (not (vla-copyfrom layout setup))
    )
  )
  ;;-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-_-

;; *************************************************** 
;;     create_dcl  function to create a dcl support   
;;                 file if it does not exist          
;;     Usage : (create_dcl "file name")               
;;     Returns : T if successful else nil             
;; ***************************************************

  ;; Inline DCL Code
  (defun create_dclpgsetup (fname / acadfn dcl-rev-check)
    
	;; Revision check function
    (defun dcl-rev-check (fn / rvdate ln lp)
      (setq rvflag "//  Revision Control 01/28/2009 Rev1.9")
	  (if (setq fn (findfile fn))
		(progn
		  (setq lp 5)
		  (setq fn (open fn "r"))
		  (while (> (setq lp (1- lp)) 0)
			(setq ln (read-line fn))
			(if (vl-string-search rvflag ln)
			  (setq lp 0)
			)  
			);end while
		  (close fn)
		  (if (= lp -1) nil t)
		);end prog
		t
	  )
    )
	
    (if (null (wcmatch (strcase fname) "*`.DCL"))
      (setq fname (strcat fname ".DCL"))
    )
    (if (dcl-rev-check fname)
      (progn
        (setq acadfn (findfile "ACAD.PAT")
              fn (strcat (substr acadfn 1 (- (strlen acadfn) 8)) fname)
              fn (open fn "w")
        )
        (foreach x (list
		 "// WARNING file will be recreated if you change the next line"
		 rvflag
		 "//"
		 "dcl_settings : default_dcl_settings { audit_level = 1;font = \"Arial\"; font_size = 14; }"
		 ""
		 "maa_pagesetupmanager : dialog { label = \"MAA Page Setup Manager Ver 1.0\";"
		 "  : row {"
		 "    : column {"
		 "      : boxed_column { label = \"Templates:\"; "
		 "        : list_box { key = \"list_templates\";  height = 12; width = 40;} "
		 "        : button { label = \"Copy to Drawing \U+2193\"; key = \"copy_to_drawing\"; height = 3;width = 20; }"
		 "      }"
		 "      : boxed_column { label = \"Current Drawing Setups:\"; "
		 "        : list_box { key = \"list_drawing_pagesetups\";  height = 12; width = 40;} "
		 "        : row {"
		 "          : button { label = \"\U+2193 Import...\"; key = \"import\"; width = 15;height = 3; }"
		 "          : button { label = \"Delete\"; key = \"delete\"; height = 3;width = 15; }"
		 "          : button { label = \"Apply \U+2192\"; key = \"apply\"; height = 3;width = 15; }"
		 "        }"
		 "      }"
		 "    }"
		 "    : column {"
		 "      : boxed_column { label = \"Tabs to set:\"; "
		 "        : list_box { key = \"list_layouts\";  height = 12; width = 40; multiple_select = true; } "
		 "      }"
		 "      : toggle { label = \"Set All Tabs:\"; key = \"checkbox_applytoalltabs\"; value = \"1\"; }"
		 "      : row {"
		 "        : button { label = \"Options...\"; key = \"options\"; height = 3;width = 15; }"
		 "        : button { label = \"Help...\"; key = \"help\"; height = 3;width = 15; }"
		 "        : button { label = \"EXIT\"; key = \"cancel\"; height = 3;width = 15; is_cancel = true; }"
		 "      }"
		 "    }"
		 "  }"
		 "}"
	   ""
	   ""
	   "// Import dialog"
	   "import_dialog : dialog { label = \"Import Page Setup from Drawing\";"
	   "  : row {"
	   "    : boxed_column { label = \"Page Setup Name\"; "
	   "      : list_box { key = \"list_import_pagesetup\";  height = 12; width = 40; multiple_select = false;} "
	   "    }"
	   ""
	   "    : column {fixed_width = true; // alignment = centered;"
	   "      : spacer {fixed_width = true; height = 12; }"
	   "      : button { label = \"&Import to Drawing\"; key = \"import2dwg\"; height = 3; width = 15; height = 3;}"
	   "      : button { label = \"&Cancel\"; key = \"cancel\"; height = 3; width = 15; height = 3; is_cancel = true; } "                   
	   "    }"
	   "  }"
	   "}"
	   ""
	   "//Option Dialog"
	   "options_dialog : dialog {"
		"label = \"Select Template File Location\";"
		": row {"
		"	: edit_box { key = \"template_path\"; label = \"File Location:\"; width = 80;}"

		"}"
		": spacer { height = 1; }"
		": row {"
		"	: button { key = \"browse\"; label = \"\U+2193 Browse...\";height = 3;width = 10;	}"
		"	: button { key = \"ok_option\"; label = \"Save\";height = 3;width = 10; is_default = true;}"
		
		"}"
		"}"
                   )
          (princ x fn)
          (write-line "" fn)
        )
        (close fn)
        (setq acadfn nil)
        (alert (strcat "\nDCL file created, please restart the routine"
                       "\n again if an error occurs."))
        t
      )
      t
    )
  )




  ;;-------------------------------------------------------------------- 
  ;;  H E L P     message for dialog box.
  ;;-------------------------------------------------------------------- 
  (defun pagesetups_help ()
  
		(alert
		(strcat
			"MAA Page Setup LISP                    (c) 2025 Mohd Azri Afifi\n"
			"Written by Mohd Azri Afifi � mohdazriafifi.ms@gmail.com\n"
			"Released under GPL 3.0 on GitHub. Based on code by Charles Alan Butler,\n"
			"heavily modified for enhanced functionality.\n\n"
			"This tool simplifies the management of page setups across layouts.\n\n"
			"Instructions:\n"
			"� If you have a template DWG to use as the base page setup, click the\n"
			"  OPTION button to set the file, then save and close the app. Restart\n"
			"  the LISP command to regenerate the template page setup list.\n"
			"� Use the COPY button to copy a page setup from the template list to\n"
			"  the current drawing's page setup list.\n"
			"� To assign a page setup to a layout, select it from the list and click\n"
			"  APPLY. (The APPLY button will be disabled if no page setup is selected.)\n"
			"� Use the IMPORT button to bring in page setups from another drawing file.\n\n"
			"Note: Changes are immediate and there is no Undo for these actions.\n\n"
			"Original Help File"
			"listarray_pagesetups.lsp                              (c) 2006 Charles Alan Butler\n"
			"This LISP routine will allow you to put page setups to any layout tab.\n"
			"Pick the page setup to use. Then pick the tabs to change to the setup\n"
			"you have chosen. You may select a range using the [Shift] + [Left Click]\n"
			"or you may select multiple tabs using the [Ctrl]+[Left Click]\n"
			"The IMPORT button will allow the user to select a drawing, then present\n"
			"a dialog pick list so you may choose the page setup(s) to import.\n" 
			"Note that there is no Undo for this operation.\n"
			"Please report any problems you may have. TheSwamp.org\n"
		)
		)

  ) ;end defun help
  ;;--------------------------------------------------------------------
	
  ;; o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o
  ;;                                                             o
  ;;            S T A R T   R O U T I N E   H E R E              o
  ;;                                                             o
  ;; o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o
	
  ;; Main Routine
  ;; Load DCL and initialize dialog
  (setq dclfile "maa_pagesetupmanager.dcl")
  (cond
  
	;if main DCL not found
    ((not (create_dclpgsetup dclfile))
     (alert "Cannot find maa_pagesetupmanager.dcl")
    )
	
	;if DCL cannot be loaded
    ((< (setq dcl# (load_dialog dclfile)) 0)
     (prompt (strcat "\nCannot load " dclfile "."))
    )
	
	;if main DCL cannot be started
    ((not (new_dialog "maa_pagesetupmanager" dcl#))
     (prompt (strcat "\nProblem with " dclfile "."))
    )
	
	;else
    (t ;No DCL problems: ok to fire it up 
	
      ;; Initialize AutoCAD objects
		(setq do_dialog t) ; flag loop to start
		(or *acad* (setq *acad* (vlax-get-acad-object)))
		(or *doc* (setq *doc* (vla-get-activedocument *acad*)))

      ;; get tab names, sort in tab order & remove model
      (vlax-map-collection
        (vla-get-layouts (vla-get-activedocument (vlax-get-acad-object)))
        '(lambda (x) (setq vlayouts (cons x vlayouts)))
      )
	  
      ;;  sort in tab order
      (setq vlayouts
              (cdr (vl-sort vlayouts
                      '(lambda (x y)
                         (< (vla-get-taborder x) (vla-get-taborder y)))))
      )

      ;;  make list of names into strings  remove Model space
      (setq *layouts (mapcar '(lambda (x) (vla-get-name x)) vlayouts))
	 
      
      ; ;; Load options and template setups
       (load_options)
       (if *template_file (get_template_page_setups))
      
	)
  );end cond
  ;;/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\ 
  ;;                      MAIN LOOP                      / 
  ;;/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\/\ 

  ;;  repeat dialog until user exits
  
	;;--------- Main dialog loop------------------------------------ 		  
      (while do_dialog
        ;; Get the page setups in the drawing to be changed
        (setq *listarray_drawing_pagesetups (acad_strlsort (getpagesetups *doc*)))
		
		;get page setup from template file and put into array
		(gettemplatesetuplist)

        (init_dcl_main) ; Setup main DCL
		
        (cond
          ((= (setq action (start_dialog)) 0)
           (setq do_dialog nil) ; User cancels the dialog
          )
		  
		  ;;--------- Apply page setup------------------------------------ 
          ((= action 1) 
            ;; Debugging output
            (prompt (strcat "\nMain loop processing action = " (itoa action)))
            (if (= *checkbox_applytoalltabs "1")
              ;; Ignore Model Space
              (foreach x (vl-remove "Model" (layoutlist)) (putpagesetup x *listarray_pagesetup))
              ;; Apply to selected tabs
              (foreach x *tablist (putpagesetup x *listarray_pagesetup))
            )
            (vla-Regen (vla-get-ActiveDocument (vlax-get-acad-object)) acActiveViewport) ; Needed to display the new setup
            
            ;; Debugging output
            (prompt (strcat "\nPage setup applied: " *listarray_pagesetup))
            (prompt (strcat "\nTabs updated: " (vl-prin1-to-string *tablist)))
            
            ;; Prompt the user in the command line 
            (prompt "\nPage setup applied. You can continue using the app.")
			;(setq do_dialog nil) ; normal exit 
            ;; Do not call `done_dialog` here to keep the dialog open
			
			(new_dialog "maa_pagesetupmanager" dcl#)
          )
		  
		  ;;--------- Import page setup------------------------------------ 		  
          ((= action 2) ; Import page setups
            (if (not (new_dialog "import_dialog" dcl#)) ; Error
              (prompt "\nProblem with Import DCL File.")
              (progn
                ;; Get the drawing to import from
                (setq dwg_import_pagesetup (get_dwg_page_setups)) ; return a path and list

                (cond
                  ((= (cadr dwg_import_pagesetup) "")
                    (alert "No Plot Styles in the drawing.")
                    (done_dialog)
                  )
                  ((null dwg_import_pagesetup)
                    (done_dialog)
                  )
                  (t
                    (setq *listarray_import_pagesetup nil)
                    (init_dcl_import (cadr dwg_import_pagesetup)) ; Set up import DCL. cadr because giving a list to import DCL to list out.
					(if 
						(and (= (setq action (start_dialog)) 4)
							*listarray_import_pagesetup)
						
						(progn						
							(setq str nil);make the str nulled
							(mapcar '(lambda (x) (setq str (if str (strcat str "," x) x))) *listarray_import_pagesetup)
							(if (member str *listarray_drawing_pagesetups)
								(progn
									(if 
										;if page setup with same name existed, show dialog box 
										(= (LM:popup "Duplicated Page Setup" "Page setup with same name already exist. Do you want to redefine?" (+ 4 32 4096)) 6) 
											(command ".-PSETUPIN" (car dwg_import_pagesetup) str "y")
											nil
									);end if
								);end progn

								; IF NO MATCH, COPY PAGE SETUP
								(progn
								  ;(princ (strcat "\nCopying page setup: " str))
								  (command ".-PSETUPIN" (car dwg_import_pagesetup) str)
								)
							)
						)
					)
                  );t
                );cond
                ;; Restart the main dialog to refresh the list
                (new_dialog "maa_pagesetupmanager" dcl#)
              );prog
            );if
          );end option 2 import page setup
		  
		  ;;--------- Copy template page setup to current drawing ------------------------------------ 		  
		  ((= action 3);copy template to page setup list
		  
		;	(prompt "\nInside Action 3\n")
				
			;get selected item in template list
			(if (/= (get_tile "list_templates") "")
				
				(progn
					(setq selectedtemplate (nth (atoi selectedtemplate_index) listarray_templatesetups))
					; (princ selectedtemplate)
					; (command ".-PSETUPIN" *template_file selectedtemplate )
					
; CHECK IF SELECTED TEMPLATE SAME AS PAGE SETUP IN DRAWING
(if (member selectedtemplate *listarray_drawing_pagesetups)

	(progn
	
		(if 
			;if page setup with same name existed, show dialog box 
			(= (LM:popup "Duplicated Page Setup" "Page setup with same name already exist. Do you want to redefine?" (+ 4 32 4096)) 6) 
				(command ".-PSETUPIN" *template_file selectedtemplate "y")
				nil
		);end if
	);end progn

;    (alert "Page setup with same name already exist. Do you want to redefine?")  ; If a match is found, print a message
    
    ; IF NO MATCH, COPY PAGE SETUP
    (progn
     ; (princ (strcat "\nCopying page setup: " selectedtemplate))
      (command ".-PSETUPIN" *template_file selectedtemplate)
    )
)
					
					
					;force refresh of the page setup listbox
					(mode_tile "list_drawing_pagesetups" 2)
					(set_tile "list_templates" selectedtemplate_index)
				)
			)
			;force reload of main DCL to refresh everything
			(new_dialog "maa_pagesetupmanager" dcl#)
		  
		  );end action 3 copy template 
		  
		  ;;--------- Delete page setup of current drawing ------------------------------------ 		  
		  ((= action 5);delete page setup
		  
		;	(prompt "\nInside Action 5\n")
				
			;get selected item in template list
			(if (/= (get_tile "list_drawing_pagesetups") "")
				
				(progn
					(setq selectedpagesetup (nth (atoi selectedpagesetup_index) *listarray_drawing_pagesetups))
					(princ selectedpagesetup)
					  (setq pc (vla-get-PlotConfigurations *doc*))
					  
					  (if (vl-catch-all-error-p
							(vl-catch-all-apply 'vla-item (list pc selectedpagesetup))
						  )
						(princ (strcat "\nPage setup \"" selectedpagesetup "\" not found."))
						(progn
						  (vla-delete (vla-item pc selectedpagesetup))
						  (princ (strcat "\nDeleted page setup: " selectedpagesetup))
						)
					  )
					
					;force refresh of the page setup listbox
					(mode_tile "list_drawing_pagesetups" 2)
				)
			)
			;force reload of main DCL to refresh everything
			(new_dialog "maa_pagesetupmanager" dcl#)
		  
		  );end action 5 
		  
		  ;;--------- Option button in main dialog ------------------------------------ 		  
		  ((= action 6)

		;	(prompt "\nInside Action 6\n")
			(show_options_dialog)
			
			;force refresh of the page setup listbox. STILL NOT WORKING
			(mode_tile "list_templates" 2)
		
			(new_dialog "maa_pagesetupmanager" dcl#)

			
			); end action 6	  
		
        ) ; End cond statement
      ) ; End while loop
	;;----------------------------------------------------------------------------- 		  
  
  
  (unload_dialog dcl#)
    ;;  We are done here, clean up and get out
	
    ;;(*error* "") ; call error hdlr to reset sys vars
  ;;  set global vars to nil
  (mapcar '(lambda (x) (set x nil))
          '(*layouts *listarray_pagesetup *listarray_drawing_pagesetups *tablist rvflag dwg_import_pagesetup)
  )
    
  (princ "\n    ***   MAA Page Setup Manager Finished   ***")
  (princ)

	
) ; END DEFUN

(prompt "\nMAA Page Setup Manager Loaded, Enter pagesetups or PSU to run. ")
(princ)

;;/'\./'\./'\./'\./'\./'\./'\./'\./'\./'\./'\./'\./'\.
;;       E n d   O f   M a i n   R o u t i n e        
;;/'\./'\./'\./'\./'\./'\./'\./'\./'\./'\./'\./'\./'\.


;; Popup  -  Lee Mac
;; A wrapper for the WSH popup method to display a message box prompting the user.
;; ttl - [str] Text to be displayed in the pop-up title bar
;; msg - [str] Text content of the message box
;; bit - [int] Bit-coded integer indicating icon & button appearance
;; Returns: [int] Integer indicating the button pressed to exit

(defun LM:popup ( ttl msg bit / wsh rtn )
    (if (setq wsh (vlax-create-object "wscript.shell"))
        (progn
            (setq rtn (vl-catch-all-apply 'vlax-invoke-method (list wsh 'popup msg 0 ttl bit)))
            (vlax-release-object wsh)
            (if (not (vl-catch-all-error-p rtn)) rtn)
        )
    )
)