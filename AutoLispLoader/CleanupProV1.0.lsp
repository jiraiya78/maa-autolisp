;;  =============================================================================
;;  Cleanup Drawing Pro [command name: CLEANUP]
;;  v1.1 - Professional Edition
;;  
;;  Updates:
;;  - Added: Purge RegApps, Flatten Z, Zero-Length Geometry, Empty Text
;;  - Optimized: "Single-Pass" Master Loop for all object processing
;;  - Fixed: RegApp Purge robustness
;;  - SuperDetach (XRef/Datalink/Image cleaning)
;;  - SuperFlatten (1e99 Projection method from Flat.lsp)
;;  =============================================================================

(vl-load-com)

;; =============================================================================
;; 1. GLOBAL VARIABLES & CONFIGURATION
;; =============================================================================
(setq *doc* (vla-get-activedocument (vlax-get-acad-object)))
(setq *RegPath* "HKEY_CURRENT_USER\\Software\\TClnp")
(setq *TrialDays* 15)
(setq *Secret* "CLNPRO")
(setq *ForceOnlineCheck* nil) ;; set to T briefly by c:CHECK-NOW only

;; Initialize Toggles (1=ON, 0=OFF)
;; T1:OffLayers, T2:FrozenLayers, T3:Hatches, T4:ForceByLayer, T5:LayerColor, T6:PurgeAll
;; T7:RegApps, T8:ZeroGeom, T9:EmptyText, T10:Flatten

(defun _InitializeVariables ()
  (if (not Toggle1$) (setq Toggle1$ "0"))
  (if (not Toggle2$) (setq Toggle2$ "0"))
  (if (not Toggle3$) (setq Toggle3$ "0"))
  (if (not Toggle4$) (setq Toggle4$ "1"))
  (if (not Toggle5$) (setq Toggle5$ "1"))
  (if (not Toggle6$) (setq Toggle6$ "0"))
  (if (not Toggle7$) (setq Toggle7$ "1"))
  (if (not Toggle8$) (setq Toggle8$ "0"))
  (if (not Toggle9$) (setq Toggle9$ "0"))
  (if (not Toggle10$) (setq Toggle10$ "0")) ;; Flatten
  (if (not Toggle11$) (setq Toggle11$ "1")) ;; Detach Xref
  (if (not Toggle12$) (setq Toggle12$ "1")) ;; Broken Datalinks
  (if (not Toggle13$) (setq Toggle13$ "0")) ;; All Datalinks
  (if (not Toggle14$) (setq Toggle14$ "0")) ;; Audit
  (if (not ObjectColor) (setq ObjectColor "8"))
)

;; Self-aware path discovery to find the Lisp Directory anchor
(defun get-my-lisp-path ( / s )
  (cond 
    ((and (getvar "LASTPROMPT")
          (setq s (getvar "LASTPROMPT"))
          (setq s (vl-string-left-trim " (load \"" s))
          (setq s (vl-string-right-trim "\") " s))
          (findfile s)) (findfile s))
    ((findfile "CleanUpDrawingv2.3.lsp")) ;; Fallback to your current name
    (t nil)))


;; =============================================================================
;; 2. UTILITY FUNCTIONS
;; =============================================================================

(defun log-msg (msg) (start_list "lb_logger" 2) (add_list msg) (end_list))

(defun _UpdateColorTile (clr / x y)
  (setq x (dimx_tile "ib_color") y (dimy_tile "ib_color"))
  (if (and x y clr) (progn (start_image "ib_color") (fill_image 0 0 x y (atoi clr)) (end_image))))

(defun Pro_SelectColor ( / newColor )
  ;; 1. Open dialog with current color as default
  (setq newColor (acad_colordlg (atoi ObjectColor)))
  
  ;; 2. Logic Validation: Colors 0 (ByBlock) and 256 (ByLayer) are illegal for Layers
  (cond
    ((null newColor) 
      (princ "\nColor selection canceled."))
    
    ((or (= newColor 0) (= newColor 256))
      (alert "Invalid Selection: Layers cannot be set to 'ByLayer' or 'ByBlock'.\nPlease select a standard color (1-255).")
      ;; Fallback: keep existing color or default to 7 (White)
      (if (not ObjectColor) (setq ObjectColor "7"))
      (_UpdateColorTile ObjectColor)
    )
    
    (t 
      (setq ObjectColor (itoa newColor))
      (_UpdateColorTile ObjectColor)
    )
  )
)

;; --- UTILS ---
(defun str-split (s d / p r)
  (while (setq p (vl-string-search d s))
    (setq r (cons (substr s 1 p) r)
          s (substr s (+ p (strlen d) 1)))
  )
  (reverse (cons s r))
)


(defun today-yyyymmdd (/ cdate)
  (setq cdate (rtos (getvar "CDATE") 2 0))
  (atoi (substr cdate 1 8))
)


(defun my-mod (a b)
  (if (= b 0) 0 (- a (* b (fix (/ a b))))))
	
(defun copy-to-clipboard (txt / tempFile file)
  (setq tempFile (strcat (getenv "TEMP") "\\pcid.txt"))
  (setq file (open tempFile "w"))
  (write-line txt file)
  (close file)
  (startapp (strcat "cmd /c type \"" tempFile "\" | clip"))
  (princ "\nCopied to clipboard.")
)

(defun _decrypt (lst)
  (vl-list->string (mapcar '(lambda (x) (- x 3)) lst)) ; Shifted by 3 for basic masking
)


;; Utility to extract and format: XXXXX-YYYYMMDD-XX -> DD-MM-YYYY
(defun clnp-format-expiry-msg (lic / parts expRaw y m d)
  (if (and lic (= (type lic) 'STR) (vl-string-search "-" lic))
    (progn
      (setq parts (str-split lic "-"))
      (if (>= (length parts) 2)
        (progn
          (setq expRaw (nth 1 parts))
          (if (= (strlen expRaw) 8)
            (setq d (substr expRaw 7 2) m (substr expRaw 5 2) y (substr expRaw 1 4)
                  expStr (strcat "Expiry Date: " d "-" m "-" y))
            (setq expStr "Status: Invalid Key Format")
          )
        )
        (setq expStr "")
      )
    )
    (setq expStr "")
  )
  expStr
)

(defun get-my-lisp-path ( / )
  (cond
    ;; 1. The most reliable way: Get the path of the file currently being executed
    ;; This works if the file was loaded via (load) or Drag & Drop
    ((and (getvar "LASTPROMPT")
          (setq s (getvar "LASTPROMPT"))
          (setq s (vl-string-left-trim " (load \"" s))
          (setq s (vl-string-right-trim "\") " s))
          (findfile s))
     (findfile s))

    ;; 2. Fallback: Search for the most likely filenames
    ((findfile "CleanUpDrawingv2.3.lsp"))
    ((findfile "CleanUpDrawing.lsp"))

    ;; 3. Final Fallback: Return nil if absolutely lost
    (t nil)
  )
)

(defun GetLockedLayers () (vlax-for lay (vla-get-layers *doc*) (if (= :vlax-true (vla-get-lock lay)) (setq LockedLayers (cons (vla-get-name lay) LockedLayers)))))
(defun UnlockLockedLayers () (vlax-for lay (vla-get-layers *doc*) (vla-put-lock lay :vlax-false)))
(defun RelockLockedLayers () (if LockedLayers (foreach name LockedLayers (vla-put-lock (vla-item (vla-get-layers *doc*) name) :vlax-true))))

;; =============================================================================
;; 3. CORE CLEANUP LOGIC (MASTER LOOP)
;; =============================================================================


(defun start-cleanup-pro ( / startTime totalBlks currentBlk)

	(start_list "lb_logger" 3) 
  (end_list)
  
  (mode_tile "yes" 0) (mode_tile "no" 1)
  (setq startTime (getvar "MILLISECS"))
  
  (_InitProgressBar) (setq progress-max-count 0 progress-current-count 0)
  (setq totalBlks (vla-get-count (vla-get-blocks *doc*)) currentBlk 0)
  
;; --- PHASE 1: REFERENCE & DATABASE PREP ---
  
  ;; 1. Detach XRefs (Toggle 11)
  (if (= Toggle11$ "1") (progn 
	(log-msg "Checking XRefs...") (_DetachUnresolvedXrefs)
	(log-msg "Checking Image XRefs...") (_DetachUnreferencedImages)
	))

  ;; 2. Datalinks (Toggle 12 & 13)
  (if (= Toggle13$ "1")
      (progn (log-msg "Removing ALL Datalinks...") (_RemoveDatalinks T))     ;; Nuclear
      (if (= Toggle12$ "1")
          (progn (log-msg "Removing Broken Datalinks...") (_RemoveDatalinks nil))) ;; Surgical
  )

  ;; 3. RegApps (Toggle 7)
  (if (= Toggle7$ "1") (progn (log-msg "Purging RegApps...") (purge-regapps)))

  ;; 4. Layers (Toggle 1 & 2)
  (if (or (= Toggle1$ "1") (= Toggle2$ "1")) (progn (log-msg "Scanning Layers...") (delete-off-frozen Toggle1$ Toggle2$)))
  
  ;; --- PHASE 2: GLOBAL FLATTEN (The 1e99 Method) ---
  ;; We do this BEFORE object processing so geometry is stable
  (if (= Toggle10$ "1") (progn (log-msg "Flattening Drawing (SuperFlat)...") (_SuperFlatten)))

  ;; --- PHASE 3: STANDARDS ---
  (if (= Toggle5$ "1") (progn (log-msg (strcat "Setting Layers to Color " ObjectColor "...")) (change-layer-color)))
  
  ;; --- PHASE 4: MASTER OBJECT LOOP ---
  (if (or (= Toggle4$ "1") (= Toggle3$ "1") (= Toggle8$ "1") (= Toggle9$ "1"))
      (progn 
        (log-msg "Processing Objects...") 
        (process-master-loop totalBlks)
      )
  )
  
  ;; --- PHASE 5: FINALIZE ---
  
  ;; Audit (Toggle 14)
 ;; (if (= Toggle14$ "1") (progn (log-msg "Auditing Database...") (command "_.audit" "_y")))

  ;; Final Purge (Toggle 6)
  (if (= Toggle6$ "1") (progn (log-msg "Deep Purging database...") (vla-purgeall *doc*)))

  (log-msg "--- PROCESS COMPLETE ---")(vlr-beep-reaction)
  (log-msg (strcat "Time: " (rtos (/ (- (getvar "MILLISECS") startTime) 1000.0) 2 2) "s"))
  (setq *ExecutePerformed* T)
  
  (mode_tile "no" 0) (set_tile "no" "Close")
  (vla-Regen *doc* acActiveViewport)
)

;; --- NEW FUNCTIONS FROM SUPERDETACH & FLAT ---

(defun _DetachUnresolvedXrefs ( / ent tempBit str blkName)
  (setq ent nil str "")
  (while (setq ent (tblnext "block" (not ent)))
    (setq tempBit (cdr (assoc 70 ent)))
    (if (and (equal (logand 4 tempBit) 4) (zerop (logand 32 tempBit))) ;; Is Xref and Not Overlay
      (if (not (findfile (cdr (assoc 1 ent))))
        (progn
          (setq blkName (cdr (assoc 2 ent)))
          (log-msg (strcat "Detaching: " blkName))
          (if (= str "") (setq str blkName) (setq str (strcat str "," blkName)))
        )
      )
    )
  )
  (if (/= str "") (command "_.xref" "_detach" str))
)

(defun _DetachUnreferencedImages ()

	(if (and 
			(setq a (dictsearch (namedobjdict) "ACAD_IMAGE_DICT"))
			(assoc 350 a)
		  )
		(progn
		  (setq b nil)
		  (if (setq s (ssget "X" (list (cons 0 "IMAGE"))))
			(progn
			  (setq n 0)
			  (repeat (sslength s)
				(setq b (cons (cdr (assoc 340 (entget (ssname s n)))) b)
					  n (1+ n))
			  )
			)
		  )
		  
		  (setq n nil)
		  (while (setq n (tblnext "BLOCK" (not n)))
			(setq s (cdr (assoc -2 n)))
			(while s
			  (if (= (cdr (assoc 0 (setq c (entget s)))) "IMAGE")
				(setq b (cons (cdr (assoc 340 c)) b))
			  )
			  (setq s (entnext s))
			)
		  )
		  
		  (setq n1 0)
		  (foreach x a
			(if (and (= (car x) 350) (not (member (cdr x) b)))
			  (progn 
				;(princ (strcat "\n  ? Removing unreferenced image: " (cdr (assoc 1 (entget (cdr x))))))
				(entdel (cdr x)) 
				;(setq n1 (1+ n1)
				;	  removedCount (1+ removedCount))
			  )
			)
		  )
		)
	  )

)

(defun _RemoveDatalinks ( removeAll / dict item obj path removed )
  (setq removed 0)
  (if (setq dict (dictsearch (namedobjdict) "ACAD_DATALINK"))
    (foreach item dict
      (if (= (car item) 350) ;; Soft-pointer to datalink
        (progn
          (setq obj (vlax-ename->vla-object (cdr item)))
          (if removeAll
             (progn (vla-delete obj) (setq removed (1+ removed)))
             (progn
                ;; Check if broken
                (setq path (vl-catch-all-apply 'vlax-get-property (list obj 'ConnectionString)))
                (if (and (not (vl-catch-all-error-p path)) (/= path "") (not (findfile path)))
                    (progn (vla-delete obj) (setq removed (1+ removed)))
                )
             )
          )
        )
      )
    )
  )
  (if (> removed 0) (log-msg (strcat "Removed " (itoa removed) " Datalinks.")))
)

(defun _SuperFlatten ( / org )
  ;; The robust 1e99 method from Flat.lsp
  (setq org (vlax-3D-point 0 0 0))
  (vlax-for blk (vla-get-blocks *doc*)
       (if (= :vlax-false (vla-get-isxref blk))
           (vlax-for obj blk
               (if (vlax-write-enabled-p obj)
                   (foreach elv '(1e99 -1e99) 
                     (vl-catch-all-apply 'vla-move (list obj org (vlax-3D-point 0 0 elv)))
                   )
               )
           )
       )
   )
)

;; --- EXISTING FUNCTIONS ---

(defun change-layer-color ( / lay layName targetColor )
  (setq targetColor (atoi ObjectColor))
  (vlax-for lay (vla-get-layers *doc*)
    (setq layName (vla-get-name lay))
    
    ;; Condition 1: Exclude XRef-dependent layers (they contain "|")
    ;; Condition 2: Only change if the color is different from the target
    (if (and (not (vl-string-search "|" layName))
             (/= (vla-get-color lay) targetColor)) 
        (progn
          (vl-catch-all-apply 'vla-put-color (list lay targetColor))
          
          ;; Optional: Force layers to be ON and THAWED so the color change is visible
          ;; (if (= (vla-get-LayerOn lay) :vlax-false) (vla-put-LayerOn lay :vlax-true))
        )
    )
  )
)

(defun purge-regapps (/ regapps)
  (setq regapps (vla-get-RegisteredApplications *doc*))
  (vlax-for app regapps
    (if (not (wcmatch (vla-get-name app) "ACAD"))
      (vl-catch-all-apply 'vla-delete (list app))
    )
  )
)

(defun delete-off-frozen (do_off do_froz / list-del ss i layName)
  (vlax-for lay (vla-get-layers *doc*)
    (cond
      ((and (= do_off "1") (= :vlax-false (vla-get-LayerOn lay))) (setq list-del (cons (vla-get-name lay) list-del)))
      ((and (= do_froz "1") (= :vlax-true (vla-get-Freeze lay))) (setq list-del (cons (vla-get-name lay) list-del)))
    )
  )
  (if list-del
    (foreach layName list-del
       (if (setq ss (ssget "_X" (list (cons 8 layName))))
           (repeat (setq i (sslength ss))
               (vl-catch-all-apply 'vla-delete (list (vlax-ename->vla-object (ssname ss (setq i (1- i))))))
           )
       )
    )
  )
)

(defun process-master-loop (totalBlks / bName currentBlk obj oName isModelOrPaper deleted)
  (setq currentBlk 0)
  (vlax-for blk (vla-get-blocks *doc*)
    (setq bName (vla-get-Name blk))
    (if (= :vlax-false (vla-get-IsXRef blk))
      (progn
        (setq currentBlk (1+ currentBlk))
        (if (= (rem currentBlk 15) 0) (_UpdateProgressBar currentBlk totalBlks))
        (setq isModelOrPaper (or (wcmatch (strcase bName) "*MODEL_SPACE*") (wcmatch (strcase bName) "*PAPER_SPACE*")))

        (vlax-for obj blk
          (setq oName (vla-get-ObjectName obj))
          (setq deleted nil)
          
          ;; 1. Hatches (Toggle 3)
          (if (and (= Toggle3$ "1") 
                   (= oName "AcDbHatch")
                   (vlax-property-available-p obj 'PatternName))
              (if (= (strcase (vla-get-PatternName obj)) "SOLID") ;; Use strcase to catch "Solid" and "SOLID"
                  (progn 
                    (vl-catch-all-apply 'vla-delete (list obj))
                    (setq deleted T)
                  )
              )
          )
          
          ;; 2. Zero Geometry (Toggle 8)
          (if (and (not deleted) (= Toggle8$ "1"))
            (cond
              ((= oName "AcDbLine")
               (if (< (distance (vlax-get obj 'StartPoint) (vlax-get obj 'EndPoint)) 1e-6) (progn (vla-delete obj) (setq deleted T))))
              ((or (= oName "AcDbPolyline") (= oName "AcDb2dPolyline"))
               (if (< (vla-get-Length obj) 1e-6) (progn (vla-delete obj) (setq deleted T))))
            )
          )

          ;; 3. Empty Text (Toggle 9)
          (if (and (not deleted) (= Toggle9$ "1") (or (= oName "AcDbText") (= oName "AcDbMText")))
              (if (= (vl-string-trim " \t\n" (vla-get-TextString obj)) "") (progn (vla-delete obj) (setq deleted T)))
          )

          ;; B. MODIFICATION CHECKS (Only if not deleted)
          (if (not deleted)
            (progn
              ;; Text Stripping
              (if (and (= Toggle4$ "1") (or (= oName "AcDbMText") (= oName "AcDbMLeader")))
                  (_strip-color-overrides obj))
              
              ;; Force ByLayer/ByBlock (Toggle 4)
              (if (and (= Toggle4$ "1") (not deleted))
                (progn
                  ;; A. Strip internal color overrides for MText and MLeaders
                  (if (member oName '("AcDbMText" "AcDbMLeader"))
                    (vl-catch-all-apply 'vla-put-TextString 
                      (list obj (_UnformatMText (vla-get-TextString obj))))
                  )

                  ;; B. Set Object Color Property
                  (if isModelOrPaper
                      (vla-put-color obj 256) ;; ByLayer
                      (vla-put-color obj 0)   ;; ByBlock
                  )
                  
                  ;; C. Handle Attributes
                  (if (and (= oName "AcDbBlockReference") (= (vla-get-HasAttributes obj) :vlax-true))
                      (foreach att (vlax-invoke obj 'GetAttributes) (vla-put-color att 256)))
                )
              )
            )
          )
		  
        )
      )
    )
  )
  (_UpdateProgressBar totalBlks totalBlks)
)

;; --- THE MASTER OBJECT PROCESSOR ---
;; Combines all object-level checks into ONE iteration per block



(defun _InitProgressBar ()
  (setq imx (dimx_tile "im_progressbar") imy (dimy_tile "im_progressbar"))
  (if (and imx imy) (progn (start_image "im_progressbar") (fill_image 0 0 imx imy 252) (end_image))))

(defun _UpdateProgressBar (val maxVal)
  (if (and imx imy (> maxVal 0))
    (progn (start_image "im_progressbar") (fill_image 0 0 (fix (/ (* (float val) imx) maxVal)) imy 5) (end_image))))

;; =============================================================================
;; 3. MTEXT FORMATTING STRIPPER (The Fix)
;; =============================================================================

(defun _strip-color-overrides (obj / txt)
  (setq txt (vla-get-TextString obj))
  ;; Check if string contains a color override code \C or \c
  (if (wcmatch (strcase txt) "*\\C#*;*")
    (progn
      (while (wcmatch (strcase txt) "*\\C#*;*")
        (setq txt (reg-replace "\\\\[Cc][0-9]+;" "" txt))
      )
      (vla-put-TextString obj txt)
    )
  )
)

(defun _UnformatMText (str / regex)
  (while (wcmatch (strcase str) "*\\C#*;*")
    (setq str 
      (vl-string-subst "" 
        (substr str 
          (setq pos (vl-string-search "\\C" (strcase str)))
          (+ 2 (vl-string-search ";" (substr str pos)))
        )
        str
      )
    )
  )
  str
)

;; Simple LISP-based replace (since we can't use full Regex without external libs)
(defun reg-replace (pat repl str / pos len)
  (while (setq pos (vl-string-search (strcase pat) (strcase str)))
    ;; This is a simplified version; in a real scenario, we use specialized logic
    ;; for AutoCAD formatting strings.
    (setq str (strcat (substr str 1 pos) repl (substr str (+ pos 5)))) ;; Basic skip for \C...;
  )
  ;; Improved Logic for MText color stripping specifically:
  (_clean-mtext-colors str)
)

(defun _clean-mtext-colors (str / res i char)
  ;; Iteratively removes {\C...; } and \C...; patterns
  (setq res "")
  (setq i 1)
  (while (<= i (strlen str))
    (setq char (substr str i 2))
    (if (wcmatch (strcase char) "\\C")
        (progn 
          (setq i (1+ i))
          (while (and (<= i (strlen str)) (/= (substr str i 1) ";")) (setq i (1+ i)))
        )
        (setq res (strcat res (substr str i 1)))
    )
    (setq i (1+ i))
  )
  res
)

;; =============================================================================
;; 4. DIALOG & INTERFACE (UPDATED)
;; =============================================================================

(defun GenerateDCL ( / f path)
  (setq path (strcat (getvar "TEMPPREFIX") "CleanupPro_v2.1.dcl"))
  (setq f (open path "w"))
  (write-line "CleanerPro : dialog { label = \"Cleanup Drawing Pro v2.1\"; " f)
  (write-line "  : row { " f)
  
  ;; --- COLUMN 1: References & Geometry ---
  (write-line "    : column { " f)
  (write-line "      : boxed_column { label = \"References & Links (New)\"; " f)
  (write-line "        : toggle {key=\"T11\"; label=\"Detach Missing XRefs\";} " f)
  (write-line "        : toggle {key=\"T12\"; label=\"Remove Broken Datalinks\";} " f)
  (write-line "        : toggle {key=\"T13\"; label=\"Remove ALL Datalinks (Nuclear)\";} " f)
  (write-line "      }" f)
  (write-line "      : boxed_column { label = \"Geometry\"; " f)
  (write-line "        : toggle {key=\"T10\"; label=\"Super Flatten (Z=0)\";} " f)
  (write-line "        : toggle {key=\"T8\"; label=\"Delete Zero-Length Objects\";} " f)
  (write-line "        : toggle {key=\"T3\"; label=\"Delete SOLID Hatches\";} " f)
  (write-line "      }" f)
  (write-line "    }" f)

  ;; --- COLUMN 2: Layers, Standards & Finalize ---
  (write-line "    : column { " f)
  (write-line "      : boxed_column { label = \"Layers & Database\"; " f)
  (write-line "        : toggle {key=\"T1\"; label=\"Remove OFF Layer Objects\";} " f)
  (write-line "        : toggle {key=\"T2\"; label=\"Remove FROZEN Layer Objects\";} " f)
  (write-line "        : toggle {key=\"T7\"; label=\"Purge Registered Apps\";} " f)
  (write-line "        : toggle {key=\"T9\"; label=\"Delete Empty Text Entities\";} " f)
  (write-line "      }" f)
  (write-line "      : boxed_column { label = \"Standards\"; " f)
  (write-line "        : toggle {key=\"T4\"; label=\"Force ByLayer / ByBlock nesting\";} " f)
  (write-line "        : row { vertical_margin = none; " f)
  (write-line "          : toggle {key=\"T5\"; label=\"Set all Layers to Color:\";} " f)
  (write-line "          : image_button {key=\"ib_color\"; width=8; height=1.2; color=0;} " f)
  (write-line "        } " f)
  (write-line "      }" f)
  (write-line "      : boxed_column { label = \"Finalize\"; " f)
  (write-line "        : toggle {key=\"T14\"; label=\"Perform Audit\";} " f)
  (write-line "        : toggle {key=\"T6\"; label=\"Deep Purge (Purge All)\";} " f)
  (write-line "      }" f)
  (write-line "    }" f)
  (write-line "  }" f) ;; End Row
  
  (write-line "  spacer; " f)
  (write-line "  : row { " f)
  (write-line "    : button {key=\"help\"; label=\"License Manager\"; fixed_width=true; width=15;} " f)
  (write-line "    : button {key=\"yes\"; label=\"Execute\"; is_default=true; fixed_width=true; width=12;} " f)
  (write-line "    : button {key=\"no\"; label=\"Close\"; is_cancel=true; fixed_width=true; width=12;} " f)
  (write-line "  }" f)
  
  (write-line "  : column { " f)
  (write-line "    : list_box {key=\"lb_logger\"; width=50; height=15; label = \"Process Monitor\";} " f)
  (write-line "    : image {key=\"im_progressbar\"; width=50; height=1; color=0;} " f)
  (write-line "  }" f)
  
  (write-line "}" f)
  (close f)
  ;path
  
  path
  
)


;; Converts any value (T, nil, or string) to a DCL-safe toggle string ("1" or "0")
(defun _to-dcl-str (val)
  (cond
    ((= val T) "1")
    ((or (null val) (= val "0")) "0")
    (t "1") ;; If it's "1" or anything else, return "1"
  )
)

(defun CleanupDialogBox ( / Dcl_Id% dcl_path Return# )
  (setq dcl_path (GenerateDCL))
  (setq Dcl_Id% (load_dialog dcl_path))
  (if (not (new_dialog "CleanerPro" Dcl_Id%)) (exit))
  
  (if (not *IsAuthorized*)
    (progn (mode_tile "yes" 1) (log-msg "RESTRICTED: Please activate via License Manager.")))

  (set_tile "T1" (_to-dcl-str Toggle1$))
  (set_tile "T2" (_to-dcl-str Toggle2$))
  (set_tile "T3" (_to-dcl-str Toggle3$))
  (set_tile "T4" (_to-dcl-str Toggle4$))
  (set_tile "T5" (_to-dcl-str Toggle5$))
  (set_tile "T6" (_to-dcl-str Toggle6$))
  (set_tile "T7" (_to-dcl-str Toggle7$))
  (set_tile "T8" (_to-dcl-str Toggle8$))
  (set_tile "T9" (_to-dcl-str Toggle9$))
  (set_tile "T10" (_to-dcl-str Toggle10$))
  (set_tile "T11" (_to-dcl-str Toggle11$))
  (set_tile "T12" (_to-dcl-str Toggle12$))
  (set_tile "T13" (_to-dcl-str Toggle13$))
  (set_tile "T14" (_to-dcl-str Toggle14$))
  
  (_InitProgressBar) (_UpdateColorTile ObjectColor)

  (action_tile "T1" "(setq Toggle1$ $value)")
  (action_tile "T2" "(setq Toggle2$ $value)")
  (action_tile "T3" "(setq Toggle3$ $value)")
  (action_tile "T4" "(setq Toggle4$ $value)")
  (action_tile "T5" "(setq Toggle5$ $value)")
  (action_tile "T6" "(setq Toggle6$ $value)")
  (action_tile "T7" "(setq Toggle7$ $value)")
  (action_tile "T8" "(setq Toggle8$ $value)")
  (action_tile "T9" "(setq Toggle9$ $value)")
  (action_tile "T10" "(setq Toggle10$ $value)")
  (action_tile "T11" "(setq Toggle11$ $value)")
  (action_tile "T12" "(setq Toggle12$ $value)")
  (action_tile "T13" "(setq Toggle13$ $value)")
  (action_tile "T14" "(setq Toggle14$ $value)")
  (action_tile "ib_color" "(Pro_SelectColor)")
  
  (action_tile "help" "(done_dialog 3)")
  (action_tile "yes" "(start-cleanup-pro)")
  (action_tile "no" "(done_dialog 0)")
  
  (setq Return# (start_dialog))
  (unload_dialog Dcl_Id%)
  (vl-file-delete dcl_path)

  ;; NOTE: This function intentionally does NOT loop or call c:CLEANUP /
  ;; c:ACTIVATE itself. c:CLEANUP owns the while-loop and branches on
  ;; Return# exactly once per iteration. Having both this function AND
  ;; c:CLEANUP react to Return#==3 (or ==1) was causing the dialog to be
  ;; opened twice per click, and the online-status check to run twice.

  Return#
)

;; =========================================================================
;; 3. HARDWARE & IDENTITY LOGIC
;; =========================================================================

(defun get-wmi-uuid (/ wmi col itm uuid)
  (setq uuid nil)
  (setq wmi (vl-catch-all-apply 'vlax-get-object (list "winmgmts:\\\\.\\root\\cimv2")))
  (if (not (vl-catch-all-error-p wmi))
    (progn
      (setq col (vl-catch-all-apply 'vlax-invoke (list wmi 'ExecQuery "SELECT UUID FROM Win32_ComputerSystemProduct")))
      (if (not (vl-catch-all-error-p col))
        (vlax-for itm col (setq uuid (vlax-get itm 'UUID)))
      )
    )
  )
  uuid
)

(defun get-pc-id (/ uuid raw sum)
  (setq uuid (get-wmi-uuid))
  (if (or (null uuid) (wcmatch uuid "*000000*"))
    (setq raw (strcat (getenv "COMPUTERNAME") (getenv "USERNAME")))
    (setq raw uuid)
  )
  ;; Improved hashing for a longer, more unique ID
  (setq sum 0)
  (foreach char (vl-string->list raw)
    (setq sum (+ (* sum 31) char))
  )
  ;; Returns a 10-character unique ID
  (substr (itoa (abs sum)) 1 10)
)

(defun pcid-tail6 (pcid)
  (if (<= (strlen pcid) 6) pcid (substr pcid (- (strlen pcid) 5))))

(defun clnp-get-sig (p d / s)
  (setq s 0)
  ;; This combines PCID, Date, AND the Secret Key before summing
  ;; Example: "1284676520" + "20260331" + "CLNPRO"
  (foreach c (vl-string->list (strcat p d *Secret*)) 
    (setq s (+ s c))
  )
  (itoa s)
)

;; =========================================================================
;; 4. LICENSE VALIDATION & FILE I/O
;; =========================================================================

(defun get-docs-path ()
  (vl-registry-read "HKEY_CURRENT_USER\\Software\\Microsoft\\Windows\\CurrentVersion\\Explorer\\Shell Folders" "Personal")
)

(defun get-lcs-fullname (/ pcid)
  (strcat (get-docs-path) "\\license-" *Secret* (get-pc-id) ".lcs")
)

(defun get-stored-license (/ lic f path)
  (setq path (get-lcs-fullname)
        lic (vl-registry-read *RegPath* "Key"))
  (if (not lic)
    (if (and path (findfile path))
      (if (setq f (open path "r")) (progn (setq lic (read-line f)) (close f)))
    )
  )
  lic
)

(defun validate-license (lic / pcid parts k-pcid k-date k-sig today valid-sig)
  (setq pcid (get-pc-id) today (today-yyyymmdd))
  (if (and lic (= (type lic) 'STR) (vl-string-search "-" lic))
    (progn
      (setq parts (str-split lic "-"))
      (if (>= (length parts) 3)
        (progn
          (setq k-pcid (nth 0 parts) 
                k-date (nth 1 parts) 
                k-sig  (nth 2 parts))
          
          ;; Generate the signature locally using the app's secret key
          (setq valid-sig (clnp-get-sig k-pcid k-date)) 
          
          (cond
            ((/= k-pcid pcid) (list nil "Error: License belongs to another PC."))
            ((/= k-sig valid-sig) (list nil "Error: Invalid Activation Code."))
            ((< (atof k-date) today) (list nil "Error: License has expired."))
            (T (list T "Success"))
          )
        )
        (list nil "Error: Invalid Key Format.")
      )
    )
    (list nil "Error: No Key Entered.")
  )
)

(defun save-local-license (lic / f path)
  (setq path (get-lcs-fullname))
  (vl-registry-write *RegPath* "Key" lic)
  (if (setq f (open path "w")) (progn (write-line lic f) (close f)))
)

(defun clnp-handle-activation ( / k res rawResponse )
  (setq k (get_tile "lic_box"))
  (setq res (validate-license k))
  
  (if (car res)
    (progn
      (save-local-license k) ;; Saves to Registry and .lcs file
      ;; Activation is a deliberate, infrequent user action, so we still
      ;; check online here directly (with the same 800ms timeout) and
      ;; refresh the cache so the 30-day throttle restarts from now.
      (setq rawResponse (check-online-status (get-pc-id) "ACTIVATE" k))
      (if (not (member rawResponse '("OFFLINE" "COM_ERROR")))
        (set-online-cache (car (parse-online-response rawResponse))))
      
      ;; Missing Success Alert added
      (alert "License Successfully Activated! Please restart the command to enable all features.")
      (setq *IsAuthorized* T)
      (done_dialog 1)
    )
    (progn
      ;; If validation fails, show error in the red text area
      (set_tile "res_msg" (cadr res))
      (mode_tile "lic_box" 2)
    )
  )
)

;; =============================================================================
;; 5. MULTI-ANCHOR LICENSE & SECURITY
;; =============================================================================

(setq *DevEmail* "developer@yourdomain.com") ;; SET YOUR EMAIL HERE

(defun get-anchor-paths (/ appData userDocs)
  ;; 1. User Documents (Stable fallback for the lisp folder)
  (setq userDocs (vl-registry-read "HKEY_CURRENT_USER\\Software\\Microsoft\\Windows\\CurrentVersion\\Explorer\\Shell Folders" "Personal"))

  ;; 2. AppData Microsoft Protect (Your existing high-security anchor)
  (setq appData (strcat (getenv "AppData") "\\Microsoft\\Protect"))
  (if (not (vl-file-directory-p (strcat (getenv "AppData") "\\Microsoft")))
      (vl-mkdir (strcat (getenv "AppData") "\\Microsoft")))
  (if (not (vl-file-directory-p appData)) (vl-mkdir appData))

	;; 3. AppData Local / TClnp (New reliable anchor replacing TEMP)
  (setq localAppData (strcat (getenv "LocalAppData") "\\TClnp"))
  (if (not (vl-file-directory-p localAppData)) 
      (vl-mkdir localAppData)
  )
	  
  (list
    (strcat userDocs "\\CLNP_cfg.dat")            ;; 1. Documents Folder
    "HKEY_CURRENT_USER\\Software\\TClnp\\TID"     ;; 2. Registry
    (strcat localAppData "\\sys_data.tmp")      		  ;; 3. User Temp (NOT Windows/Temp)
    (strcat appData "\\user_sys.dat")             ;; 4. AppData Protect
  )
)

(defun all-match-p (lst)
  (if (<= (length lst) 1) T (not (vl-some '(lambda (x) (/= x (car lst))) (cdr lst))))
)

(defun set-trial-anchors (datStr / anchors f)
  (setq anchors (get-anchor-paths))
  (if (setq f (open (nth 0 anchors) "w")) (progn (write-line datStr f) (close f)))
  (vl-registry-write *RegPath* "TID" datStr)
  (if (setq f (open (nth 2 anchors) "w")) (progn (write-line datStr f) (close f)))
  (if (setq f (open (nth 3 anchors) "w")) (progn (write-line datStr f) (close f)))
)

;; Returns an ABSOLUTE minute count, but rebased to days-since-2025-01-01
;; rather than a full Julian Day Number. A full JDN is already ~2.46
;; million, and JDN*1440 (~3.5 billion) overflows AutoLISP's 32-bit
;; signed integer range (~+/-2.1 billion), which silently wraps into
;; negative numbers - this was the actual cause of the corrupted trial/
;; cache values. Days-since-2025-01-01 stays in the low thousands for
;; decades, so day*1440 + hh*60+mm stays safely within 32-bit range while
;; still never wrapping at month/year boundaries like the original
;; day-of-month-only version did.
(defun _julian-day-number (y m d / a y2 m2)
  ;; Standard Gregorian-calendar JDN algorithm (integer math only)
  (setq a (fix (/ (- 14 m) 12)))
  (setq y2 (- (+ y 4800) a))
  (setq m2 (+ m (* 12 a) -3))
  (+ d
     (fix (/ (+ (* 153 m2) 2) 5))
     (* 365 y2)
     (fix (/ y2 4))
     (- (fix (/ y2 100)))
     (fix (/ y2 400))
     -32045
  )
)

;; JDN of 2025-01-01, used purely to rebase to a small day count.
(setq *EpochJDN* (_julian-day-number 2025 1 1))

(defun current-time-mins (/ cdate yyyy mm dd hh mn daysSinceEpoch)
  (setq cdate (rtos (getvar "CDATE") 2 6)) ;; "YYYYMMDD.HHMMSS" as text
  (setq yyyy (atoi (substr cdate 1 4)))
  (setq mm   (atoi (substr cdate 5 2)))
  (setq dd   (atoi (substr cdate 7 2)))
  (setq hh   (atoi (substr cdate 10 2)))
  (setq mn   (atoi (substr cdate 12 2)))
  (setq daysSinceEpoch (- (_julian-day-number yyyy mm dd) *EpochJDN*))
  (+ (* daysSinceEpoch 1440) (* hh 60) mn)
)

;; Inverse of the date math in current-time-mins: converts an absolute
;; minute count (days-since-2025-01-01 based) back into a real calendar
;; date string "YYYYMMDD", e.g. for sending the local trial-start date to
;; the server. Standard JDN -> Gregorian inverse algorithm.
(defun mins-to-yyyymmdd (mins / totalDays jdn a b c d e m day month year)
  (setq totalDays (fix (/ mins 1440.0)))
  (setq jdn (+ totalDays *EpochJDN*))
  (setq a (+ jdn 32044))
  (setq b (fix (/ (+ (* 4 a) 3) 146097)))
  (setq c (- a (fix (/ (* 146097 b) 4))))
  (setq d (fix (/ (+ (* 4 c) 3) 1461)))
  (setq e (- c (fix (/ (* 1461 d) 4))))
  (setq m (fix (/ (+ (* 5 e) 2) 153)))
  (setq day   (+ (- e (fix (/ (+ (* 153 m) 2) 5))) 1))
  (setq month (+ m 3 (* -12 (fix (/ m 10)))))
  (setq year  (+ (* 100 b) d -4800 (fix (/ m 10))))
  (strcat
    (itoa year)
    (if (< month 10) "0" "") (itoa month)
    (if (< day 10) "0" "") (itoa day)
  )
)


;; Read-only helper for check-online-status: returns the local trial-start
;; date as "YYYYMMDD" for the server to compare against its own recorded
;; join date, or "" if no (consistent) local anchor exists yet. Unlike
;; get-trial-status, this NEVER writes/creates anchors - it only reads
;; whatever is already there, since a URL-building helper should not have
;; the side effect of starting a new trial.
(defun get-local-trial-start-yyyymmdd (/ anchors dates f val firstDate)
  (setq anchors (get-anchor-paths) dates nil)
  (if (and (nth 0 anchors) (setq f (open (nth 0 anchors) "r")))
      (progn (setq dates (cons (read-line f) dates)) (close f)))
  (if (setq val (vl-registry-read *RegPath* "TID"))
      (setq dates (cons val dates)))
  (if (and (nth 2 anchors) (setq f (open (nth 2 anchors) "r")))
      (progn (setq dates (cons (read-line f) dates)) (close f)))
  (if (and (nth 3 anchors) (setq f (open (nth 3 anchors) "r")))
      (progn (setq dates (cons (read-line f) dates)) (close f)))

  (if (and (= (length dates) 4) (all-match-p dates))
    (progn
      (setq firstDate (atof (car dates)))
      ;; Same sanity bound as get-trial-status: don't send obviously
      ;; corrupted/incompatible data to the server.
      (if (and (>= firstDate 0) (< firstDate (* 36500 1440)))
        (mins-to-yyyymmdd firstDate)
        ""
      )
    )
    "" ;; no anchors yet, or they disagree - nothing meaningful to send
  )
)

(defun get-trial-status (/ anchors dates today firstDate f val now diffMins diffDays)
  (setq anchors (get-anchor-paths) 
        dates nil)
  
  (setq now (current-time-mins)) ;; absolute minutes (Julian-day based)
  
  ;; Collect dates from all 4 anchors to ensure integrity
  (if (and (nth 0 anchors) (setq f (open (nth 0 anchors) "r"))) 
      (progn (setq dates (cons (read-line f) dates)) (close f)))
  (if (setq val (vl-registry-read *RegPath* "TID")) 
      (setq dates (cons val dates)))
  (if (and (nth 2 anchors) (setq f (open (nth 2 anchors) "r"))) 
      (progn (setq dates (cons (read-line f) dates)) (close f)))
  (if (and (nth 3 anchors) (setq f (open (nth 3 anchors) "r"))) 
      (progn (setq dates (cons (read-line f) dates)) (close f)))

  (cond
    ;; First Run: Create the anchors
    ((= (length dates) 0) 
     (set-trial-anchors (rtos now 2 0)) 
     (list T *TrialDays*)) 

    ;; Tampering Check
    ((or (/= (length dates) 4) (not (all-match-p dates))) 
     (list nil "Access Blocked: Trial data integrity failure."))

    ;; Calculate Expiry
    (T 
     (setq firstDate (atof (car dates)))
     (setq diffMins (- now firstDate))
     ;; firstDate values written under an older scale (e.g. before this
     ;; codebase's current-time-mins switched to absolute Julian-day
     ;; minutes) would produce a diff so large or so negative that the
     ;; result is meaningless garbage rather than a real day count. Treat
     ;; any wildly out-of-range diff as corrupted/incompatible anchor data
     ;; and restart the trial cleanly, instead of showing a nonsense
     ;; number like "750850032 days left".
     (if (or (< diffMins (* -1 1440)) (> diffMins (* 3650 1440)))
       (progn
         (set-trial-anchors (rtos now 2 0))
         (list T *TrialDays*)
       )
       (progn
         (setq diffDays (/ diffMins 1440.0)) ;; minutes -> days
         (if (> diffDays *TrialDays*) 
            (list nil "Trial Expired.")
            (list T (fix (+ 0.9999 (- *TrialDays* diffDays))))) ;; round up so the last partial day still shows >=1
       )
     )
    )
  )
)

;; =========================================================================
;; 5b. ONLINE CHECK CACHE (Monthly throttle, stored across the 4 anchors)
;; =========================================================================
;; Cache record format stored in each anchor: "<status>|<lastCheckMinutes>"
;; e.g. "ACTIVE|757440"
;; We piggyback on the SAME 4 anchor paths used for trial integrity, but
;; under a distinct key/filename suffix so we don't collide with trial data.

(setq *OnlineCheckIntervalMins* (* 30 1440)) ;; 30 days, in minutes

;; Returns the 3 FILE-based cache paths (Documents, Temp, AppData-Protect).
;; The registry slot is handled separately via vl-registry-write/read on
;; *RegPath* + "OC", matching the pattern used elsewhere in this file
;; (e.g. get-trial-status), so it is not included in this list.
(defun get-online-cache-paths (/ anchors)
  (setq anchors (get-anchor-paths))
  (list
    (strcat (nth 0 anchors) ".oc")          ;; 1. Documents Folder companion file
    (strcat (nth 2 anchors) ".oc")           ;; 2. User Temp companion file
    (strcat (nth 3 anchors) ".oc")           ;; 3. AppData Protect companion file
  )
)

(defun _read-file-line (path / f s)
  (if (and path (findfile path) (setq f (open path "r")))
    (progn (setq s (read-line f)) (close f) s)
    nil
  )
)

(defun _write-file-line (path s / f)
  (if (and path (setq f (open path "w")))
    (progn (write-line s f) (close f) T)
    nil
  )
)

;; Writes the same cache record to the registry + all 3 file anchors
;; (mirrors set-trial-anchors)
(defun set-online-cache (status / paths rec)
  (setq paths (get-online-cache-paths))
  (setq rec (strcat status "|" (rtos (current-time-mins) 2 0)))
  (_write-file-line (nth 0 paths) rec)
  (vl-registry-write *RegPath* "OC" rec)
  (_write-file-line (nth 1 paths) rec)
  (_write-file-line (nth 2 paths) rec)
  rec
)

;; Reads cache records from the registry + all 3 file anchors. Returns
;; (status . ageMins) using the MOST RECENT record found (so a single
;; missing/cleared anchor doesn't force an unnecessary re-check). This
;; cache is purely a throttle, not a security boundary - the trial anchors
;; elsewhere already handle tamper detection for trial dates.
(defun get-online-cache (/ paths recs r parts status mins best bestMins now)
  (setq paths (get-online-cache-paths) recs nil)
  (setq r (_read-file-line (nth 0 paths))) (if r (setq recs (cons r recs)))
  (setq r (vl-registry-read *RegPath* "OC")) (if r (setq recs (cons r recs)))
  (setq r (_read-file-line (nth 1 paths))) (if r (setq recs (cons r recs)))
  (setq r (_read-file-line (nth 2 paths))) (if r (setq recs (cons r recs)))

  (if (not recs)
    nil ;; No cache yet anywhere - force a fresh check
    (progn
      (setq now (current-time-mins) best nil bestMins nil)
      (foreach rec recs
        (setq parts (str-split rec "|"))
        (if (= (length parts) 2)
          (progn
            (setq status (nth 0 parts) mins (atof (nth 1 parts)))
            ;; Prefer the most recent timestamp; ignore corrupt/future
            ;; entries AND anything wildly out of range (e.g. a leftover
            ;; record written under an earlier, overflow-prone version of
            ;; current-time-mins, before it was rebased to a small epoch).
            (if (and (<= mins now)
                     (> mins (* -3650 1440))
                     (or (null bestMins) (> mins bestMins)))
              (setq best status bestMins mins)
            )
          )
        )
      )
      (if best (cons best bestMins) nil)
    )
  )
)

(defun online-cache-is-stale-p (/ cache)
  (setq cache (get-online-cache))
  (if (not cache)
    T ;; never checked - stale
    (> (- (current-time-mins) (cdr cache)) *OnlineCheckIntervalMins*)
  )
)

;; Your Apps Script returns "STATUS|YYYYMMDD", e.g. "ACTIVE|20260619" or
;; "TRIAL|20260619". check-online-status returns this raw string unchanged;
;; everything that needs just the status (or the server's date) should go
;; through this parser rather than comparing the raw string directly.
;; Returns (status . serverDateStr-or-nil). For OFFLINE/COM_ERROR (no "|"
;; present) serverDateStr is nil and status is the raw string as-is.
(defun parse-online-response (raw / parts)
  (if (and raw (= (type raw) 'STR) (vl-string-search "|" raw))
    (progn
      (setq parts (str-split raw "|"))
      (cons (nth 0 parts) (if (>= (length parts) 2) (nth 1 parts) nil))
    )
    (cons raw nil)
  )
)

;; NOTE: timeouts dropped to 800ms (from 1000ms). This function is now only
;; called once every *OnlineCheckIntervalMins* (see clnp-is-authorized-p),
;; so the rare worst-case 800ms pause is acceptable, whereas calling this
;; every dialog refresh (the old behavior) was the actual cause of the freeze.
;; reqType: nil for a plain status check, or "ACTIVATE" / "DEACTIVATE" to
;; tell the server this is a deliberate user action (matches the Apps
;; Script's `type` parameter branches).
(defun check-online-status (pcid reqType licKey / web url res status typeParam keyParam localStartParam s_url)

  ;; Replace the string below with your actual Google Apps Script Executable URL
  (setq s_url "https://script.google.com/macros/s/AKfycbzrGq0e2U5-9kZkH61yC5kfyzS4RLIhMMrMlA60NqswTHnYpkw3-64_bsPsnHxFkEJpEg/exec")

  (setq typeParam (if reqType (strcat "&type=" reqType) ""))
  (setq keyParam  (if (and reqType licKey) (strcat "&key=" (vl-princ-to-string licKey)) ""))
  ;; Send the locally-recorded trial-start date (YYYYMMDD) alongside every
  ;; check, so the server can compare it against its own recorded join
  ;; date and flag a mismatch for the user to see in the spreadsheet.
  ;; localStartParam is "" if no local trial anchor exists yet (e.g. a
  ;; brand new install activating a key before any trial data was ever
  ;; written) - your Apps Script should treat a missing/blank value as
  ;; "nothing to compare" rather than a mismatch.
  (setq localStartParam (strcat "&localStart=" (get-local-trial-start-yyyymmdd)))
  (setq url (strcat s_url "?pcid=" (vl-princ-to-string pcid) typeParam keyParam localStartParam))

  ;; Create the HTTP Object
  (setq web (vl-catch-all-apply 'vlax-create-object (list "WinHttp.WinHttpRequest.5.1")))

  (if (and web (not (vl-catch-all-error-p web)))
    (progn
      (log-msg "Connecting to license server...")
      ;; Set timeouts: Resolve, Connect, Send, Receive (in milliseconds)
      (vlax-invoke-method web 'SetTimeouts 800 800 800 800)

      (setq res (vl-catch-all-apply
        '(lambda ()
           (vlax-invoke-method web 'Open "GET" url :vlax-false)
           (vlax-invoke-method web 'SetRequestHeader "User-Agent" "AutoCAD-Lisp-Client")
           (vlax-invoke-method web 'Send)
           (vlax-get-property web 'ResponseText)
        )
      ))

      (setq status (if (vl-catch-all-error-p res) "OFFLINE" res))
      (vlax-release-object web)
      (vl-string-trim " \n\r\t" status)
    )
    "COM_ERROR" ;; WinHTTP object could not be created
  )
)



(defun current-is-string-p (s) (= (type s) 'STR))

;; Local-only authorization: license key validation, then trial fallback.
;; Pulled out as its own function so both the cached-path and the
;; fresh-check-path can call it identically.
(defun clnp-local-authorized-p (/ licStatus trialInfo)
  (setq licStatus (validate-license (get-stored-license)))
  (if (car licStatus)
    T
    (progn
      (setq trialInfo (get-trial-status))
      (if (car trialInfo) T nil)
    )
  )
)

(defun clnp-is-authorized-p (forceCheck / pcid rawResponse parsed onlineStatus cached)
  (setq pcid (get-pc-id))

  ;; Only hit the network if the cache is empty or older than
  ;; *OnlineCheckIntervalMins* (30 days) - OR if forceCheck is true, which
  ;; bypasses the cache entirely regardless of age (used by c:CHECK-NOW).
  ;; Otherwise use cached status only to decide BLACKLISTED/EXPIRED
  ;; blocking; local validation always runs regardless and is what
  ;; actually grants access day-to-day.
  (if (or forceCheck (online-cache-is-stale-p))
    (progn
      (setq rawResponse (check-online-status pcid nil nil))
      (cond
        ;; OFFLINE / COM_ERROR: the network call itself failed (timeout,
        ;; no connection, COM object couldn't be created). Do NOT update
        ;; the cache timestamp, so we simply retry next launch instead of
        ;; waiting out the full 30 days. Treat this session as local-only.
        ((member rawResponse '("OFFLINE" "COM_ERROR"))
         (setq onlineStatus nil))
        ;; Any other response is a REAL answer from the server, shaped as
        ;; "STATUS|YYYYMMDD" (e.g. "ACTIVE|20260619", "TRIAL|20260619").
        ;; Parse out just the status and cache THAT (not the raw string
        ;; with the date glued on) so every reader gets a clean value.
        (T
         (setq parsed (parse-online-response rawResponse))
         (setq onlineStatus (car parsed))
         (set-online-cache onlineStatus))
      )
    )
    ;; Cache still fresh - use the cached verdict, no network call at all
    (progn
      (setq cached (get-online-cache))
      (setq onlineStatus (if cached (car cached) nil))
    )
  )

  ;; MISMATCH: the server detected the locally-reported trial-start date
  ;; doesn't match its own recorded join date for this PCID. This does
  ;; NOT restrict access on its own (local validation below still
  ;; decides that) - it's purely a visible notice, both as a popup and
  ;; as a persistent line in the main dialog's status log.
  (if (= onlineStatus "MISMATCH")
    (progn
      (alert
        (strcat
          "NOTICE: License Data Mismatch\n\nPCID: " pcid
          "\n\nThe server detected a discrepancy between this machine's "
          "local trial-start date and its recorded join date.\n\n"
          "If you believe this is in error, please contact technical support."
        )
      )
      (log-msg "MISMATCH: License data discrepancy detected. Contact support.")
    )
  )

  (cond
    ((or (= onlineStatus "BLACKLISTED") (= onlineStatus "EXPIRED"))
     (alert (strcat "ACCESS DENIED\nPCID: " pcid "\nThis machine is blocked."))
     nil)
    (T (clnp-local-authorized-p)) ;; Local key/trial validation decides access
  )
)


;; =========================================================================
;; 6. DIALOG & REMOVAL LOGIC
;; =========================================================================

(defun process-license-removal (/ sh res f ocPaths backupPath rawResponse)
  (setq sh (vl-catch-all-apply 'vlax-create-object (list "WScript.Shell")))
  (if (and sh (not (vl-catch-all-error-p sh)))
    (progn
      (setq res (vlax-invoke-method sh 'Popup "Deactivate Full License? (Trial data will remain)" 0 "Confirm" (+ 4 32)))
      (if (= res 6)
        (progn 
          ;; ONLY remove the Full License Key
          (vl-registry-delete *RegPath* "Key") 
          
          ;; Rename/Backup the license file instead of deleting it to be
          ;; safe. Wrapped in vl-catch-all-apply: vl-file-rename THROWS if
          ;; the destination already exists (e.g. a "-backup" file left
          ;; over from a previous removal attempt during testing), and an
          ;; uncaught error here would abort the rest of this function -
          ;; including the alert and done_dialog below - which is why the
          ;; dialog could appear to "do nothing" after clicking Remove.
          (setq f (get-lcs-fullname))
          (if (and f (findfile f))
            (progn
              (setq backupPath (strcat f "-backup"))
              (if (findfile backupPath) (vl-catch-all-apply 'vl-file-delete (list backupPath)))
              (vl-catch-all-apply 'vl-file-rename (list f backupPath))
            )
          )

          ;; Tell the server too, so the spreadsheet doesn't keep showing
          ;; ACTIVE with the old expiry after a local removal. Best-effort:
          ;; this is a deliberate, infrequent user action (same as
          ;; Activate), so a brief 800ms pause here is acceptable, and a
          ;; failed/offline call just falls through without blocking the
          ;; local removal that already happened above.
          (setq rawResponse (check-online-status (get-pc-id) "DEACTIVATE" nil))
          (if (not (member rawResponse '("OFFLINE" "COM_ERROR")))
            (set-online-cache (car (parse-online-response rawResponse))))

          ;; Clear the cached online status too, so a stale "ACTIVE"
          ;; verdict doesn't linger in the anchors for up to 30 days
          ;; after a local removal (the server's spreadsheet still says
          ;; ACTIVE until the next real check, but this keeps the local
          ;; cache from disagreeing with what the user just did).
          (vl-registry-delete *RegPath* "OC")
          (setq ocPaths (get-online-cache-paths))
          (foreach path ocPaths
            (if (findfile path) (vl-catch-all-apply 'vl-file-delete (list path)))
          )
          
          (vlax-release-object sh) (setq sh nil)
          
          ;; Missing Alert Dialog added
          (alert "Full License Removed. The application has reverted to Trial/Locked status.")
          (done_dialog 2) 
        )
      )
      (if sh (vlax-release-object sh))
    )
  )
)

(defun write-license-dcl (/ f)
  (setq f (open (strcat (getenv "TEMP") "\\license.dcl") "w"))
  (write-line "license_dialog : dialog { label = \"Drawing CleanUp Pro License Manager\";" f)
  (write-line "  : row {" f) ;; Start Side-by-Side Layout
  
  ;; --- LEFT SIDE: Disclaimer ---
(write-line "    : column { width = 55; " f)
  (write-line ": boxed_column { height = 3; fixed_height=true;" f)
(write-line "      : text { label = \"Software Disclaimer and Limitation of Liability\"; }" f)
(write-line "     spacer;" f)
(write-line "     spacer;" f)
(write-line "      : text { label = \"As-Is Warranty\"; } " f)
(write-line "      : text { label = \"This software is provided 'as-is'. The developer is not\"; } " f)
(write-line "      : text { label = \"liable for data loss. ALWAYS BACKUP YOUR .DWG FILES.\"; } " f)
(write-line "     spacer;" f)
(write-line "      : text { label = \"Privacy Policy\"; } " f)
(write-line "      : text { label = \"We collect your PCID and Computer Name solely for license\"; } " f)
(write-line "      : text { label = \"activation. We do NOT access your drawing content.\"; } " f)
(write-line "     spacer;" f)
(write-line "      : text { label = \"End User License Agreement (Eula)\"; } " f)
(write-line "      : text { label = \"- 1 License per workstation (tied to PCID).\"; } " f)
(write-line "      : text { label = \"- No reverse engineering or unauthorized redistribution.\"; } " f)
(write-line "     spacer;" f)
(write-line "      : text { label = \"Technical Support\"; } " f)
(write-line "      : text { label = \"Email: turtlerockcreative@gmail.com\"; } " f)
(write-line "      : text { label = \"Please include your PCID in the subject line.\"; } " f)
(write-line "      spacer;" f)
(write-line "      : button { key = \"view_legal\"; label = \"View Full Disclaimer and Notice...\"; }" f)
;(write-line "      spacer_1;" f)
(write-line "    }}" f)

  
  ;; --- RIGHT SIDE: License Controls ---
  (write-line "    : column { alignment = bottom; children_alignment = bottom;" f)
  (write-line ": text {}" f)
  (write-line ": boxed_column { fixed_height=true;" f)
  (write-line "      : text { key=\"status_lbl\"; } " f)
  (write-line "      : row { :text{label=\"PCID:\";} :text{key=\"pcid_val\";} :button{key=\"copy\";label=\"Copy\";} }" f)
  (write-line "      spacer;" f)
  (write-line "      : edit_box { label=\"License Key:\"; key=\"lic_box\"; width=45; }" f)
  (write-line "      : button { key=\"pick\"; label=\"Browse/Recover File...\"; }" f)
  (write-line "      : text { key=\"res_msg\"; color=1; } spacer;" f) ;; Color 1 is Red
    (write-line "      : text { key=\"bak_label\"; }" f) 
  (write-line "      spacer;" f)
  (write-line "      : text { label=\"Backup Location:\"; }" f)
  (write-line "      : text { key=\"path_lbl\"; width=45; small_font=true; }" f)
  (write-line "      spacer;" f)
  ;; Action Buttons
  (write-line "      : row { :button{key=\"ok\";label=\"Activate\";is_default=true;}" f)
  (write-line "              :button{key=\"remove\";label=\"Remove\";}" f)
  (write-line "              :button{key=\"cancel\";label=\"Close\";is_cancel=true;} }" f)
  (write-line "    } }" f)
  
  (write-line "  }" f) ;; End Row
  (write-line "}" f) ;; End Dialog
  (close f)
)

(defun show-full-disclaimer (/ f path)
  (setq path (strcat (getenv "TEMP") "\\CleanupPro_Disclaimer.txt"))
  (setq f (open path "w"))
(write-line "===============================================" f)
(write-line "Software Disclaimer and Limitation of Liability" f)
(write-line "===============================================" f)
(write-line "" f)
(write-line "1. \"As-Is\" Warranty" f)
(write-line "" f)
(write-line "This software (the \"Plugin/Lisp Tool\") is provided \"as is\" and \"" f)
(write-line "with all faults.\" The developer makes no representations or " f)
(write-line "warranties of any kind concerning the safety, suitability, lack of " f)
(write-line "viruses, inaccuracies, typographical errors, or other harmful " f)
(write-line "components of this software." f)
(write-line "" f)
(write-line "2. No Warranty on User Expectation or Fitness for Purpose" f)
(write-line "" f)
(write-line "The developer does not warrant that the functions contained in the " f)
(write-line "software will meet your specific requirements, expectations, or " f)
(write-line "intended workflow. This tool is provided without any guarantee of " f)
(write-line "\"Fitness for a Particular Purpose.\" It is the user’s sole " f)
(write-line "responsibility to evaluate whether the software’s logic, output, " f)
(write-line "and behavior align with their professional standards or project needs." f)
(write-line "" f)
(write-line "3. Assumption of Risk" f)
(write-line "" f)
(write-line "There are inherent dangers in the use of any software that modifies " f)
(write-line "digital drawings and engineering data. The user is solely responsible " f)
(write-line "for determining whether this Plugin/Lisp Tool is compatible with " f)
(write-line "their version of AutoCAD and other installed software." f)
(write-line "" f)
(write-line "4. Limitation of Liability" f)
(write-line "" f)
(write-line "In no event shall the developer be liable for any direct, indirect, " f)
(write-line "punitive, special, incidental, or consequential damages (including, " f)
(write-line "without limitation, damages for loss of projects, loss of data, " f)
(write-line "corrupted drawing files, or loss of profits) arising out of the use " f)
(write-line "of or inability to use this software, even if the developer has " f)
(write-line "been advised of the possibility of such damages." f)
(write-line "" f)
(write-line "5. User Responsibility" f)
(write-line "" f)
(write-line "It is the user's responsibility to:" f)
(write-line "" f)
(write-line "Maintain original backups of all .dwg and project files before " f)
(write-line "running this tool." f)
(write-line "" f)
(write-line "Verify the accuracy and precision of any geometry, annotations, " f)
(write-line "or data generated or modified by the software." f)
(write-line "" f)
(write-line "Test the software in a non-production environment before " f)
(write-line "implementing it in professional workflows." f)
(write-line "" f)
(write-line "6. Acceptance of Terms" f)
(write-line "" f)
(write-line "By loading, executing, or using this Plugin/Lisp Tool, you " f)
(write-line "signify your agreement to these terms. If you do not agree, " f)
(write-line "delete the software immediately." f)
(write-line "" f)
(write-line "===============================================" f)
(write-line "Privacy Policy for Drawing CleanUp Pro" f)
(write-line "===============================================" f)
(write-line "Last Updated: January 2026" f)
(write-line "" f)
(write-line "1. OVERVIEW " f)
(write-line "" f)
(write-line "This Privacy Policy describes how Turtlerock Creative " f)
(write-line "(\"we,\" \"us,\" or \"our\") handles data through the " f)
(write-line "Drawing CleanUp Pro Lisp Tool (the \"Plugin\"). " f)
(write-line "" f)
(write-line "We are committed to protecting user privacy and ensuring " f)
(write-line "transparency regarding the minimal data required for software " f)
(write-line "licensing." f)
(write-line "" f)
(write-line "2. DATA WE COLLECT (ACTIVATION DATA) " f)
(write-line "" f)
(write-line "The Plugin does not collect, read, or transmit any data " f)
(write-line "from your .dwg files, project folders, or internal business " f)
(write-line "data. The only data collected is \"Activation Data\" used " f)
(write-line "solely to prevent software piracy:" f)
(write-line "" f)
(write-line "Unique Hardware Identifier (PCID): A non-reversible hash " f)
(write-line "generated from your computer's motherboard UUID or Disk " f)
(write-line "Serial Number." f)
(write-line "" f)
(write-line "Workstation Name: Your local computer name (e.g., \"OFFICE-PC-01\") " f)
(write-line "to help you identify which license belongs to which machine " f)
(write-line "in your records." f)
(write-line "" f)
(write-line "License Key: The alphanumeric code provided at the time of purchase." f)
(write-line "" f)
(write-line "3. HOW DATA IS TRANSMITTED" f)
(write-line "" f)
(write-line "Encrypted Requests: Data is sent via HTTPS to our secure Google " f)
(write-line "Cloud/Apps Script backend." f)
(write-line "" f)
(write-line "No Background Tracking: The Plugin only communicates with the " f)
(write-line "server during the initial activation process and occasionally " f)
(write-line "to verify the subscription status upon startup." f)
(write-line "" f)
(write-line "4. DATA USAGE & THIRD PARTIES" f)
(write-line "" f)
(write-line "Purpose: Data is used exclusively to validate your right to use " f)
(write-line "the software and to manage seat counts for multi-user licenses." f)
(write-line "" f)
(write-line "No Sale of Data: We do not sell, rent, or trade your Activation " f)
(write-line "Data to third parties." f)
(write-line "" f)
(write-line "Service Providers: We use Google Cloud Services for data storage; " f)
(write-line "their privacy standards comply with global security frameworks." f)
(write-line "" f)
(write-line "5. DRAWING DATA PRIVACY (THE \"NO-SPY\" PLEDGE) " f)
(write-line "" f)
(write-line "The Plugin operates locally on your machine. All drawing cleanup, " f)
(write-line "geometry processing, and file modifications occur within your " f)
(write-line "local AutoCAD environment. At no point is the content of your " f)
(write-line "drawings uploaded to our servers or made accessible to the developer." f)
(write-line "" f)
(write-line "6. DATA RETENTION & DELETION " f)
(write-line "" f)
(write-line "We retain Activation Data for as long as your license is active. " f)
(write-line "If you wish to have your machine's ID removed from our database " f)
(write-line "after uninstalling the software, please contact us at " f)
(write-line "turtlerockcreative@gmail.com." f)
(write-line "" f)
(write-line "7. COMPLIANCE " f)
(write-line "" f)
(write-line "By using this Plugin, you acknowledge that you understand and " f)
(write-line "agree to this collection of technical data for licensing purposes." f)
(write-line "" f)
(write-line "" f)
(write-line "===============================================" f)
(write-line "End User License Agreement (EULA)" f)
(write-line "===============================================" f)
(write-line "" f)
(write-line "1. Grant of License " f)
(write-line "" f)
(write-line "Turtlerock Creative grants you a non-exclusive, non-transferable " f)
(write-line "license to use Drawing CleanUp Pro on the number of workstations " f)
(write-line "specified at the time of purchase. Each license is tied to a " f)
(write-line "unique PCID (Hardware ID)." f)
(write-line "" f)
(write-line "2. Restrictions You shall not:" f)
(write-line "" f)
(write-line "Decompile, reverse engineer, or attempt to derive the " f)
(write-line "source code of the Plugin." f)
(write-line "" f)
(write-line "Modify the license validation logic or bypass the activation " f)
(write-line "server." f)
(write-line "" f)
(write-line "Redistribute, sell, or rent the Plugin to third parties " f)
(write-line "without express written consent." f)
(write-line "" f)
(write-line "Use the Plugin for any illegal purpose or to process " f)
(write-line "corrupted data intentionally." f)
(write-line "" f)
(write-line "3. Ownership " f)
(write-line "" f)
(write-line "This software is licensed, not sold. All intellectual " f)
(write-line "property rights, including copyrights and trade secrets, " f)
(write-line "remain the sole property of the developer (Turtlerock Creative)." f)
(write-line "" f)
(write-line "4. Termination " f)
(write-line "" f)
(write-line "Your license may be terminated automatically if you fail " f)
(write-line "to comply with any of the terms of this EULA. Upon termination, " f)
(write-line "you must cease all use of the software and delete all copies " f)
(write-line "from your systems." f)
(write-line "" f)
(write-line "===============================================" f)
(write-line "Technical Support & Contact Info" f)
(write-line "===============================================" f)
(write-line "" f)
(write-line "1. Support Hours " f)
(write-line "" f)
(write-line "Technical support is available via email from Monday to " f)
(write-line "Thursday, 9:00 AM – 5:00 PM (GMT/UTC +8)." f)
(write-line "" f)
(write-line "2. Contact Details" f)
(write-line "" f)
(write-line "Email: turtlerockcreative@gmail.com" f)
(write-line "" f)
(write-line "3. How to Request Support " f)
(write-line "" f)
(write-line "To help us resolve your issue quickly, please include the " f)
(write-line "following in your email:" f)
(write-line "" f)
(write-line "- Your PCID (found in the License Manager dialog)." f)
(write-line "- A brief description of the issue." f)
(write-line "- The version of AutoCAD you are using (e.g., AutoCAD 2025)." f)
(write-line "- (Optional) A screenshot of any error messages." f)


  (close f)
  (startapp "notepad.exe" path) ;; Open the file in Notepad
)


;; --- DIALOG SUB-ROUTINE ---
;; Moved to a separate function to keep the logic clean
(defun clnp-run-dialog (pcid isLicensed trialInfo / dcl_id diag_res statusTxt licKey)
 (write-license-dcl)
  (setq dcl_id (load_dialog (strcat (getenv "TEMP") "\\license.dcl")))
  
  (if (new_dialog "license_dialog" dcl_id)
    (progn            
      (set_tile "pcid_val" pcid)
      (set_tile "path_lbl" (get-lcs-fullname))
      
      ;; 2. Determine Status and Disable 'Remove' if not activated
      (cond
        ((car isLicensed) 
         (setq statusTxt "STATUS: Fully Activated")
         (mode_tile "remove" 0)) ;; 0 = Enabled
        (T
         (mode_tile "remove" 1) ;; 1 = Disabled (Grayed out)
         (if (and (car trialInfo) (numberp (cadr trialInfo)))
             (setq statusTxt (strcat "STATUS: Trial (" (itoa (cadr trialInfo)) " left)"))
             (setq statusTxt (strcat "STATUS: " (if (cadr trialInfo) (cadr trialInfo) "Locked")))))
      )
      (set_tile "status_lbl" statusTxt)
      
      ;| (if (car isLicensed)
        (progn
          (setq statusTxt "STATUS: Fully Activated")
          (set_tile "path_lbl" (get-lcs-fullname))
          (set_tile "bak_label" "Backup Location:")
          (set_tile "res_msg" (clnp-format-expiry-msg (get-stored-license)))
        )
        (progn
          (set_tile "path_lbl" "")
          (set_tile "bak_label" "")
          (set_tile "res_msg" "Please enter a valid license key.")
          (cond
            ((and (car trialInfo) (numberp (cadr trialInfo)))
             (setq statusTxt (strcat "STATUS: Trial (" (itoa (cadr trialInfo)) " left)")))
            (T (setq statusTxt (strcat "STATUS: " (if (cadr trialInfo) (cadr trialInfo) "Locked"))))
          )
        )
      )
      (set_tile "status_lbl" statusTxt) |;

      ;; Fixed Browse Button (Simplified and robust)
      (action_tile "pick" 
        "(setq picked (getfiled \"Select License File\" \"\" \"lcs\" 0))
         (if (and picked (findfile picked))
             (progn 
               (setq f (open picked \"r\")) 
               (set_tile \"lic_box\" (read-line f)) 
               (close f)))")
      
      (action_tile "copy" "(copy-to-clipboard pcid)")
      (action_tile "view_legal" "(show-full-disclaimer)")      
      (action_tile "remove" "(process-license-removal)")
      (action_tile "ok" "(clnp-handle-activation)")
      (action_tile "cancel" "(done_dialog 0)")
      (setq diag_res (start_dialog))
      (unload_dialog dcl_id)
    )
  )
  diag_res ;; Must be the function's last form so c:ACTIVATE can see whether
           ;; the user removed their license (2), activated (1), or
           ;; cancelled (0) - this value was previously discarded.
)




;; =============================================================================
;; 7. MAIN COMMAND & LOOP HANDLING
;; =============================================================================

(defun c:CLEANUP ( / oldosmode oldcmdecho Return# )
;; 1. Setup environment
  (_InitializeVariables)
	
	;; Start by performing the silent check. *ForceOnlineCheck* (set by
	;; c:CHECK-NOW just before calling this) bypasses the 30-day cache for
	;; this one initial check; normal CLEANUP invocations leave it nil and
	;; behave exactly as before. Using a global rather than a parameter
	;; here because c: command functions invoked directly from the
	;; AutoCAD command line cannot reliably take arguments.
  (setq *IsAuthorized* (clnp-is-authorized-p *ForceOnlineCheck*))
	
  (setq oldosmode (getvar "osmode") oldcmdecho (getvar "cmdecho"))
  (setvar "osmode" 0) (setvar "cmdecho" 0)
  (setvar "regenmode" 0) 
  (vla-StartUndoMark *doc*)
  (setq LockedLayers nil) (GetLockedLayers) (UnlockLockedLayers)		
	(if (not ObjectColor) (setq ObjectColor "8"))
		

  
  ;; Loop the dialog so it doesn't "die" after one action
  (setq Return# 3) ;; Initial state to enter
  (while (or (= Return# 3) (= Return# 1))
    (setq *IsAuthorized* (clnp-is-authorized-p nil)) ;; RE-CHECK status every loop (cache-respecting after the first force, if any)
    (setq Return# (CleanupDialogBox))
    
    (cond 
      ((= Return# 1) (start-cleanup-pro)) ;; Run Cleanup
      ;; If the user removes their license inside the License Manager,
      ;; c:ACTIVATE sets *LicDlgResult* to 2 (via process-license-removal's
      ;; done_dialog 2). Loop straight back into the License Manager so
      ;; they immediately see the reverted Trial/Locked status, instead
      ;; of silently dropping that signal like the old code did.
      ((= Return# 3)
       (setq *LicDlgResult* 3)
       (while (progn (c:ACTIVATE) (= *LicDlgResult* 2)))
      )
    )
  )
  
	(if (and (= Toggle14$ "1") *ExecutePerformed*) 
			(progn
				(princ "\nCleaning up dialog memory...")
				(princ "\nPerforming Database Audit...")
				;; Using command-s or vl-cmdf can sometimes be more stable for Audit 
				;; after a DCL, but (command) should work now that the dialog is gone.
				(command "_.audit" "_y")
			)
		)

  (RelockLockedLayers)	
  (vla-EndUndoMark *doc*)

  (setvar "osmode" oldosmode) (setvar "cmdecho" oldcmdecho)
  (setvar "regenmode" 1)
  (princ "\nCleanup Pro session ended.")
  (princ)
	
	
)



(defun c:RESET-TRIAL (/ anchors ocPaths f)
  (setq anchors (get-anchor-paths))
  (setq ocPaths (get-online-cache-paths))
  (vl-registry-delete *RegPath* "TID")
  (vl-registry-delete *RegPath* "Key")
  (vl-registry-delete *RegPath* "OC")
  (foreach path anchors (if (findfile path) (vl-file-delete path)))
  (foreach path ocPaths (if (findfile path) (vl-file-delete path)))
  (if (findfile (get-lcs-fullname)) (vl-file-delete (get-lcs-fullname)))
  (alert "Developer Wipe Complete. Restart to begin fresh trial.")
  (princ)
)

;; DEV/TEST ONLY: simulates trial expiry by rewinding the trial-start
;; anchors N days into the past, without touching the system clock or
;; anything else. Reuses set-trial-anchors directly, so the result is
;; byte-for-byte the same format a genuine trial start produces - just
;; backdated - meaning the normal tamper-check in get-trial-status will
;; treat it as perfectly valid data, exactly as intended for testing.
;;
;; Usage: SIMULATE-TRIAL-AGE then enter a number of days, e.g.:
;;   16  -> trial now looks 16 days old (past a 15-day *TrialDays* limit,
;;          so the next CLEANUP/ACTIVATE check should show "Trial Expired"
;;          and disable Execute)
;;   5   -> trial looks 5 days old (10 days remaining, with *TrialDays*=15)
;;   0   -> trial looks like it started right now (full days remaining)
(defun c:SIMULATE-TRIAL-AGE (/ daysAgo backdatedNow)
  (setq daysAgo (getint "\nSimulate trial as started how many days ago? "))
  (if daysAgo
    (progn
      (setq backdatedNow (- (current-time-mins) (* daysAgo 1440)))
      (set-trial-anchors (rtos backdatedNow 2 0))
      (alert
        (strcat
          "Trial anchors rewound.\n\n"
          "Simulated trial start: " (itoa daysAgo) " day(s) ago.\n"
          "Trial limit: " (itoa *TrialDays*) " day(s).\n\n"
          (if (>= daysAgo *TrialDays*)
            "This should now show as EXPIRED on next check."
            (strcat (itoa (- *TrialDays* daysAgo)) " day(s) should remain.")
          )
          "\n\nRun CLEANUP or ACTIVATE to see the updated status."
        )
      )
    )
  )
  (princ)
)

;; Runs the exact same flow as typing CLEANUP, except the very first
;; authorization check is forced to hit the server regardless of the
;; 30-day cache. Useful for testing what a real monthly check would show
;; right now - including the MISMATCH popup/status-box notice, and the
;; BLACKLISTED/EXPIRED hard block - without waiting for the cache to age
;; out or wiping any data via RESET-TRIAL.
(defun c:CHECK-NOW ()
  (setq *ForceOnlineCheck* T)
  (c:CLEANUP)
  (setq *ForceOnlineCheck* nil) ;; reset so a later plain CLEANUP isn't affected
  (princ)
)

(defun c:ACTIVATE (/ pcid isLicensed trialInfo rawResponse)
  (setq pcid (get-pc-id)
        isLicensed (validate-license (get-stored-license))
        trialInfo (get-trial-status))
  ;; Respect the same 30-day throttle here instead of calling the network
  ;; every time the License Manager dialog is opened (this was previously
  ;; an unconditional blocking call, and its result wasn't even used below).
  (if (online-cache-is-stale-p)
    (progn
      (setq rawResponse (check-online-status pcid nil nil))
      ;; Cache any real response (TRIAL, ACTIVE, INVALID_KEY_FORMAT, etc.) -
      ;; only skip caching on an actual connection failure. Parse out just
      ;; the status from "STATUS|YYYYMMDD" before caching it.
      (if (not (member rawResponse '("OFFLINE" "COM_ERROR")))
        (set-online-cache (car (parse-online-response rawResponse))))
    )
  )
  ;; Stored in a global (mirrors the existing *IsAuthorized* pattern) so
  ;; c:CLEANUP's loop can see whether Remove (2) was clicked, without
  ;; changing c:ACTIVATE's own return value / command-line echo behavior.
  (setq *LicDlgResult* (clnp-run-dialog pcid isLicensed trialInfo))
  (princ)
)

(defun c:GENKEY ( / pcid expDate sig finalKey)
  (setq pcid (getstring t "\nEnter User's PCID: "))
  (setq expDate (getstring "\nEnter Expiry Date (YYYYMMDD): "))
  
  ;; Use the same secret key defined in your app
  (if (not *Secret*) (setq *Secret* "CLNPRO"))
  
  ;; Generate the Signature (Salted Hash)
  (setq sig (clnp-get-sig pcid expDate))
  
  ;; Construct the final key: PCID-DATE-SIGNATURE
  (setq finalKey (strcat pcid "-" expDate "-" sig))
  
  (princ (strcat "\nGenerated Key: " finalKey))
  (alert (strcat "Copy this key for the user:\n\n" finalKey))
  (princ)
)







(princ "\nCleanup Pro v1.1 Loaded. Type CLEANUP.") (princ)