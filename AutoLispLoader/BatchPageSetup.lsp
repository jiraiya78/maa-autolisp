;;; =========================================================================
;;; File:        BatchPageSetup.lsp
;;; Command:     BPSA
;;; Description: Batch-assigns a page setup from a template/source drawing
;;;              to layouts across multiple drawings via ObjectDBX.
;;; Version:     2.2
;;; Date:        28-11-2026
;;; =========================================================================

(vl-load-com)

;; -------- Globals --------
(setq *bpsa_folders*    nil)
(setq *bpsa_template*   nil)
(setq *bpsa_source*     nil)
(setq *bpsa_setup*      nil)
(setq *bpsa_recursive*  "1")
(setq *bpsa_setuplist*  nil)
(setq *bpsa_log*        nil)
(setq *bpsa_lastdir*    nil)
(setq *bpsa_settings*   (strcat (getenv "TEMP") "\\bpsa_settings.txt"))

;; ============================================================
;; SETTINGS PERSISTENCE
;; ============================================================
(defun bpsa:load-settings ( / fh l1 l2 l3)
  (if (findfile *bpsa_settings*)
    (progn
      (setq fh (open *bpsa_settings* "r"))
      (if fh
        (progn
          (setq l1 (read-line fh))
          (setq l2 (read-line fh))
          (setq l3 (read-line fh))
          (close fh)
          (if (and l1 (> (strlen l1) 0) (findfile l1))
            (setq *bpsa_template* l1))
          (if (and l2 (> (strlen l2) 0) (findfile l2))
            (setq *bpsa_source* l2))
          (if (and l3 (> (strlen l3) 0) (vl-file-directory-p l3))
            (setq *bpsa_lastdir* l3))
          (if (and (null *bpsa_source*) *bpsa_template*)
            (setq *bpsa_source* *bpsa_template*)))))))

(defun bpsa:save-settings ( / fh)
  (setq fh (open *bpsa_settings* "w"))
  (if fh
    (progn
      (write-line (if *bpsa_template* *bpsa_template* "") fh)
      (write-line (if *bpsa_source*   *bpsa_source*   "") fh)
      (write-line (if *bpsa_lastdir*  *bpsa_lastdir*  "") fh)
      (close fh))))

;; ============================================================
;; ObjectDBX PRIMITIVES
;; ============================================================
(defun bpsa:mkdbx ( / acad oVer)
  (setq acad (vlax-get-acad-object))
  (setq oVer (substr (getvar "acadver") 1 2))
  (if (< (atoi oVer) 16)
    (vla-getinterfaceobject acad "ObjectDBX.AxDbDocument")
    (vla-getinterfaceobject acad
      (strcat "ObjectDBX.AxDbDocument." oVer))))

(defun bpsa:dbx-open (path / dbx rtn)
  (setq dbx (bpsa:mkdbx))
  (setq rtn (vl-catch-all-apply 'vla-open (list dbx path)))
  (if (vl-catch-all-error-p rtn)
    (progn (vlax-release-object dbx) nil)
    dbx))

(defun bpsa:get-pc (doc name / r)
  (setq r (vl-catch-all-apply 'vla-item
            (list (vla-get-plotconfigurations doc) name)))
  (if (vl-catch-all-error-p r) nil r))

(defun bpsa:release (obj)
  (if (and obj (not (vlax-object-released-p obj)))
    (vlax-release-object obj)))

;; ============================================================
;; PLOT PROPERTY COPY
;; ============================================================
(defun bpsa:copy-plot-props (lay pc / props p val)
  (setq props
    '("ConfigName" "CanonicalMediaName" "PaperUnits" "PlotPaperUnits"
      "PlotRotation" "PlotType" "StandardScale" "CustomScale"
      "UseStandardScale" "PlotWithPlotStyles" "PlotWithLineweights"
      "ScaleLineweights" "PlotViewportBorders" "ShowPlotStyles"
      "CenterPlot" "PlotHidden" "PlotTransparency" "StyleSheet"))
  (foreach p props
    (setq val (vl-catch-all-apply 'vlax-get-property (list pc p)))
    (if (not (vl-catch-all-error-p val))
      (vl-catch-all-apply 'vlax-put-property (list lay p val)))))

(defun bpsa:apply-to-layouts (doc pc layoutnames / applied lay nm)
  (setq applied 0)
  (vlax-for lay (vla-get-layouts doc)
    (setq nm (vla-get-name lay))
    (if (/= (strcase nm) "MODEL")
      (progn
        (vl-catch-all-apply 'vla-copyfrom (list lay pc))
        (bpsa:copy-plot-props lay pc)
        (setq applied (1+ applied)))))
  applied)

;; ============================================================
;; APPLY PAGESETUP
;; ============================================================
(defun bpsa:apply-setup-doit (src srcPC tgt targetfile setupname layoutnames
                              / tgtPC existing applied rtn err1 err2)
  (setq tgtPC (vla-get-plotconfigurations tgt))
  (setq existing (bpsa:get-pc tgt setupname))
  (if existing
    (vla-copyfrom existing srcPC)
    (vla-copyfrom (vla-add tgtPC setupname) srcPC))
  (setq tgtPC (bpsa:get-pc tgt setupname))
  (setq applied (bpsa:apply-to-layouts tgt tgtPC layoutnames))
  (setq rtn (vl-catch-all-apply 'vla-saveas (list tgt targetfile)))
  (if (not (vl-catch-all-error-p rtn))
    (cons T (strcat "OK (" (itoa applied) " layout(s))"))
    (progn
      (setq err1 (vl-catch-all-error-message rtn))
      (setq rtn (vl-catch-all-apply 'vla-save (list tgt)))
      (if (not (vl-catch-all-error-p rtn))
        (cons T (strcat "OK (" (itoa applied) " layout(s)) [save]"))
        (progn
          (setq err2 (vl-catch-all-error-message rtn))
          (cons nil (strcat "Save failed: " err1 " | " err2)))))))

(defun bpsa:apply-setup-target (src srcPC targetfile setupname layoutnames
                                / tgt result)
  (setq tgt (bpsa:dbx-open targetfile))
  (cond
    ((null tgt) (cons nil "Cannot open target (locked?)"))
    (T
     (setq result (bpsa:apply-setup-doit src srcPC tgt targetfile
                                         setupname layoutnames))
     (bpsa:release tgt)
     result)))

(defun bpsa:apply-setup (srcfile setupname targetfile layoutnames
                         / src srcPC result)
  (setq src (bpsa:dbx-open srcfile))
  (cond
    ((null src) (cons nil "Cannot open source"))
    ((null (setq srcPC (bpsa:get-pc src setupname)))
     (bpsa:release src)
     (cons nil (strcat "Setup '" setupname "' not found")))
    (T
     (setq result (bpsa:apply-setup-target src srcPC targetfile
                                           setupname layoutnames))
     (bpsa:release src)
     result)))

;; ============================================================
;; FILE HELPERS
;; ============================================================
(defun bpsa:is-open (path / lst isopen)
  (setq isopen nil)
  (setq lst (vla-get-documents (vlax-get-acad-object)))
  (vlax-for d lst
    (if (equal (strcase (vla-get-fullname d)) (strcase path))
      (setq isopen T)))
  isopen)

(defun bpsa:get-setups (dwgpath / dbx ret)
  (setq dbx (bpsa:dbx-open dwgpath))
  (if (null dbx)
    nil
    (progn
      (setq ret '())
      (vlax-for pc (vla-get-plotconfigurations dbx)
        (setq ret (cons (vla-get-name pc) ret)))
      (bpsa:release dbx)
      (acad_strlsort ret))))

(defun bpsa:collect-dwgs (folder recurse / out lst d)
  (setq out '())
  (setq lst (vl-directory-files folder "*.dwg" 1))
  (foreach f lst
    (setq out (cons (strcat folder "\\" f) out)))
  (if recurse
    (foreach d (vl-directory-files folder "*.*" -1)
      (if (and (/= d ".") (/= d "..")
               (vl-file-directory-p (strcat folder "\\" d)))
        (setq out (append out
          (bpsa:collect-dwgs (strcat folder "\\" d) T))))))
  out)

(defun bpsa:collect-all ( / dwgs f)
  (setq dwgs '())
  (foreach f *bpsa_folders*
    (setq dwgs (append dwgs (bpsa:collect-dwgs f *bpsa_recursive*))))
  dwgs)

;; ============================================================
;; STRING HELPERS
;; ============================================================
(defun bpsa:split (str delim / pos lst)
  (setq lst '())
  (while (setq pos (vl-string-search delim str))
    (setq lst (append lst (list (substr str 1 pos))))
    (setq str (substr str (+ pos 1 (strlen delim)))))
  (append lst (list str)))

;;; Insert thousands separators into an integer string.
;;; 12483 -> "12,483"
(defun bpsa:format-ms (ms / s n out i)
  (setq s (itoa ms))
  (setq n (strlen s))
  (setq out "")
  (setq i n)
  (while (> i 0)
    (setq out (strcat (substr s (max 1 (- i 2)) (min 3 i))
                      (if (= out "") "" ",")
                      out))
    (setq i (- i 3)))
  out)

;;; Word-wrap a string at spaces, indent continuation lines.
(defun bpsa:wrap-text (str maxlen / words line out w indent)
  (setq indent "       ")
  (setq out '())
  (setq words (bpsa:split str " "))
  (setq line "")
  (foreach w words
    (if (<= (+ (strlen line) (strlen w) 1) maxlen)
      (setq line (if (= line "") w (strcat line " " w)))
      (progn
        (if (/= line "") (setq out (append out (list line))))
        (setq line (strcat indent w)))))
  (if (/= line "") (setq out (append out (list line))))
  (if (null out) (setq out (list "")))
  out)

;; ============================================================
;; DCL CREATION
;; ============================================================
(defun bpsa:create-dcl (fname / acadfn fn x lines)
  (if (null (wcmatch (strcase fname) "*`.DCL"))
    (setq fname (strcat fname ".DCL")))
  (setq acadfn (findfile "ACAD.PAT"))
  (if (null acadfn)
    (progn (alert "Cannot locate ACAD.PAT for DCL path.") (exit)))
  (setq fn (strcat (substr acadfn 1 (- (strlen acadfn) 8)) fname))
  (setq fn (open fn "w"))
  (setq lines
   '("//  Batch Page Setup Assigner v2.2  —  auto-generated"
     ""
     "dcl_settings : default_dcl_settings { audit_level = 1; font = \"Segoe UI\"; font_size = 9; }"
     ""
     "bpsa_main : dialog { label = \"Batch Page Setup Assigner  v2.2 by MAA\";"
     ""
     "  : row {"
     ""
     "    : column {"
     "      : boxed_column { label = \"  1.  Folders to Process  \"; width = 56; fixed_width = true;"
     "        : text { label = \"Paste or type a folder path, then click + Add:\"; }"
     "        : row {"
     "          : edit_box { key = \"eb_newfolder\"; width = 42; edit_width = 38; }"
     "          : button   { key = \"btn_browse\"; label = \"Browse...\"; width = 12; }"
     "        }"
     "        : row {"
     "          : button { label = \"+ Add\";     key = \"btn_add\"; width = 12; }"
     "          : button { label = \"- Remove\";  key = \"btn_rem\"; width = 12; }"
     "          : button { label = \"Clear All\"; key = \"btn_clr\"; width = 12; }"
     "        }"
     "        : list_box { key = \"lst_folders\"; height = 13; width = 56;"
     "                     multiple_select = true; }"
     "        : edit_box { key = \"eb_folderpath\"; width = 56; edit_width = 52;"
     "                     read_only = true; label = \"Selected:\"; }"
     "        : toggle { label = \"Include Subfolders\"; key = \"tog_recurse\"; value = \"1\"; }"
     "      }"
     "      : spacer { height = 0; }"
     "    }"
     ""
     "    : column {"
     "      : boxed_column { label = \"  2.  Page Setup Source  \"; width = 48; fixed_width = true;"
     "        : text { label = \"Source DWG file (template or any drawing):\"; }"
     "        : row {"
     "          : edit_box { key = \"eb_source\"; width = 38; edit_width = 34; }"
     "          : button   { key = \"btn_pick\"; label = \"...\"; width = 6; }"
     "        }"
     "        : row {"
     "          : button { key = \"btn_loadtmpl\"; label = \"Load Template\";    width = 16; }"
     "          : button { key = \"btn_settmpl\";  label = \"Save as Template\"; width = 18; }"
     "        }"
     "        : spacer { height = 0; }"
     "        : text { label = \"Select a page setup to apply to ALL layouts (except Model):\"; }"
     "        : list_box { key = \"lst_setups\"; height = 10; width = 48; }"
     "        : spacer { height = 0; }"
     "        : text { label = \"Selected page setup:\"; }"
     "        : edit_box { key = \"eb_selected\"; width = 48; edit_width = 44;"
     "                     read_only = true; }"
     "      }"
     "      : boxed_column { label = \"  3.  Run Batch  \"; width = 48; fixed_width = true;"
     "        : row {"
     "          : button { label = \"  START BATCH  \"; key = \"btn_start\";"
     "                     width = 22; height = 2; is_default = true; }"
     "          : button { label = \"  Close  \"; key = \"btn_close\";"
     "                     width = 14; height = 2; is_cancel = true; }"
     "        }"
     "      }"
     "    }"
     ""
     "    : column {"
     "      : boxed_column { label = \"  Status Log  \"; width = 62; fixed_width = true;"
     "        : text { label = \"[ OK ] success     [FAIL] failed     [SKIP] skipped     [INFO] note\"; }"
     "        : list_box { key = \"lst_status\"; height = 30; width = 62; }"
     "        : row {"
     "          : button { label = \"Clear Log\";   key = \"btn_clrlog\"; width = 12; }"
     "          : button { label = \"Save Log...\"; key = \"btn_savelog\"; width = 14; }"
     "        }"
     "      }"
     "    }"
     ""
     "  }"
     "}"
     ""))
  (foreach x lines (write-line x fn))
  (close fn)
  (findfile fname))

;; ============================================================
;; CONFIRMATION POPUP
;; ============================================================
(defun bpsa:confirm (msg / wsh rtn)
  (if (setq wsh (vlax-create-object "wscript.shell"))
    (progn
      (setq rtn (vl-catch-all-apply 'vlax-invoke-method
                  (list wsh 'popup msg 0 "Confirm" (+ 4 32 256))))
      (vlax-release-object wsh)
      (if (not (vl-catch-all-error-p rtn)) (= rtn 6)))))

;; ============================================================
;; UI HELPERS
;; ============================================================
(defun bpsa:refresh-folders ( / )
  (start_list "lst_folders")
  (mapcar 'add_list *bpsa_folders*)
  (end_list))

;;; Show full path of the selected folder in the read-only edit box.
(defun bpsa:show-folder-path (val / idxs)
  (cond
    ((or (null val) (= val ""))
     (set_tile "eb_folderpath" "(no folder selected)"))
    (T
     (setq idxs (read (strcat "(" val ")")))
     (if (= (length idxs) 1)
       (set_tile "eb_folderpath" (nth (car idxs) *bpsa_folders*))
       (set_tile "eb_folderpath"
         (strcat (itoa (length idxs)) " folders selected"))))))

(defun bpsa:refresh-setups ( / )
  (start_list "lst_setups")
  (mapcar 'add_list *bpsa_setuplist*)
  (end_list)
  (setq *bpsa_setup* (car *bpsa_setuplist*))
  (if *bpsa_setuplist*
    (progn
      (set_tile "lst_setups" "0")
      (set_tile "eb_selected" *bpsa_setup*))
    (set_tile "eb_selected" "(none selected)")))

(defun bpsa:log (txt / wrapped)
  (setq wrapped (bpsa:wrap-text txt 88))
  (foreach w wrapped
    (setq *bpsa_log* (append *bpsa_log* (list w))))
  (start_list "lst_status")
  (mapcar 'add_list *bpsa_log*)
  (end_list)
  (set_tile "lst_status" (itoa (1- (length *bpsa_log*)))))

(defun bpsa:clear-log ( / )
  (setq *bpsa_log* nil)
  (start_list "lst_status") (end_list))

;; ============================================================
;; FOLDER BROWSER  (standard Windows dialog, remembers last dir)
;; ============================================================
;;; Normalize a user-typed path:
;;;   - strip surrounding quotes (Explorer "Copy as path" gives these)
;;;   - trim whitespace
;;;   - forward slashes -> backslashes
;;;   - drop trailing backslash (but keep "C:\")
(defun bpsa:normalize-path (s / p)
  (setq p (if s s ""))
  (if (and (> (strlen p) 1)
           (= (substr p 1 1) "\"")
           (= (substr p (strlen p) 1) "\""))
    (setq p (substr p 2 (- (strlen p) 2))))
  (setq p (vl-string-trim " \t" p))
  (setq p (vl-string-translate "/" "\\" p))
  (if (and (> (strlen p) 3)
           (= (substr p (strlen p) 1) "\\"))
    (setq p (substr p 1 (1- (strlen p)))))
  p)

;;; Add the path from the edit box to the folder list.
(defun bpsa:add-folder-from-edit ( / p)
  (setq p (bpsa:normalize-path (get_tile "eb_newfolder")))
  (cond
    ((or (null p) (= p ""))
     (alert (strcat "Type or paste a folder path into the field,\n"
                    "then click + Add.\n\n"
                    "Or click Browse... to navigate visually.")))
    ((not (vl-file-directory-p p))
     (alert (strcat "Not a valid folder:\n\n" p)))
    ((member p *bpsa_folders*)
     (alert "That folder is already in the list.")
     (set_tile "eb_newfolder" ""))
    (T
     (setq *bpsa_folders* (append *bpsa_folders* (list p)))
     (bpsa:refresh-folders)
     (set_tile "eb_newfolder" "")
     (setq *bpsa_lastdir* p)
     (bpsa:save-settings))))

;;; Browse button — opens the picker, drops the result into the edit box.
;;; The user then clicks + Add to commit.
(defun bpsa:browse-and-fill ( / f)
  (setq f (bpsa:browse-folder))
  (if f
    (set_tile "eb_newfolder" f)))
    
(defun bpsa:browse-folder ( / sh folder rtn def)
  (setq def
    (cond
      (*bpsa_lastdir*                     *bpsa_lastdir*)
      ((and *bpsa_source* (findfile *bpsa_source*))
       (vl-filename-directory *bpsa_source*))
      (T (strcat (getenv "USERPROFILE") "\\Documents"))))
  (setq sh (vlax-create-object "Shell.Application"))
  (if (null sh)
    nil
    (progn
      ;; BrowseForFolder(0, title, options, rootFolder)
      ;; The COM method uses the current folder as the start location
      ;; when we set the process CWD to `def` first.
      (setq rtn
        (vl-catch-all-apply
          (function
            (lambda ( / oldcur)
              (setq oldcur (getvar "DWGPREFIX"))
              (vl-catch-all-apply 'vlax-invoke-method
                (list sh 'BrowseForFolder 0
                      (strcat "Select a folder   (start: " def ")")
                      0))
              )) nil))
      (bpsa:release sh)
      (if (or (null rtn) (vl-catch-all-error-p rtn))
        nil
        (progn
          (setq folder rtn)
          (setq folder (vlax-get-property folder 'Self))
          (setq folder (vlax-get-property folder 'Path))
          (setq *bpsa_lastdir* folder)
          (bpsa:save-settings)
          folder)))))

;; ============================================================
;; UI ACTIONS — FOLDERS
;; ============================================================
(defun bpsa:add-folder ( / f)
  (setq f (bpsa:browse-folder))
  (if (and f (not (member f *bpsa_folders*)))
    (progn
      (setq *bpsa_folders* (append *bpsa_folders* (list f)))
      (bpsa:refresh-folders))))

(defun bpsa:remove-folder ( / sel idxs new i)
  (setq sel (get_tile "lst_folders"))
  (if (= sel "")
    (alert "Select folder(s) to remove.")
    (progn
      (setq idxs (read (strcat "(" sel ")")))
      (setq new '())
      (setq i 0)
      (foreach f *bpsa_folders*
        (if (not (member i idxs))
          (setq new (append new (list f))))
        (setq i (1+ i)))
      (setq *bpsa_folders* new)
      (bpsa:refresh-folders)
      (set_tile "eb_folderpath" "(no folder selected)"))))

;; ============================================================
;; UI ACTIONS — SOURCE FILE
;; ============================================================
(defun bpsa:pick-source ( / f def)
  (setq def
    (cond
      ((and *bpsa_source*   (findfile *bpsa_source*))   *bpsa_source*)
      ((and *bpsa_template* (findfile *bpsa_template*)) *bpsa_template*)
      (*bpsa_folders* (car *bpsa_folders*))
      (T (strcat (getenv "USERPROFILE") "\\Documents"))))
  (setq f (getfiled "Select source DWG file" def "dwg" 0))
  (if f
    (progn
      (setq *bpsa_source* f)
      (setq *bpsa_lastdir* (vl-filename-directory f))
      (set_tile "eb_source" f)
      (setq *bpsa_setuplist* (bpsa:get-setups f))
      (bpsa:refresh-setups)
      (bpsa:save-settings))))

(defun bpsa:load-template ( / )
  (cond
    ((null *bpsa_template*)
     (alert "No template has been saved yet."))
    ((not (findfile *bpsa_template*))
     (alert (strcat "Saved template file not found:\n" *bpsa_template*)))
    (T
     (setq *bpsa_source* *bpsa_template*)
     (set_tile "eb_source" *bpsa_source*)
     (setq *bpsa_setuplist* (bpsa:get-setups *bpsa_source*))
     (bpsa:refresh-setups)
     (bpsa:save-settings))))

(defun bpsa:set-template ( / )
  (cond
    ((null *bpsa_source*)
     (alert "No source file selected."))
    ((not (bpsa:confirm
            (strcat "Save this file as the persistent template?\n\n"
                    *bpsa_source*)))
     nil)
    (T
     (setq *bpsa_template* *bpsa_source*)
     (bpsa:save-settings)
     (alert (strcat "Template saved:\n" *bpsa_template*)))))

;; ============================================================
;; UI ACTIONS — LOG
;; ============================================================
(defun bpsa:save-log ( / f fh l)
  (setq f (getfiled "Save log file" "" "txt" 1))
  (if f
    (progn
      (setq fh (open f "w"))
      (foreach l *bpsa_log* (write-line l fh))
      (close fh)
      (alert "Log saved."))))

;; ============================================================
;; BATCH PROCESSING
;; ============================================================
(defun bpsa:process-one (dwg / result)
  (cond
    ((equal (strcase dwg) (strcase *bpsa_source*))
     (strcat "[SKIP] " (vl-filename-base dwg) "  (is source file)"))
    ((bpsa:is-open dwg)
     (strcat "[SKIP] " (vl-filename-base dwg) "  (open in editor)"))
    (T
     (setq result
       (bpsa:apply-setup *bpsa_source* *bpsa_setup* dwg '("*ALL*")))
     (if (car result)
       (strcat "[ OK ] " (vl-filename-base dwg) "  " (cdr result))
       (strcat "[FAIL] " (vl-filename-base dwg) "  " (cdr result))))))

(defun bpsa:process-batch ( / dwgs total n f t0 t1 elapsed)
  (cond
    ((null *bpsa_folders*)
     (alert "Add at least one folder."))
    ((null *bpsa_source*)
     (alert "Pick a source file first."))
    ((null *bpsa_setup*)
     (alert "Select a page setup from the list."))
    (T
     (setq *bpsa_recursive* (get_tile "tog_recurse"))
     (setq dwgs (bpsa:collect-all))
     (setq total (length dwgs))
     (if (zerop total)
       (alert "No DWG files found in selected folder(s).")
       (progn
         (bpsa:clear-log)
         (bpsa:log (strcat "[INFO] Batch started: " (itoa total) " files"))
         (bpsa:log (strcat "[INFO] Source: " *bpsa_source*))
         (bpsa:log (strcat "[INFO] Setup:  " *bpsa_setup*))
         (bpsa:log "-----------------------------------------------------")
         (setq t0 (getvar "millisecs"))
         (setq n 0)
         (foreach f dwgs
           (setq n (1+ n))
           (bpsa:log (bpsa:process-one f)))
         (setq t1 (getvar "millisecs"))
         (setq elapsed (- t1 t0))
         (bpsa:log "-----------------------------------------------------")
         (bpsa:log (strcat "[INFO] Batch complete: " (itoa total) " files"))
         (bpsa:log (strcat "[INFO] Elapsed: "
                           (bpsa:format-ms elapsed) " ms  ("
                           (rtos (/ elapsed 1000.0) 2 2) " s)"))
         (alert (strcat "Batch complete.\n\n"
                        (itoa total) " files processed.\n"
                        "Elapsed: " (bpsa:format-ms elapsed) " ms")))))))

;; ============================================================
;; MAIN COMMAND
;; ============================================================
(defun c:BPSA ( / dclfile dcl#)
  (bpsa:load-settings)
  (setq dclfile (bpsa:create-dcl "bpsa_dialog.dcl"))
  (if (null dclfile)
    (progn (alert "Cannot create DCL.") (exit)))
  (setq dcl# (load_dialog dclfile))
  (if (< dcl# 0)
    (progn (alert "Cannot load DCL.") (exit)))
  (if (not (new_dialog "bpsa_main" dcl#))
    (progn (alert "Cannot show dialog.") (exit)))

  (bpsa:refresh-folders)
    (mode_tile "eb_newfolder" 2)   ; 2 = set focus
  (set_tile "eb_folderpath" "(no folder selected)")
  (set_tile "tog_recurse" (if *bpsa_recursive* *bpsa_recursive* "1"))
  (if *bpsa_source*
    (progn
      (set_tile "eb_source" *bpsa_source*)
      (setq *bpsa_setuplist* (bpsa:get-setups *bpsa_source*))
      (bpsa:refresh-setups))
    (set_tile "eb_selected" "(none selected)"))

  (action_tile "btn_browse"  "(bpsa:browse-and-fill)")
  (action_tile "btn_add"     "(bpsa:add-folder-from-edit)")
  (action_tile "btn_rem"     "(bpsa:remove-folder)")
  (action_tile "btn_clr"     "(progn (setq *bpsa_folders* nil) (bpsa:refresh-folders) (set_tile \"eb_folderpath\" \"(no folder selected)\"))")
  (action_tile "tog_recurse" "(setq *bpsa_recursive* $value)")
  (action_tile "lst_folders" "(bpsa:show-folder-path $value)")
  (action_tile "btn_pick"    "(bpsa:pick-source)")
  (action_tile "btn_loadtmpl" "(bpsa:load-template)")
  (action_tile "btn_settmpl"  "(bpsa:set-template)")
  (action_tile "lst_setups"
    "(setq *bpsa_setup* (nth (atoi $value) *bpsa_setuplist*))
     (set_tile \"eb_selected\" (if *bpsa_setup* *bpsa_setup* \"\"))")
  (action_tile "btn_start"   "(bpsa:process-batch)")
  (action_tile "btn_clrlog"  "(bpsa:clear-log)")
  (action_tile "btn_savelog" "(bpsa:save-log)")
  (action_tile "btn_close"   "(done_dialog 0)")

  (start_dialog)
  (unload_dialog dcl#)
  (princ))

(prompt "\nBatch Page Setup Assigner v2.2 loaded. Type BPSA to run.")
(princ)