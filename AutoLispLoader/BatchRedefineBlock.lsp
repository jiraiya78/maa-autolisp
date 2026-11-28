;;; =========================================================================
;;; File:        BatchRedefineBlock.lsp
;;; Command:     UpdateBlock, REDEFINEBLOCKS
;;; Description: Batch-redefines block definitions from source drawings with
;;;              a dialog UI, status log, and folder-based processing.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

(vl-load-com)

(setq *Redefine-Root* "D:\\OneDrive\\Documents\\TRCV\\CAD Lib\\#Working\\Zed Folder")
(setq *Redefine-DCL-Active* nil)
(setq *Redefine-Data* nil)
(setq *Redefine-Pending* nil)

;; ---------------------------------------------------------------------------
;; File log
;; ---------------------------------------------------------------------------

(defun Redefine-LogPath ( / )
  (strcat *Redefine-Root* "\\sample\\RedefineBlocks.log")
)

(defun Redefine-Log ( msg / ts line f path dir )
  (setq path (Redefine-LogPath))
  (setq dir  (vl-filename-directory path))
  (if (not (vl-file-directory-p dir)) (vl-mkdir dir))
  (setq ts   (menucmd "m=$(edtime,$(getvar,date),YYYY/MO/DD HH:MM:SS)"))
  (setq line (strcat "[" ts "] " msg))
  (setq f (open path "a"))
  (if f (progn (write-line line f) (close f)))
)

(defun Redefine-StatusMsg ( msg / lines )
  (Redefine-Log msg)
  (setq lines (append (Redefine-Data-Get 'statusLines) (list msg)))
  (if (> (length lines) 250)
    (setq lines (reverse (cdr (reverse lines))))
  )
  (Redefine-Data-Set 'statusLines lines)
  (if *Redefine-DCL-Active*
    (Redefine-DCL-RefreshStatusList lines)
  )
)

(defun Redefine-DCL-RefreshStatusList ( lines / )
  (vl-catch-all-apply
    '(lambda ()
       (start_list "status")
       (foreach l lines (add_list l))
       (end_list)
     )
  )
)

(defun Redefine-Ding ( / )
  (princ "\007")
)

;; ---------------------------------------------------------------------------
;; Block helpers
;; ---------------------------------------------------------------------------

(defun Redefine-ValidBlock ( blk / name )
  (setq name (strcase (vla-get-name blk)))
  (and
    (= (vla-get-islayout blk) :vlax-false)
    (= (vla-get-isxref blk) :vlax-false)
    (not (wcmatch name "*MODEL_SPACE*"))
    (not (wcmatch name "*PAPER_SPACE*"))
    (not (wcmatch name "`**"))
    (not (wcmatch name "_*"))
  )
)

(defun Redefine-NamedBlock ( name )
  (not (wcmatch (strcase name) "A$C*"))
)

(defun Redefine-AnonBlock ( name )
  (not (Redefine-NamedBlock name))
)

(defun Redefine-GetBlockNames ( blocks / names )
  (setq names '())
  (vlax-for blk blocks
    (if (Redefine-ValidBlock blk)
      (setq names (cons (strcase (vla-get-name blk)) names))
    )
  )
  names
)

(defun Redefine-GetUsedBlockNames ( blocks / names rName )
  (setq names '())
  (vlax-for blk blocks
    (if (= (vla-get-islayout blk) :vlax-true)
      (vlax-for ent blk
        (if (= (vla-get-objectname ent) "AcDbBlockReference")
          (progn
            (setq rName (Redefine-BlockRefName ent))
            (if (and (Redefine-NamedBlock rName) (not (member rName names)))
              (setq names (cons rName names))
            )
          )
        )
      )
    )
  )
  names
)

(defun Redefine-BlockRefName ( ent / eff )
  (setq eff (vl-catch-all-apply 'vla-get-effectivename (list ent)))
  (if (vl-catch-all-error-p eff)
    (strcase (vla-get-name ent))
    (strcase eff)
  )
)

(defun Redefine-RefsInBlock ( blk / refs ent rName )
  (setq refs '())
  (vlax-for ent blk
    (if (= (vla-get-objectname ent) "AcDbBlockReference")
      (progn
        (setq rName (Redefine-BlockRefName ent))
        (if (not (member rName refs))
          (setq refs (cons rName refs))
        )
      )
    )
  )
  refs
)

(defun Redefine-ExpandAllNested ( seedNames blocks / expanded prev refs r ref )
  (setq expanded (Redefine-Unique (mapcar 'strcase seedNames)))
  (while
    (progn
      (setq prev expanded)
      (foreach r prev
        (setq refs (vl-catch-all-apply 'Redefine-RefsInBlock
                                       (list (vla-item blocks r))))
        (if (not (vl-catch-all-error-p refs))
          (foreach ref refs
            (setq ref (strcase ref))
            (if (not (member ref expanded))
              (setq expanded (cons ref expanded))
            )
          )
        )
      )
      (setq expanded (Redefine-Unique expanded))
      (/= (length prev) (length expanded))
    )
  )
  expanded
)

(defun Redefine-Unique ( lst / out x )
  (setq out '())
  (foreach x lst
    (if (not (member x out))
      (setq out (cons x out))
    )
  )
  (reverse out)
)

(defun Redefine-SortChildFirst ( names blocks / sorted remaining refs r dep done )
  (setq sorted '() remaining names)
  (while remaining
    (setq done nil)
    (foreach r remaining
      (setq refs (vl-catch-all-apply 'Redefine-RefsInBlock
                                      (list (vla-item blocks r))))
      (if (vl-catch-all-error-p refs) (setq refs '()))
      (setq dep (vl-remove-if
                  '(lambda (x) (or (equal (strcase x) r) (not (member (strcase x) remaining))))
                  refs))
      (if (not dep)
        (setq sorted (cons r sorted) remaining (vl-remove r remaining) done T)
      )
    )
    (if (not done)
      (setq sorted (append (reverse remaining) sorted) remaining nil)
    )
  )
  (reverse sorted)
)

(defun Redefine-GetBlock ( blocks bName / found )
  (setq found (vl-catch-all-apply 'vla-item (list blocks bName)))
  (if (not (vl-catch-all-error-p found))
    found
    (progn
      (setq found nil)
      (vlax-for blk blocks
        (if (= (strcase (vla-get-name blk)) (strcase bName))
          (setq found blk)
        )
      )
      found
    )
  )
)

(defun Redefine-Round ( n )
  (if (numberp n) (rtos n 2 4) "0")
)

(defun Redefine-EntSig ( ent / en el typ lay d p )
  (setq en (vlax-vla-object->ename ent))
  (if (not en)
    ""
    (progn
      (setq el  (entget en)
            typ (cdr (assoc 0 el))
            lay (cdr (assoc 8 el))
      )
      (cond
        ((= typ "INSERT")
          (strcat typ ":" lay ":" (Redefine-BlockRefName ent)))
        ((= typ "LINE")
          (setq p (cdr (assoc 10 el)) d (cdr (assoc 11 el)))
          (strcat typ ":" lay ":"
                  (Redefine-Round (car p)) "," (Redefine-Round (cadr p)) ","
                  (Redefine-Round (car d)) "," (Redefine-Round (cadr d))))
        ((= typ "CIRCLE")
          (setq p (cdr (assoc 10 el)))
          (strcat typ ":" lay ":"
                  (Redefine-Round (car p)) "," (Redefine-Round (cadr p)) ":"
                  (Redefine-Round (cdr (assoc 40 el)))))
        ((= typ "ARC")
          (setq p (cdr (assoc 10 el)))
          (strcat typ ":" lay ":"
                  (Redefine-Round (car p)) "," (Redefine-Round (cadr p)) ":"
                  (Redefine-Round (cdr (assoc 40 el))) ":"
                  (Redefine-Round (cdr (assoc 50 el))) ":"
                  (Redefine-Round (cdr (assoc 51 el)))))
        ((= typ "TEXT")
          (setq p (cdr (assoc 10 el)))
          (strcat typ ":" lay ":"
                  (Redefine-Round (car p)) "," (Redefine-Round (cadr p)) ":"
                  (cdr (assoc 1 el))))
        ((= typ "MTEXT")
          (setq p (cdr (assoc 10 el)))
          (strcat typ ":" lay ":"
                  (Redefine-Round (car p)) "," (Redefine-Round (cadr p)) ":"
                  (substr (cdr (assoc 1 el)) 1 (min 32 (strlen (cdr (assoc 1 el)))))))
        (T (strcat typ ":" lay))
      )
    )
  )
)

(defun Redefine-BlockSignature ( blocks bName / blk sigs ent on )
  (setq blk (Redefine-GetBlock blocks bName))
  (if (not blk)
    ""
    (progn
      (setq sigs '())
      (vlax-for ent blk
        (setq on (vla-get-objectname ent))
        (if (and (/= on "AcDbBlockBegin") (/= on "AcDbBlockEnd"))
          (setq sigs (cons (Redefine-EntSig ent) sigs))
        )
      )
      (setq sigs (vl-sort sigs '<))
      (if sigs (apply 'strcat (mapcar '(lambda (s) (strcat s "|")) sigs)) "")
    )
  )
)

(defun Redefine-BlockInfo ( blocks bName / blk n h on ename )
  (setq blk (Redefine-GetBlock blocks bName) n 0 h nil)
  (if (not blk)
    (list 0 nil)
    (progn
      (vlax-for ent blk
        (setq on (vla-get-objectname ent))
        (if (and (/= on "AcDbBlockBegin") (/= on "AcDbBlockEnd"))
          (progn
            (setq n (1+ n))
            (if (not h)
              (progn
                (setq ename (vlax-vla-object->ename ent))
                (if ename (setq h (cdr (assoc 5 (entget ename)))))
              )
            )
          )
        )
      )
      (list n h)
    )
  )
)

;; ---------------------------------------------------------------------------
;; Scan / compare
;; ---------------------------------------------------------------------------

(defun Redefine-CollectSeeds ( targetBlocks srcNames / seeds bName )
  (setq seeds '())
  (vlax-for blk targetBlocks
    (if (Redefine-ValidBlock blk)
      (progn
        (setq bName (strcase (vla-get-name blk)))
        (if (member bName srcNames)
          (setq seeds (cons bName seeds))
        )
      )
    )
  )
  (foreach bName (Redefine-GetUsedBlockNames targetBlocks)
    (if (member bName srcNames)
      (setq seeds (cons bName seeds))
    )
  )
  (Redefine-Unique seeds)
)

(defun Redefine-ScanDrawings ( sourcePath / rdxAcad rdxDocs tgtDoc srcDoc tgtBlocks srcBlocks
                                  srcNames seeds tree rows stats bName srcSig tgtSig
                                  status diffList sameList )
  (setq rdxAcad (vlax-get-acad-object)
        rdxDocs (vla-get-documents rdxAcad)
        tgtDoc  (vla-get-activedocument rdxAcad)
        tgtBlocks (vla-get-blocks tgtDoc)
  )
  (setq srcDoc (vl-catch-all-apply 'vla-open (list rdxDocs sourcePath :vlax-false)))
  (if (vl-catch-all-error-p srcDoc)
    (list nil (strcat "Cannot open source: " (vl-catch-all-error-message srcDoc)))
    (progn
      (setq srcBlocks (vla-get-blocks srcDoc)
            srcNames  (Redefine-GetBlockNames srcBlocks)
            seeds     (Redefine-CollectSeeds tgtBlocks srcNames)
            tree      (if seeds (Redefine-ExpandAllNested seeds tgtBlocks) '())
            rows      '()
            diffList  '()
            sameList  '()
      )
      (foreach bName tree
        (if (member bName srcNames)
          (progn
            (setq srcSig (Redefine-BlockSignature srcBlocks bName)
                  tgtSig (Redefine-BlockSignature tgtBlocks bName)
            )
            (if (equal srcSig tgtSig)
              (progn
                (setq status "SAME")
                (setq sameList (cons bName sameList))
              )
              (progn
                (setq status "DIFF")
                (setq diffList (cons bName diffList))
              )
            )
            (setq rows (append rows (list (list bName status (Redefine-AnonBlock bName)))))
          )
        )
      )
      (setq stats (list
                    (cons 'totalTarget (length (Redefine-GetBlockNames tgtBlocks)))
                    (cons 'totalSource (length srcNames))
                    (cons 'nested (length tree))
                    (cons 'anon
                          (length (vl-remove-if-not '(lambda (r) (caddr r)) rows)))
                    (cons 'named
                          (length (vl-remove-if '(lambda (r) (caddr r)) rows)))
                    (cons 'diff (length diffList))
                    (cons 'same (length sameList))
                    (cons 'seeds (length seeds))
                  ))
      (list T srcDoc rows stats (Redefine-Unique diffList) (Redefine-Unique sameList) tree)
    )
  )
)

;; ---------------------------------------------------------------------------
;; CopyObjects import
;; ---------------------------------------------------------------------------

(defun Redefine-ClearBlockDef ( blk / on )
  (vlax-for ent blk
    (setq on (vla-get-objectname ent))
    (if (and (/= on "AcDbBlockBegin") (/= on "AcDbBlockEnd"))
      (vla-delete ent)
    )
  )
)

(defun Redefine-BlockObjList ( blk / lst on )
  (setq lst '())
  (vlax-for ent blk
    (setq on (vla-get-objectname ent))
    (if (and (/= on "AcDbBlockBegin") (/= on "AcDbBlockEnd"))
      (setq lst (cons ent lst))
    )
  )
  (reverse lst)
)

(defun Redefine-MakeObjArray ( objList / sa i )
  (setq sa (vlax-make-safearray vlax-vbObject (cons 0 (1- (length objList)))))
  (setq i 0)
  (foreach o objList
    (vlax-safearray-put-element sa i o)
    (setq i (1+ i))
  )
  (vlax-make-variant sa)
)

(defun Redefine-ImportOneBlock ( bName srcDoc targetBlocks / srcBlk tgtBlk srcObjs err before after )
  (setq before (Redefine-BlockInfo targetBlocks bName))
  (Redefine-StatusMsg (strcat "Copying \"" bName "\"..."))

  (setq srcBlk (Redefine-GetBlock (vla-get-blocks srcDoc) bName))
  (setq tgtBlk (Redefine-GetBlock targetBlocks bName))
  (if (or (not srcBlk) (not tgtBlk))
    (progn
      (Redefine-StatusMsg (strcat "  SKIP - not in source/target: \"" bName "\""))
      nil
    )
    (progn
      (setq srcObjs (Redefine-BlockObjList srcBlk))
      (if (not srcObjs)
        (progn
          (Redefine-StatusMsg (strcat "  SKIP - empty source: \"" bName "\""))
          nil
        )
        (progn
          (Redefine-ClearBlockDef tgtBlk)
          (setq err (vl-catch-all-apply 'vla-CopyObjects
                    (list srcDoc (Redefine-MakeObjArray srcObjs) tgtBlk)))
          (if (vl-catch-all-error-p err)
            (progn
              (Redefine-StatusMsg (strcat "  FAILED: " (vl-catch-all-error-message err)))
              nil
            )
            (progn
              (setq after (Redefine-BlockInfo targetBlocks bName))
              (if (equal before after)
                (progn
                  (Redefine-StatusMsg (strcat "  VERIFY FAILED - \"" bName "\" unchanged."))
                  nil
                )
                (progn
                  (Redefine-StatusMsg (strcat "  OK \"" bName "\" (" (itoa (car before))
                                              " -> " (itoa (car after)) " ents)"))
                  T
                )
              )
            )
          )
        )
      )
    )
  )
)

(defun Redefine-ProcessBlocks ( blockList srcDoc / rdxDoc targetBlocks sorted count i total listToSync bName )
  (setq rdxDoc (vla-get-activedocument (vlax-get-acad-object))
        targetBlocks (vla-get-blocks rdxDoc)
        sorted (Redefine-SortChildFirst blockList targetBlocks)
        count 0 i 0 total (length sorted)
        listToSync '()
  )
  (if (not sorted)
    (progn (Redefine-StatusMsg "Nothing to process.") nil)
    (progn
      (Redefine-StatusMsg (strcat "Processing " (itoa total) " block(s)..."))
      (foreach bName sorted
        (setq i (1+ i))
        (Redefine-DCL-SetProgress (fix (* 100.0 (/ (float i) (max 1 total)))))
        (if (Redefine-ImportOneBlock bName srcDoc targetBlocks)
          (progn
            (setq count (1+ count))
            (setq listToSync (cons bName listToSync))
          )
        )
      )
      ;; Close source before regen - open document + regen inside DCL can crash
      (if srcDoc
        (progn
          (vl-catch-all-apply 'vla-close (list srcDoc :vlax-false))
          (Redefine-Data-Set 'srcDoc nil)
        )
      )
      (Redefine-DCL-SetProgress 100)
      (Redefine-StatusMsg (strcat "Complete. " (itoa count) " block(s) updated."))
      (list count (reverse listToSync))
    )
  )
)

;; ---------------------------------------------------------------------------
;; Inline DCL
;; ---------------------------------------------------------------------------

(defun Redefine-WriteDCL ( / f path )
  (setq path (strcat (getenv "TEMP") "\\RedefineBlocks.dcl"))
  (setq f (open path "w"))
  (write-line "redefine : dialog {" f)
  (write-line "  label = \"Block Redefine Tool\";" f)
  (write-line "  : row {" f)
  (write-line "    : boxed_column {" f)
  (write-line "      label = \"Source Library Drawing\";" f)
  (write-line "      : row {" f)
  (write-line "        : edit_box { key = \"srcpath\"; width = 58; }" f)
  (write-line "        : button { key = \"browse\"; label = \"Browse...\"; width = 10; fixed_width = true; }" f)
  (write-line "      }" f)
  (write-line "    }" f)
  (write-line "  }" f)
  (write-line "  : text { key = \"summary\"; label = \"Click Scan to compare current drawing with source.\"; }" f)
  (write-line "  : boxed_column {" f)
  (write-line "    label = \"Blocks (select for Process Selected)\";" f)
  (write-line "    : list_box { key = \"blklist\"; width = 68; height = 10; multiple_select = true; }" f)
  (write-line "  }" f)
  (write-line "  : boxed_column {" f)
  (write-line "    label = \"Status / Log\";" f)
  (write-line "    : list_box { key = \"status\"; width = 68; height = 8; }" f)
  (write-line "  }" f)
  (write-line "  : slider { key = \"progress\"; min = 0; max = 100; value = 0; width = 68; }" f)
  (write-line "  : text { key = \"progtxt\"; label = \"Progress: 0%\"; }" f)
  (write-line "  : row {" f)
  (write-line "    fixed_width = true; alignment = centered;" f)
  (write-line "    : button { key = \"scan\"; label = \"Scan\"; width = 12; }" f)
  (write-line "    : button { key = \"proc_all\"; label = \"Process All Different\"; width = 18; }" f)
  (write-line "    : button { key = \"proc_sel\"; label = \"Process Selected\"; width = 16; }" f)
  (write-line "    : button { key = \"cancel\"; label = \"Close\"; width = 10; is_cancel = true; }" f)
  (write-line "  }" f)
  (write-line "}" f)
  (close f)
  path
)

(defun Redefine-Data-New ( / )
  (list
    (cons 'sourcePath "")
    (cons 'srcDoc nil)
    (cons 'rows '())
    (cons 'stats nil)
    (cons 'diffList '())
    (cons 'tree '())
    (cons 'statusLines (list "Ready."))
  )
)

(defun Redefine-Data-Set ( key val / )
  (setq *Redefine-Data*
        (subst (cons key val) (assoc key *Redefine-Data*) *Redefine-Data*))
)

(defun Redefine-Data-Get ( key / p )
  (setq p (assoc key *Redefine-Data*))
  (if p (cdr p) nil)
)

(defun Redefine-DCL-AddStatus ( msg / lines )
  (if (not *Redefine-DCL-Active*)
    (Redefine-Log msg)
    (Redefine-StatusMsg msg)
  )
)

(defun Redefine-DCL-SetProgress ( pct / )
  (if *Redefine-DCL-Active*
    (progn
      (if (< pct 0) (setq pct 0))
      (if (> pct 100) (setq pct 100))
      (vl-catch-all-apply
        '(lambda ()
           (set_tile "progress" (itoa pct))
           (set_tile "progtxt" (strcat "Progress: " (itoa pct) "%"))
         )
      )
    )
  )
)

(defun Redefine-DCL-FormatSummary ( stats / )
  (if (not stats)
    "Click Scan to compare current drawing with source."
    (strcat
      "Target blocks: " (itoa (cdr (assoc 'totalTarget stats)))
      " | Source: " (itoa (cdr (assoc 'totalSource stats)))
      " | Nested tree: " (itoa (cdr (assoc 'nested stats)))
      " | Named: " (itoa (cdr (assoc 'named stats)))
      " | Anonymous: " (itoa (cdr (assoc 'anon stats)))
      " | DIFF: " (itoa (cdr (assoc 'diff stats)))
      " | SAME: " (itoa (cdr (assoc 'same stats)))
    )
  )
)

(defun Redefine-PostProcess ( blockNames / )
  (if blockNames
    (progn
      (Redefine-StatusMsg "Running ATTSYNC...")
      (foreach b blockNames
        (if (Redefine-NamedBlock b)
          (vl-catch-all-apply 'vl-cmdf (list "._-ATTSYNC" "_Name" b "_No"))
        )
      )
      (vl-catch-all-apply 'vl-cmdf (list "._REGENALL"))
    )
  )
)

(defun Redefine-DCL-UpdateBlockList ( rows / line )
  (vl-catch-all-apply
    '(lambda ()
       (start_list "blklist")
       (foreach r rows
         (setq line (strcat (cadr r) "  " (car r)
                            (if (caddr r) "  [anon]" "")))
         (add_list line)
       )
       (end_list)
     )
  )
)

(defun Redefine-DCL-Browse ( / folder path )
  (setq folder (getvar "DWGPREFIX"))
  (setq path (getfiled "Select Master Block Library" folder "dwg" 0))
  (if (and path (setq path (findfile path)))
    (progn
      (Redefine-Data-Set 'sourcePath path)
      (set_tile "srcpath" path)
      (Redefine-DCL-AddStatus (strcat "Source selected: " path))
    )
  )
)

(defun Redefine-DCL-CloseSource ( / srcOpen )
  (setq srcOpen (Redefine-Data-Get 'srcDoc))
  (if srcOpen
    (progn
      (vl-catch-all-apply 'vla-close (list srcOpen :vlax-false))
      (Redefine-Data-Set 'srcDoc nil)
    )
  )
)

(defun Redefine-DCL-Scan ( / path res srcDoc rows stats diffList tree )
  (Redefine-DCL-CloseSource)
  (setq path (get_tile "srcpath"))
  (if (and path (/= path "") (setq path (findfile path)))
    (progn
      (Redefine-Data-Set 'sourcePath path)
      (set_tile "srcpath" path)
      (Redefine-DCL-SetProgress 0)
      (Redefine-DCL-AddStatus "Scanning...")
      (setq res (Redefine-ScanDrawings path))
      (if (not (car res))
        (Redefine-DCL-AddStatus (cadr res))
        (progn
          (setq srcDoc   (nth 1 res)
                rows     (nth 2 res)
                stats    (nth 3 res)
                diffList (nth 4 res)
                tree     (nth 6 res)
          )
          (Redefine-Data-Set 'srcDoc srcDoc)
          (Redefine-Data-Set 'rows rows)
          (Redefine-Data-Set 'stats stats)
          (Redefine-Data-Set 'diffList diffList)
          (Redefine-Data-Set 'tree tree)
          (set_tile "summary" (Redefine-DCL-FormatSummary stats))
          (Redefine-DCL-UpdateBlockList rows)
          (Redefine-DCL-SetProgress 100)
          (Redefine-DCL-AddStatus (strcat "Scan done. "
                                          (itoa (cdr (assoc 'diff stats)))
                                          " block(s) need update."))
        )
      )
    )
    (Redefine-DCL-AddStatus "Select a valid source DWG first.")
  )
)

(defun Redefine-DCL-ParseIndices ( s / lst pos tok )
  (setq lst '())
  (if (and s (/= s ""))
    (progn
      (setq s (vl-string-trim " " s))
      (while (> (strlen s) 0)
        (setq pos (vl-string-search " " s))
        (if pos
          (progn
            (setq tok (substr s 1 pos))
            (setq s (vl-string-trim " " (substr s (+ pos 2))))
          )
          (progn (setq tok s) (setq s ""))
        )
        (if (and tok (/= tok ""))
          (setq lst (cons (atoi tok) lst))
        )
      )
      (reverse lst)
    )
  )
)

(defun Redefine-MarkProcessed-Data ( okNames / rows newRows stats newDiff row name diffCnt sameCnt )
  (setq rows (Redefine-Data-Get 'rows)
        newRows '()
        newDiff '()
  )
  (foreach row rows
    (setq name (car row))
    (if (member name okNames)
      (setq row (list name "SAME" (caddr row)))
      (if (= (cadr row) "DIFF")
        (setq newDiff (cons name newDiff))
      )
    )
    (setq newRows (cons row newRows))
  )
  (setq newRows (reverse newRows)
        diffCnt 0
        sameCnt 0
  )
  (foreach row newRows
    (if (= (cadr row) "SAME")
      (setq sameCnt (1+ sameCnt))
      (if (= (cadr row) "DIFF")
        (setq diffCnt (1+ diffCnt))
      )
    )
  )
  (setq stats (Redefine-Data-Get 'stats))
  (if stats
    (setq stats (list
                  (cons 'totalTarget (cdr (assoc 'totalTarget stats)))
                  (cons 'totalSource (cdr (assoc 'totalSource stats)))
                  (cons 'nested (cdr (assoc 'nested stats)))
                  (cons 'anon (cdr (assoc 'anon stats)))
                  (cons 'named (cdr (assoc 'named stats)))
                  (cons 'diff diffCnt)
                  (cons 'same sameCnt)
                  (cons 'seeds (cdr (assoc 'seeds stats)))
                ))
  )
  (Redefine-Data-Set 'rows newRows)
  (Redefine-Data-Set 'stats stats)
  (Redefine-Data-Set 'diffList (Redefine-Unique newDiff))
)

(defun Redefine-DCL-MarkProcessed ( okNames / stats )
  (Redefine-MarkProcessed-Data okNames)
  (setq stats (Redefine-Data-Get 'stats))
  (vl-catch-all-apply
    '(lambda ()
       (set_tile "summary" (Redefine-DCL-FormatSummary stats))
       (Redefine-DCL-UpdateBlockList (Redefine-Data-Get 'rows))
     )
  )
  (Redefine-DCL-AddStatus
    (strcat "Updated " (itoa (length okNames)) " block(s). Click Scan before next batch."))
)

(defun Redefine-ExecutePending ( / srcDoc blockList result okNames )
  (setq blockList
        (cond
          ((eq *Redefine-Pending* 'all) (Redefine-Data-Get 'diffList))
          ((listp *Redefine-Pending*) *Redefine-Pending*)
          (T nil)
        )
  )
  (setq *Redefine-Pending* nil)
  (setq srcDoc (Redefine-Data-Get 'srcDoc))
  (cond
    ((not srcDoc)
     (Redefine-StatusMsg "Run Scan first."))
    ((not blockList)
     (Redefine-StatusMsg "No blocks selected / no differences."))
    (T
     (princ (strcat "\nRedefine: processing " (itoa (length blockList)) " block(s)..."))
     (setq result (Redefine-ProcessBlocks blockList srcDoc))
     (if (and result (> (car result) 0))
       (progn
         (setq okNames (cadr result))
         (Redefine-MarkProcessed-Data okNames)
         (Redefine-PostProcess okNames)
         (Redefine-StatusMsg
           (strcat "Updated " (itoa (length okNames))
                   " block(s). Click Scan before next batch."))
         (Redefine-Ding)
         (princ (strcat "\nRedefine: " (itoa (length okNames)) " block(s) updated."))
       )
       (Redefine-StatusMsg "No blocks were updated.")
     )
    )
  )
  (princ)
)

(defun Redefine-DCL-ProcessAll ( / diffList srcDoc )
  (setq srcDoc (Redefine-Data-Get 'srcDoc))
  (setq diffList (Redefine-Data-Get 'diffList))
  (cond
    ((not srcDoc)
     (Redefine-DCL-AddStatus "Run Scan first."))
    ((not diffList)
     (Redefine-DCL-AddStatus "No differences to process."))
    (T
     (setq *Redefine-Pending* 'all)
     (done_dialog 1)
    )
  )
)

(defun Redefine-DCL-ProcessSel ( / idx rows out row i )
  (setq rows (Redefine-Data-Get 'rows))
  (setq idx (Redefine-DCL-ParseIndices (get_tile "blklist")))
  (if (not idx)
    (Redefine-DCL-AddStatus "Select one or more blocks from the list.")
    (progn
      (setq out '())
      (foreach i idx
        (setq row (nth i rows))
        (if (and row (= (cadr row) "DIFF"))
          (setq out (cons (car row) out))
        )
      )
      (setq out (Redefine-Unique out))
      (cond
        ((not out)
         (Redefine-DCL-AddStatus "Selected block(s) are SAME - nothing to update."))
        ((not (Redefine-Data-Get 'srcDoc))
         (Redefine-DCL-AddStatus "Run Scan first."))
        (T
         (setq *Redefine-Pending* out)
         (done_dialog 1)
        )
      )
    )
  )
)

(defun Redefine-DCL-InitTiles ( / stats rows )
  (set_tile "srcpath" (Redefine-Data-Get 'sourcePath))
  (setq stats (Redefine-Data-Get 'stats))
  (set_tile "summary" (Redefine-DCL-FormatSummary stats))
  (setq rows (Redefine-Data-Get 'rows))
  (if rows
    (Redefine-DCL-UpdateBlockList rows)
    (progn
      (start_list "blklist")
      (end_list)
    )
  )
  (Redefine-DCL-RefreshStatusList (Redefine-Data-Get 'statusLines))
  (Redefine-DCL-SetProgress 0)
)

(defun Redefine-ShowDialog ( / dclFile dclId ret keepGoing )
  (if (not *Redefine-Data*)
    (setq *Redefine-Data* (Redefine-Data-New))
  )
  (setq keepGoing T)
  (while keepGoing
    (setq dclFile (Redefine-WriteDCL))
    (setq dclId (load_dialog dclFile))
    (if (not dclId)
      (progn
        (alert "Cannot load Redefine DCL.")
        (setq keepGoing nil)
      )
      (progn
        (if (new_dialog "redefine" dclId)
          (progn
            (setq *Redefine-DCL-Active* T)
            (Redefine-DCL-InitTiles)
            (action_tile "browse" "(Redefine-DCL-Browse)")
            (action_tile "scan" "(Redefine-DCL-Scan)")
            (action_tile "proc_all" "(Redefine-DCL-ProcessAll)")
            (action_tile "proc_sel" "(Redefine-DCL-ProcessSel)")
            (action_tile "cancel" "(done_dialog 0)")
            (setq ret (start_dialog))
            (setq *Redefine-DCL-Active* nil)
          )
          (progn
            (alert "Cannot show Redefine dialog.")
            (setq ret 0)
          )
        )
        (unload_dialog dclId)
        (cond
          ((= ret 1)
           (Redefine-ExecutePending)
          )
          (T
           (setq keepGoing nil)
          )
        )
      )
    )
  )
  (Redefine-DCL-CloseSource)
  (princ)
)

;; ---------------------------------------------------------------------------
;; Commands
;; ---------------------------------------------------------------------------

(defun Redefine-OpenLog ( / f path )
  (setq path (Redefine-LogPath))
  (setq f (open path "a"))
  (if f
    (progn
      (write-line "============================================================" f)
      (write-line (strcat "Session started - "
                          (menucmd "m=$(edtime,$(getvar,date),YYYY/MO/DD HH:MM:SS)")) f)
      (close f)
    )
  )
)

(defun c:UpdateBlock ( / )
  (setq *Redefine-Data* nil)
  (setq *Redefine-Pending* nil)
  (Redefine-OpenLog)
  (Redefine-Log "UPDATEBLOCKSFROMDWG started (GUI).")
  (Redefine-ShowDialog)
)

(defun c:REDEFINEBLOCKS ( / )
  (c:UPDATEBLOCKSFROMDWG)
)

(princ (strcat "\nRedefine loaded. Commands: UPDATEBLOCKSFROMDWG / REDEFINEBLOCKS"))
(princ (strcat "\nLog: " (Redefine-LogPath)))
(princ)
