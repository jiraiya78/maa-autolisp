;;; =========================================================================
;;; File:        DBCountZ.lsp
;;; Command:     dbz
;;; Description: Counts standard blocks, dynamic blocks, and xrefs in the current layout,
;;;              including visibility-state totals; can write CSV/TXT and create a table.
;;; Author:      Lee Mac
;;; Version:     1.1
;;; Date:        28-11-2026
;;; =========================================================================

;; Create Table in AutoCAD - Adds a table with Block Name, Visibility State, and Count
;; Create Table in AutoCAD - Auto-detects MM units and scales text/row size accordingly
(defun LM:createblockcounttable (lst / doc mspt inspt nRows nCols tblObj rowIdx totalRows
                                      unitScale txtsize headerHeight dataHeight titleHeight
                                      col0 col1 col2 maxlen colWidths r c)

  (vl-load-com)
  (setq doc   (vla-get-ActiveDocument (vlax-get-acad-object))
        mspt  (vla-get-ModelSpace doc)
        nCols 3
        ;; Dynamic blocks count 1 main header row + N visibility rows
        nRows (+ 2 (apply '+ (mapcar '(lambda (blk)
                                         (if (listp (cadr blk))
                                           (1+ (length (cdr blk)))
                                           1)) lst)))
  )

  ;; Check if drawing unit is Millimeters (INSUNITS = 4)
  ;; Scales table size by 1000 if true, otherwise keeps scale 1.0
  (setq unitScale (if (= 4 (getvar 'INSUNITS)) 1000.0 1.0))

  ;; Prompt for insertion point
  (initget 1)
  (setq inspt (getpoint "\nSpecify insertion point for table: "))

  ;; Apply unit scale multiplier to base text size
  (setq txtsize (* (getvar 'TEXTSIZE) unitScale))

  (setq headerHeight (* txtsize 1.2))
  (setq dataHeight   (* txtsize 1.2))

  (setq tblObj (vla-AddTable mspt
                             (vlax-3d-point inspt)
                             nRows
                             nCols
                             headerHeight
                             (* txtsize 2.0)
              )
  )

  (vla-put-StyleName tblObj (getvar 'ctablestyle))

  ;; Set table title (row 0)
  (vla-SetText tblObj 0 0 "BLOCK COUNT TABLE")
  ;; Set column headers (row 1)
  (vla-SetText tblObj 1 0 "BLOCK NAME")
  (vla-SetText tblObj 1 1 "VSTATE NAME")
  (vla-SetText tblObj 1 2 "COUNT")

  ;; Retrieve text heights based on scaled settings
  (setq titleHeight  (* (vla-gettextheight tblObj acTitleRow) unitScale))
  (setq headerHeight (* (vla-gettextheight tblObj acHeaderRow) unitScale))
  (setq dataHeight   (* (vla-gettextheight tblObj acDataRow) unitScale))

  ;; --- Calculate max string length for each column ---
  (setq col0 (list "Block Name"))
  (setq col1 (list "Visibility State"))
  (setq col2 (list "Count"))
  (foreach blk lst
    (cond
      ((listp (cadr blk))
        (setq col0 (cons (car blk) col0))
        (setq col1 (cons "" col1))
        (setq col2 (cons (itoa (apply '+ (mapcar 'cadr (cdr blk)))) col2))
        (foreach vis (cdr blk)
          (setq col0 (cons "" col0))
          (setq col1 (cons (car vis) col1))
          (setq col2 (cons (itoa (cadr vis)) col2))
        )
      )
      (T
        (setq col0 (cons (car blk) col0))
        (setq col1 (cons "" col1))
        (setq col2 (cons (itoa (cadr blk)) col2))
      )
    )
  )
  (defun _maxlen (lst) (apply 'max (mapcar 'strlen lst)))
  (setq maxlen (list (_maxlen col0) (_maxlen col1) (_maxlen col2)))

  ;; Set width for each column dynamically scaled
  (setq colWidths
    (mapcar '(lambda (len) (* dataHeight (max len 8))) maxlen)
  )
  (vla-SetColumnWidth tblObj 0 (nth 0 colWidths))
  (vla-SetColumnWidth tblObj 1 (nth 1 colWidths))
  (vla-SetColumnWidth tblObj 2 (nth 2 colWidths))

  ;; Fill table rows (start from row 2)
  (setq rowIdx 2)
  (setq totalRows nRows)
  (foreach blk lst
    (cond
      ((listp (cadr blk))
        ;; Write the block name and total count
        (if (< rowIdx totalRows)
          (progn
            (vla-SetText tblObj rowIdx 0 (car blk))
            (vla-SetText tblObj rowIdx 1 "")
            (vla-SetText tblObj rowIdx 2 (itoa (apply '+ (mapcar 'cadr (cdr blk)))))
            (vla-SetRowHeight tblObj rowIdx dataHeight)
            (setq rowIdx (1+ rowIdx))
          )
        )
        ;; Write each visibility state
        (foreach vis (cdr blk)
          (if (< rowIdx totalRows)
            (progn
              (vla-SetText tblObj rowIdx 0 "")
              (vla-SetText tblObj rowIdx 1 (car vis))
              (vla-SetText tblObj rowIdx 2 (itoa (cadr vis)))
              (vla-SetRowHeight tblObj rowIdx dataHeight)
              (setq rowIdx (1+ rowIdx))
            )
          )
        )
      )
      (T
        (if (< rowIdx totalRows)
          (progn
            (vla-SetText tblObj rowIdx 0 (car blk))
            (vla-SetText tblObj rowIdx 1 "")
            (vla-SetText tblObj rowIdx 2 (itoa (cadr blk)))
            (vla-SetRowHeight tblObj rowIdx dataHeight)
            (setq rowIdx (1+ rowIdx))
          )
        )
      )
    )
  )

  ;; Apply cell formatting (alignment & text heights)
  (setq r 0)
  (while (< r nRows)
    (setq c 0)
    (while (< c nCols)
      (vla-SetTextRotation tblObj r c 0.0)
      (vla-SetAlignment tblObj acTitleRow acMiddleCenter)
      (vla-SetAlignment tblObj acHeaderRow acMiddleCenter)
      (vla-SetAlignment tblObj acDataRow acMiddleCenter)
      (cond
        ((= r 0) (vla-SetCellTextHeight tblObj r c titleHeight))
        ((= r 1) (vla-SetCellTextHeight tblObj r c headerHeight))
        (T      (vla-SetCellTextHeight tblObj r c dataHeight))
      )
      (setq c (1+ c))
    )
    (setq r (1+ r))
  )

  (vla-put-RegenerateTableSuppressed tblObj :vlax-false)
  (vla-Update tblObj)
  (princ "\nTable created in drawing.")
)
                               

(defun c:dbz ( / *error* all bln del des idx lst obj ofn out sel vis vsl )

    (defun *error* ( msg )
        (if (= 'file (type des)) (close des))
        (if (not (wcmatch (strcase msg t) "*break,*cancel*,*exit*"))
            (princ (strcat "\nError: " msg))
        )
        (princ)
    )
    
    (cond
        (   (null
                (setq all
                    (ssget "_X"
                        (list
                           '(0 . "INSERT")
                            (if (= 1 (getvar 'cvport))
                                (cons 410 (getvar 'ctab))
                               '(410 . "Model")
                            )
                        )
                    )
                )
            )
            (princ "\nNo blocks found in the current layout.")
        )
        (   (progn
                (setvar 'nomutt 1)
                (princ "\nSelect blocks to count <all>: ")
                (setq sel
                    (cond
                        (   (null (setq sel (vl-catch-all-apply 'ssget '(((0 . "INSERT"))))))
                            all
                        )
                        (   (null (vl-catch-all-error-p sel))
                            sel
                        )
                    )
                )
                (setvar 'nomutt 0)
                sel
            )
            (repeat (setq idx (sslength sel))
                (setq lst
                    (LM:nassoc++
                        (cons (setq bln (LM:blockname (setq obj (vlax-ename->vla-object (ssname sel (setq idx (1- idx)))))))
                            (if
                                (and
                                    (setq vis
                                        (cdr
                                            (cond
                                                (   (assoc bln vsl))
                                                (   (car (setq vsl (cons (cons bln (LM:getvisibilityparametername obj)) vsl))))
                                            )
                                        )
                                    )
                                    (setq vis
                                        (vl-some
                                           '(lambda ( x )
                                                (if (= vis (vla-get-propertyname x))
                                                    (vlax-get x 'value)
                                                )
                                            )
                                            (vlax-invoke obj 'getdynamicblockproperties)
                                        )
                                    )
                                )
                                (list vis)
                            )
                        )
                        lst
                    )
                )
            )
            (princ (LM:padbetween "\n" "" "=" 46))
            (princ (LM:padbetween "\n Block" "Count" "." 46))
            (princ (LM:padbetween "\n" "" "=" 46))
            (foreach blk (setq lst (vl-sort lst '(lambda ( a b ) (< (car a) (car b)))))
                (cond
                    (   (listp (cadr blk))
                        (princ (LM:padbetween (strcat "\n " (car blk)) (itoa (apply '+ (mapcar 'cadr (cdr blk)))) "." 46))
                        (foreach vis (cdr blk)
                            (princ (LM:padbetween (strcat "\n    " (car vis)) (itoa (cadr vis)) "." 46))
                        )
                    )
                    (   (princ (LM:padbetween (strcat "\n " (car blk)) (itoa (cadr blk)) "." 46))   )
                )
                (princ (LM:padbetween "\n" "" "-" 46))
            )
            (princ (LM:padbetween "\r" "" "=" 46))
            ;; (textpage) ; <-- Commented out to stop auto showing of text window

            ;; Create table in drawing
            (LM:createblockcounttable lst)

            (initget "TXT CSV")
            (if
                (and
                    (setq out (getkword "\nOutput results to [TXT/CSV] <exit>: "))
                    (setq ofn (LM:uniquefilename (strcat (getvar 'dwgprefix) (vl-filename-base (getvar 'dwgname))) (strcat "." (strcase out t))))
                )
                (if (setq des (open ofn "w"))
                    (progn
                        (setq del (if (= "TXT" out) "\t" ","))
                        (write-line (strcat "Block" del del "Count") des)
                        (foreach blk lst
                            (cond
                                (   (listp (cadr blk))
                                    (write-line (strcat (car blk) del del (itoa (apply '+ (mapcar 'cadr (cdr blk))))) des)
                                    (foreach vis (cdr blk)
                                        (write-line (strcat del (car vis) del (itoa (cadr vis))) des)
                                    )
                                )
                                (   (write-line (strcat (car blk) del del (itoa (cadr blk))) des))
                            )
                        )
                        (setq des (close des))
                        (startapp "explorer" ofn)
                    )
                    (princ (strcat "\nUnable to open \"" ofn "\" for writing."))
                )
            )
            (graphscr)
        )
    )
    (princ)
)

;; Unique Filename  -  Lee Mac
;; Returns a filename suffixed for uniqueness

(defun LM:uniquefilename ( pth ext / fnm tmp )
    (if (findfile (setq fnm (strcat pth ext)))
        (progn
            (setq tmp 1)
            (while (findfile (setq fnm (strcat pth "(" (itoa (setq tmp (1+ tmp))) ")" ext))))
        )
    )
    fnm
)

;; Block Name  -  Lee Mac
;; Returns the true (effective) name of a supplied block reference
                        
(defun LM:blockname ( obj )
    (if (vlax-property-available-p obj 'effectivename)
        (defun LM:blockname ( obj ) (vla-get-effectivename obj))
        (defun LM:blockname ( obj ) (vla-get-name obj))
    )
    (LM:blockname obj)
)

;; Nested Assoc++  -  Lee Mac
;; Increments the value of a key in an association list with possible
;; nested structure, or adds the set of keys to the list if not present.
;; key - [lst] List of keys
;; lst - [lst] Association list or nil
;; Returns: [lst] Association list with key incremented or added

(defun LM:nassoc++ ( key lst / itm )
    (if key
        (if (setq itm (assoc (car key) lst))
            (subst (cons (car key) (LM:nassoc++ (cdr key) (cdr itm))) itm lst)
            (cons  (cons (car key) (LM:nassoc++ (cdr key) nil)) lst)
        )
        (if lst (list (1+ (car lst))) '(1))
    )
)

;; Pad Between Strings  -  Lee Mac
;; Returns a string of a minimum specified length which is the concatenation
;; of two supplied strings padded to a desired length using a supplied character.
;; s1,s2 - [str] Strings to be concatenated
;; ch    - [str] Single character for padding
;; ln    - [int] Minimum length of returned string
;; Returns: [str] Concatenation of s1,s2 padded to a minimum length

(defun LM:padbetween ( s1 s2 ch ln )
    (
        (lambda ( a b c )
            (repeat (- ln (length b) (length c)) (setq c (cons a c)))
            (vl-list->string (append b c))
        )
        (ascii ch)
        (vl-string->list s1)
        (vl-string->list s2)
    )
)

;; Get Visibility Parameter Name  -  Lee Mac
;; Returns the name of the Visibility Parameter of a Dynamic Block (if present)
;; blk - [vla] VLA Dynamic Block Reference object
;; Returns: [str] Name of Visibility Parameter, else nil

(defun LM:getvisibilityparametername ( blk / vis )  
    (if
        (and
            (vlax-property-available-p blk 'effectivename)
            (setq blk
                (vla-item
                    (vla-get-blocks (vla-get-document blk))
                    (vla-get-effectivename blk)
                )
            )
           ;(= :vlax-true (vla-get-isdynamicblock blk)) to account for NUS dynamic blocks
            (= :vlax-true (vla-get-hasextensiondictionary blk))
            (setq vis
                (vl-some
                   '(lambda ( pair )
                        (if
                            (and
                                (= 360 (car pair))
                                (= "BLOCKVISIBILITYPARAMETER" (cdr (assoc 0 (entget (cdr pair)))))
                            )
                            (cdr pair)
                        )
                    )
                    (dictsearch
                        (vlax-vla-object->ename (vla-getextensiondictionary blk))
                        "ACAD_ENHANCEDBLOCK"
                    )
                )
            )
        )
        (cdr (assoc 301 (entget vis)))
    )
)

;;----------------------------------------------------------------------;;

(vl-load-com)
(princ
    (strcat
        "\n:: DBCount.lsp | Version 1.1 | \\U+00A9 Lee Mac "
        (menucmd "m=$(edtime,0,yyyy)")
        " www.lee-mac.com ::"
        "\n:: Type \"DBCount\" to Invoke ::"
    )
)
(princ)

;;----------------------------------------------------------------------;;
;;                             End of File                              ;;
;;----------------------------------------------------------------------;;
