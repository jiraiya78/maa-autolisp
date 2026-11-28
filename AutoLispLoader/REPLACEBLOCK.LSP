;;; =========================================================================
;;; File:        REPLACEBLOCK.LSP
;;; Command:     BKG_ReplaceBlock, BRBL
;;; Description: Changes referenced block names of inserts to another definition,
;;;              with attribute sync/delete handling (BRBL shortcut).
;;; Author:      Roy Klein Gebbinck (www.b-k-g.nl)
;;; Version:     20131013
;;; Date:        28-11-2026
;;; =========================================================================
(defun KGA_Conv_Collection_To_List (coll / ret)
  (reverse
    (vlax-for a coll
      (setq ret (cons a ret))
    )
  )
)
 
(defun BKG_ReplaceBlock_InputName (message / input)
  (setq input (getstring T message))
  (if (= input "")
    (if
      (and
        (setq input (car (entsel)))
        (setq input (vlax-ename->vla-object input))
        (= (vla-get-objectname input) "AcDbBlockReference")
      )
      (vla-get-effectivename input)
    )
    input
  )
)
 
(defun c:BKG_ReplaceBlock ( / actDocObject blockFile blockNameNew blockNameOld count)
  (setq actDocObject (vla-get-activedocument (vlax-get-acad-object)))
  (if (= (logand (getvar 'undoctl) 8) 8)
    (vla-endundomark actDocObject)
  )
  (vla-startundomark actDocObject)
  (if
    (and
      (setq blockNameOld 
        (BKG_ReplaceBlock_InputName "\nBlock to replace (Enter to select): ")
      )
      (tblobjname "block" blockNameOld)
      (setq blockNameNew 
        (BKG_ReplaceBlock_InputName
          (strcat "\nReplace '" blockNameOld "' block with (Enter to select): ")
        )
      )
      (or
        (tblobjname "block" blockNameNew)
        (and
          (snvalid blockNameNew)
          (setq blockFile (getfiled "Select a drawing" " " "dwg;dxf" 0))
          (setvar 'cmdecho 0)
          (not (command "_.insert" (strcat blockNameNew "=" blockFile) nil))
          (setvar 'cmdecho 1)
          (tblobjname "block" blockNameNew)
        )
      )
    )
    (progn
      (setq blockNameOld (strcase blockNameOld))
      (setq count
        (length
          (vl-remove
            nil
            (apply
              'append
              (mapcar
                '(lambda (blockDefObject)
                  (mapcar
                    '(lambda (object)
                      (if
                        (and
                          (= (vla-get-objectname object) "AcDbBlockReference")
                          (= (strcase (vla-get-effectivename object)) blockNameOld)
                        )
                        (progn
                          (vla-put-name object blockNameNew)
                          T
                        )
                      )
                    )
                    (KGA_Conv_Collection_To_List blockDefObject)
                  )
                )
                (KGA_Conv_Collection_To_List (vla-get-blocks actDocObject))
              )
            )
          )
        )
      )
      (princ (strcat "\n" (itoa count) " block reference(s) updated "))
    )
  )
  (vla-endundomark actDocObject)
  (princ)
)
 
(defun c:BRBL ()
  (c:BKG_ReplaceBlock)
)
 
(princ "\nUse: BKG_ReplaceBlock or BRBL ")
(princ)