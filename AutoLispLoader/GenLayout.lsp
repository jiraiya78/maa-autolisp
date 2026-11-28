;;; =========================================================================
;;; File:        GenLayout.lsp
;;; Command:     GenLayouts
;;; Description: Creates numbered DwgArr_ layouts from selected rectangles using a
;;;              (plotArrTemplate) layout, fitting a viewport to each rectangle.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

(defun c:GenLayouts ( / *error* adoc layouts tempLayout selectRectangles findNextNum 
                        rectEnt rectObj minPt maxPt ctrPt width height 
                        newLayoutName newLayout newVportObj actLayout loop selectedHandles rectHandle
                        vpSS vpEnt vpObj idx vpID sortLayoutTabs errVal)
  
  (vl-load-com)
  
  ;; Safe Error Handler: Intercepts ESC key (Function cancelled) at any time
  (defun *error* (msg)
    ;; 1. Unhighlight all highlighted polylines
    (if selectRectangles
      (foreach rect selectRectangles
        (vl-catch-all-apply 'redraw (list (vlax-vla-object->ename rect) 4))
      )
    )
    ;; 2. Make sure we exit MSPACE/PSPACE cleanly and switch back to the original layout
    (vl-catch-all-apply '(lambda () (command "_.pspace")))
    (if (and actLayout (not (vlax-erased-p actLayout)))
      (vl-catch-all-apply 'vla-put-ActiveLayout (list adoc actLayout))
    )
    ;; 3. Roll back any half-created layouts using the undo mark
    (vl-catch-all-apply 'vla-AbortUndoMark (list adoc))
    
    (if (not (member msg '("Function cancelled" "quit / exit abort" "quit / exit")))
      (princ (strcat "\nError: " msg))
      (princ "\nCommand cancelled by user (ESC). All changes rolled back.")
    )
    (princ)
  )

  (setq adoc (vla-get-ActiveDocument (vlax-get-acad-object)))
  
  ;; Start an Undo group so ESC rolls back all created layouts at once
  (vla-StartUndoMark adoc)
  (setq layouts (vla-get-Layouts adoc))
  
  ;; 1. Verify template layout exists
  (setq tempLayout nil)
  (vlax-for lay layouts
    (if (= (strcase (vla-get-Name lay)) (strcase "(plotArrTemplate)"))
      (setq tempLayout lay)
    )
  )
  
  (if (not tempLayout)
    (progn
      (alert "Template layout '(plotArrTemplate)' was not found in this drawing.\nPlease create it before running this command.")
      (exit)
    )
  )

  ;; Helper: Find next available suffix for DwgArr_X
  (defun findNextNum ( / maxNum curName suffix numStr)
    (setq maxNum 0)
    (vlax-for lay layouts
      (setq curName (vla-get-Name lay))
      (if (= (strcase (substr curName 1 7)) "DWGARR_")
        (progn
          (setq suffix (substr curName 8))
          (setq numStr (vl-string-trim " " suffix))
          (if (and numStr (distof numStr 2))
            (setq maxNum (max maxNum (atoi numStr)))
          )
        )
      )
    )
    (1+ maxNum)
  )

  ;; Helper: Sort all DwgArr_ layouts numerically and place them at the end of the tabs
  (defun sortLayoutTabs (layouts / layList otherLays dwgArrLays sortedLays idx)
    (vlax-for lay layouts
      (if (/= (strcase (vla-get-Name lay)) "MODEL")
        (setq layList (cons lay layList))
      )
    )
    (foreach lay layList
      (if (= (strcase (substr (vla-get-Name lay) 1 7)) "DWGARR_")
        (setq dwgArrLays (cons lay dwgArrLays))
        (setq otherLays (cons lay otherLays))
      )
    )
    (setq otherLays (vl-sort otherLays '(lambda (a b) (< (vla-get-TabOrder a) (vla-get-TabOrder b)))))
    (setq dwgArrLays (vl-sort dwgArrLays 
                      '(lambda (a b) 
                         (< (atoi (substr (vla-get-Name a) 8)) 
                            (atoi (substr (vla-get-Name b) 8))))))
    (setq sortedLays (append otherLays dwgArrLays))
    (setq idx 1)
    (foreach lay sortedLays
      (vla-put-TabOrder lay idx)
      (setq idx (1+ idx))
    )
  )

  ;; Store current layout
  (setq actLayout (vla-get-ActiveLayout adoc))

  ;; 2. Safe Selection Loop (Prevents duplicates & highlights choices)
  (princ "\nSelect rectangles in sequence. Press ENTER or ESC when finished.")
  (setq selectRectangles nil
        selectedHandles nil
        loop t)
  
  (while loop
    (setvar "ERRNO" 0)
    ;; Using vl-catch-all-apply so that ESC inside entsel triggers the main *error* handler cleanly
    (setq rectEnt (car (entsel "\nSelect next rectangle [or press ENTER/ESC to finish]: ")))
    (setq errVal (getvar "ERRNO"))
    (cond
      ;; Case A: User intentionally pressed ENTER to finish (ERRNO = 52)
      ((= errVal 52)
       (setq loop nil)
      )
      ;; Case B: User missed the click (clicked in empty space) (ERRNO = 7)
      ((= errVal 7)
       (princ "\nMissed click. Please click directly on a rectangle boundary, or press ENTER to finish.")
      )
      ;; Case C: Input was "Exit"
      ((= rectEnt "Exit")
       (setq loop nil)
      )
      ;; Case D: A valid object was selected
      (rectEnt
       (setq rectHandle (cdr (assoc 5 (entget rectEnt))))
       (cond
         ((member rectHandle selectedHandles)
          (princ "\nThis rectangle has already been selected. Choose a different one.")
         )
         (t
          (setq rectObj (vlax-ename->vla-object rectEnt))
          (if (and (member (vla-get-ObjectName rectObj) '("AcDbPolyline" "AcDb2dPolyline"))
                   (= (vla-get-Closed rectObj) :vlax-true))
            (progn
              (redraw rectEnt 3) ; Highlight object
              (setq selectRectangles (cons rectObj selectRectangles))
              (setq selectedHandles (cons rectHandle selectedHandles))
              (princ (strcat " (Added " (itoa (length selectRectangles)) " rectangle(s))"))
            )
            (princ "\nSelected object is not a closed polyline/rectangle. Try again.")
          )
         )
       )
      )
    )
  )

  ;; First clicked is first processed
  (setq selectRectangles (reverse selectRectangles))

  ;; 3. Generate layouts sequentially
  (if selectRectangles
    (progn
      (foreach rect selectRectangles
        ;; Read coordinates of selected rectangle
        (vla-GetBoundingBox rect 'minPt 'maxPt)
        (setq minPt (vlax-safearray->list minPt)
              maxPt (vlax-safearray->list maxPt)
              ctrPt (mapcar '(lambda (a b) (* (+ a b) 0.5)) minPt maxPt)
              width (- (car maxPt) (car minPt))
              height (- (cadr maxPt) (cadr minPt))
        )
        
        ;; Determine numbering
        (setq newLayoutName (strcat "DwgArr_" (itoa (findNextNum))))
        
        ;; Safe, native layout copy
        (vl-cmdf "_.layout" "_copy" "(plotArrTemplate)" newLayoutName)
        (setq newLayout (vla-Item layouts newLayoutName))
        
        ;; Set active layout to configure viewports
        (vla-put-ActiveLayout adoc newLayout)
        (setvar "TILEMODE" 0)
        
        ;; Find Viewport object and extract its correct ID (DXF 69)
        (setq newVportObj nil
              vpID nil)
        (setq vpSS (ssget "_X" (list '(0 . "VIEWPORT") (cons 410 newLayoutName))))
        (if vpSS
          (progn
            (setq idx 0)
            (while (and (< idx (sslength vpSS)) (not newVportObj))
              (setq vpEnt (ssname vpSS idx))
              (setq vpObj (vlax-ename->vla-object vpEnt))
              (setq tempID (cdr (assoc 69 (entget vpEnt))))
              (if (> tempID 1)
                (setq newVportObj vpObj
                      vpID tempID)
              )
              (setq idx (1+ idx))
            )
          )
        )
        
        (if (and newVportObj vpID)
          (progn
            ;; Unlock viewport to set new view properties
            (vla-put-ViewportOn newVportObj :vlax-true)
            (vla-put-DisplayLocked newVportObj :vlax-false)
            
            ;; Enter Layout space but initialize model space interaction
            (command "_.mspace")
            
            ;; Activate specific viewport by its DXF 69 dynamic ID
            (setvar "CVPORT" vpID)
            
            ;; Zoom exactly to model window bounding box
            (command "_.zoom" "_window" "_non" minPt "_non" maxPt)
            
            ;; Safely escape out to paper space (PSPACE)
            (command "_.pspace")
            
            ;; Lock viewport so layout views don't accidentally shift later
            (vla-put-DisplayLocked newVportObj :vlax-true)
          )
          (princ (strcat "\nWarning: No unlocked viewport found in copied layout: " newLayoutName))
        )
      )
      
      ;; Clear highlights once processing is complete
      (foreach rect selectRectangles
        (redraw (vlax-vla-object->ename rect) 4)
      )
      
      ;; Sort all layout tabs so DwgArr_1 is placed first and DwgArr_N is placed last
      (sortLayoutTabs layouts)
      
      ;; Cleanly return to the starting layout
      (vla-put-ActiveLayout adoc actLayout)
      (vla-EndUndoMark adoc)
      (princ "\nLayout generation complete and tabs sorted successfully!")
    )
    (progn
      (vla-EndUndoMark adoc)
      (princ "\nNo rectangles were selected. No layouts generated.")
    )
  )
  (princ)
)

(princ "\nType GenLayouts to run.")
(princ)
