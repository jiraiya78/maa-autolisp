;;; =========================================================================
;;; File:        BasicDraftingLISP.LSP
;;; Command:     BF, BB, CS, QQ, CTAL, FLAT, GOTO, LV, QS, SQ, ZAL, SELHAT, SELDIM, BINDA, H, CPS, SS, RED, REC, ZW, BC, BX, BE
;;; Description: Collection of drafting utilities: draw order, tilemode toggle,
;;;              layout tools, flatten, purge/save, xref bind, and selection helpers.
;;; Author:      M.Azri Afifi
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

;Bring-to-front "One method"
(defun c:ee()
(command ".selectsimilar")
(command ".erase")
(princ))


;; ===================================================
;;
;; Usage : bring to front, bring to back
;;
;; Command: BF, BB
;;
;; ===================================================

;Bring-to-front "One method"
(defun c:bf( / ss)
(princ "\nSelect object to bring to front: ")
(setq ss (ssget))
(command "._draworder" ss "" "f")
(princ))


;Bring-to-Back "One method"
(defun c:bB( / ss)
(princ "\nSelect object to bring to BACK: ")
(setq ss (ssget))
(command "._draworder" ss "" "B")
(princ))


;; ===================================================
;;
;; Usage : Change between model and layout view.
;;
;; M. Azri Afifi MS 2022-12-28 	azri.kun@gmail.com
;;
;; Command: CS
;;
;; credits to hints by Land1Surveyor at Autodesk Forum
;; https://forums.autodesk.com/t5/visual-lisp-autolisp-and-general/determine-whether-you-are-in-model-or-paper-space/m-p/10525732/highlight/true#M418431
;; ===================================================

(defun c:CS ()
  (cond (
	(and (=
	     (getvar "TILEMODE") 0)
             (= (getvar "CVPORT") 1))
           	 ;; If layout tab and paper space
           	(command "_tilemode" "1")
	 	(prompt "--> Changed to Model View <--")
	 (princ)
       	)
      	(T ;; model space so do this
		(command "_tilemode" "0")
	 	(prompt "--> Changed to Layout View <--")
	 (princ)
       	)
	) ; end cond
)

;; ===================================================
;;
;; Close without save
;; command : QQ
;;
;; ===================================================

(defun c:QQ ()
 (command "_.close" "_Y")
  (princ)
)

;; ===================================================
;;
;; Copy object(s) To All Layouts (excluding current and Model)
;; Alan J. Thompson, 11.23.11 / 2012.09.05
;;
;; ===================================================

(defun c:CTAL (/ *error* _ss2lst llst olst)


  (vl-load-com)

  (defun *error* (msg)
    (and *AcadDoc* (vla-endundomark *AcadDoc*))
    (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*QUIT*,")))
      (princ (strcat "\nError: " msg))
    )
  )

  (defun _ss2lst (ss / i l)
    (if ss
      (repeat (setq i (sslength ss))
        (setq l (cons (vlax-ename->vla-object (ssname ss (setq i (1- i)))) l))
      )
    )
  )

  (vla-startundomark
    (cond (*AcadDoc*)
          ((setq *AcadDoc* (vla-get-activedocument (vlax-get-acad-object))))
    )
  )

  (if (eq (getvar 'CVPORT) 1)
    (progn (princ "\nSelect object(s) to copy to all other layouts: ")
           (if (setq llst (list "Model" (getvar 'CTAB))
                     olst (_ss2lst (ssget "_:L" (list (cons 410 (getvar 'CTAB)))))
               )
             (vlax-for layout (vla-get-layouts *AcadDoc*)
               (if (not (member (vla-get-name layout) llst))
                 (vlax-invoke *AcadDoc* 'CopyObjects olst (vla-get-block layout))
               )
             )
           )
    )
    (alert "\n ** Command cannot be executed in ModelSpace! **")
  )

  (*error* nil)
  (princ)
)
;; ===================================================
;;
;;  Flat.lsp [command name: FLAT] 
;;  To change all entities to 0 elavation
;;  unknown source from forum
;;
;; ===================================================

(defun c:flat ( / doc org )
   (setq doc (vla-get-activedocument (vlax-get-acad-object))
         org (vlax-3D-point 0 0 0)
   )
   (vlax-for blk (vla-get-blocks doc)
       (if (= :vlax-false (vla-get-isxref blk))
           (vlax-for obj blk
               (if (vlax-write-enabled-p obj)
                   (foreach elv '(1e99 -1e99) (vla-move obj org (vlax-3D-point 0 0 elv)))
               )
           )
       )
   )
   (vla-regen doc acallviewports)
   (prompt "\n--> Flattening Process Completed <--")
   (princ)
)
(vl-load-com) 

;; ===================================================
;;  Goto layout number
;;; By Alan H
;;; https://www.cadtutor.net/forum/topic/50360-move-layout-rename-layouts-goto-layout/
;;
;; ===================================================



(defun C:goto (/ x alllayouts laynum num)

  (setq num (getint "\nEnter tab number"))
  (setq	alllayouts
	 (vla-get-Layouts
	   (vla-get-activedocument (vlax-get-acad-object))
	 )
  )
  (SETQ LAYNUM 0)
  (vlax-for x alllayouts
    (Setq laynum (+ 1 laynum))
  )					;total number of layouts

  (if (> num laynum)
    (setq num (- laynum 1))
  )
  (vlax-for lay	alllayouts
    (if	(= num (vla-get-taborder lay))
      (setvar "ctab" (vla-get-name lay))
    )					; if
  )					; for
)					; defun

;; ===================================================
;;
;;; Function: Lock/Unlock Viewports
;;; Command Line: LV
;;; Description: By locking the Display you ensure your
;;;              model view will not accidentally shift
;;;              if you activate the viewport
;;;
;;; Developed by Theodorus Winata
;;; April 2006
;;;
;;
;; ===================================================


(defun get-objects ()
  (setq DPL (vlax-ename->vla-object (ssname SSG CNT))
	CNT (1+ CNT)
  );;setq
);;get-objects

;;;********** Error Handler **********
(defun ERR (msg)
  (princ)
);;ERR

;;;********** Main Program **********
(defun C:LV (/ CME CNT DPL *ERROR* OP SSG)
  (vl-load-com)
  (setq *ERROR* ERR
        CME (getvar "CMDECHO")
  );;setq
  (setvar "CMDECHO" 0)
  (if (= (getvar "TILEMODE") 1) (setvar "TILEMODE" 0))
  (command "pspace")
  (setq SSG (ssget "X" (list (cons 0 "VIEWPORT")))
	CNT 0
  );;setq
  (initget "Yes No")
  (setq OP (getkword "Display locked [Yes/No] <Y>: "))
  (cond
    ((or (= OP nil) (= OP "Yes"))
      (repeat (sslength SSG)
        (get-objects)	
	(vla-put-DisplayLocked DPL :vlax-true)
      );;repeat
      (prompt "\n\tAll Viewports Locked...!")
    );;"Yes"
    ((= OP "No")
      (repeat (sslength SSG)
	(get-objects)
	(vla-put-DisplayLocked DPL :vlax-false)
      );;repeat
      (prompt "\n\tAll Viewports Unlocked...!")
    );;"No"
  );;cond
  (setvar "CMDECHO" CME)
  (princ)
  (princ
  (strcat
    "  LV.LSP v1.0 (Copyright 2006 by "
    "\"Theo Winata and You\") loaded...!"
  )
)
(princ)
);;C:LV


;; =======================================================
;;  
;; Purge excess block, zoom extent all layout, save
;; M.Azri 2022-12-21 	azri.kun@gmail.com
;; 
;; Credit to others for ZoomExtentAll and timer routine
;;
;; Usage: QS - purge, zoom extents, save
;; Usage: SQ - purge, zoom extents, save, close
;;
;; =======================================================

(defun c:qs( / ss)
  (timer)
  (command "-purge" "b" "*" "n")  
  (c:zal)
  (command "_tilemode" "0")
  (command ".qsave")  
    (alert (strcat "All excess blocks have been purged.\nAll layout have been put to Zoom>Extent.\n\nDrawing is saved.\n\nElapsed time: "
					(itoa (timer))"ms")
	)
  
 ) ; end of QS 

(defun c:sq( / ss)
  (timer)
  (command "-purge" "b" "*" "n")  
  (c:zal)
  (command "_tilemode" "0")
  (command ".qsave")
  
  (alert (strcat "All excess blocks have been purged.\nAll layout have been put to Zoom>Extent.\n\nDrawing is saved.\n\nElapsed time: "
					(itoa (timer))"ms" "\n\nClosing drawing now..")
	)
   (command ".close")
   
) ; End of SQ
  

;; =======================================================
;;  
;; Zoom extents in All Layouts (excluding Model)
;; command: ZAL
;; Alan J. Thompson, 12.23.10
;;
;; =======================================================

(defun c:zal (/)

  (vl-load-com)
  (or *Acad* (setq *Acad* (vlax-get-acad-object)))
  (or *AcadDoc* (setq *AcadDoc* (vla-get-activedocument *Acad*)))
  ((lambda (ctab)
     (foreach layout (layoutlist)
       (setvar 'ctab layout)
       (vla-put-mspace *AcadDoc* :vlax-false)
       (vla-zoomextents *Acad*)
     )
     (setvar 'ctab ctab)
   )
    (getvar 'ctab)
  )
  (princ)
)

;; =======================================================
;;  
;; select hatches and dimension
;;
;; =======================================================

(defun c:selhat (/ sset)
(ssget "X" (list (cons 0 "HATCH")))
(setq sset (ssget "P"))
(sssetfirst sset sset)
(princ)
)

(defun c:seldim (/ sset)
(ssget "X" (list (cons 0 "DIMENSION")))
(setq sset (ssget "P"))
(sssetfirst sset sset)
(princ)
)


; Global variable for the timer
(setq *g-timer-start-time* nil)

; Stores the current time when called, and then returns
; the time difference when called the next time. Time
; difference is returned in milliseconds.
; Usage: (timer)
(defun timer ( / rTimeDiff)
  ; Check to see if the function was previously called
  (if (= *g-timer-start-time* nil)
    (progn
      ; Stores the current milliseconds
      (setq *g-timer-start-time* (getvar "MILLISECS"))
      (princ)
    )
    (progn
      ; Calculates and returns the time difference
      (setq rTimeDiff (- (getvar "MILLISECS") *g-timer-start-time*)
            *g-timer-start-time* nil)
      rTimeDiff
    )
  )
)

;; =======================================================
;;  
;; BIND ALL XREF
;;
;; =======================================================

(defun C:binda ()
(foreach x
  (mapcar 'cadr (ssnamex (ssget "_X" '((0 . "INSERT") (410 . "MODEL")))))
  (setq blk (cdr (assoc 2 (entget x))))
  (if (assoc 1 (tblsearch "block" blk)) (command "_.xref" "_bind" blk))
)
	)
	
	
;;; By Alan H
;;; https://www.cadtutor.net/forum/topic/50360-move-layout-rename-layouts-goto-layout/


(defun C:H (/ x alllayouts laynum num)

  (setq num (getint "\nEnter tab number"))
  (setq	alllayouts
	 (vla-get-Layouts
	   (vla-get-activedocument (vlax-get-acad-object))
	 )
  )
  (SETQ LAYNUM 0)
  (vlax-for x alllayouts
    (Setq laynum (+ 1 laynum))
  )					;total number of layouts

  (if (> num laynum)
    (setq num (- laynum 1))
  )
  (vlax-for lay	alllayouts
    (if	(= num (vla-get-taborder lay))
      (setvar "ctab" (vla-get-name lay))
    )					; if
  )					; for
)					; defun


;; Copy current layout page setup to all layout tabs
(vl-load-com)
(defun c:CPS (/ Adoc Layts clyt)
  (setq	aDoc  (vla-get-activedocument (vlax-get-acad-object))
	Layts (vla-get-layouts aDoc)
	clyt  (vla-get-activelayout aDoc)
  )
  (foreach
	    itm
	       (vl-remove (vla-get-name clyt) (layoutlist))
    (vla-copyfrom (vla-item Layts itm) clyt)
  )
  (prompt "\n--> Page setup assignment to all layout completed <--")
  (princ)
)


;; ===================================================
;;
;; Usage : Quick select previous selection. Only object selection with command will be counted as previous selection.
;;
;; M. Azri Afifi MS 2024-10-28 	azri.kun@gmail.com
;;
;; Command: SS
;;
;; ===================================================

(defun c:ss ()

    (command "._pselect" "p")
	(prompt "\n--> Previous Selection Actived <--")
	; (princ)
)

;; ===================================================
;;
;; Usage : Quick Ref Edit in place and Quick Close
;;
;; M. Azri Afifi MS 2024-11-19 	azri.kun@gmail.com
;;
;; Command: RED - edit 
;;			REC - save and close
;;
;; =======================================================

(defun c:red()
	(command "refedit" "" "")
	)

(defun c:rec()
	(command "refclose" "")
	)
	
	
;;; ===========================================================================
;;; COMMAND: ZW (Zoom Window Object)
;;; DESCRIPTION: Zooms the display to the extents of a selected object.
;;;              Eliminates the need to pick two diagonal points.
;;;
;;; AUTHOR: Gemini AI / Azri
;;; DATE:   January 2026
;;; ===========================================================================
;;; INSTRUCTIONS:
;;; 1. Load the routine via APPLOAD.
;;; 2. Type ZW at the command line.
;;; 3. Select a rectangle, polyline, or any object to zoom to its bounds.
;;; ===========================================================================	
	
(defun c:ZW (/ *error* oldcmd ent pts ucs_pts x_coords y_coords ucs_p1 ucs_p2)
  (vl-load-com) ; Load Visual LISP extensions
  
  ;; Error handler to safely restore settings
  (defun *error* (msg)
    (if oldcmd (setvar "CMDECHO" oldcmd))
    (if (not (member msg '("Function cancelled" "quit / exit abort")))
      (princ (strcat "\nError: " msg))
    )
    (vla-endundomark (vla-get-activedocument (vlax-get-acad-object)))
    (princ)
  )

  ;; Start Undo block and silence command echoing
  (vla-startundomark (vla-get-activedocument (vlax-get-acad-object)))
  (setq oldcmd (getvar "CMDECHO"))
  (setvar "CMDECHO" 0)
  
  (princ "\nSelect the rectangle/polyline to zoom into: ")
  (setq ent (entsel)) ; Ask user to pick one object
  
  (if (and ent (= (cdr (assoc 0 (entget (car ent)))) "LWPOLYLINE"))
    (progn
      (setq ent (car ent))
      
      ;; 1. Extract the actual physical vertices of the polyline
      (setq pts (mapcar 'cdr (vl-remove-if-not '(lambda (x) (= (car x) 10)) (entget ent))))
      
      ;; 2. Double-translate the points to map perfectly to the active screen view
      ;; Convert from Entity OCS to World (0), then from World to Current UCS (1)
      (setq ucs_pts 
        (mapcar 
          '(lambda (p) 
             (trans (trans (list (car p) (cadr p) 0.0) ent 0) 0 1)
          ) 
          pts
        )
      )
      
      ;; 3. Find the exact high and low boundaries within the current screen angle
      (setq x_coords (mapcar 'car ucs_pts)
            y_coords (mapcar 'cadr ucs_pts)
      )
      (setq ucs_p1 (list (apply 'min x_coords) (apply 'min y_coords) 0.0)
            ucs_p2 (list (apply 'max x_coords) (apply 'max y_coords) 0.0)
      )
      
      ;; 4. Execute a perfectly framed zoom window
      (command "_.ZOOM" "_window" ucs_p1 ucs_p2)
      (princ "\nZoomed tightly to object bounds.")
    )
    (princ "\nNothing selected or object is not a lightweight polyline.")
  )

  ;; Restore settings
  (setvar "CMDECHO" oldcmd)
  (vla-endundomark (vla-get-activedocument (vlax-get-acad-object)))
  (princ)
)

;;; ============================================================
;;; blockeditor.lsp
;;; BC = Save and close the Block Editor
;;; BX = Discard changes and close the Block Editor
;;; Both auto-detect if you're inside the Block Editor.
;;; ============================================================

;; ─────────────────────────────────────────
;; BC — Save & Close
;; ─────────────────────────────────────────
(defun c:BC (/ *error* oldecho)

  (setq oldecho (getvar "CMDECHO"))

  (defun *error* (msg)
    (setvar "CMDECHO" oldecho)
    (if (not (member msg '("Function cancelled" "quit / exit abort")))
      (princ (strcat "\n[BC] Error: " msg))
    )
    (princ "\n[BC] Aborted. No changes were saved.")
    (princ)
  )

  (if (= (getvar "BLOCKEDITOR") 1)
    (progn
      (setvar "CMDECHO" 0)
      (princ "\nSaving and closing Block Editor...")
      (command "_.BSAVE")
      (command "_.BCLOSE")
      (princ "\n[BC] Done! Block saved and closed.")
    )
    (princ "\n[BC] Error: You are not in the Block Editor. Open a block first.")
  )

  (setvar "CMDECHO" oldecho)
  (princ)
)


;; ─────────────────────────────────────────
;; BX — Discard & Close
;; ─────────────────────────────────────────
(defun c:BX (/ *error* oldecho ans)

  (setq oldecho (getvar "CMDECHO"))

  (defun *error* (msg)
    (setvar "CMDECHO" oldecho)
    (if (not (member msg '("Function cancelled" "quit / exit abort")))
      (princ (strcat "\n[BX] Error: " msg))
    )
    (princ "\n[BX] Aborted. You are still in the Block Editor.")
    (princ)
  )

  (if (= (getvar "BLOCKEDITOR") 1)
    (progn
      (setvar "CMDECHO" 0)

      ;; initget 6 = bit 2 (no empty) + bit 4 (no other)
      ;; Forces Yes or No only. Escape triggers *error*, Enter re-prompts.
      (initget 6 "Yes No")
      (setq ans (getkword "\nDiscard changes and exit Block Editor? [Yes/No] <No>: "))

      (if (= ans "Yes")
        (progn
          (princ "\nClosing and discarding changes...")
          (command "_.BCLOSE" "_Discard")
          (princ "\n[BX] Done! Block Editor closed. Changes were discarded.")
        )
        (princ "\n[BX] Cancelled. You are still in the Block Editor.")
      )
    )
    (princ "\n[BX] Error: You are not in the Block Editor. Open a block first.")
  )

  (setvar "CMDECHO" oldecho)
  (princ)
)


;; ─────────────────────────────────────────
;; BE — Enter Block Editor
;; ─────────────────────────────────────────
;; Supports pre-selection or post-selection.
;; Highlights invalid picks (non-blocks or multiple entities).
;; Detects if already inside the Block Editor.
;; ─────────────────────────────────────────
;; ─────────────────────────────────────────
;; BE — Enter Block Editor
;; ─────────────────────────────────────────
(defun c:BE (/ *error* oldecho ss ent etype bname inBE)
  (setq oldecho (getvar "CMDECHO"))
  
  ;; --- Error Handler ---
  (defun *error* (msg)
    (setvar "CMDECHO" oldecho)
    (if (not (member msg '("Function cancelled" "quit / exit abort")))
      (princ (strcat "\n[BE] Error: " msg))
    )
    (princ "\n[BE] Aborted.")
    (princ)
  )

  (setvar "CMDECHO" 0)

  ;; Check if currently in Block Editor
  (setq inBE (= (getvar "BLOCKEDITOR") 1))

  ;; --- 1. Get Selection (Pre or Post) ---
  (setq ss (ssget "_I")) ; Check pre-selection
  (if (not ss)
    (setq ss (ssget '((0 . "INSERT")))) ; Filtered post-selection
  )

  ;; --- 2. Process Selection ---
  (if ss
    (if (= (sslength ss) 1)
      (progn
        (setq ent (ssname ss 0))
        ;; Get the block name
        (setq bname (cdr (assoc 2 (entget ent))))

        ;; If already in Block Editor, save and close current block first
        (if inBE
          (progn
            (command "_.BSAVE")
            (command "_.BCLOSE")
          )
        )

        ;; Open the selected block
        (command "_.BEDIT" bname)
      )
      (princ "\n[BE] Please select only ONE block.")
    )
    (princ "\n[BE] No block insert selected.")
  )

  (setvar "CMDECHO" oldecho)
  (princ)
)
;; ─────────────────────────────────────────
;; PURGEALL
;; ─────────────────────────────────────────
;; Quick purge without any prompts.
;; ─────────────────────────────────────────


(defun c:PurgeAll ()
  (setvar "CMDECHO" 0)
  (princ "\nPurging drawing... please wait.")
  
  ;; Regapps must be purged first and separately
  (command "-PURGE" "R" "*" "N")
  
  ;; Loop standard purge to clear out nested items
  (repeat 4
    (command "-PURGE" "A" "*" "N")
  )
  
  ;; Clean up zero-length geometry and empty text (AutoCAD 2010+)
  (command "-PURGE" "O" "")
  
  (setvar "CMDECHO" 1)
  (princ "\nPurge complete!")
  (princ)
)