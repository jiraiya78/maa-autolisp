;;; =========================================================================
;;; File:        PurgeSaveQuit-QS SQ.LSP
;;; Command:     qs, sq
;;; Description: Purges excess blocks, zooms extents on all layouts, then saves
;;;              (QS) or saves and closes the drawing (SQ).
;;; Author:      M.Azri azri.kun@gmail.com
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================
(defun c:qs( / ss)
  (timer)
  (command "-purge" "b" "*" "n")  
  (ZoomExtentAll)
  (command "_tilemode" "0")
  (command ".qsave")  
    (alert (strcat "All excess blocks have been purged.\nAll layout have been put to Zoom>Extent.\n\nDrawing is saved.\n\nElapsed time: "
					(itoa (timer))"ms")
	)
  
 ) ; end of QS 

(defun c:sq( / ss)
  (timer)
  (command "-purge" "b" "*" "n")  
  (ZoomExtentAll)
  (command "_tilemode" "0")
  (command ".qsave")
  
  (alert (strcat "All excess blocks have been purged.\nAll layout have been put to Zoom>Extent.\n\nDrawing is saved.\n\nElapsed time: "
					(itoa (timer))"ms" "\n\nClosing drawing now..")
	)
   (command ".close")
   
) ; End of SQ
  



(defun ZoomExtentAll (/)
  ;; Zoom extents in All Layouts (excluding Model)
  ;; Alan J. Thompson, 12.23.10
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