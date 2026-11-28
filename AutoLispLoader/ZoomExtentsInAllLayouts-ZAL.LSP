;;; =========================================================================
;;; File:        ZoomExtentsInAllLayouts-ZAL.LSP
;;; Command:     ZAL
;;; Description: Zooms extents in every paper-space layout, then restores the
;;;              previously current layout tab.
;;; Author:      Alan J. Thompson
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

(defun c:ZAL (/)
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