;;; =========================================================================
;;; File:        QuickUCS.lsp
;;; Command:     qcs
;;; Description: Sets a new UCS from a line or polyline segment with PLAN preview
;;;              and optional 180° flip; ESC-safe error handling.
;;; Author:      Azri SSP / ChatGPT
;;; Version:     1.5
;;; Date:        28-11-2026
;;; =========================================================================
(defun c:qcs ( / *error* ent pick obj name pt1 pt2 xdir ydir param idx ptoncurve opt oldcmdecho)

  (vl-load-com)

  ;; Save system variables
  (setq oldcmdecho (getvar "CMDECHO"))
  (setvar "CMDECHO" 0)

  ;; Localized Error Handler (Catches ESC or unexpected cancels)
  (defun *error* (msg)
    (if (and msg (not (member msg '("Function cancelled" "quit / exit abort"))))
      (princ (strcat "\nError: " msg))
    )
    (setvar "CMDECHO" oldcmdecho)
    (princ "\nQCS cancelled.")
    (princ)
  )

  ;; Always reset to World UCS first
  (command "_.UCS" "_World")

  ;; Pick entity (nested selection allowed)
  (setq ent (nentsel "\nSelect line or polyline segment: "))

  (if ent
    (progn
      (setq pick (cadr ent))                    ;; pick point
      (setq obj  (vlax-ename->vla-object (car ent)))
      (setq name (vla-get-ObjectName obj))

      ;; Determine what was selected
      (cond
        ;; Case 1: Plain LINE
        ((= name "AcDbLine")
          (setq pt1 (vlax-get obj 'StartPoint))
          (setq pt2 (vlax-get obj 'EndPoint))
        )

        ;; Case 2: Polyline (lightweight or 2D polyline)
        ((member name '("AcDbPolyline" "AcDb2dPolyline"))
          ;; Project pick point onto the curve
          (setq ptoncurve (vlax-curve-getClosestPointTo obj pick))
          (setq param     (vlax-curve-getParamAtPoint obj ptoncurve))

          ;; Make sure we got a number
          (if (numberp param)
            (progn
              (setq idx (fix param))
              (setq pt1 (vlax-curve-getPointAtParam obj idx))
              (setq pt2 (vlax-curve-getPointAtParam obj (+ idx 1)))
            )
          )
        )

        ;; Not supported
        (t
          (setq pt1 nil)
          (setq pt2 nil)
        )
      )

      ;; If valid geometry found
      (if (and pt1 pt2)
        (progn
          ;; Force direction left-to-right (WCS X comparison) for default start
          (if (> (car pt1) (car pt2))
            (setq tmp pt1
                  pt1 pt2
                  pt2 tmp)
          )

          ;; Vector along X
          (setq xdir (mapcar '- pt2 pt1))
          (setq ydir (list
                       (- (* (cadr '(0 0 1)) (caddr xdir)) (* (caddr '(0 0 1)) (cadr xdir)))
                       (- (* (caddr '(0 0 1)) (car   xdir)) (* (car   '(0 0 1)) (caddr xdir)))
                       (- (* (car   '(0 0 1)) (cadr xdir)) (* (cadr '(0 0 1)) (car   xdir)))
                     ))

          ;; 1. Set initial UCS and PLAN view
          (command "_.UCS" "_3p" pt1 pt2 (mapcar '+ pt1 ydir))
          (command "_.PLAN" "")

          ;; 2. Ask user if orientation is correct
          (initget "Flip Keep")
          (setq opt (getkword "\nOrientation correct? [Flip 180�/Keep] <Keep>: "))

          ;; 3. If Flip selected, rotate current UCS 180 degrees around Z axis
          (if (= opt "Flip")
            (progn
              (command "_.UCS" "_Z" "180")
              (command "_.PLAN" "")
              (princ "\nUCS flipped 180�.")
            )
            (princ "\nUCS kept as-is.")
          )
        )
        (princ "\nNot a supported object or bad pick.")
      )
    )
  )

  ;; Restore system variables
  (setvar "CMDECHO" oldcmdecho)
  (princ)
)