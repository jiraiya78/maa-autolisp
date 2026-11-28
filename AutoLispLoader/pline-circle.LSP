;;; =========================================================================
;;; File:        pline-circle.LSP
;;; Command:     PLCircle
;;; Description: Draws a polyline then places circles at start, end, or both;
;;;              diameter and location options persist in a temp config file.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================
(vl-load-com)

(defun c:PLCircle ( / tempFile f dia opt inputDia inputOpt choice pt ent startPt endPt looping )
  
  ;; 1. Define temp config file path
  (setq tempFile (strcat (getenv "TEMP") "\\autocad_plcircle_cfg.txt"))

  ;; Default values if config doesn't exist yet
  (setq dia 10.0)
  (setq opt "Both")

  ;; Read settings from temp file if available
  (if (findfile tempFile)
    (progn
      (setq f (open tempFile "r"))
      (setq dia (read (read-line f)))
      (setq opt (read-line f))
      (close f)
      (if (not (numberp dia)) (setq dia 10.0))
      (if (not opt) (setq opt "Both"))
    )
  )

  (setq looping T)
  (while looping
    ;; 2. Prompt user to start drawing immediately or type 'O' for Options
    (initget "O")
    (setq pt (getpoint (strcat "\nSpecify start point or [Options] <Dia: " (rtos dia 2 2) ", Opt: " opt ">: ")))

    (cond
      ((= pt "O")
       ;; User chose Options
       (initget "Diameter Location")
       (setq choice (getkword "\nWhat do you want to change? [Diameter/Location] <Diameter>: "))
       
       (if (or (= choice "Diameter") (null choice))
         (progn
           (initget 6)
           (setq inputDia (getdist (strcat "\nEnter new circle diameter <" (rtos dia 2 2) ">: ")))
           (if inputDia (setq dia inputDia))
         )
       )
       
       (if (= choice "Location")
         (progn
           (initget "Start End Both")
           (setq inputOpt (getkword (strcat "\nChoose circle location [Start/End/Both] <" opt ">: ")))
           (if inputOpt (setq opt inputOpt))
         )
       )

       ;; Save updated settings to temp file
       (setq f (open tempFile "w"))
       (write-line (vl-prin1-to-string dia) f)
       (write-line opt f)
       (close f)
       ;; Loop continues back to the start prompt
      )
      
      ((listp pt)
       ;; User picked a start point, proceed to draw polyline
       (setq looping nil)
       (command "_.pline" pt)
       (while (> (getvar "CMDACTIVE") 0)
         (command pause)
       )

       ;; Retrieve the last created entity and draw circles
       (setq ent (entlast))
       (if (and ent (or (= (cdr (assoc 0 (entget ent))) "LWPOLYLINE")
                        (= (cdr (assoc 0 (entget ent))) "POLYLINE")))
         (progn
           (setq startPt (vlax-curve-getStartPoint ent))
           (setq endPt   (vlax-curve-getEndPoint ent))

           ;; Draw circles based on the chosen option (radius = diameter / 2.0)
           (cond
             ((= opt "Start")
              (command "_.circle" startPt (/ dia 2.0))
             )
             ((= opt "End")
              (command "_.circle" endPt (/ dia 2.0))
             )
             ((= opt "Both")
              (command "_.circle" startPt (/ dia 2.0))
              (command "_.circle" endPt (/ dia 2.0))
             )
           )
         )
         (princ "\nNo valid polyline was created.")
       )
      )
      
      (t
       ;; Exit loop if user cancels or presses Enter incorrectly
       (setq looping nil)
      )
    )
  )

  (princ)
)

(princ "\nLoaded successfully! Type PLCIRCLE to run.")
(princ)