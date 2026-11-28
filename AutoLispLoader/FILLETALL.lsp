;;; =========================================================================
;;; File:        FILLETALL.lsp
;;; Command:     filletall
;;; Description: Fillets multiple polylines with a user-defined radius that can be saved
;;;              and reused from a temp file.
;;; Author:      Azri
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

(defun c:filletall ( / radiusFile rad sset key f i cmdEcho lineStr cnt )
  (vl-load-com)

  ;; Save and suppress command echo
  (setq cmdEcho (getvar "CMDECHO"))
  (setvar "CMDECHO" 0)

  (setq radiusFile "C:\\temp\\fillet_radius.txt")

  ;; Ensure directory exists
  (if (not (vl-file-directory-p "C:\\temp"))
    (vl-mkdir "C:\\temp")
  )

  ;; Load saved radius
  (setq rad nil)
  (if (and (findfile radiusFile)
           (setq f (open radiusFile "r")))
    (progn
      (setq lineStr (read-line f))
      (close f)
      (if lineStr
        (setq rad (distof lineStr))
      )
    )
  )

  ;; If radius couldn't be loaded, prompt user
  (if (not rad)
    (progn
      (setq rad (getreal "\nEnter fillet radius: "))
      (if rad
        (progn
          (setq f (open radiusFile "w"))
          (if f
            (progn
              (write-line (rtos rad 2 6) f)
              (close f)
            )
          )
        )
      )
    )
  )

  ;; Exit gracefully if user cancelled radius input
  (if (not rad)
    (progn
      (setvar "CMDECHO" cmdEcho)
      (princ "\n*Cancelled*")
      (setq rad nil)   ;; signal to skip rest
    )
  )

  (if rad
    (progn
      ;; Check for pre-selection (Noun/Verb selection)
      (setq sset (ssget "_I"))

      ;; Prompt user for R or Enter
      (initget "R")
      (setq key (getkword "\nPress [R] to set radius or ENTER to continue: "))
      (if (= key "R")
        (progn
          (setq rad (getreal (strcat "\nEnter new fillet radius <" (rtos rad 2 2) ">: ")))
          (if rad
            (progn
              (setq f (open radiusFile "w"))
              (if f
                (progn
                  (write-line (rtos rad 2 6) f)
                  (close f)
                )
              )
            )
          )
        )
      )

      ;; If user cancelled the new radius prompt, exit gracefully
      (if (not rad)
        (progn
          (setvar "CMDECHO" cmdEcho)
          (princ "\n*Cancelled*")
        )
      )

      (if rad
        (progn
          ;; If no pre-selection, ask user to select objects
          (if (not sset)
            (progn
              (princ "\nSelect polylines to fillet: ")
              (setq sset (ssget '((0 . "LWPOLYLINE,POLYLINE"))))
            )
          )

          ;; Apply fillet to all selected polylines
          (if sset
            (progn
              ;; Set the AutoCAD system variable for fillet radius
              (setvar "FILLETRAD" rad)

              (setq i 0
                    cnt (sslength sset))
              (while (< i cnt)
                (command "_.fillet" "_poly" (ssname sset i))
                (setq i (1+ i))
              )
              (princ (strcat "\nSuccessfully processed "
                             (itoa cnt)
                             " polyline(s) with radius "
                             (rtos rad 2 2) "."))
            )
            (princ "\nNo valid polylines selected.")
          )
        )
      )
    )
  )

  ;; Restore command echo
  (setvar "CMDECHO" cmdEcho)
  (princ)
)
