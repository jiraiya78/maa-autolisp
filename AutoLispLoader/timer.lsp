;;; =========================================================================
;;; File:        timer.lsp
;;; Command:     CounterLoop
;;; Description: Provides millisecond timer helpers and a CounterLoop demo that
;;;              reports elapsed time after 10000 iterations.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================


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

(defun c:CounterLoop ( / loop cnt cur)
  ; Store the current time
  (timer)

  ; Loop 10000 times and output a message every 100 loops
  (setq loop 0 cnt 0)
  (repeat 10000
    (setq cur (fix (/ loop 100.0)))
    (if (= cnt cur)
      (progn
        (prompt (strcat "\nLoop: " (itoa loop)))
        (setq cnt (1+ cnt)) 
      )
    )
    (setq loop (1+ loop))
  )

  (prompt (strcat "\nLoop: " (itoa loop)))

  ; Output the number of elapsed milliseconds
  (prompt (strcat "\nElapsed time (ms): " (itoa (timer))))
 (princ)
)


;| Takes two values in milliseconds and returns the
;   difference as an integer/long or double/float

;   bMilliseconds = T   - Return value in milliseconds
;   bMilliseconds = nil - Return value in seconds

;   Usage: (TimeDiff T1 T2 T) - Milliseconds example
;   Usage: (TimeDiff T1 T2 nil) - Seconds example

;   Example(s)
;   (setq T1 24092498)
;   (setq T2 24188267)
;   (TimeDiff T1 T2 T)
;   95769

;   (TimeDiff T1 T2 nil)
;   95.769

(defun TimeDiff (nStart nEnd bReturnMilliseconds / nDiff)
 
  ;; Get the time difference
  (if (> nStart nEnd)
    (setq nDiff (- nStart nEnd))
    (setq nDiff (- nEnd nStart))
  )

  ;; Return the time difference in milliseconds or seconds
  (if (= bReturnMilliseconds nil)
    (/ nDiff 1000.0)
    nDiff
  )
)

;| Formats milliseconds or seconds into the
;   HH:MM:SS:mmm (00:00:00:000) format

;   bMilliseconds = T   - Time is expressed in milliseconds
;   bMilliseconds = nil - Time is expressed in seconds

;   Usage: (FormatTime 122.021 nil) - Seconds example
;   Usage: (FormatTime 95769 T)     - Milliseconds example

;   Example(s)
;   (setq T1 24092498)
;   (setq T2 24188267)
;   (FormatTime (TimeDiff T1 T2 T) T)
;   "00:01:35:769"

;   (FormatTime 122.021 nil)
;   "00:02:02:021"
;
(defun FormatTime (dTime bMilliseconds / dDiff sHrs nHrs sMins
                                         nMins sSecs sMSecs nSecs)
  (if bMilliseconds
    (setq dDiff (/ dTime 1000.0))
    (setq dDiff dTime)
  )

  ; Set the default values
  (setq sHrs   "00"
        sMins  "00"
        sSecs  "00"
        sMSecs "000")
   
  ; Get the number of seconds
  (setq nSecs (fix dDiff))

  ; Get the number of milliseconds left
  (setq sMSecs (rtos (* (- dDiff nSecs) 1000.0) 2 0))

  ; Get the number of minutes
  (setq nMins (/ nSecs 60)
        sMins (itoa nMins))

  ; Get the number of hours and minutes, if minutes are greater than 60
  (if (> nMins 60)
    (setq nHrs (fix (/ nMins 60))
          sHrs (itoa nHrs)
          nMins (- nMins (* nHrs 60))
          sMins (itoa nMins))
  )

  ; Get the number of seconds
  (setq sSecs (itoa (- nSecs (* (/ nSecs 60) 60))))

  ; Format Hours to "00"
  (if (= (strlen sHrs) 1)
    (setq sHrs (strcat "0" sHrs))
  )

  ; Format Minutes to "00"
  (if (= (strlen sMins) 1)
    (setq sMins (strcat "0" sMins))
  )

  ; Format Seconds to "00"
  (if (= (strlen sSecs) 1)
    (setq sSecs (strcat "0" sSecs))
  )

  ; Format Milliseconds to "000"
  (while (< (strlen sMSecs) 3)
    (setq sMSecs (strcat "0" sMSecs))
  )

  ; Return the output in the 00:00:00:000 format
  (strcat sHrs ":" sMins ":" sSecs ":" sMSecs) 
)