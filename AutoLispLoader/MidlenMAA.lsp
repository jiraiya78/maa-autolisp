;;; =========================================================================
;;; File:        MidlenMAA.lsp
;;; Command:     midlen
;;; Description: Labels selected linear/curved objects with live length-field MText
;;;              at midpoint; supports decimals, suffix, and thousand separators.
;;; Author:      Mohd Azri
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

(defun c:midlen ( / *error* ent fmt idx ins ocs par sel spc txt typ uxa suffix dec txtHeight)

  ;; === Prompt user for settings ===
  (setq suffix (getstring t "\nEnter suffix (e.g. mm, m, ft) <none>: "))
  (if (= suffix "") (setq suffix ""))

  (initget 0)
  (setq dec (getint "\nEnter decimal precision <1>: "))
  ;(if (null dec) (setq dec 1))
	(if (or (< dec 0) (> dec 6)) (setq dec 1)) ; clamp to 0-6 if you want

  (initget 6)
  (setq txtHeight (getreal "\nEnter text height <current>: "))

  ;; === Build field formatting string ===
  (setq fmt (strcat "%lu2%pr" (itoa dec) "%th44"))


  (defun *error* ( msg )
    (LM:endundo (LM:acdoc))
    (if (not (wcmatch (strcase msg t) "*break,*cancel*,*exit*"))
      (princ (strcat "\nError: " msg))
    )
    (princ)
  )

  (if
    (setq sel
      (ssget
        (list
         '(0 . "ARC,CIRCLE,LINE,*POLYLINE")
         '(-4 . "<NOT")
             '(-4 . "<AND")
                 '(0 . "POLYLINE")
                 '(-4 . "&")
                 '(70 . 80)
             '(-4 . "AND>")
         '(-4 . "NOT>")
         (if (= 1 (getvar 'cvport))
           (cons 410 (getvar 'ctab))
           '(410 . "Model")
         )
        )
      )
    )
    (progn
      (setq spc
        (vlax-get-property (LM:acdoc)
          (if (= 1 (getvar 'cvport))
            'paperspace
            'modelspace
          )
        )
      )
      (setq ocs (trans '(0.0 0.0 1.0) 1 0 t)
            uxa (angle '(0.0 0.0) (trans (getvar 'ucsxdir) 0 ocs t))
      )
      (LM:startundo (LM:acdoc))
      (repeat (setq idx (sslength sel))
        (setq ent (ssname sel (setq idx (1- idx)))
              par (vlax-curve-getparamatdist ent (/ (vlax-curve-getdistatparam ent (vlax-curve-getendparam ent)) 2.0))
              ins (vlax-curve-getpointatparam ent par)
              typ (cdr (assoc 0 (entget ent)))
        )
        (setq txt
          (vlax-invoke spc 'addmtext ins 0.0
            (strcat
              "%<\\AcObjProp Object(%<\\_ObjId " (LM:objectid (vlax-ename->vla-object ent)) ">%)."
              (cond
                ((= "CIRCLE" typ) "Circumference")
                ((= "ARC"    typ) "ArcLength")
                ("Length")
              )
              " \\f \"" fmt "\">%" suffix
            )
          )
        )
        (vla-put-backgroundfill  txt :vlax-true)
        (vla-put-attachmentpoint txt acattachmentpointmiddlecenter)
        (vla-put-insertionpoint  txt (vlax-3D-point ins))
        (vla-put-rotation txt (LM:readable (- (angle '(0.0 0.0 0.0) (trans (vlax-curve-getfirstderiv ent par) 0 ocs t)) uxa)))
        (if txtHeight (vla-put-height txt txtHeight))
      )
      (LM:endundo (LM:acdoc))
    )
  )
  (princ)
)

;; Readable - Correct angle for readability
(defun LM:readable ( a )
  ((lambda ( a )
     (if (and (< (* pi 0.5) a) (<= a (* pi 1.5)))
       (LM:readable (+ a pi))
       a
     )
   )
   (rem (+ a pi pi) (+ pi pi))
  )
)

;; ObjectID retrieval
(defun LM:objectid ( obj )
  (eval
    (list 'defun 'LM:objectid '( obj )
      (if (wcmatch (getenv "PROCESSOR_ARCHITECTURE") "*64*")
        (if (vlax-method-applicable-p (vla-get-utility (LM:acdoc)) 'getobjectidstring)
          (list 'vla-getobjectidstring (vla-get-utility (LM:acdoc)) 'obj ':vlax-false)
          '(LM:ename->objectid (vlax-vla-object->ename obj))
        )
        '(itoa (vla-get-objectid obj))
      )
    )
  )
  (LM:objectid obj)
)

(defun LM:ename->objectid ( ent )
  (LM:hex->decstr
    (setq ent (vl-string-right-trim ">" (vl-prin1-to-string ent))
          ent (substr ent (+ (vl-string-position 58 ent) 3))
    )
  )
)

(defun LM:hex->decstr ( hex / foo bar )
  (defun foo ( lst rtn )
    (if lst
      (foo (cdr lst) (bar (- (car lst) (if (< 57 (car lst)) 55 48)) rtn))
      (apply 'strcat (mapcar 'itoa (reverse rtn)))
    )
  )
  (defun bar ( int lst )
    (if lst
      (if (or (< 0 (setq int (+ (* 16 (car lst)) int))) (cdr lst))
        (cons (rem int 10) (bar (/ int 10) (cdr lst)))
      )
      (bar int '(0))
    )
  )
  (foo (vl-string->list (strcase hex)) nil)
)

(defun LM:startundo ( doc )
  (LM:endundo doc)
  (vla-startundomark doc)
)

(defun LM:endundo ( doc )
  (while (= 8 (logand 8 (getvar 'undoctl)))
    (vla-endundomark doc)
  )
)

(defun LM:acdoc nil
  (eval (list 'defun 'LM:acdoc 'nil (vla-get-activedocument (vlax-get-acad-object))))
  (LM:acdoc)
)

(vl-load-com)
(princ
  (strcat
    "\n:: MidLen.lsp | User-customizable field formatting | � Lee Mac + modified ::"
    "\n:: Type \"MIDLEN\" to run ::"
  )
)
(princ)
