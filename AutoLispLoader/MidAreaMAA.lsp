;;; =========================================================================
;;; File:        MidAreaMAA.lsp
;;; Command:     midarea
;;; Description: Labels closed polylines with live area-field MText at the centroid
;;;              showing drawing units, m², and ft².
;;; Author:      Mohd Azri + Copilot modification
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================
(defun c:midarea ( / *error* ent idx ins ocs par sel spc txt typ uxa dec txtHeight
                  areaField areaFieldM2 areaFieldFt2
                  unitName unitSuffix toM2 toFt2
                )

  ;; --- Unit detection table (INSUNITS) ---
  (defun GetUnitInfo ( code / )
    (cond
      ((= code 1)  (list "Inches" "in�" 0.00064516 0.001076391)) ; inch to m� and ft�
      ((= code 2)  (list "Feet"   "ft�" 0.09290304 1.0))         ; foot to m� and ft�
      ((= code 4)  (list "Millimeters" "mm�" 0.000001 0.00001076391))
      ((= code 5)  (list "Centimeters" "cm�" 0.0001   0.001076391))
      ((= code 6)  (list "Meters"      "m�"   1.0      10.76391))
      (T           (list "Units"       "u�"   1.0      10.76391)) ; fallback
    )
  )

  (setq insunits (getvar "INSUNITS"))
  (setq unitInfo (GetUnitInfo insunits))
  (setq unitName (nth 0 unitInfo))
  (setq unitSuffix (nth 1 unitInfo))
  (setq toM2 (nth 2 unitInfo))
  (setq toFt2 (nth 3 unitInfo))

  ;; --- Prompt for decimal ---
  (initget 0)
  (setq dec (getint "\nEnter decimal precision <2>: "))
  (if (or (null dec) (< dec 0) (> dec 6)) (setq dec 2))

  (initget 6)
  (setq txtHeight (getreal "\nEnter text height <current>: "))

  (defun *error* ( msg )
    (LM:endundo (LM:acdoc))
    (if (not (wcmatch (strcase msg t) "*break,*cancel*,*exit*"))
      (princ (strcat "\nError: " msg))
    )
    (princ)
  )

  ;; Selection filter: Only closed LWPOLYLINE or closed POLYLINE (group 70 bit 1 set)
  (if
    (setq sel
      (ssget
        (list
         '(-4 . "<OR")
           '(0 . "LWPOLYLINE")
           (cons 0 "POLYLINE")
         '(-4 . "OR>")
         (cons 70 1) ; Only closed polylines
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
      (LM:startundo (LM:acdoc))
      (repeat (setq idx (sslength sel))
        (setq ent (ssname sel (setq idx (1- idx)))
              typ (cdr (assoc 0 (entget ent)))
        )
        (setq ins (LM:poly-centroid ent))
        (if ins
          (progn
            ;; --- FIELD expressions for area ---
            (setq objId (LM:objectid (vlax-ename->vla-object ent)))
            (setq fmt (strcat "%lu2%pr" (itoa dec) "%th44")) ; formatting for all

            ;; 1. Drawing units
(setq areaField
  (strcat
    "%<\\AcObjProp Object(%<\\_ObjId " objId ">%).Area"
    " \\f \"" fmt "\">%" unitSuffix
  )
)
(setq areaFieldM2
  (strcat
    "%<\\AcExpr ("
    "%<\\AcObjProp Object(%<\\_ObjId " objId ">%).Area>% * " (rtos toM2 2 10)
    ") \\f \"" fmt "%ps[,m2]\">%"
  )
)
(setq areaFieldFt2
  (strcat
    "%<\\AcExpr ("
    "%<\\AcObjProp Object(%<\\_ObjId " objId ">%).Area>% * " (rtos toFt2 2 10)
    ") \\f \"" fmt "%ps[,ft2]\">%"
  )
)

            ;; --- Compose MText with 3 lines ---
            (setq txt
              (vlax-invoke spc 'addmtext ins 0.0
                (strcat
                  areaField
                  "\\P"
                  areaFieldM2
                  "\\P"
                  areaFieldFt2
                )
              )
            )
            (vla-put-backgroundfill  txt :vlax-true)
            (vla-put-attachmentpoint txt acattachmentpointmiddlecenter)
            (vla-put-insertionpoint  txt (vlax-3D-point ins))
            (vla-put-rotation txt 0.0)
            (if txtHeight (vla-put-height txt txtHeight))
          )
        )
      )
      (LM:endundo (LM:acdoc))
    )
  )
  (princ)
)

;; Centroid of closed polyline
(defun LM:poly-centroid ( ent / obj coords n area x y i j xi yi xj yj a )
  (setq obj (vlax-ename->vla-object ent))
  (if (= (vla-get-closed obj) :vlax-true)
    (progn
      (setq coords (vlax-get obj 'coordinates)
            n (/ (length coords) 2)
            area 0.0
            x 0.0
            y 0.0
            i 0
      )
      (repeat n
        (setq xi (nth (* i 2) coords)
              yi (nth (1+ (* i 2)) coords)
              j (rem (1+ i) n)
              xj (nth (* j 2) coords)
              yj (nth (1+ (* j 2)) coords)
              a  (- (* xi yj) (* xj yi))
              area (+ area a)
              x (+ x (* (+ xi xj) a))
              y (+ y (* (+ yi yj) a))
              i (1+ i)
        )
      )
      (if (/= area 0)
        (list (/ x (* 3 area)) (/ y (* 3 area)) 0.0)
      )
    )
  )
)

;; Lee Mac utility functions (unchanged)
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
    "\n:: MidArea.lsp | Multiline area label at centroid for closed polylines | ::"
    "\n:: Type \"MIDAREA\" to run ::"
  )
)
(princ)