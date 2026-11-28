;;; =========================================================================
;;; File:        SLD.lsp
;;; Command:     SLD
;;; Description: Builds a distribution-board single-line diagram from configured
;;;              breaker, RCCB, SPD, cable gland, and earthing symbols.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

(vl-load-com)

(setq *SLD:AMPS* '("6" "10" "16" "20" "25" "32" "40" "50" "63" "80" "100" "125" "160" "200" "250" "320" "400")
      *SLD:KAS*  '("10" "20" "40" "65" "100")
      *SLD:MAS*  '("10" "30" "100" "300")
      *SLD:POL*  '("SPN" "TPN"))

;; ---------------------------------------------------
;; Small helpers
;; ---------------------------------------------------

(defun sld-trim (s)
  (if s (vl-string-trim " \t" s) "")
)

(defun sld-str (cfg k / v)
  (setq v (cdr (assoc k cfg)))
  (if v (sld-trim (vl-princ-to-string v)) "")
)

(defun sld-num (cfg k)
  (atoi (sld-str cfg k))
)

(defun sld-env (key def / v)
  (setq v (getenv key))
  (if (and v (/= (sld-trim v) "")) (sld-trim v) def)
)

(defun sld-putenv (key val)
  (if (and key val) (setenv key (vl-princ-to-string val)))
)

(defun sld-nn (s maxv / n)
  (setq s (sld-trim (if s s "")))
  (cond
    ((= s "") 0)
    ((wcmatch s "*[~0-9]*") nil)
    ((> (setq n (atoi s)) maxv) nil)
    (T n)
  )
)

(defun sld-index (lst val fallback / i found)
  (setq i 0 found nil)
  (while (and lst (not found))
    (if (= (car lst) val)
      (setq found (itoa i))
      (setq lst (cdr lst) i (1+ i))
    )
  )
  (if found found fallback)
)

(defun sld-nth (lst idx fallback)
  (if (and idx (>= idx 0) (< idx (length lst)))
    (nth idx lst)
    fallback
  )
)

(defun sld-tpn-p (cfg)
  (/= (strcase (sld-str cfg 'poles)) "SPN")
)

(defun sld-ip-label (s)
  (setq s (strcase (sld-trim s)))
  (cond
    ((= s "") "IP21")
    ((wcmatch s "IP*") s)
    (T (strcat "IP" s))
  )
)

;; Text styles are created here, named with the prefix SLD_example,
;; so the diagram does not depend on styles in the user's drawing.
;;   SLD_example       romans.shx  width 1.0   notes, ratings, cables
;;   SLD_example_DB    romand.shx  width 0.8   DB name and schedule
;;   SLD_example_RCCB  romans.shx  width 0.9   RCCB label inside the box

(defun sld-lts (/ s)
  (setq s (getvar "LTSCALE"))
  (if (and s (> s 0.0001)) (/ 1.0 s) 1.0)
)

(defun sld-ensure-style (name font width / rec data)
  (setq rec (tblsearch "STYLE" name))
  (cond
    (rec
     (setq data rec)
     (if (assoc 3 data)
       (setq data (subst (cons 3 font) (assoc 3 data) data))
       (setq data (append data (list (cons 3 font))))
     )
     (if (assoc 40 data)
       (setq data (subst '(40 . 0.0) (assoc 40 data) data))
     )
     (if (assoc 41 data)
       (setq data (subst (cons 41 width) (assoc 41 data) data))
       (setq data (append data (list (cons 41 width))))
     )
     (entmod data)
     name)
    ((entmake
       (list
         '(0 . "STYLE")
         '(100 . "AcDbSymbolTableRecord")
         '(100 . "AcDbTextStyleTableRecord")
         (cons 2 name)
         '(70 . 0)
         '(40 . 0.0)
         (cons 41 width)
         '(50 . 0.0)
         '(71 . 0)
         '(42 . 2.5)
         (cons 3 font)
         '(4 . "")
       )
     )
     name)
    (T "Standard")
  )
)

(defun sld-styles (/ db)
  (setq db (if (findfile "romand.shx") "romand.shx" "romans.shx"))
  (sld-ensure-style "SLD_example" "romans.shx" 1.0)
  (sld-ensure-style "SLD_example_DB" db 0.8)
  (sld-ensure-style "SLD_example_RCCB" "romans.shx" 0.9)
)

(defun sld-style ()
  (sld-ensure-style "SLD_example" "romans.shx" 1.0)
)

(defun sld-ensure-ltype (name / ok)
  (if (not (tblsearch "LTYPE" name))
    (progn
      (setq ok (vl-catch-all-apply 'vl-cmdf (list "_.-LINETYPE" "_L" name "acad.lin" "")))
      (if (or (vl-catch-all-error-p ok) (not (tblsearch "LTYPE" name)))
        (vl-cmdf "_.-LINETYPE" "_L" name "acadiso.lin" "")
      )
    )
  )
  (if (tblsearch "LTYPE" name) name "Continuous")
)

(defun sld-rotpt (p x y rot / px py)
  (setq px (car p)
        py (cadr p))
  (list (+ x (- (* px (cos rot)) (* py (sin rot))))
        (+ y (+ (* px (sin rot)) (* py (cos rot))))
        0.0)
)

;; ---------------------------------------------------
;; Drawing primitives. entmake is used so the routine runs with or
;; without the ActiveX document. COM is used for the undo group when
;; the AutoCAD application object is available.
;; ---------------------------------------------------

(defun sld-layer (name col)
  (if (not (tblsearch "LAYER" name))
    (entmake
      (list
        '(0 . "LAYER")
        '(100 . "AcDbSymbolTableRecord")
        '(100 . "AcDbLayerTableRecord")
        (cons 2 name)
        '(70 . 0)
        (cons 62 col)
        '(6 . "Continuous")
      )
    )
  )
  name
)

(defun sld-pl (pts width col lt lts lay closed / e p n w)
  (setq n (length pts)
        w (if (and width (numberp width)) width 0.0))
  (if (> n 1)
    (progn
      (setq e (list
                '(0 . "LWPOLYLINE")
                '(100 . "AcDbEntity")
                (cons 8 (if (and lay (= (type lay) 'STR) (/= lay ""))
                            lay
                            "0_SLD"))))
      (if (and col (numberp col))
        (setq e (append e (list (cons 62 (fix col)))))
      )
      (if (and lt (= (type lt) 'STR) (/= lt "") (/= (strcase lt) "CONTINUOUS"))
        (setq e (append e (list (cons 6 lt))))
      )
      (if (and lts (numberp lts) (> lts 0.0))
        (setq e (append e (list (cons 48 lts))))
      )
      (setq e (append e
                (list
                  '(100 . "AcDbPolyline")
                  (cons 90 n)
                  (cons 70 (if closed 1 0))
                  (cons 43 w))))
      (foreach p pts
        (setq e (append e (list (cons 10 (list (car p) (cadr p))))))
      )
      (entmake e)
    )
  )
)

(defun sld-line (ms x1 y1 x2 y2 col lt lay)
  (sld-pl (list (list x1 y1) (list x2 y2)) 0.0 col lt nil lay nil)
)

;; Enclosure: one closed polyline, BORDER, linetype scale 5, colour 71.
(defun sld-box (x1 y1 x2 y2 / lt)
  (setq lt (sld-ensure-ltype "BORDER"))
  (sld-pl
    (list (list x1 y1) (list x2 y1) (list x2 y2) (list x1 y2))
    0.0 71 lt 5.0 nil T)
)

(defun sld-wide (x1 y1 x2 y2 width col)
  (sld-pl (list (list x1 y1) (list x2 y2)) width col nil nil nil nil)
)

(defun sld-poly (pts)
  (sld-pl pts 0.0 nil nil nil nil nil)
)

(defun sld-rect (ms x1 y1 x2 y2)
  (entmake
    (list
      '(0 . "LWPOLYLINE")
      '(100 . "AcDbEntity")
      '(8 . "0_SLD")
      '(100 . "AcDbPolyline")
      '(90 . 4)
      '(70 . 1)
      (cons 10 (list x1 y1))
      (cons 10 (list x2 y1))
      (cons 10 (list x2 y2))
      (cons 10 (list x1 y2))
    )
  )
)

(defun sld-text (ms str x y ht rot just lay sty col / hcode vcode e)
  (if (and str (/= str ""))
    (progn
      (setq hcode (cond ((or (= just 'c) (= just 'mc) (= just 'tc)) 1)
                        ((or (= just 'r) (= just 'mr)) 2)
                        (T 0))
            vcode (cond ((or (= just 'mc) (= just 'ml) (= just 'mr)) 2)
                        ((= just 'tc) 3)
                        (T 0))
            rot (if rot rot 0.0)
            e (list
                '(0 . "TEXT")
                '(100 . "AcDbEntity")
                (cons 8 "0_SLD_Text")))
      (if (and col (numberp col))
        (setq e (append e (list (cons 62 (fix col)))))
      )
      (if (entmake
            (append e
              (list
                '(100 . "AcDbText")
                (cons 10 (list x y 0.0))
                (cons 40 ht)
                (cons 1 str)
                (cons 50 rot)
                (cons 7 (if (and sty (= (type sty) 'STR) (/= sty "")) sty (sld-style)))
                (cons 72 hcode)
                (cons 11 (list x y 0.0))
                '(100 . "AcDbText")
                (cons 73 vcode)
              )
            )
          )
        (setq *SLD:TXTS* (cons (entlast) *SLD:TXTS*))
      )
    )
  )
)

(defun sld-att71 (just)
  (cond
    ((= just 'tl) 1) ((= just 'tc) 2) ((= just 'tr) 3)
    ((= just 'ml) 4) ((= just 'mc) 5) ((= just 'mr) 6)
    ((= just 'bl) 7) ((= just 'bc) 8) ((= just 'br) 9)
    ((= just 'l) 1) ((= just 'c) 2) ((= just 'r) 3)
    ((and (numberp just) (>= just 1) (<= just 9)) (fix just))
    (T 1)
  )
)

(defun sld-mtext (ms str x y ht rot wid attach lay sty col / e)
  (if (and str (/= str ""))
    (progn
      (setq e (list
                '(0 . "MTEXT")
                '(100 . "AcDbEntity")
                (cons 8 "0_SLD_Text")))
      (if (and col (numberp col))
        (setq e (append e (list (cons 62 (fix col)))))
      )
      (if (entmake
            (append e
              (list
                '(100 . "AcDbMText")
                (cons 10 (list x y 0.0))
                (cons 40 ht)
                (cons 41 (if (and wid (numberp wid) (> wid 0.0)) wid 0.0))
                (cons 71 (sld-att71 attach))
                '(72 . 1)
                (cons 1 str)
                (cons 7 (if (and sty (= (type sty) 'STR) (/= sty "")) sty (sld-style)))
                (cons 50 (if rot rot 0.0))
                '(210 0.0 0.0 1.0)
              )
            )
          )
        (setq *SLD:TXTS* (cons (entlast) *SLD:TXTS*))
      )
    )
  )
)

(defun sld-attdefs (name / b ent ed out)
  (setq b (tblobjname "BLOCK" name)
        out nil)
  (if b
    (progn
      (setq ent (entnext b))
      (while (and ent (setq ed (entget ent)) (/= "ENDBLK" (cdr (assoc 0 ed))))
        (if (= "ATTDEF" (cdr (assoc 0 ed)))
          (setq out (cons ed out))
        )
        (setq ent (entnext ent))
      )
    )
  )
  (reverse out)
)

(defun sld-att-val (tag def atts / hit)
  (setq hit nil)
  (foreach p atts
    (if (= (strcase (car p)) (strcase tag))
      (setq hit (cdr p))
    )
  )
  (if hit hit (if def def ""))
)

(defun sld-make-attrib (ad x y rot atts / tag p val hcode)
  (setq tag (cdr (assoc 2 ad))
        hcode (if (cdr (assoc 72 ad)) (cdr (assoc 72 ad)) 0)
        p (sld-rotpt
            (if (and (/= hcode 0) (cdr (assoc 11 ad)))
              (cdr (assoc 11 ad))
              (cdr (assoc 10 ad)))
            x y rot)
        val (sld-att-val tag (cdr (assoc 1 ad)) atts))
  (entmake
    (list
      '(0 . "ATTRIB")
      '(8 . "0_SLD_Text")
      (cons 10 p)
      (cons 11 p)
      (cons 40 (if (cdr (assoc 40 ad)) (cdr (assoc 40 ad)) 2.0))
      (cons 1 val)
      (cons 2 tag)
      '(70 . 0)
      (cons 7 (sld-ensure-style "SLD_example_RCCB" "romans.shx" 0.9))
      (cons 50 rot)
      (cons 72 hcode)
    )
  )
)

(defun sld-insert (ms name x y rot atts / ads base)
  (if (not (tblsearch "BLOCK" name))
    (progn (princ (strcat "\nCannot insert block " name ".")) nil)
    (progn
      (setq ads (sld-attdefs name)
            base (list
                   '(0 . "INSERT")
                   (cons 2 name)
                   '(8 . "0_SLD")
                   (cons 10 (list x y 0.0))
                   '(41 . 1.0)
                   '(42 . 1.0)
                   '(43 . 1.0)
                   (cons 50 (if rot rot 0.0))))
      (if ads
        (progn
          (entmake (append base '((66 . 1))))
          (foreach ad ads (sld-make-attrib ad x y (if rot rot 0.0) atts))
          (entmake '((0 . "SEQEND")))
        )
        (entmake base)
      )
      (entlast)
    )
  )
)

(defun sld-del-ins (e / nxt ed)
  (if (and e (setq ed (entget e)))
    (progn
      (setq nxt (entnext e))
      (entdel e)
      (while (and nxt
                  (setq ed (entget nxt))
                  (member (cdr (assoc 0 ed)) '("ATTRIB" "SEQEND")))
        (setq e nxt
              nxt (entnext nxt))
        (entdel e)
      )
    )
  )
)

(defun sld-dot (ms x y / e)
  (setq e
    (cond
      ((tblsearch "BLOCK" "DOT") (sld-insert ms "DOT" x y 0.0 nil))
      (T
       (entmake
         (list
           '(0 . "CIRCLE")
           '(8 . "0_SLD")
           (cons 10 (list x y 0.0))
           '(40 . 0.5)
         )
       )
       (entlast))
    )
  )
  (if e (setq *SLD:DOTS* (cons (list e x y) *SLD:DOTS*)))
  e
)

(defun sld-gland (ms x y rot / e)
  (setq e
    (cond
      ((tblsearch "BLOCK" "CABLEGLAND") (sld-insert ms "CABLEGLAND" x y rot nil))
      ((tblsearch "BLOCK" "GL") (sld-insert ms "GL" x y rot nil))
      (T nil)
    )
  )
  (if e (setq *SLD:GLANDS* (cons (list e x y rot) *SLD:GLANDS*)))
  e
)

(defun sld-rccb (ms x y / e)
  (setq e
    (if (tblsearch "BLOCK" "$ProtectionRelay")
      (sld-insert ms "$ProtectionRelay" x y 0.0 '(("$INST_TAG" . "RCCB")))
      (progn
        (sld-rect ms (- x 5.08) (- y 2.27) (+ x 5.08) (+ y 2.27))
        (sld-text ms "RCCB" x y 2.0 0.0 'mc "0_SLD_Text" "SLD_example_RCCB" 130)
        (entlast)
      )
    )
  )
  (if e (setq *SLD:RCCBS* (cons (list e x y) *SLD:RCCBS*)))
  e
)

(defun sld-reent (e / ed)
  (if (and e (setq ed (entget e)))
    (progn
      (entdel e)
      (entmake
        (vl-remove-if
          (function (lambda (p) (member (car p) '(-1 5 102 330 360 410))))
          ed))
    )
  )
)

(defun sld-bring-front (/ rec e x y rot)
  (foreach rec *SLD:RCCBS*
    (sld-del-ins (car rec))
  )
  (foreach rec *SLD:GLANDS*
    (sld-del-ins (car rec))
  )
  (foreach rec *SLD:DOTS*
    (sld-del-ins (car rec))
  )
  (foreach rec (reverse *SLD:RCCBS*)
    (setq x (cadr rec) y (caddr rec))
    (if (tblsearch "BLOCK" "$ProtectionRelay")
      (sld-insert nil "$ProtectionRelay" x y 0.0 '(("$INST_TAG" . "RCCB")))
    )
  )
  (foreach rec (reverse *SLD:GLANDS*)
    (setq x (cadr rec) y (caddr rec) rot (cadddr rec))
    (cond
      ((tblsearch "BLOCK" "CABLEGLAND") (sld-insert nil "CABLEGLAND" x y rot nil))
      ((tblsearch "BLOCK" "GL") (sld-insert nil "GL" x y rot nil))
    )
  )
  (foreach rec (reverse *SLD:DOTS*)
    (setq x (cadr rec) y (caddr rec))
    (if (tblsearch "BLOCK" "DOT")
      (sld-insert nil "DOT" x y 0.0 nil)
      (entmake
        (list
          '(0 . "CIRCLE")
          '(8 . "0_SLD")
          (cons 10 (list x y 0.0))
          '(40 . 0.5)
        )
      )
    )
  )
  (foreach rec (reverse *SLD:TXTS*)
    (sld-reent rec)
  )
  (setq *SLD:RCCBS* nil *SLD:GLANDS* nil *SLD:DOTS* nil *SLD:TXTS* nil)
)

(defun sld-earth (ms x y)
  (cond
    ((tblsearch "BLOCK" "EARTHING") (sld-insert ms "EARTHING" x y 0.0 nil))
    (T
     (sld-pl (list (list (- x 2.0) y) (list (+ x 2.0) y)) 0.0 nil nil nil nil nil)
     (sld-pl (list (list (- x 1.2) (- y 0.8)) (list (+ x 1.2) (- y 0.8))) 0.0 nil nil nil nil nil)
     (sld-pl (list (list (- x 0.58) (- y 1.6)) (list (+ x 0.58) (- y 1.6))) 0.0 nil nil nil nil nil))
  )
)

;; Sample DB earth uses EARTHING2 (base at the earth tick).
(defun sld-earth-db (ms x y)
  (cond
    ((tblsearch "BLOCK" "EARTHING2") (sld-insert ms "EARTHING2" x y 0.0 nil))
    ((tblsearch "BLOCK" "SLD_EarthBusbars")
     (sld-insert ms "SLD_EarthBusbars" (- x 26.4) (+ y 5.5) 0.0 nil))
    (T (sld-earth ms x y))
  )
)

(defun sld-spd-sym (ms x y)
  (cond
    ((tblsearch "BLOCK" "SPD") (sld-insert ms "SPD" x y 0.0 nil))
    (T
     (sld-rect ms x (- y 2.28) (+ x 8.26) (+ y 2.28))
     (sld-text ms "SPD" (+ x 4.13) (- y 1.0) 2.0 0.0 'c "0_SLD_Text" nil nil))
  )
  (+ x 8.26)
)

;; Breaker geometry
;;   SLD_MCB and MCCB grow upward from the insert point (length 6.8).
;;   The arc-style MCB block grows downward, so it is rotated 180 deg.
(defun sld-brk-spec (kind / name arc)
  (setq name
    (cond
      ((and (= kind "MCCB") (tblsearch "BLOCK" "MCCB")) "MCCB")
      ((tblsearch "BLOCK" "SLD_MCB") "SLD_MCB")
      ((tblsearch "BLOCK" "MCCB") "MCCB")
      ((tblsearch "BLOCK" "MCB") "MCB")
      (T nil)
    )
  )
  (setq arc (and name (= (strcase name) "MCB")))
  (list name (if arc 6.7 6.8) arc)
)

;; dir 'up or 'right. Returns (far-x far-y length).
(defun sld-brk (ms kind x y dir / spec name len arc rot)
  (setq spec (sld-brk-spec kind)
        name (car spec)
        len  (cadr spec)
        arc  (caddr spec))
  (if (null name)
    (progn (princ "\nNo breaker block found (SLD_MCB / MCCB / MCB).") nil)
    (cond
      ((= dir 'up)
       (setq rot (if arc pi 0.0))
       (sld-insert ms name x y rot nil)
       (list x (+ y len) len))
      (T
       (setq rot (if arc (* 1.5 pi) (* 0.5 pi)))
       (sld-insert ms name (+ x len) y rot nil)
       (list (+ x len) y len))
    )
  )
)

;; ---------------------------------------------------
;; Bring block definitions in from sample\SLD.dwg
;; ---------------------------------------------------

(defun sld-lsp-dir (/ f)
  (setq f (findfile "SLD.lsp"))
  (if f (vl-filename-directory f) "")
)

(defun sld-join (dir name)
  (if (and dir (/= dir "") name)
    (strcat dir (if (= (substr dir (strlen dir)) "\\") "" "\\") name)
    ""
  )
)

(defun sld-sample-dwg (/ hit c)
  (foreach c (list
               (getenv "SLD_SAMPLE")
               (sld-join (sld-lsp-dir) "sample\\SLD.dwg")
               (sld-join (getvar "DWGPREFIX") "sample\\SLD.dwg")
               (sld-join (getvar "DWGPREFIX") "..\\sample\\SLD.dwg")
               "D:\\OneDrive\\Documents\\TRCV\\CAD Lib\\#Working\\Zed Folder\\sample\\SLD.dwg")
    (if (and (not hit) c (/= (sld-trim c) "") (findfile c))
      (setq hit (findfile c))
    )
  )
  hit
)

(defun sld-missing-blocks (/ need)
  (setq need nil)
  (foreach b '("SLD_MCB" "MCCB" "MCB" "CABLEGLAND" "DOT" "SPD" "EARTHING" "EARTHING2" "SLD_EarthBusbars" "$ProtectionRelay")
    (if (not (tblsearch "BLOCK" b))
      (setq need (cons b need))
    )
  )
  need
)

(defun sld-ensure-blocks (/ dwg miss old att dia)
  (setq miss (sld-missing-blocks))
  (if miss
    (progn
      (setq dwg (sld-sample-dwg))
      (if (not dwg)
        (princ "\nSample drawing not found. Open sample\\SLD.dwg, or set SLD_SAMPLE to its full path.")
        (progn
          (princ (strcat "\nLoading symbols from " dwg))
          (setq old (getvar "CMDECHO")
                att (getvar "ATTREQ")
                dia (getvar "ATTDIA"))
          (setvar "CMDECHO" 0)
          (setvar "ATTREQ" 0)
          (setvar "ATTDIA" 0)
          (vl-cmdf "_.-INSERT" (strcat "SLD_LIB=" dwg) "0,0" 1 1 0)
          (if (entlast) (entdel (entlast)))
          (vl-cmdf "_.-PURGE" "_B" "SLD_LIB" "_N")
          (setvar "CMDECHO" old)
          (setvar "ATTREQ" att)
          (setvar "ATTDIA" dia)
        )
      )
    )
  )
  (if (or (tblsearch "BLOCK" "SLD_MCB")
          (tblsearch "BLOCK" "MCCB")
          (tblsearch "BLOCK" "MCB"))
    T
    nil
  )
)

;; ---------------------------------------------------
;; Build the diagram
;; ---------------------------------------------------

(defun sld-trap (msg)
  (if (and msg (not (wcmatch (strcase msg) "*BREAK*,*CANCEL*,*QUIT*")))
    (princ (strcat "\nSLD error: " msg))
  )
  (if (not *SLD:CLOSED*)
    (progn
      (setq *SLD:CLOSED* T)
      (if *SLD:DOC*
        (vl-catch-all-apply 'vla-EndUndoMark (list *SLD:DOC*))
        (vl-cmdf "_.UNDO" "_E")
      )
    )
  )
  (if *SLD:CLAY* (setvar "CLAYER" *SLD:CLAY*))
  (setq *error* *SLD:ERR*)
  (princ)
)

(defun sld-bus-word (tpn)
  (if tpn "4" "2")
)

(defun sld-pole-in (tpn)
  (if tpn "TPN" "SPN")
)

(defun sld-pole-fd (tpn)
  (if tpn "3P+N" "SPN")
)

;; Place circuit groups left to right. Local X, incoming reserved at the midpoint.
(defun sld-place (cfg / pitch gap cursor specs placed allx item n xs i)
  (setq pitch 12.0
        gap 36.0
        cursor 0.0
        specs nil
        placed nil
        allx nil)
  (if (> (sld-num cfg 'lt-n) 0)
    (setq specs (append specs
                  (list (list "LT" (sld-num cfg 'lt-n) (sld-str cfg 'lt-a)
                              (sld-str cfg 'lt-f) (sld-str cfg 'lt-r)
                              "LIGHTING POINT" nil)))))
  (if (> (sld-num cfg 'pw-n) 0)
    (setq specs (append specs
                  (list (list "PW" (sld-num cfg 'pw-n) (sld-str cfg 'pw-a)
                              (sld-str cfg 'pw-f) (sld-str cfg 'pw-r)
                              "13A SWITCH SOCKET OUTLET" nil)))))
  (if (and (sld-g-on cfg 'ac-on) (> (sld-num cfg 'ac-n) 0))
    (setq specs (append specs
                  (list (list "AC" (sld-num cfg 'ac-n) (sld-str cfg 'ac-a)
                              (sld-str cfg 'ac-f) (sld-str cfg 'ac-r)
                              "AIR-COND POINT" nil)))))
  (if (> (sld-num cfg 'ad-n) 0)
    (setq specs (append specs
                  (list (list "AD" (sld-num cfg 'ad-n) (sld-str cfg 'ad-a)
                              (sld-str cfg 'ad-type) ""
                              "SPARE" T)))))
  (foreach item specs
    (setq n (nth 1 item) xs nil i 0)
    (repeat n
      (setq xs (append xs (list (+ cursor (* i pitch))))
            i (1+ i))
    )
    (if xs
      (progn
        (setq allx (append allx xs))
        (setq placed (append placed (list (append item (list xs)))))
        (setq cursor (+ (last xs) gap))
      )
    )
  )
  (list placed allx)
)

(defun sld-g-on (cfg k)
  (= (sld-str cfg k) "1")
)

(defun sld-wx (local mid xi)
  (+ xi (- local mid))
)

(defun sld-cable (kind)
  (cond
    ((= kind "LT")
     "2 x 1.5sq.mm 1/C PVC Cu. CABLE\\P& 1 x 1.5sq.mm 1/C Cu. EARTHWIRE\\PIN CONCEALED G.I PIPE.")
    ((= kind "AC")
     "2 x 4.0sq.mm 1/C PVC CABLE\\P& 1 x 4.0sq.mm 1/C Cu. EARTHWIRE\\PIN CONCEALED G.I PIPE.")
    (T
     "2 x 2.5sq.mm 1/C PVC Cu. CABLE\\P& EARTHWIRE IN CONCEALED uPVC DUCT.")
  )
)

(defun sld-strw (str ht sty / b)
  (setq b (vl-catch-all-apply 'textbox
            (list (list (cons 1 str)
                        (cons 40 ht)
                        (cons 7 (if (and sty (= (type sty) 'STR) (/= sty "")) sty (sld-style)))))))
  (if (or (null b) (vl-catch-all-error-p b))
    (* ht 0.85 (strlen str))
    (- (caadr b) (caar b))
  )
)

(defun sld-mt-width (str ht sty / s i line mx)
  (setq mx 0.0 s str)
  (while (setq i (vl-string-search "\\P" s))
    (setq line (substr s 1 i)
          mx (max mx (sld-strw line ht sty))
          s (substr s (+ i 3)))
  )
  (max mx (sld-strw s ht sty))
)

;; Filled arrow, length 2. dir -1 points left, +1 points right.
(defun sld-ahd (tipx y dir / bx)
  (setq bx (+ tipx (* dir -2.0)))
  (entmake
    (list
      '(0 . "SOLID")
      '(100 . "AcDbEntity")
      '(8 . "0_SLD")
      '(62 . 20)
      '(100 . "AcDbTrace")
      (cons 10 (list tipx y 0.0))
      (cons 11 (list bx (+ y 0.67) 0.0))
      (cons 12 (list bx (- y 0.67) 0.0))
      (cons 13 (list bx (- y 0.67) 0.0))
    )
  )
)

;; Leader from the way (arrow at x-from, size 2) toward x-to.
(defun sld-ldr (x-from x-to y / sdir adir base)
  (setq sdir (if (> x-to x-from) 1.0 -1.0)
        adir (* sdir -1.0)
        base (+ x-from (* sdir 2.0)))
  (sld-ahd x-from y adir)
  (if (> (abs (- x-to base)) 0.2)
    (sld-pl (list (list base y) (list x-to y)) 0.0 20 nil nil "0_SLD" nil)
  )
)

;; Rating leader: arrow at each outer way, text middle-aligned, 2pt gap each side.
(defun sld-rate (x1 x2 y label / mid tw half gap t1 t2)
  (setq mid (/ (+ x1 x2) 2.0)
        tw (sld-strw label 2.0 "SLD_example")
        half (/ tw 2.0)
        gap 2.0)
  (if (< (- x2 x1) 1.0)
    (progn
      (sld-ldr x1 (+ x1 10.0) y)
      (sld-text nil label (+ x1 12.0) y 2.0 0.0 'ml "0_SLD_Text" "SLD_example" nil)
    )
    (progn
      (setq t1 (- mid half gap)
            t2 (+ mid half gap))
      (sld-text nil label mid y 2.0 0.0 'mc "0_SLD_Text" "SLD_example" nil)
      (sld-ldr x1 t1 y)
      (sld-ldr x2 t2 y)
    )
  )
)

;; Outgoing circuit continues 5pt past the gland run. Identification leader
;; sits 2pt below the previous bar; slanted ticks cross that leader, not the
;; circuit tips. Cable MTEXT starts at the vertical end of the L-leader.
(defun sld-identify (xs y-gland y-from desc note mid xi / wx xs2 left right bar top stub hid wid)
  (setq xs2 nil)
  (foreach wx xs
    (setq xs2 (append xs2 (list (sld-wx wx mid xi))))
  )
  (setq left (apply 'min xs2)
        right (apply 'max xs2)
        bar (+ y-gland 9.3)
        top (+ y-gland 16.3)
        stub (- left 6.0)
        hid (if (= desc "SPARE") "HIDDEN" nil)
        wid (+ (sld-mt-width note 2.0 "SLD_example") 0.6))
  (foreach wx xs2
    (sld-pl (list (list wx y-from) (list wx top)) 0.0 nil hid (if hid 10.0 nil) nil nil)
    (sld-pl (list (list (- wx 0.68) (- bar 0.62)) (list (+ wx 0.69) (+ bar 0.63)))
            0.0 7 nil nil "LMC ELECT" nil)
    (sld-text nil desc (+ wx 1.4) (+ top 1.2) 2.0 (/ pi 2.0) 'l
              "0_SLD_Text" "SLD_example" 130)
  )
  (sld-pl (list (list right bar) (list stub bar) (list stub (+ bar 4.5)))
          0.0 nil nil nil nil nil)
  (sld-mtext nil note (+ stub 0.8) (+ bar 7.5) 2.0 (/ pi 2.0) wid 'bl
             "0_SLD_Text" "SLD_example" nil)
)

(defun sld-build (ms cfg base / xi tpn inc-a inc-type spd-on spd-ka
                      placed allx mid xmin xmax
                      y0 y-gland y-brk y-top y-spd y-bus
                      y-fbase y-fend y-rccb y-sub y-wbase y-wend y-ogland
                      len box-l box-r box-t bus-l bus-r spd-far
                      item xs fx fa wa rma desc direct i x wx
                      pole-in pole-fd busn cable src loc dbname
                      kind note sub-l sub-r tx vx ka demand cload
                      mode stack)
  (sld-styles)
  (sld-ensure-ltype "BORDER")
  (sld-ensure-ltype "HIDDEN")
  (sld-layer "0_SLD" 7)
  (sld-layer "0_SLD_Text" 3)
  (sld-layer "LMC ELECT" 6)
  (setq xi (car base)
        y0 (cadr base)
        tpn (sld-tpn-p cfg)
        inc-a (if (= (sld-str cfg 'inc-a) "") "63" (sld-str cfg 'inc-a))
        inc-type (if (= (strcase (sld-str cfg 'inc-type)) "MCB") "MCB" "MCCB")
        spd-on (= (sld-str cfg 'spd-on) "1")
        spd-ka (if (= (sld-str cfg 'spd-ka) "") "40" (sld-str cfg 'spd-ka))
        pole-in (sld-pole-in tpn)
        pole-fd (sld-pole-fd tpn)
        busn (sld-bus-word tpn)
        dbname (if (= (sld-str cfg 'dbname) "") "DB-1" (sld-str cfg 'dbname))
        loc (sld-str cfg 'loc)
        src (if (= (sld-str cfg 'src) "") "TNB METER" (sld-str cfg 'src))
        cable (sld-str cfg 'cable)
        demand (if (= (sld-str cfg 'demand) "") "1.0kW" (sld-str cfg 'demand))
        cload (if (= (sld-str cfg 'cload) "") "2.0kW" (sld-str cfg 'cload))
        *SLD:DOTS* nil
        *SLD:GLANDS* nil
        *SLD:RCCBS* nil
        *SLD:TXTS* nil
        mode (strcase (sld-str cfg 'mode))
        stack (member mode '("LT" "PW" "AC" "AD"))
        len 6.8)
  (if stack (setq spd-on nil))

  (setq placed (car (setq allx (sld-place cfg)))
        allx (cadr allx))
  (if allx
    (setq mid (/ (+ (apply 'min allx) (apply 'max allx)) 2.0)
          xmin (apply 'min allx)
          xmax (apply 'max allx))
    (setq mid 0.0 xmin -36.0 xmax 36.0)
  )

  (if stack
    (setq y-gland y0
          y-brk   y0
          y-top   y0
          y-spd   nil
          y-bus   y0)
    (progn
      (setq y-gland (+ y0 14.0)
            y-brk   (+ y-gland 14.0)
            y-top   (+ y-brk len))
      (if spd-on
        (setq y-spd (+ y-top 11.0)
              y-bus (+ y-spd 16.0))
        (setq y-spd nil
              y-bus (+ y-top 14.0))
      )
    )
  )
  (setq y-fbase (+ y-bus 4.0)
        y-fend  (+ y-fbase len)
        y-rccb  (+ y-fend 5.3)
        y-sub   (+ y-rccb 11.3)
        y-wbase (+ y-sub 3.0)
        y-wend  (+ y-wbase len)
        y-ogland (+ y-wend 16.0))

  ;; SPD branch reaches this far to the right of the incoming riser
  (setq spd-far (if spd-on (+ 5.0 len 2.0 8.26 8.0) 0.0))
  (setq xmin (sld-wx xmin mid xi)
        xmax (sld-wx xmax mid xi))
  (if spd-on (setq xmax (max xmax (+ xi spd-far))))

  (setq box-l (- xmin 48.0)
        box-r (+ xmax 18.0)
        box-t (if placed y-ogland (+ y-bus 18.0))
        bus-l (+ box-l 6.0)
        bus-r (- box-r 6.0)
        tx (+ box-l 2.0)
        ka (if (= (sld-str cfg 'ka) "") "10" (sld-str cfg 'ka)))

  (if stack
    (sld-wide (- xmin 6.0) y-bus (+ xmax 6.0) y-bus 1.0 1)
    (progn
      ;; Enclosure. One closed BORDER polyline, linetype scale 5.
      (sld-box box-l y-gland box-r box-t)

      ;; Main bus, width 1, red. Label 4 points below the bus.
      (sld-wide bus-l y-bus bus-r y-bus 1.0 1)
      (sld-text ms (strcat busn " x " inc-a "A Cu. Busbars")
                bus-l (- y-bus 4.0) 2.0 0.0 'l "0_SLD_Text" "SLD_example" nil)

      ;; Earth at the bottom-right, EARTHING2 as in the sample.
      (sld-earth-db ms (+ box-r 4.7) (- y-gland 5.5))
      (sld-mtext ms "Earthing connect back to source"
                 (- box-r 25.0) (- y-gland 4.0) 2.0 0.0 0.0 'tr
                 "0_SLD_Text" "SLD_example" nil)

      ;; Incoming riser, one polyline below the breaker and one above.
      (sld-dot ms xi y0)
      (sld-wide xi y0 xi y-brk 1.0 nil)
      (sld-gland ms xi y-gland pi)
      (sld-brk ms inc-type xi y-brk 'up)
      (sld-wide xi y-top xi y-bus 1.0 nil)
      (sld-dot ms xi y-bus)
      (sld-text ms (strcat inc-a "A " pole-in " " inc-type)
                (+ xi 10.0) (+ y-brk 4.0) 2.0 0.0 'l
                "0_SLD_Text" "SLD_example" nil)
      (sld-text ms (strcat "INCOMING FROM " src)
                (- xi 23.0) (- y0 6.0) 2.5 0.0 'l
                "0_SLD_Text" "SLD_example" 3)
      (if (/= cable "")
        (progn
          (sld-pl (list (list xi (+ y0 3.0)) (list (+ xi 8.0) (+ y0 3.0)))
                  0.0 3 nil nil nil nil)
          (sld-mtext ms cable (+ xi 8.5) (+ y0 3.5) 2.0 0.0 42.0 'ml
                    "0_SLD_Text" "SLD_example" 3)
        )
      )

      (if spd-on
        (sld-draw-spd ms xi y-spd inc-a pole-in spd-ka len nil)
      )

      ;; Schedule inside the lower left. Name and location just below the box.
      (setq vx (+ tx 43.0))
      (sld-text ms "Cable Entry:" tx (+ y-gland 1.6) 2.5 0.0 'l "0_SLD_Text" "SLD_example_DB" 3)
      (sld-text ms "TOP/BOTTOM" vx (+ y-gland 1.6) 2.5 0.0 'l "0_SLD_Text" "SLD_example_DB" 3)
      (sld-text ms "Metalclad:" tx (+ y-gland 5.1) 2.5 0.0 'l "0_SLD_Text" "SLD_example_DB" 3)
      (sld-text ms (sld-ip-label (sld-str cfg 'ip)) vx (+ y-gland 5.1) 2.5 0.0 'l "0_SLD_Text" "SLD_example_DB" 3)
      (sld-text ms "Short Circuit Rating:" tx (+ y-gland 8.6) 2.5 0.0 'l "0_SLD_Text" "SLD_example_DB" 3)
      (sld-text ms (strcat ka "KA") vx (+ y-gland 8.6) 2.5 0.0 'l "0_SLD_Text" "SLD_example_DB" 3)
      (sld-text ms "Max. Demand:" tx (+ y-gland 12.1) 2.5 0.0 'l "0_SLD_Text" "SLD_example_DB" 3)
      (sld-text ms demand vx (+ y-gland 12.1) 2.5 0.0 'l "0_SLD_Text" "SLD_example_DB" 3)
      (sld-text ms "Conn. Load:" tx (+ y-gland 15.6) 2.5 0.0 'l "0_SLD_Text" "SLD_example_DB" 3)
      (sld-text ms cload vx (+ y-gland 15.6) 2.5 0.0 'l "0_SLD_Text" "SLD_example_DB" 3)
      (sld-text ms dbname tx (- y-gland 3.7) 2.5 0.0 'l "0_SLD_Text" "SLD_example_DB" 3)
      (if (/= loc "")
        (sld-text ms (strcat "(LOCATED AT " loc ")") tx (- y-gland 7.5) 2.5 0.0 'l "0_SLD_Text" "SLD_example_DB" 3)
      )
    )
  )

  (foreach item placed
    (setq xs (last item)
          kind (nth 0 item)
          fx (sld-wx (/ (+ (car xs) (last xs)) 2.0) mid xi)
          wa (nth 2 item)
          fa (nth 3 item)
          rma (nth 4 item)
          desc (nth 5 item)
          direct (nth 6 item)
          note (sld-cable kind)
          i 0)
    (if direct
      (progn
        (foreach x xs
          (setq wx (sld-wx x mid xi))
          (sld-dot ms wx y-bus)
          (sld-pl (list (list wx y-bus) (list wx y-fbase)) 0.0 5 nil nil nil nil)
          (sld-brk ms fa wx y-fbase 'up)
          (sld-gland ms wx y-ogland 0.0)
        )
        (sld-rate (sld-wx (car xs) mid xi) (sld-wx (last xs) mid xi)
                  (+ y-fend 5.0) (strcat wa "A " pole-fd " " fa))
        (sld-identify xs y-ogland y-fend desc note mid xi)
      )
      (progn
        (setq sub-l (sld-wx (- (car xs) 4.0) mid xi)
              sub-r (sld-wx (+ (last xs) 4.0) mid xi))
        (sld-wide sub-l y-sub sub-r y-sub 1.0 1)
        (sld-text ms (strcat busn " x " fa "A Cu. Busbars")
                  sub-l (- y-sub 8.0) 2.0 0.0 'l "0_SLD_Text" "SLD_example" nil)
        (sld-dot ms fx y-bus)
        (sld-dot ms fx y-sub)
        (sld-pl (list (list fx y-bus) (list fx y-fbase)) 0.0 5 nil nil nil nil)
        (sld-brk ms "MCB" fx y-fbase 'up)
        (sld-pl (list (list fx y-fend) (list fx y-sub)) 0.0 5 nil nil nil nil)
        (sld-rccb ms fx y-rccb)
        (sld-mtext ms (strcat fa "A " pole-fd " MCB")
                   (+ fx 6.2) (- y-rccb 7.7) 2.0 0.0 0.0 'tl "0_SLD_Text" "SLD_example" 7)
        (sld-mtext ms (strcat rma "mA\\PSENSITIVITY")
                   (+ fx 6.2) (+ y-rccb 3.0) 2.0 0.0 0.0 'tl "0_SLD_Text" "SLD_example" 7)
        (foreach x xs
          (setq i (1+ i)
                wx (sld-wx x mid xi))
          (sld-dot ms wx y-sub)
          (sld-pl (list (list wx y-sub) (list wx y-wbase)) 0.0 nil nil nil nil nil)
          (sld-brk ms "MCB" wx y-wbase 'up)
          (sld-gland ms wx y-ogland 0.0)
          (sld-text ms (itoa i) wx (- y-sub 2.6) 2.0 0.0 'tc
                    "0_SLD_Text" "SLD_example" 130)
        )
        (sld-rate (sld-wx (car xs) mid xi) (sld-wx (last xs) mid xi)
                  (+ y-wend 5.0) (strcat wa "A SPN MCB"))
        (sld-identify xs y-ogland y-wend desc note mid xi)
      )
    )
  )

  (sld-bring-front)

  (princ (if stack
           (strcat "\nSLD stack created: "
                   (cond
                     ((= mode "LT") "lighting")
                     ((= mode "PW") "power")
                     ((= mode "AC") "aircond")
                     (T "MCCB/MCB"))
                   "  "
                   (itoa (cond
                           ((= mode "LT") (sld-num cfg 'lt-n))
                           ((= mode "PW") (sld-num cfg 'pw-n))
                           ((= mode "AC") (sld-num cfg 'ac-n))
                           (T (sld-num cfg 'ad-n))))
                   " way(s).")
           (strcat "\nSLD created: " dbname
                   "  " inc-a "A " pole-in " " inc-type
                   "  SPD " (if spd-on (strcat spd-ka "kA") "off")
                   "  lighting " (itoa (sld-num cfg 'lt-n))
                   "  power " (itoa (sld-num cfg 'pw-n))
                   "  AC " (if (and (sld-g-on cfg 'ac-on) (> (sld-num cfg 'ac-n) 0))
                            (itoa (sld-num cfg 'ac-n)) "off")
                   "  additional " (itoa (sld-num cfg 'ad-n)) ".")))
  T
)

(defun sld-draw-spd (ms xi y-spd inc-a pole-in spd-ka len layt / x1 x2 x3 xe ye)
  (setq x1 (+ xi 5.0)
        x2 (+ x1 len)
        x3 (+ x2 2.0))
  (sld-dot ms xi y-spd)
  (sld-pl (list (list xi y-spd) (list x1 y-spd)) 0.0 nil nil nil nil nil)
  (sld-brk ms "MCB" x1 y-spd 'right)
  (sld-pl (list (list x2 y-spd) (list x3 y-spd)) 0.0 nil nil nil nil nil)
  (setq x2 (sld-spd-sym ms x3 y-spd)
        xe (+ x2 6.0)
        ye (- y-spd 8.0))
  (sld-pl (list (list x2 y-spd) (list xe y-spd) (list xe ye)) 0.0 nil nil nil nil nil)
  (sld-earth ms xe ye)
  (sld-text ms (strcat inc-a "A " pole-in " MCB")
            (+ x1 0.5) (+ y-spd 3.2) 2.0 0.0 'l "0_SLD_Text" "SLD_example" 3)
  (sld-text ms (strcat spd-ka "kA PER MODE")
            (+ x2 2.0) (- y-spd 1.4) 2.0 0.0 'l "0_SLD_Text" "SLD_example" 3)
  (sld-text ms "FULL MODE"
            (+ xe 2.0) (- y-spd 4.4) 2.0 0.0 'l "0_SLD_Text" "SLD_example" 3)
)

(defun sld-acad-doc (/ app)
  (setq app (vl-catch-all-apply 'vlax-get-acad-object '()))
  (if (or (null app) (vl-catch-all-error-p app))
    nil
    (progn
      (setq app (vl-catch-all-apply 'vla-get-ActiveDocument (list app)))
      (if (or (null app) (vl-catch-all-error-p app)) nil app)
    )
  )
)

(defun sld-draw (cfg base / doc ms ok)
  (vl-load-com)
  (setq *SLD:ERR* *error*
        *error* sld-trap
        *SLD:CLOSED* nil
        *SLD:CLAY* (getvar "CLAYER")
        doc (sld-acad-doc)
        *SLD:DOC* doc
        ms nil)
  (if doc
    (vla-StartUndoMark doc)
    (vl-cmdf "_.UNDO" "_BE")
  )
  (if (sld-ensure-blocks)
    (progn
      (setvar "CLAYER" (sld-layer "0_SLD" 7))
      (setq ok (vl-catch-all-apply 'sld-build (list ms cfg base)))
      (if (vl-catch-all-error-p ok)
        (princ (strcat "\nSLD error: " (vl-catch-all-error-message ok)))
      )
    )
    (princ "\nBreaker blocks are not available. Load sample\\SLD.dwg first.")
  )
  (if (not *SLD:CLOSED*)
    (progn
      (setq *SLD:CLOSED* T)
      (if doc
        (vla-EndUndoMark doc)
        (vl-cmdf "_.UNDO" "_E")
      )
    )
  )
  (if *SLD:CLAY* (setvar "CLAYER" *SLD:CLAY*))
  (setq *error* *SLD:ERR*)
  (princ)
)

;; ---------------------------------------------------
;; In-line DCL
;; ---------------------------------------------------

(defun sld-write-dcl (/ f p)
  (setq p (vl-filename-mktemp "sld_ui" (getvar "TEMPPREFIX") ".dcl")
        f (open p "w"))
  (foreach line '(
    "sld_main : dialog {"
    "  label = \"Single Line Diagram\";"
    "  initial_focus = \"dbname\";"
    "  : row {"
    "    : column {"
    "      : boxed_radio_column {"
    "        label = \"Create\";"
    "        : radio_button { key = \"mode_db\"; label = \"Whole DB\"; }"
    "        : radio_button { key = \"mode_lt\"; label = \"Lighting stack only\"; }"
    "        : radio_button { key = \"mode_pw\"; label = \"Power stack only\"; }"
    "        : radio_button { key = \"mode_ac\"; label = \"Aircond stack only\"; }"
    "        : radio_button { key = \"mode_ad\"; label = \"MCCB/MCB set only\"; }"
    "      }"
    "      : boxed_column {"
    "        label = \"Board\";"
    "        : edit_box { key = \"dbname\"; label = \"DB name\"; edit_width = 16; }"
    "        : edit_box { key = \"loc\"; label = \"Location\"; edit_width = 16; }"
    "        : popup_list { key = \"poles\"; label = \"System\"; edit_width = 16; }"
    "        : edit_box { key = \"ka\"; label = \"Fault (kA)\"; edit_width = 16; }"
    "        : edit_box { key = \"ip\"; label = \"IP rating\"; edit_width = 16; }"
    "        : edit_box { key = \"demand\"; label = \"Max. Demand\"; edit_width = 16; }"
    "        : edit_box { key = \"cload\"; label = \"Conn. Load\"; edit_width = 16; }"
    "        : edit_box { key = \"src\"; label = \"Incoming from\"; edit_width = 16; }"
    "        : edit_box { key = \"cable\"; label = \"Cable note\"; edit_width = 16; }"
    "      }"
    "      : boxed_column {"
    "        label = \"Incoming breaker\";"
    "        : popup_list { key = \"inc_a\"; label = \"Size (A)\"; edit_width = 16; }"
    "        : radio_row {"
    "          : radio_button { key = \"inc_mcb\"; label = \"MCB\"; }"
    "          : radio_button { key = \"inc_mccb\"; label = \"MCCB\"; }"
    "        }"
    "      }"
    "      : boxed_column {"
    "        label = \"SPD\";"
    "        : toggle { key = \"spd_on\"; label = \"Include SPD\"; }"
    "        : popup_list { key = \"spd_ka\"; label = \"Rating (kA)\"; edit_width = 16; }"
    "      }"
    "    }"
    "    : column {"
    "      : boxed_column {"
    "        label = \"Lighting\";"
    "        : edit_box { key = \"lt_n\"; label = \"Outgoing nos\"; edit_width = 6; }"
    "        : popup_list { key = \"lt_a\"; label = \"Way MCB (A)\"; edit_width = 8; }"
    "        : popup_list { key = \"lt_f\"; label = \"Feeder (A)\"; edit_width = 8; }"
    "        : popup_list { key = \"lt_r\"; label = \"RCCB (mA)\"; edit_width = 8; }"
    "      }"
    "      : boxed_column {"
    "        label = \"Power\";"
    "        : edit_box { key = \"pw_n\"; label = \"Outgoing nos\"; edit_width = 6; }"
    "        : popup_list { key = \"pw_a\"; label = \"Way MCB (A)\"; edit_width = 8; }"
    "        : popup_list { key = \"pw_f\"; label = \"Feeder (A)\"; edit_width = 8; }"
    "        : popup_list { key = \"pw_r\"; label = \"RCCB (mA)\"; edit_width = 8; }"
    "      }"
    "      : boxed_column {"
    "        label = \"AC circuit\";"
    "        : toggle { key = \"ac_on\"; label = \"Include AC circuit\"; }"
    "        : edit_box { key = \"ac_n\"; label = \"Outgoing nos\"; edit_width = 6; }"
    "        : popup_list { key = \"ac_a\"; label = \"Way MCB (A)\"; edit_width = 8; }"
    "        : popup_list { key = \"ac_f\"; label = \"Feeder (A)\"; edit_width = 8; }"
    "        : popup_list { key = \"ac_r\"; label = \"RCCB (mA)\"; edit_width = 8; }"
    "      }"
    "      : boxed_column {"
    "        label = \"Additional at main busbar\";"
    "        : edit_box { key = \"ad_n\"; label = \"Nos\"; edit_width = 6; }"
    "        : popup_list { key = \"ad_a\"; label = \"Size (A)\"; edit_width = 8; }"
    "        : radio_row {"
    "          : radio_button { key = \"ad_mcb\"; label = \"MCB\"; }"
    "          : radio_button { key = \"ad_mccb\"; label = \"MCCB\"; }"
    "        }"
    "      }"
    "    }"
    "  }"
    "  : text { key = \"msg\"; width = 90; }"
    "  ok_cancel;"
    "}"
  )
    (write-line line f)
  )
  (close f)
  p
)

(defun sld-fill-pop (key lst idx)
  (start_list key)
  (foreach a lst (add_list a))
  (end_list)
  (set_tile key idx)
)

(defun sld-mode-key ()
  (cond
    ((= (get_tile "mode_lt") "1") "LT")
    ((= (get_tile "mode_pw") "1") "PW")
    ((= (get_tile "mode_ac") "1") "AC")
    ((= (get_tile "mode_ad") "1") "AD")
    (T "DB")
  )
)

(defun sld-en (keys on)
  (foreach k keys (mode_tile k (if on 0 1)))
)

(defun sld-sync (/ mode db)
  (setq mode (sld-mode-key)
        db (= mode "DB"))
  (sld-en '("dbname" "loc" "ka" "ip" "demand" "cload" "src" "cable"
            "inc_a" "inc_mcb" "inc_mccb" "spd_on") db)
  (mode_tile "spd_ka" (if (and db (= (get_tile "spd_on") "1")) 0 1))
  (sld-en '("lt_n" "lt_a" "lt_f" "lt_r") (or db (= mode "LT")))
  (sld-en '("pw_n" "pw_a" "pw_f" "pw_r") (or db (= mode "PW")))
  (mode_tile "ac_on" (if db 0 1))
  (sld-en '("ac_n" "ac_a" "ac_f" "ac_r")
          (or (= mode "AC") (and db (= (get_tile "ac_on") "1"))))
  (sld-en '("ad_n" "ad_a" "ad_mcb" "ad_mccb") (or db (= mode "AD")))
)

(defun sld-fill-dialog ()
  (set_tile "dbname" (sld-env "SLD_DBNAME" "DB-1"))
  (set_tile "loc" (sld-env "SLD_LOC" "GROUND FLOOR"))
  (set_tile "ka" (sld-env "SLD_KA" "10"))
  (set_tile "ip" (sld-env "SLD_IP" "IP21"))
  (set_tile "demand" (sld-env "SLD_DEMAND" "1.0kW"))
  (set_tile "cload" (sld-env "SLD_CLOAD" "2.0kW"))
  (set_tile "src" (sld-env "SLD_SRC" "TNB METER"))
  (set_tile "cable" (sld-env "SLD_CABLE" "4 x 16sq.mm Cu. CABLE & EARTH IN TRUNKING"))
  (set_tile "lt_n" (sld-env "SLD_LT_N" "6"))
  (set_tile "pw_n" (sld-env "SLD_PW_N" "4"))
  (set_tile "ac_n" (sld-env "SLD_AC_N" "2"))
  (set_tile "ad_n" (sld-env "SLD_AD_N" "1"))
  (set_tile "spd_on" (sld-env "SLD_SPD_ON" "1"))
  (set_tile "ac_on" (sld-env "SLD_AC_ON" "1"))
  (cond
    ((= (sld-env "SLD_MODE" "DB") "LT") (set_tile "mode_lt" "1"))
    ((= (sld-env "SLD_MODE" "DB") "PW") (set_tile "mode_pw" "1"))
    ((= (sld-env "SLD_MODE" "DB") "AC") (set_tile "mode_ac" "1"))
    ((= (sld-env "SLD_MODE" "DB") "AD") (set_tile "mode_ad" "1"))
    (T (set_tile "mode_db" "1"))
  )
  (if (= (sld-env "SLD_INC_TYPE" "MCCB") "MCB")
    (set_tile "inc_mcb" "1")
    (set_tile "inc_mccb" "1")
  )
  (if (= (sld-env "SLD_AD_TYPE" "MCB") "MCCB")
    (set_tile "ad_mccb" "1")
    (set_tile "ad_mcb" "1")
  )
  (sld-fill-pop "poles" *SLD:POL* (sld-index *SLD:POL* (sld-env "SLD_POLES" "TPN") "1"))
  (sld-fill-pop "inc_a" *SLD:AMPS* (sld-index *SLD:AMPS* (sld-env "SLD_INC_A" "63") "8"))
  (sld-fill-pop "spd_ka" *SLD:KAS* (sld-index *SLD:KAS* (sld-env "SLD_SPD_KA" "40") "2"))
  (sld-fill-pop "lt_a" *SLD:AMPS* (sld-index *SLD:AMPS* (sld-env "SLD_LT_A" "10") "1"))
  (sld-fill-pop "lt_f" *SLD:AMPS* (sld-index *SLD:AMPS* (sld-env "SLD_LT_F" "40") "6"))
  (sld-fill-pop "lt_r" *SLD:MAS* (sld-index *SLD:MAS* (sld-env "SLD_LT_R" "30") "1"))
  (sld-fill-pop "pw_a" *SLD:AMPS* (sld-index *SLD:AMPS* (sld-env "SLD_PW_A" "20") "3"))
  (sld-fill-pop "pw_f" *SLD:AMPS* (sld-index *SLD:AMPS* (sld-env "SLD_PW_F" "40") "6"))
  (sld-fill-pop "pw_r" *SLD:MAS* (sld-index *SLD:MAS* (sld-env "SLD_PW_R" "30") "1"))
  (sld-fill-pop "ac_a" *SLD:AMPS* (sld-index *SLD:AMPS* (sld-env "SLD_AC_A" "20") "3"))
  (sld-fill-pop "ac_f" *SLD:AMPS* (sld-index *SLD:AMPS* (sld-env "SLD_AC_F" "40") "6"))
  (sld-fill-pop "ac_r" *SLD:MAS* (sld-index *SLD:MAS* (sld-env "SLD_AC_R" "100") "2"))
  (sld-fill-pop "ad_a" *SLD:AMPS* (sld-index *SLD:AMPS* (sld-env "SLD_AD_A" "32") "5"))
  (set_tile "msg" "")
  (sld-sync)
)

(defun sld-remember (cfg)
  (foreach pair '(
    ("SLD_MODE" mode)
    ("SLD_DBNAME" dbname) ("SLD_LOC" loc) ("SLD_POLES" poles)
    ("SLD_KA" ka) ("SLD_IP" ip) ("SLD_DEMAND" demand) ("SLD_CLOAD" cload)
    ("SLD_SRC" src) ("SLD_CABLE" cable)
    ("SLD_INC_A" inc-a) ("SLD_INC_TYPE" inc-type)
    ("SLD_SPD_ON" spd-on) ("SLD_SPD_KA" spd-ka)
    ("SLD_LT_N" lt-n) ("SLD_LT_A" lt-a) ("SLD_LT_F" lt-f) ("SLD_LT_R" lt-r)
    ("SLD_PW_N" pw-n) ("SLD_PW_A" pw-a) ("SLD_PW_F" pw-f) ("SLD_PW_R" pw-r)
    ("SLD_AC_ON" ac-on) ("SLD_AC_N" ac-n) ("SLD_AC_A" ac-a) ("SLD_AC_F" ac-f) ("SLD_AC_R" ac-r)
    ("SLD_AD_N" ad-n) ("SLD_AD_A" ad-a) ("SLD_AD_TYPE" ad-type))
    (sld-putenv (car pair) (sld-str cfg (cadr pair)))
  )
)

(defun sld-on-ok (/ cfg lt pw ac ad mode ac-on)
  (setq lt (sld-nn (get_tile "lt_n") 24)
        pw (sld-nn (get_tile "pw_n") 24)
        ac (sld-nn (get_tile "ac_n") 24)
        ad (sld-nn (get_tile "ad_n") 12)
        mode (sld-mode-key)
        ac-on (get_tile "ac_on"))
  (cond
    ((or (null lt) (null pw) (null ac) (null ad))
     (set_tile "msg" "Outgoing numbers must be whole numbers (lighting/power/AC 0-24, additional 0-12)."))
    ((and (= mode "LT") (= lt 0))
     (set_tile "msg" "Lighting stack needs at least 1 outgoing."))
    ((and (= mode "PW") (= pw 0))
     (set_tile "msg" "Power stack needs at least 1 outgoing."))
    ((and (= mode "AC") (= ac 0))
     (set_tile "msg" "Aircond stack needs at least 1 outgoing."))
    ((and (= mode "AD") (= ad 0))
     (set_tile "msg" "MCCB/MCB set needs at least 1 outgoing."))
    (T
     (if (/= mode "DB")
       (progn
         (if (/= mode "LT") (setq lt 0))
         (if (/= mode "PW") (setq pw 0))
         (cond
           ((= mode "AC") (setq ac-on "1"))
           (T (setq ac 0 ac-on "0"))
         )
         (if (/= mode "AD") (setq ad 0))
       )
     )
     (setq cfg (list
       (cons 'mode mode)
       (cons 'dbname (sld-trim (get_tile "dbname")))
       (cons 'loc (sld-trim (get_tile "loc")))
       (cons 'poles (sld-nth *SLD:POL* (atoi (get_tile "poles")) "TPN"))
       (cons 'ka (sld-trim (get_tile "ka")))
       (cons 'ip (sld-trim (get_tile "ip")))
       (cons 'demand (sld-trim (get_tile "demand")))
       (cons 'cload (sld-trim (get_tile "cload")))
       (cons 'src (sld-trim (get_tile "src")))
       (cons 'cable (sld-trim (get_tile "cable")))
       (cons 'inc-a (sld-nth *SLD:AMPS* (atoi (get_tile "inc_a")) "63"))
       (cons 'inc-type (if (= (get_tile "inc_mcb") "1") "MCB" "MCCB"))
       (cons 'spd-on (get_tile "spd_on"))
       (cons 'spd-ka (sld-nth *SLD:KAS* (atoi (get_tile "spd_ka")) "40"))
       (cons 'lt-n lt)
       (cons 'lt-a (sld-nth *SLD:AMPS* (atoi (get_tile "lt_a")) "10"))
       (cons 'lt-f (sld-nth *SLD:AMPS* (atoi (get_tile "lt_f")) "40"))
       (cons 'lt-r (sld-nth *SLD:MAS* (atoi (get_tile "lt_r")) "30"))
       (cons 'pw-n pw)
       (cons 'pw-a (sld-nth *SLD:AMPS* (atoi (get_tile "pw_a")) "20"))
       (cons 'pw-f (sld-nth *SLD:AMPS* (atoi (get_tile "pw_f")) "40"))
       (cons 'pw-r (sld-nth *SLD:MAS* (atoi (get_tile "pw_r")) "30"))
       (cons 'ac-on ac-on)
       (cons 'ac-n (if (= ac-on "1") ac 0))
       (cons 'ac-a (sld-nth *SLD:AMPS* (atoi (get_tile "ac_a")) "20"))
       (cons 'ac-f (sld-nth *SLD:AMPS* (atoi (get_tile "ac_f")) "40"))
       (cons 'ac-r (sld-nth *SLD:MAS* (atoi (get_tile "ac_r")) "100"))
       (cons 'ad-n ad)
       (cons 'ad-a (sld-nth *SLD:AMPS* (atoi (get_tile "ad_a")) "32"))
       (cons 'ad-type (if (= (get_tile "ad_mccb") "1") "MCCB" "MCB"))
     ))
     (setq *SLD:CFG* cfg)
     (sld-remember cfg)
     (done_dialog 1)
    )
  )
)

(defun sld-dialog (/ p id rc)
  (setq p (sld-write-dcl)
        id (load_dialog p))
  (if (or (null id) (< id 0))
    (progn (princ "\nCannot load the SLD dialog.") nil)
    (progn
      (if (not (new_dialog "sld_main" id))
        (progn
          (unload_dialog id)
          (princ "\nCannot open the SLD dialog.")
          nil
        )
        (progn
          (sld-fill-dialog)
          (action_tile "accept" "(sld-on-ok)")
          (action_tile "cancel" "(done_dialog 0)")
          (action_tile "spd_on" "(sld-sync)")
          (action_tile "ac_on" "(sld-sync)")
          (action_tile "mode_db" "(sld-sync)")
          (action_tile "mode_lt" "(sld-sync)")
          (action_tile "mode_pw" "(sld-sync)")
          (action_tile "mode_ac" "(sld-sync)")
          (action_tile "mode_ad" "(sld-sync)")
          (setq rc (start_dialog))
          (unload_dialog id)
          (if (= rc 1) *SLD:CFG* nil)
        )
      )
    )
  )
)

(defun c:SLD (/ cfg pt)
  (setq cfg (sld-dialog))
  (if cfg
    (progn
      (setq pt (getpoint
                 (if (member (strcase (sld-str cfg 'mode)) '("LT" "PW" "AC" "AD"))
                   "\nPick the bus connection for the outgoing stack: "
                   "\nPick the incoming point (bottom of the diagram): ")))
      (if pt
        (sld-draw cfg (trans pt 1 0))
        (princ "\nCancelled.")
      )
    )
  )
  (princ)
)

(princ "\nSingle Line Diagram loaded. Type SLD to run.")
(princ)
