;;; =========================================================================
;;; SMART MULTI-ROOM LED LIGHTING LAYOUT GENERATOR (FAST v9 + BLOCK PICKER)
;;; Command Name: LIGHTLAYOUT
;;; =========================================================================
;;; v9 fixes:
;;;   - Removed absolute-size linear-mode trigger that forced single-row
;;;     layouts in small rooms. Linear mode now triggers ONLY on aspect
;;;     ratio > 2.5 (or user-forced).
;;;   - Vertex extraction and point-in-polygon now work entirely in UCS,
;;;     matching the candidate point space. Previously, WCS verts vs UCS
;;;     points caused rejections in rotated UCS, producing single-row.
;;;   - Removed now-redundant 4-vertex special case (generic loop handles
;;;     all shapes: 4-vertex rectangles, N-vertex polygons, circle/ellipse
;;;     bbox corners).
;;; =========================================================================

(vl-load-com)

(setq *LL:MAX-FIXTURES-PER-ROOM* 2000)
(setq *LL:CFG-FILE* (strcat (getenv "TEMP") "\\lightlayout.cfg"))

;;; -------------------------------------------------------------------------
;;; Small helpers
;;; -------------------------------------------------------------------------
(defun LL:IsStr (x)
  (and x (= (type x) 'STR) (> (strlen x) 0))
)

(defun LL:FindChar (ch s / n i c)
  (setq n (strlen s) i 1)
  (while (and (<= i n) (not c))
    (if (= (substr s i 1) ch)
      (setq c (1- i)))
    (setq i (1+ i)))
  c
)

(defun LL:IsValidBlockName (bname / tbl)
  (if (LL:IsStr bname)
    (progn
      (setq tbl (tblsearch "BLOCK" bname))
      (and tbl (= (logand (cdr (assoc 70 tbl)) 1) 0) (/= (substr bname 1 1) "*")))
    nil
  )
)

;;; -------------------------------------------------------------------------
;;; Pick an existing block from the drawing (by entity pick or name input)
;;; Returns valid block name string or nil if cancelled.
;;; -------------------------------------------------------------------------
(defun LL:PickLuminaireBlock (cur_blk / pick_res ent elist bname typed)
  (setq bname nil)
  (while (not bname)
    (initget "Name")
    (setq pick_res (entsel "\nSelect existing luminaire block in drawing or [Name]: "))
    (cond
      ((null pick_res)
       ;; User pressed Enter or cancelled; offer direct block name prompt
       (setq typed (getstring T (strcat "\nEnter block name <"
                                        (if (LL:IsStr cur_blk) cur_blk "LE-downlight")
                                        ">: ")))
       (cond
         ((null typed) (setq bname 'CANCEL))
         ((= typed "")
          (if (LL:IsValidBlockName cur_blk)
            (setq bname cur_blk)
            (princ "\n[LIGHTLAYOUT] Current default block is not defined in drawing.")))
         ((LL:IsValidBlockName typed)
          (setq bname (cdr (assoc 2 (tblsearch "BLOCK" typed)))))
         (t
          (princ (strcat "\n[LIGHTLAYOUT] Block \"" typed "\" not found in drawing.")))))
      ((= pick_res "Name")
       (setq typed (getstring T "\nEnter block name: "))
       (cond
         ((null typed) (setq bname 'CANCEL))
         ((= typed "") (princ "\n[LIGHTLAYOUT] Block name cannot be empty."))
         ((LL:IsValidBlockName typed)
          (setq bname (cdr (assoc 2 (tblsearch "BLOCK" typed)))))
         (t
          (princ (strcat "\n[LIGHTLAYOUT] Block \"" typed "\" not found in drawing.")))))
      (T
       (setq ent (car pick_res)
             elist (entget ent))
       (if (= (cdr (assoc 0 elist)) "INSERT")
         (progn
           (setq typed (cdr (assoc 2 elist)))
           ;; Handle dynamic blocks by checking effective block name if available
           (if (vlax-property-available-p (vlax-ename->vla-object ent) "EffectiveName")
             (setq typed (vla-get-EffectiveName (vlax-ename->vla-object ent))))
           (if (LL:IsValidBlockName typed)
             (setq bname typed)
             (princ (strcat "\n[LIGHTLAYOUT] Selected block \"" typed "\" is not valid for placement."))))
         (princ "\n[LIGHTLAYOUT] Selected object is not a block reference. Try again."))))
  )
  (if (= bname 'CANCEL) nil bname)
)

;;; -------------------------------------------------------------------------
;;; Config load / save
;;; -------------------------------------------------------------------------
(defun LL:SaveCfg (cfg_lst / f kv k v)
  (setq f (open *LL:CFG-FILE* "w"))
  (if f
    (progn
      (foreach kv cfg_lst
        (if (and (listp kv) (car kv) (cadr kv))
          (progn
            (setq k (car kv) v (cadr kv))
            (if (and (LL:IsStr k) (LL:IsStr v))
              (write-line (strcat k "=" v) f)))))
      (close f)))
)

(defun LL:LoadCfg ( / f line pos key val result)
  (setq result '())
  (if (findfile *LL:CFG-FILE*)
    (progn
      (setq f (open *LL:CFG-FILE* "r"))
      (if f
        (progn
          (while (setq line (read-line f))
            (if (LL:IsStr line)
              (progn
                (setq pos (LL:FindChar "=" line))
                (if (and pos (> pos 0))
                  (progn
                    (setq key (substr line 1 pos)
                          val (substr line (+ pos 2)))
                    (if (and (LL:IsStr key) (LL:IsStr val))
                      (setq result (cons (cons key val) result))))))))
          (close f)))))
  result
)

(defun LL:CfgGet (key default cfg / kv)
  (setq kv (assoc key cfg))
  (if kv (cdr kv) default)
)

;;; -------------------------------------------------------------------------
;;; Main command
;;; -------------------------------------------------------------------------
(defun c:LIGHTLAYOUT ( / *error* fname f dcl_id result loop_done picked_blk sel ent elist
                         area area_m2 bbox minp maxp width height ftype fmode arr_mode
                         orient fit_lum req_lux room_h off_x off_y sp_x sp_y UF MF
                         total_lum total_fixtures rows cols dx dy start_x start_y i j
                         px py pt_wcs pt_ucs blk_name blk_angle k num_ents undo_started
                         cfg verts def_ftype def_custblk def_fmode def_arrmode def_orient
                         def_hgt def_lum def_lux def_offx def_offy def_spx def_spy
                         old_regen old_blip old_cmdecho inserts)

  (setq undo_started nil)
  (setvar "INSUNITS" 4)

  (setq cfg (LL:LoadCfg))
  (setq def_ftype   (LL:CfgGet "ftype"   "0"            cfg))
  (setq def_custblk (LL:CfgGet "custblk" "LE-downlight" cfg))
  (setq def_fmode   (LL:CfgGet "fmode"   "1"            cfg))
  (setq def_arrmode (LL:CfgGet "arrmode" "0"            cfg))
  (setq def_orient  (LL:CfgGet "orient"  "0"            cfg))
  (setq def_hgt     (LL:CfgGet "hgt"     "2.8"          cfg))
  (setq def_lum     (LL:CfgGet "lum"     "1200"         cfg))
  (setq def_lux     (LL:CfgGet "lux"     "500"          cfg))
  (setq def_offx    (LL:CfgGet "offx"    "600"          cfg))
  (setq def_offy    (LL:CfgGet "offy"    "600"          cfg))
  (setq def_spx     (LL:CfgGet "spx"     "1800"         cfg))
  (setq def_spy     (LL:CfgGet "spy"     "1800"         cfg))

  (defun *error* (msg)
    (if (and dcl_id (> dcl_id 0))
      (progn (unload_dialog dcl_id) (setq dcl_id nil)))
    (if (and fname (findfile fname))
      (vl-file-delete fname))
    (if undo_started
      (vl-catch-all-apply 'vla-EndUndoMark (list (vla-get-activedocument (vlax-get-acad-object)))))
    (if old_regen    (setvar "REGENMODE" old_regen))
    (if old_blip     (setvar "BLIPMODE"  old_blip))
    (if old_cmdecho  (setvar "CMDECHO"   old_cmdecho))
    (cond
      ((not msg) (princ))
      ((member msg '("Function cancelled" "quit / exit abort" "console break"))
       (princ "\n[LIGHTLAYOUT] Command cancelled by user."))
      (t (princ (strcat "\n[LIGHTLAYOUT] Error: " msg)))
    )
    (princ)
  )

  (LL:CreateBlocks)

  (princ "\nSelect closed Polylines, Rectangles, or Polygons: ")
  (setq sel (ssget '((0 . "LWPOLYLINE,POLYLINE,CIRCLE,ELLIPSE"))))
  (if (not sel)
    (progn (princ "\nNo valid closed shape selected.") (exit))
  )

  ;; ---- DCL ----
  (setq fname (vl-filename-mktemp "light_dialog.dcl"))
  (setq f (open fname "w"))
  (write-line "light_layout_dialog : dialog {" f)
  (write-line "  label = \"Smart Multi-Room Lighting Layout (UCS Aligned)\";" f)
  (write-line "  : boxed_column {" f)
  (write-line "    label = \"1. Select Fitting Type\";" f)
  (write-line "    children_alignment = top;" f)
  (write-line "    : popup_list {" f)
  (write-line "      key = \"cb_ftype\";" f)
  (write-line "      list = \"LED Downlight (R150mm)\\nLED Panel 600x600 (LE-4x4)\\nLED Panel 600x1200 (LE-2x4)\\n1x1200mm T8 LED Batten (LE-1x4)\\n1x600mm T8 LED Batten (LE-1x2)\\nCustom Block (Picked from Drawing)\";" f)
  (write-line "      value = \"0\";" f)
  (write-line "    }" f)
  (write-line "    : row {" f)
  (write-line "      : edit_box { label = \"Block Name:\"; key = \"eb_custblk\"; value = \"LE-downlight\"; edit_width = 18; }" f)
  (write-line "      : button { key = \"btn_pickblk\"; label = \"Pick Block...\"; fixed_width = true; width = 14; }" f)
  (write-line "    }" f)
  (write-line "    : popup_list {" f)
  (write-line "      label = \"Fitting Orientation (2x4, Battens & Custom):\";" f)
  (write-line "      key = \"cb_orient\";" f)
  (write-line "      list = \"Auto (Match room long side)\\nHorizontal\\nVertical\";" f)
  (write-line "      value = \"0\";" f)
  (write-line "    }" f)
  (write-line "  }" f)
  (write-line "  : boxed_column {" f)
  (write-line "    label = \"2. Calculation & Arrangement Method\";" f)
  (write-line "    children_alignment = top;" f)
  (write-line "    : radio_button { label = \"Lux Estimation Method (Lumen Formula)\"; key = \"rb_est\"; value = \"1\"; }" f)
  (write-line "    : radio_button { label = \"Manual Grid Setup (Offsets & Spacing)\"; key = \"rb_man\"; value = \"0\"; }" f)
  (write-line "    : popup_list {" f)
  (write-line "      label = \"Arrangement Mode:\";" f)
  (write-line "      key = \"cb_arrmode\";" f)
  (write-line "      list = \"Auto-Detect (Linear if Aspect > 2.5)\\nForce Grid Array\\nForce Single Line (Linear)\";" f)
  (write-line "      value = \"0\";" f)
  (write-line "    }" f)
  (write-line "  }" f)
  (write-line "  : boxed_column {" f)
  (write-line "    label = \"3. Room & Estimation Parameters\";" f)
  (write-line "    children_alignment = top;" f)
  (write-line "    : edit_box { label = \"Room Height (m):\"; key = \"eb_hgt\"; value = \"2.8\"; }" f)
  (write-line "    : edit_box { label = \"Fixture Output (Lumens):\"; key = \"eb_lum\"; value = \"1200\"; }" f)
  (write-line "    : edit_box { label = \"Target Light Level (Lux):\"; key = \"eb_lux\"; value = \"500\"; }" f)
  (write-line "  }" f)
  (write-line "  : boxed_column {" f)
  (write-line "    label = \"4. Manual Setup Settings (mm)\";" f)
  (write-line "    children_alignment = top;" f)
  (write-line "    : edit_box { label = \"Border Offset X (mm):\"; key = \"eb_offx\"; value = \"600\"; }" f)
  (write-line "    : edit_box { label = \"Border Offset Y (mm):\"; key = \"eb_offy\"; value = \"600\"; }" f)
  (write-line "    : edit_box { label = \"Spacing X (mm):\"; key = \"eb_spx\"; value = \"1800\"; }" f)
  (write-line "    : edit_box { label = \"Spacing Y (mm)\"; key = \"eb_spy\"; value = \"1800\"; }" f)
  (write-line "  }" f)
  (write-line "  : row {" f)
  (write-line "    : button { key = \"btn_reset\"; label = \"Reset Defaults\"; }" f)
  (write-line "    ok_cancel;" f)
  (write-line "  }" f)
  (write-line "}" f)
  (close f)

  (setq loop_done nil
        result 0)

  (while (not loop_done)
    (setq dcl_id (load_dialog fname))
    (if (not (new_dialog "light_layout_dialog" dcl_id)) (exit))

    (set_tile "cb_ftype"   def_ftype)
    (set_tile "eb_custblk" def_custblk)
    (set_tile "rb_est"     def_fmode)
    (set_tile "rb_man"     (if (= def_fmode "1") "0" "1"))
    (set_tile "cb_arrmode" def_arrmode)
    (set_tile "cb_orient"  def_orient)
    (set_tile "eb_hgt"     def_hgt)
    (set_tile "eb_lum"     def_lum)
    (set_tile "eb_lux"     def_lux)
    (set_tile "eb_offx"    def_offx)
    (set_tile "eb_offy"    def_offy)
    (set_tile "eb_spx"     def_spx)
    (set_tile "eb_spy"     def_spy)

    (if (= def_ftype "5")
      (progn
        (mode_tile "eb_custblk" 0)
        (mode_tile "btn_pickblk" 0)
        (mode_tile "cb_orient" 0))
      (progn
        (mode_tile "eb_custblk" 1)
        (mode_tile "btn_pickblk" 1)
        (if (or (= def_ftype "0") (= def_ftype "1"))
          (mode_tile "cb_orient" 1)
          (mode_tile "cb_orient" 0))))

    (action_tile "cb_ftype"
      "(progn
         (cond
           ((= $value \"0\") (set_tile \"eb_lum\" \"1200\"))
           ((= $value \"1\") (set_tile \"eb_lum\" \"3600\"))
           ((= $value \"2\") (set_tile \"eb_lum\" \"7200\"))
           ((= $value \"3\") (set_tile \"eb_lum\" \"1800\"))
           ((= $value \"4\") (set_tile \"eb_lum\" \"900\")))
         (if (= $value \"5\")
           (progn
             (mode_tile \"eb_custblk\" 0)
             (mode_tile \"btn_pickblk\" 0)
             (mode_tile \"cb_orient\" 0))
           (progn
             (mode_tile \"eb_custblk\" 1)
             (mode_tile \"btn_pickblk\" 1)
             (if (or (= $value \"0\") (= $value \"1\"))
               (mode_tile \"cb_orient\" 1)
               (mode_tile \"cb_orient\" 0)))))")

    (action_tile "btn_pickblk"
      "(progn
         (setq def_ftype   (get_tile \"cb_ftype\")
               def_custblk (get_tile \"eb_custblk\")
               def_orient  (get_tile \"cb_orient\")
               def_fmode   (get_tile \"rb_est\")
               def_arrmode (get_tile \"cb_arrmode\")
               def_hgt     (get_tile \"eb_hgt\")
               def_lum     (get_tile \"eb_lum\")
               def_lux     (get_tile \"eb_lux\")
               def_offx    (get_tile \"eb_offx\")
               def_offy    (get_tile \"eb_offy\")
               def_spx     (get_tile \"eb_spx\")
               def_spy     (get_tile \"eb_spy\"))
         (done_dialog 2))")

    (action_tile "btn_reset"
      "(progn
         (set_tile \"cb_ftype\"   \"0\")
         (set_tile \"eb_custblk\" \"LE-downlight\")
         (set_tile \"cb_orient\"  \"0\")
         (set_tile \"rb_est\"     \"1\")
         (set_tile \"rb_man\"     \"0\")
         (set_tile \"cb_arrmode\" \"0\")
         (set_tile \"eb_hgt\"     \"2.8\")
         (set_tile \"eb_lum\"     \"1200\")
         (set_tile \"eb_lux\"     \"500\")
         (set_tile \"eb_offx\"    \"600\")
         (set_tile \"eb_offy\"    \"600\")
         (set_tile \"eb_spx\"     \"1800\")
         (set_tile \"eb_spy\"     \"1800\")
         (mode_tile \"eb_custblk\" 1)
         (mode_tile \"btn_pickblk\" 1)
         (mode_tile \"cb_orient\" 1))")

    (action_tile "accept"
      "(setq ftype     (get_tile \"cb_ftype\")
             def_custblk (get_tile \"eb_custblk\")
             orient    (get_tile \"cb_orient\")
             fmode     (get_tile \"rb_est\")
             arr_mode  (get_tile \"cb_arrmode\")
             room_h    (atof (get_tile \"eb_hgt\"))
             fit_lum   (atof (get_tile \"eb_lum\"))
             req_lux   (atof (get_tile \"eb_lux\"))
             off_x     (atof (get_tile \"eb_offx\"))
             off_y     (atof (get_tile \"eb_offy\"))
             sp_x      (atof (get_tile \"eb_spx\"))
             sp_y      (atof (get_tile \"eb_spy\")))
       (done_dialog 1)")

    (action_tile "cancel" "(done_dialog 0)")

    (setq result (start_dialog))
    (unload_dialog dcl_id)
    (setq dcl_id nil)

    (cond
      ((= result 2)
       (setq picked_blk (LL:PickLuminaireBlock def_custblk))
       (if picked_blk
         (progn
           (setq def_custblk picked_blk)
           (setq def_ftype "5")
           (princ (strcat "\n[LIGHTLAYOUT] Selected block: " def_custblk)))))
      (T
       (setq loop_done T)))
  )

  (vl-file-delete fname)

  (if (= result 1)
    (progn
      (LL:SaveCfg
        (list
          (list "ftype"   ftype)
          (list "custblk" def_custblk)
          (list "fmode"   fmode)
          (list "arrmode" arr_mode)
          (list "orient"  orient)
          (list "hgt"     (rtos room_h  2 4))
          (list "lum"     (rtos fit_lum 2 4))
          (list "lux"     (rtos req_lux 2 4))
          (list "offx"    (rtos off_x   2 4))
          (list "offy"    (rtos off_y   2 4))
          (list "spx"     (rtos sp_x    2 4))
          (list "spy"     (rtos sp_y    2 4))))

      (setq blk_name
        (cond
          ((= ftype "0") "LE-downlight")
          ((= ftype "1") "LE-4x4")
          ((= ftype "2") "LE-2x4")
          ((= ftype "3") "LE-1x4")
          ((= ftype "4") "LE-1x2")
          ((= ftype "5")
           (if (LL:IsValidBlockName def_custblk)
             (cdr (assoc 2 (tblsearch "BLOCK" def_custblk)))
             "LE-downlight"))
          (t "LE-downlight")))

      (if (not (LL:IsValidBlockName blk_name))
        (progn
          (princ (strcat "\n[LIGHTLAYOUT] Block \"" blk_name "\" unavailable; falling back to LE-downlight."))
          (setq blk_name "LE-downlight")))

      (setq old_regen   (getvar "REGENMODE")
            old_blip    (getvar "BLIPMODE")
            old_cmdecho (getvar "CMDECHO"))
      (setvar "REGENMODE" 0)
      (setvar "BLIPMODE"  0)
      (setvar "CMDECHO"   0)

      (vla-StartUndoMark (vla-get-activedocument (vlax-get-acad-object)))
      (setq undo_started T)

      (setq k 0
            num_ents (sslength sel))

      (while (< k num_ents)
        (setq ent (ssname sel k))
        (setq elist (entget ent))

        (setq bbox (LL:GetUCSBoundingBox ent))
        (setq minp (car bbox)
              maxp (cadr bbox)
              width  (abs (- (car maxp)  (car minp)))
              height (abs (- (cadr maxp) (cadr minp))))

        (setq area (LL:GetArea ent elist))
        (if (not (numberp area)) (setq area 0.0))
        (setq area_m2 (/ area 1000000.0))

        ;; Rotation for this room
        (setq blk_angle 0.0)
        (if (or (= ftype "2") (= ftype "3") (= ftype "4") (= ftype "5"))
          (cond
            ((= orient "1") (setq blk_angle 0.0))
            ((= orient "2") (setq blk_angle (/ pi 2.0)))
            (t (if (> width height)
                 (setq blk_angle 0.0)
                 (setq blk_angle (/ pi 2.0))))))

        (setq cols 0 rows 0)

        (if (= fmode "1")
          (progn
            (setq UF (cond
                       ((<= room_h 2.5) 0.70)
                       ((<= room_h 3.2) 0.65)
                       ((<= room_h 4.0) 0.58)
                       (t 0.50))
                  MF 0.80)

            (if (or (<= fit_lum 0.0) (<= area_m2 0.0))
              (setq total_fixtures 1)
              (progn
                (setq total_lum (/ (* req_lux area_m2) (* UF MF)))
                (setq total_fixtures (fix (1+ (/ total_lum fit_lum))))
                (if (< total_fixtures 1) (setq total_fixtures 1))
                (if (> total_fixtures *LL:MAX-FIXTURES-PER-ROOM*)
                  (progn
                    (princ (strcat "\n[LIGHTLAYOUT] Room needs "
                                   (itoa total_fixtures)
                                   " fixtures - capping at "
                                   (itoa *LL:MAX-FIXTURES-PER-ROOM*) "."))
                    (setq total_fixtures *LL:MAX-FIXTURES-PER-ROOM*)))
              )
            )

            ;; *** LINEAR MODE NOW TRIGGERS ONLY ON ASPECT RATIO ***
            (if (or (= arr_mode "2")
                    (and (= arr_mode "0")
                         (or (and (> height 0.0) (> (/ width height) 2.5))
                             (and (> width 0.0)  (> (/ height width) 2.5)))))
              (if (>= width height)
                (setq cols total_fixtures rows 1)
                (setq cols 1 rows total_fixtures))
              (progn
                (setq cols (fix (max 1 (sqrt (* total_fixtures (/ width (max height 1.0)))))))
                (setq rows (fix (max 1 (/ total_fixtures (max cols 1))))))
            )

            (if (< cols 1) (setq cols 1))
            (if (< rows 1) (setq rows 1))

            (setq dx (/ width cols)
                  dy (/ height rows)
                  start_x (+ (car minp) (/ dx 2.0))
                  start_y (+ (cadr minp) (/ dy 2.0)))
          )
          (progn
            (if (<= sp_x 0.0) (setq sp_x 1.0))
            (if (<= sp_y 0.0) (setq sp_y 1.0))
            (if (= arr_mode "2")
              (if (>= width height)
                (progn
                  (setq dx sp_x dy height
                        start_x (+ (car minp) off_x)
                        start_y (+ (cadr minp) (/ height 2.0))
                        cols (fix (1+ (/ (- width (* 2 off_x)) dx)))
                        rows 1))
                (progn
                  (setq dx width dy sp_y
                        start_x (+ (car minp) (/ width 2.0))
                        start_y (+ (cadr minp) off_y)
                        cols 1
                        rows (fix (1+ (/ (- height (* 2 off_y)) dy))))))
              (progn
                (setq dx sp_x dy sp_y
                      start_x (+ (car minp) off_x)
                      start_y (+ (cadr minp) off_y)
                      cols (fix (1+ (/ (- width (* 2 off_x)) dx)))
                      rows (fix (1+ (/ (- height (* 2 off_y)) dy)))))
            )
            (if (< cols 1) (setq cols 1))
            (if (< rows 1) (setq rows 1))

            (if (> (* cols rows) *LL:MAX-FIXTURES-PER-ROOM*)
              (progn
                (princ (strcat "\n[LIGHTLAYOUT] Manual grid "
                               (itoa cols) "x" (itoa rows)
                               " exceeds cap - clamping."))
                (if (>= cols rows)
                  (setq rows (max 1 (fix (/ *LL:MAX-FIXTURES-PER-ROOM* cols))))
                  (setq cols (max 1 (fix (/ *LL:MAX-FIXTURES-PER-ROOM* rows)))))
              )
            )
          )
        )

        ;; ---- UCS vertex list for this entity ----
        (setq verts (LL:GetUCSVerts ent elist))

        ;; ---- Build all INSERTs ----
        (setq inserts '())
        (setq i 0)
        (while (< i cols)
          (setq j 0)
          (while (< j rows)
            (setq px (+ start_x (* i dx))
                  py (+ start_y (* j dy))
                  pt_ucs (list px py 0.0))

            (if (LL:IsPointInsideFast pt_ucs verts)
              (setq inserts (cons (trans pt_ucs 1 0) inserts)))
            (setq j (1+ j))
          )
          (setq i (1+ i))
        )

        (foreach p inserts
          (entmake
            (list
              '(0 . "INSERT")
              (cons 2 blk_name)
              (cons 10 p)
              '(41 . 1.0)
              '(42 . 1.0)
              '(43 . 1.0)
              (cons 50 blk_angle)
            )
          )
        )

        (setq k (1+ k))
      )

      (vla-EndUndoMark (vla-get-activedocument (vlax-get-acad-object)))
      (setq undo_started nil)

      (setvar "REGENMODE" old_regen)
      (setvar "BLIPMODE"  old_blip)
      (setvar "CMDECHO"   old_cmdecho)

      (princ (strcat "\n[LIGHTLAYOUT] Placed layouts across " (itoa num_ents) " boundary(ies) using block \"" blk_name "\"."))
    )
    (princ "\n[LIGHTLAYOUT] Layout generation cancelled.")
  )
  (princ)
)

;;; =========================================================================
;;; FAST HELPERS
;;; =========================================================================

;;; Extract UCS vertices from entity. One pass over entget.
;;; Returns list of (x y) in the current UCS.
;;; For CIRCLE/ELLIPSE, returns 4 corners of the UCS bounding box
;;; (approximation, sufficient for layout containment).
(defun LL:GetUCSVerts (ent elist / typ pts c r cen maj ratio a b)
  (if (not elist) (setq elist (entget ent)))
  (setq typ (cdr (assoc 0 elist)))
  (cond
    ((or (= typ "LWPOLYLINE") (= typ "POLYLINE"))
     (setq pts nil)
     (foreach item elist
       (if (= (car item) 10)
         (setq pts (cons (trans (cdr item) 0 1) pts))))
     (reverse pts))
    ((= typ "CIRCLE")
     (setq c (trans (cdr (assoc 10 elist)) 0 1)
           r (cdr (assoc 40 elist)))
     (list (list (- (car c) r) (- (cadr c) r))
           (list (+ (car c) r) (- (cadr c) r))
           (list (+ (car c) r) (+ (cadr c) r))
           (list (- (car c) r) (+ (cadr c) r))))
    ((= typ "ELLIPSE")
     (setq cen   (trans (cdr (assoc 10 elist)) 0 1)
           maj   (cdr (assoc 11 elist))
           ratio (cdr (assoc 40 elist))
           a     (sqrt (+ (* (car maj) (car maj)) (* (cadr maj) (cadr maj)))))
     (list (list (- (car cen) a) (- (cadr cen) a))
           (list (+ (car cen) a) (- (cadr cen) a))
           (list (+ (car cen) a) (+ (cadr cen) a))
           (list (- (car cen) a) (+ (cadr cen) a))))
    (t nil))
)

;;; Fast point-in-polygon. pt and verts both in UCS.
(defun LL:IsPointInsideFast (pt verts / xi yi cnt p1 p2 dy x edges)
  (if (or (null verts) (< (length verts) 3))
    nil
    (progn
      (setq xi (car pt) yi (cadr pt)
            cnt 0
            edges verts)
      (while edges
        (setq p1 (car edges)
              p2 (if (cdr edges) (cadr edges) (car verts)))
        (setq dy (- (cadr p2) (cadr p1)))
        (if (/= dy 0.0)
          (if (or (and (> (cadr p1) yi) (<= (cadr p2) yi))
                  (and (> (cadr p2) yi) (<= (cadr p1) yi)))
            (progn
              (setq x (+ (car p1)
                         (/ (* (- yi (cadr p1)) (- (car p2) (car p1))) dy)))
              (if (> x xi) (setq cnt (1+ cnt))))))
        (setq edges (cdr edges)))
      (= (rem cnt 2) 1)))
)

;;; =========================================================================
;;; HELPER: UCS-ALIGNED BOUNDING BOX
;;; =========================================================================
(defun LL:GetUCSBoundingBox (ent / obj minp maxp pts xs ys)
  (setq obj (vlax-ename->vla-object ent))
  (vla-getboundingbox obj 'minp 'maxp)
  (setq minp (vlax-safearray->list minp)
        maxp (vlax-safearray->list maxp))
  (setq pts (list
              (trans minp 0 1)
              (trans (list (car maxp) (cadr minp) (caddr minp)) 0 1)
              (trans maxp 0 1)
              (trans (list (car minp) (cadr maxp) (caddr minp)) 0 1)))
  (setq xs (mapcar 'car pts)
        ys (mapcar 'cadr pts))
  (list (list (apply 'min xs) (apply 'min ys) 0.0)
        (list (apply 'max xs) (apply 'max ys) 0.0))
)

;;; =========================================================================
;;; HELPER: SAFE AREA (mm²)
;;; =========================================================================
(defun LL:GetArea (ent elist / typ res)
  (if (not elist) (setq elist (entget ent)))
  (setq typ (cdr (assoc 0 elist)))
  (cond
    ((= typ "CIRCLE")
     (let ((r (cdr (assoc 40 elist))))
       (* pi r r)))
    ((= typ "ELLIPSE")
     (let* ((maj (cdr (assoc 11 elist)))
            (a   (sqrt (+ (* (car maj) (car maj)) (* (cadr maj) (cadr maj)))))
            (ratio (cdr (assoc 40 elist)))
            (b   (* a ratio)))
       (* pi a b)))
    (t
     (setq res (vl-catch-all-apply
                 '(lambda ()
                    (vla-get-area (vlax-ename->vla-object ent)))))
     (if (vl-catch-all-error-p res) 0.0 res))
  )
)

;;; =========================================================================
;;; HELPER: CREATE DEFAULT BLOCKS (mm)
;;; =========================================================================
(defun LL:CreateBlocks ()
  (if (not (tblsearch "BLOCK" "LE-downlight"))
    (progn
      (entmake '((0 . "BLOCK") (2 . "LE-downlight") (70 . 0) (10 0.0 0.0 0.0)))
      (entmake '((0 . "CIRCLE") (8 . "0") (10 0.0 0.0 0.0) (40 . 150.0)))
      (entmake '((0 . "LINE") (8 . "0") (10 -150.0 0.0 0.0) (11 150.0 0.0 0.0)))
      (entmake '((0 . "LINE") (8 . "0") (10 0.0 -150.0 0.0) (11 0.0 150.0 0.0)))
      (entmake '((0 . "ENDBLK")))))

  (if (not (tblsearch "BLOCK" "LE-4x4"))
    (progn
      (entmake '((0 . "BLOCK") (2 . "LE-4x4") (70 . 0) (10 0.0 0.0 0.0)))
      (entmake '((0 . "LWPOLYLINE") (100 . "AcDbEntity") (100 . "AcDbPolyline") (90 . 4) (70 . 1)
                 (10 -300.0 -300.0) (10 300.0 -300.0) (10 300.0 300.0) (10 -300.0 300.0)))
      (entmake '((0 . "LINE") (8 . "0") (10 -300.0 -300.0) (11 300.0 300.0)))
      (entmake '((0 . "LINE") (8 . "0") (10 -300.0 300.0) (11 300.0 -300.0)))
      (entmake '((0 . "ENDBLK")))))

  (if (not (tblsearch "BLOCK" "LE-2x4"))
    (progn
      (entmake '((0 . "BLOCK") (2 . "LE-2x4") (70 . 0) (10 0.0 0.0 0.0)))
      (entmake '((0 . "LWPOLYLINE") (100 . "AcDbEntity") (100 . "AcDbPolyline") (90 . 4) (70 . 1)
                 (10 -600.0 -300.0) (10 600.0 -300.0) (10 600.0 300.0) (10 -600.0 300.0)))
      (entmake '((0 . "LINE") (8 . "0") (10 -600.0 -300.0) (11 300.0 300.0)))
      (entmake '((0 . "LINE") (8 . "0") (10 -600.0 300.0) (11 300.0 -300.0)))
      (entmake '((0 . "ENDBLK")))))

  (if (not (tblsearch "BLOCK" "LE-1x4"))
    (progn
      (entmake '((0 . "BLOCK") (2 . "LE-1x4") (70 . 0) (10 0.0 0.0 0.0)))
      (entmake '((0 . "LWPOLYLINE") (100 . "AcDbEntity") (100 . "AcDbPolyline") (90 . 4) (70 . 1)
                 (10 -600.0 -50.0) (10 600.0 -50.0) (10 600.0 50.0) (10 -600.0 50.0)))
      (entmake '((0 . "LINE") (8 . "0") (10 -600.0 0.0) (11 600.0 0.0)))
      (entmake '((0 . "ENDBLK")))))

  (if (not (tblsearch "BLOCK" "LE-1x2"))
    (progn
      (entmake '((0 . "BLOCK") (2 . "LE-1x2") (70 . 0) (10 0.0 0.0 0.0)))
      (entmake '((0 . "LWPOLYLINE") (100 . "AcDbEntity") (100 . "AcDbPolyline") (90 . 4) (70 . 1)
                 (10 -300.0 -50.0) (10 300.0 -50.0) (10 300.0 50.0) (10 -300.0 50.0)))
      (entmake '((0 . "LINE") (8 . "0") (10 -300.0 0.0) (11 300.0 0.0)))
      (entmake '((0 . "ENDBLK")))))
)

(princ "\nType 'LIGHTLAYOUT' to start lighting layout generator.")
(princ)