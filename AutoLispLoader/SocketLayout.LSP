;;; =========================================================================
;;; File:        SocketLayout.LSP
;;; Command:     SOCKETLAYOUT
;;; Description: Estimates socket outlet counts from room boundaries and places
;;;              socket blocks along polyline edges (MS 1825 helper, fixed v2).
;;; Version:     2.0
;;; Date:        28-11-2026
;;; =========================================================================

(vl-load-com)

(defun c:SOCKETLAYOUT ( / *error* fname f dcl_id result sel ent elist area area_m2 minp maxp
                           calc_mode socket_qty watt_sqm power_per_so off_wall
                           total_watt total_so k num_ents pts_wcs pts_ucs len_idx_list
                           side1_pts side2_pts blk_name
                           old_regen old_blip old_cmdecho undo_started)

  (setq undo_started nil)

  ;; Force millimeters so blocks render at true size
  (setvar "INSUNITS" 4)

  (defun *error* (msg)
    (if (and dcl_id (> dcl_id 0)) 
      (progn (unload_dialog dcl_id) (setq dcl_id nil)))
    (if (and fname (findfile fname)) 
      (vl-file-delete fname))
    (if undo_started 
      (vl-catch-all-apply 'vla-EndUndoMark 
        (list (vla-get-activedocument (vlax-get-acad-object)))))
    (if old_regen    (setvar "REGENMODE" old_regen))
    (if old_blip     (setvar "BLIPMODE"  old_blip))
    (if old_cmdecho  (setvar "CMDECHO"   old_cmdecho))
    (cond
      ((not msg) (princ))
      ((member msg '("Function cancelled" "quit / exit abort" "console break"))
       (princ "\n[SOCKETLAYOUT] Command cancelled by user."))
      (t (princ (strcat "\n[SOCKETLAYOUT] Error: " msg)))
    )
    (princ)
  )

  (SO:CreateBlock)

  (princ "\nSelect closed Polylines, Rectangles, or Polygons: ")
  (setq sel (ssget '((0 . "LWPOLYLINE,POLYLINE"))))
  (if (not sel)
    (progn (princ "\nNo valid closed shape selected.") (exit))
  )

  ;; ---- DCL ----
  (setq fname (vl-filename-mktemp "socket_dialog.dcl"))
  (setq f (open fname "w"))
  (write-line "socket_layout_dialog : dialog {" f)
  (write-line "  label = \"MS 1825 Socket Outlet Generator (UCS Aligned)\";" f)
  (write-line "  : boxed_column {" f)
  (write-line "    label = \"1. Calculation Method\";" f)
  (write-line "    : radio_button { label = \"Estimate by Power Density (MS 1825 Standard)\"; key = \"rb_est\"; value = \"1\"; }" f)
  (write-line "    : radio_button { label = \"Manual Socket Quantity Input\"; key = \"rb_man\"; value = \"0\"; }" f)
  (write-line "  }" f)
  (write-line "  : boxed_column {" f)
  (write-line "    label = \"2. MS 1825 Power Density Parameters\";" f)
  (write-line "    : edit_box { label = \"Design Load (Watt / m2):\"; key = \"eb_wsqm\"; value = \"25\"; }" f)
  (write-line "    : edit_box { label = \"Assumed Load per Socket (W):\"; key = \"eb_pso\"; value = \"250\"; }" f)
  (write-line "  }" f)
  (write-line "  : boxed_column {" f)
  (write-line "    label = \"3. Manual Setup & Layout Parameters\";" f)
  (write-line "    : edit_box { label = \"Total Socket Outlets (If Manual):\"; key = \"eb_qty\"; value = \"6\"; }" f)
  (write-line "    : edit_box { label = \"Offset from Wall (mm):\"; key = \"eb_off\"; value = \"100\"; }" f)
  (write-line "  }" f)
  (write-line "  ok_cancel;" f)
  (write-line "}" f)
  (close f)

  (setq dcl_id (load_dialog fname))
  (if (not (new_dialog "socket_layout_dialog" dcl_id)) (exit))

  (action_tile "accept"
    "(setq calc_mode (get_tile \"rb_est\")
           watt_sqm (atof (get_tile \"eb_wsqm\"))
           power_per_so (atof (get_tile \"eb_pso\"))
           socket_qty (atoi (get_tile \"eb_qty\"))
           off_wall (atof (get_tile \"eb_off\")))
     (done_dialog 1)")
  (action_tile "cancel" "(done_dialog 0)")

  (setq result (start_dialog))
  (unload_dialog dcl_id)
  (setq dcl_id nil)
  (vl-file-delete fname)

  ;; ---- Execution ----
  (if (= result 1)
    (progn
      (setq old_regen   (getvar "REGENMODE")
            old_blip    (getvar "BLIPMODE")
            old_cmdecho (getvar "CMDECHO"))
      (setvar "REGENMODE" 0)
      (setvar "BLIPMODE"  0)
      (setvar "CMDECHO"   0)

      (vla-StartUndoMark (vla-get-activedocument (vlax-get-acad-object)))
      (setq undo_started T)

      (setq k 0
            num_ents (sslength sel)
            blk_name "SO-13A")

      (while (< k num_ents)
        (setq ent (ssname sel k))
        (setq elist (entget ent))

        ;; ---- Safe area ----
        (setq area (SO:GetArea ent elist))
        (if (not (numberp area)) (setq area 0.0))
        (setq area_m2 (/ area 1000000.0))

        ;; ---- Total sockets ----
        (if (= calc_mode "1")
          (progn
            (setq total_watt (* area_m2 watt_sqm))
            (if (<= power_per_so 0.0)
              (setq total_so 2)
              (setq total_so (fix (max 2 (1+ (/ total_watt power_per_so))))))
          )
          (setq total_so (max 2 socket_qty))
        )

        ;; ---- Vertices ----
        (setq pts_wcs (SO:GetPolyVertices ent))
        (setq pts_ucs (mapcar '(lambda (p) (trans p 0 1)) pts_wcs))

        (setq len_idx_list (SO:GetOppositeLongestSides pts_ucs))
        (setq side1_pts (nth 0 len_idx_list)
              side2_pts (nth 1 len_idx_list))

        (SO:DistributeSocketsOnSide side1_pts (fix (/ (+ total_so 1) 2)) off_wall blk_name ent)
        (SO:DistributeSocketsOnSide side2_pts (fix (/ total_so 2)) off_wall blk_name ent)

        (setq k (1+ k))
      )

      (vla-EndUndoMark (vla-get-activedocument (vlax-get-acad-object)))
      (setq undo_started nil)

      (setvar "REGENMODE" old_regen)
      (setvar "BLIPMODE"  old_blip)
      (setvar "CMDECHO"   old_cmdecho)

      (princ (strcat "\n[SOCKETLAYOUT] Placed sockets across " (itoa num_ents) " boundary(ies)."))
    )
    (princ "\n[SOCKETLAYOUT] Command cancelled.")
  )
  (princ)
)

;;; =========================================================================
;;; HELPER: CREATE DUAL 13A SOCKET OUTLET BLOCK IF MISSING
;;; Block drawn in MILLIMETERS. 240mm wide wall plate.
;;; =========================================================================
(defun SO:CreateBlock ()
  (if (not (tblsearch "BLOCK" "SO-13A"))
    (progn
      (entmake '((0 . "BLOCK") (2 . "SO-13A") (70 . 0) (10 0.0 0.0 0.0)))
      ;; Wall plate outline (240 x 80 mm) - drawn parallel to X axis
      (entmake '((0 . "LWPOLYLINE") (100 . "AcDbEntity") (100 . "AcDbPolyline") (90 . 4) (70 . 1)
                 (10 -120.0 -40.0) (10 120.0 -40.0) (10 120.0 40.0) (10 -120.0 40.0)))
      ;; Socket arc symbols (arcs pointing outward along +Y)
      (entmake '((0 . "ARC") (8 . "0") (10 -50.0 0.0 0.0) (40 . 30.0) (50 . 0.0) (51 . 3.14159)))
      (entmake '((0 . "ARC") (8 . "0") (10 50.0 0.0 0.0) (40 . 30.0) (50 . 0.0) (51 . 3.14159)))
      (entmake '((0 . "ENDBLK")))))
)

;;; =========================================================================
;;; HELPER: EXTRACT VERTICES FROM LWPOLYLINE (WCS)
;;; =========================================================================
(defun SO:GetPolyVertices (ent / elist pts)
  (setq elist (entget ent))
  (foreach item elist
    (if (= (car item) 10)
      (setq pts (cons (cdr item) pts))))
  (reverse pts)
)

;;; =========================================================================
;;; HELPER: FIND 2 LONGEST OPPOSITE SIDES OF A POLYGON (IN UCS)
;;; =========================================================================
(defun SO:GetOppositeLongestSides (pts / n i p1 p2 len max1_len idx1 idx2 side1 side2)
  (setq n (length pts)
        i 0
        max1_len 0.0
        idx1 0)

  (while (< i n)
    (setq p1 (nth i pts)
          p2 (nth (rem (1+ i) n) pts)
          len (distance p1 p2))
    (if (> len max1_len)
      (setq max1_len len idx1 i))
    (setq i (1+ i)))

  (setq idx2 (rem (+ idx1 (fix (/ n 2))) n))

  (setq side1 (list (nth idx1 pts) (nth (rem (1+ idx1) n) pts)))
  (setq side2 (list (nth idx2 pts) (nth (rem (1+ idx2) n) pts)))

  (list side1 side2)
)

;;; =========================================================================
;;; HELPER: DISTRIBUTE SOCKETS ALONG A WALL SEGMENT (UCS SAFE)
;;; Inserts via entmake (no unit auto-conversion).
;;; =========================================================================
(defun SO:DistributeSocketsOnSide (seg_pts qty offset blk_name poly_ent
                                   / p1 p2 seg_len wall_ang normal_ang step i
                                     dist pos_on_wall offset_pt offset_wcs pt_wcs)
  (if (> qty 0)
    (progn
      (setq p1 (car seg_pts)
            p2 (cadr seg_pts)
            seg_len (distance p1 p2)
            wall_ang (angle p1 p2)
            normal_ang (+ wall_ang (/ PI 2.0))
            step (/ seg_len (1+ qty)))

      (setq i 1)
      (while (<= i qty)
        (setq dist (* i step))
        (setq pos_on_wall (polar p1 wall_ang dist))

        ;; Offset inward into polygon in UCS
        (setq offset_pt (polar pos_on_wall normal_ang offset))
        (setq offset_wcs (trans offset_pt 1 0))

        ;; If normal pushed us outside, flip to the other side
        (if (not (SO:IsPointInside offset_wcs poly_ent))
          (progn
            (setq normal_ang (- normal_ang PI))
            (setq offset_pt (polar pos_on_wall normal_ang offset))
            (setq offset_wcs (trans offset_pt 1 0))))

        ;; Rotation = wall direction, expressed as DXF 50 (radians)
        (setq pt_wcs (trans offset_pt 1 0))

        (entmake
          (list
            '(0 . "INSERT")
            (cons 2 blk_name)
            (cons 10 pt_wcs)
            '(41 . 1.0)
            '(42 . 1.0)
            '(43 . 1.0)
            (cons 50 wall_ang)
          )
        )

        (setq i (1+ i))
      )
    )
  )
)

;;; =========================================================================
;;; HELPER: SAFE AREA (mm²) - VLA with fallback
;;; =========================================================================
(defun SO:GetArea (ent elist / typ res)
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
;;; HELPER: POINT-IN-POLYGON (WCS) - no division by zero
;;; =========================================================================
(defun SO:IsPointInside (pt_wcs ent / elist pts cnt n i p1 p2 dy x xi yi)
  (setq elist (entget ent))
  (setq pts nil)
  (foreach item elist
    (if (= (car item) 10)
      (setq pts (cons (cdr item) pts))))
  (setq pts (reverse pts))
  (setq n (length pts))
  (if (< n 3)
    nil
    (progn
      (setq cnt 0 i 0 xi (car pt_wcs) yi (cadr pt_wcs))
      (while (< i n)
        (setq p1 (nth i pts)
              p2 (nth (rem (1+ i) n) pts))
        (setq dy (- (cadr p2) (cadr p1)))
        (if (/= dy 0.0)
          (if (or (and (> (cadr p1) yi) (<= (cadr p2) yi))
                  (and (> (cadr p2) yi) (<= (cadr p1) yi)))
            (progn
              (setq x (+ (car p1)
                         (/ (* (- yi (cadr p1)) (- (car p2) (car p1))) dy)))
              (if (> x xi) (setq cnt (1+ cnt))))))
        (setq i (1+ i)))
      (= (rem cnt 2) 1)))
)

(princ "\nType 'SOCKETLAYOUT' to start socket outlet estimation.")
(princ)