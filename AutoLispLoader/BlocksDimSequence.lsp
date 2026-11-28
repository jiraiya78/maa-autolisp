;;; =========================================================================
;;; File:        BlocksDimSequence.lsp
;;; Command:     BDS
;;; Description: Draws aligned dimensions between insertion points of
;;;              selected blocks ordered by positional sequence.
;;; Author:      Kent Cooper
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

;; --- GLOBAL VARIABLE NOTICE ---
;; *BDS-Global-Offset* is left out of the local variables list below
;; so that it persists in AutoCAD memory for the entire session.

(defun C:BDS ; = Blocks Dimensioned in Sequence
  (/ *error* doc svnames svvals bss qua n iplist ref list1 listall w x z offs defoffset flip flipang)

  (defun *error* (errmsg)
    (if (not (wcmatch errmsg "Function cancelled,quit / exit abort,console break"))
      (princ (strcat "\nError: " errmsg))
    ); if
    (mapcar 'setvar svnames svvals); reset System Variables
    (vla-endundomark doc)
    (princ)
  ); defun -- *error*

  (setq doc (vla-get-activedocument (vlax-get-acad-object)))
  (vla-startundomark doc)
  (setq
    svnames '(osmode cmdecho blipmode) ; System Variable NAMES
    svvals (mapcar 'getvar svnames); their initial VALueS
  ); setq
  (prompt "\nTo put aligned Dimensions along the insertions points of a sequence of Blocks,")
  (if (and (setq bss (ssget '((0 . "INSERT")))) (> (sslength bss) 1))
    (progn ; then
      
      ;; --- Offset Distance Memory ---
      (if (not *BDS-Global-Offset*)
        (setq *BDS-Global-Offset* (* (getvar 'dimtxt) (getvar 'dimscale) 2))
      )
      
      (initget 2) ; Prevents 0 or negative inputs, allows null (Enter)
      (setq defoffset (getdist (strcat "\nSpecify dimension line offset distance <" (rtos *BDS-Global-Offset*) ">: ")))
      (if defoffset (setq *BDS-Global-Offset* defoffset))

      ;; --- Option to Flip Side ---
      (initget "Yes No")
      (setq flip (getkword "\nFlip dimension side? [Yes/No] <No>: "))
      (if (= flip "Yes")
        (setq flipang pi)  ; 180 degree flip angle
        (setq flipang 0.0) ; original direction
      )

      (mapcar 'setvar svnames '(0 0 0)); Osnap/Command-echo/Blips off
      (repeat (setq n (setq qua (sslength bss)))
        (setq iplist ; = list of Insertion Points
          (cons (cdr (assoc 10 (entget (ssname bss (setq n (1- n)))))) iplist)
        ); setq
      ); repeat
      (repeat (setq n qua); list distances to other insertion points
        (setq
          ref (nth (setq n (1- n)) iplist)
          list1
            (cdr ; omit first one [will be to itself at 0 distance]
              (vl-sort
                (mapcar '(lambda (x) (cons x (distance x ref))) iplist)
                  ; list of points paired with their distances from ref
                '(lambda (a b) (< (cdr a) (cdr b)))
                  ; sorted in order of distance, closest first
              ); vl-sort
            ); cdr
          list1 (list ref (caar list1) (caadr list1)); point with closest 2 others
          listall (cons list1 listall); add this one's list to overall list of lists
        ); setq
      ); repeat
      ;; w = list of a point with 2 others closest to it
      ;; x = reference point [first in list w]
      ;; y = one of its closest 2 others [if remaining]
      ;; z = list of point y and its closest 2 others
      (repeat (setq n qua)
        (foreach y (cdr (setq w (nth (setq n (1- n)) listall)))
          ;; each of the 2 closest points to it [if any remain]
          (if (member (setq x (car w)) (setq z (assoc y listall)))
            ;; 1st-in-w is member of 2nd/3rd-in-w's list [mutually closest to each other];
            ;; prevents end ones from being Dimensioned to 2 in same general direction
            (progn ; then
              (command
                "_.dimaligned" x y
                (polar x
                  (+
                    (if (= (setq offs (rem (+ (angle x y) (/ pi 2)) pi)) 0) pi offs)
                    flipang ; <-- Adds 180 degrees only if "Yes" was selected
                  )
                  *BDS-Global-Offset*
                ); polar
              ); command
              (setq listall (subst (vl-remove x z) z listall)); remove 1st-in-w from
                ;; other-closest-point's list [otherwise, Dimensions each pair twice]
            ); progn
          ); if
        ); foreach
      ); repeat
    ); progn [then]
    (prompt "\nNo Block(s), or only one, selected."); else
  ); if [selected Blocks or not]
  (mapcar 'setvar svnames svvals); reset
  (vla-endundomark doc)
  (princ)
); defun -- BDS

(vl-load-com)
(prompt "\nType BDS to select Blocks and Dimension them in Sequence.")