;;; =========================================================================
;;; File:        SuperDetachR2.lsp
;;; Command:     SuperDetach
;;; Description: Removes missing/unreferenced xrefs, images, and datalinks with a
;;;              detailed report of each removed reference.
;;; Version:     2.1
;;; Date:        28-11-2026
;;; =========================================================================

(defun c:SuperDetach (/ Ent tempBit Str a b c n n1 s removedCount)
  (setq removedCount 0)  ; Initialize counter for removed items
  
  (princ "\n=== Starting Reference Cleanup Utility ===")
  (princ (strcat "\nCurrent Date and Time (UTC): " 
                 (menucmd "M=$(edtime,$(getvar,date),YYYY-MM-DD HH:MM:SS)")))
  (princ (strcat "\nCurrent User's Login: " 
                 (if (getenv "LOGNAME") 
                     (getenv "LOGNAME") 
                     "Unknown")))
  
  ;;;---------------------------------------------------------------------
  ;;; SECTION 1: Remove Not Found XRefs
  ;;;---------------------------------------------------------------------
  (princ "\n\nScanning for missing XRefs...")
  (while (setq Ent (tblnext "block" (not Ent)))
    (setq tempBit (cdr (assoc 70 Ent)))
    (if (and
          (equal (logand 4 tempBit) 4)
          (zerop (logand 32 tempBit))
        )
      (if (not (findfile (cdr (assoc 1 Ent))))
        (progn
          (princ (strcat "\n  → Found missing XRef: " (cdr (assoc 2 Ent))))
          (setq Str
            (if Str
              (strcat Str "," (cdr (assoc 2 Ent)))
              (cdr (assoc 2 Ent))
            )
          )
        )
      )
    )
  )
  
  (if Str
    (progn
      (princ "\n\nDetaching missing XRefs:")
      (foreach xref (LM:string->list Str ",")
        (princ (strcat "\n  → Detaching: " xref))
        (setq removedCount (1+ removedCount))
      )
      (command "_.xref" "_detach" Str)
    )
    (princ "\n  → No missing XRefs found.")
  )
  (command "_.xref" "_reload" "*")
  
  ;;;---------------------------------------------------------------------
  ;;; SECTION 2: Remove Unreferenced Images
  ;;;---------------------------------------------------------------------
  (princ "\n\nScanning for unreferenced images...")
  
  (if (and 
        (setq a (dictsearch (namedobjdict) "ACAD_IMAGE_DICT"))
        (assoc 350 a)
      )
    (progn
      (setq b nil)
      (if (setq s (ssget "X" (list (cons 0 "IMAGE"))))
        (progn
          (setq n 0)
          (repeat (sslength s)
            (setq b (cons (cdr (assoc 340 (entget (ssname s n)))) b)
                  n (1+ n))
          )
        )
      )
      
      (setq n nil)
      (while (setq n (tblnext "BLOCK" (not n)))
        (setq s (cdr (assoc -2 n)))
        (while s
          (if (= (cdr (assoc 0 (setq c (entget s)))) "IMAGE")
            (setq b (cons (cdr (assoc 340 c)) b))
          )
          (setq s (entnext s))
        )
      )
      
      (setq n1 0)
      (foreach x a
        (if (and (= (car x) 350) (not (member (cdr x) b)))
          (progn 
            (princ (strcat "\n  → Removing unreferenced image: " 
                          (cdr (assoc 1 (entget (cdr x))))))
            (entdel (cdr x)) 
            (setq n1 (1+ n1)
                  removedCount (1+ removedCount))
          )
        )
      )
      (if (> n1 0) 
        (princ (strcat "\n  Total unreferenced images removed: " (itoa n1)))
        (princ "\n  → No unreferenced images found.")
      )
    )
  )
  
  (setq a nil b nil c nil n nil n1 nil s nil)
  
  ;;;---------------------------------------------------------------------
  ;;; SECTION 3: Remove Datalinks
  ;;;---------------------------------------------------------------------
  (princ "\n\nScanning for datalinks...")
  (if (setq e (dictsearch (namedobjdict) "ACAD_DATALINK"))
    (progn
      (princ "\n  → Removing datalink references")
      (vla-delete (vlax-ename->vla-object (cdr (assoc -1 e))))
      (setq removedCount (1+ removedCount))
    )
    (princ "\n  → No datalinks found.")
  )
  
  (RUI)
  
  (princ (strcat "\n\n=== Reference cleanup completed ==="))
  (princ (strcat "\nTotal items removed: " (itoa removedCount)))
  (princ "\n")
  (princ)
)

;;;=========================================================================
;;; Helper Functions
;;;=========================================================================

(defun LM:string->list ( str del / pos lst )
  (while (setq pos (vl-string-search del str))
    (setq lst (cons (substr str 1 pos) lst)
          str (substr str (+ pos 2)))
  )
  (reverse (cons str lst))
)

;;;=========================================================================
;;; RUI - Reference Utility for Images
;;;=========================================================================
(defun RUI (/ ss cnt i_dict s_lst e_lst d_ent d_obj i_path indx i_tst len tmp)
  (vl-load-com)
  
  (defun massoc (key alist / x nlist)
    (foreach x alist 
      (if (eq key (car x)) 
        (setq nlist (cons (cdr x) nlist))
      )
    )
    (reverse nlist)
  )
  
  (defun remlst (/ tmp1)
    (setq tmp (length (member (cdr (assoc 340 (entget d_ent))) e_lst)))
    (repeat (- (length s_lst) tmp)
      (setq tmp1 (cons (car s_lst) tmp1))
      (setq s_lst (cdr s_lst))
    )
    (setq tmp (list (car s_lst)))
    (setq s_lst (append (reverse tmp1) (cdr s_lst)))
  )
  
  (setq ss (ssget "x" '((0 . "IMAGE")))
        cnt 0
        len 0
        i_dict (dictsearch (namedobjdict) "acad_image_dict")
        s_lst (massoc 3 i_dict)
        e_lst (massoc 350 i_dict)
  )
  
  (princ "\n\nScanning for orphaned image references...")
  (cond 
    (ss
      (setq len (sslength ss))
      (while (< cnt (sslength ss))
        (setq d_ent (ssname ss cnt)
              d_obj (vlax-ename->vla-object d_ent)
              i_path (vla-get-ImageFile d_obj)
              indx (- (strlen i_path) 5)
              i_tst (substr i_path indx (1+ (- (strlen i_path) indx)))
        )
        (remlst)
        (while (and 
                (/= T (wcmatch i_tst "\\*")) 
                (not (zerop (1- indx)))
              )
          (setq iname i_tst
                indx (1- indx)
                i_tst (substr i_path indx (1+ (strlen iname)))
          )
        )
        (cond 
          ((and (not (findfile i_path)) (not (findfile iname)))
            (princ (strcat "\n  → Removing orphaned image reference: " iname))
            (dictremove (cdr (car i_dict)) (car tmp))
            (append tmp s_lst)
            (ssdel d_ent ss)
            (entdel d_ent)
          )
          (t (setq cnt (1+ cnt)))
        )
      )
      (setq tmp (length s_lst))
      (while s_lst
        (dictremove (cdr (car i_dict)) (car s_lst))
        (setq s_lst (cdr s_lst))
      )
    )
    (t 
      (setq tmp (length s_lst))
      (while s_lst
        (dictremove (cdr (car i_dict)) (car s_lst))
        (setq s_lst (cdr s_lst))
      )
      (princ "\n  → No orphaned image references found.")
    )
  )
)