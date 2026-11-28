;;; =========================================================================
;;; File:        Text2MtextMask.lsp
;;; Command:     t2tm
;;; Description: Converts TEXT to MText and/or applies background mask and optional
;;;              text frame with a remembered offset factor.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

(defun c:t2tm ( / ss i ent dxf obj objType bitFlag frameAns offsetFact mDxf txtStr pt hgt lay sty rot minPt maxPt centerPt width newObj)
  (vl-load-com)
  (vla-StartUndoMark (vla-get-ActiveDocument (vlax-get-acad-object)))
  
  ;; Initialize global configuration variables if they don't exist
  (if (null *TxtMask_FrameAns*)  (setq *TxtMask_FrameAns* "Yes"))
  (if (null *TxtMask_OffsetFact*) (setq *TxtMask_OffsetFact* 1.2))
  
  ;; 1. Get/Remember Text Frame Option
  (initget "Yes No")
  (setq frameAns (getkword (strcat "\nShow text frame? [Yes/No] <" *TxtMask_FrameAns* ">: ")))
  (if (null frameAns) 
    (setq frameAns *TxtMask_FrameAns*)
    (setq *TxtMask_FrameAns* frameAns) ; Save setting
  )
  
  ;; Determine DXF 90 bitflag based on choice
  (if (= frameAns "Yes")
    (setq bitFlag 19) ; Enable Mask (1) + Background Color (2) + Frame (16)
    (setq bitFlag 3)  ; Enable Mask (1) + Background Color (2)
  )
  
  ;; 2. Get/Remember Masking Offset Factor
  (setq offsetFact (getreal (strcat "\nSet masking offset factor (1.0-5.0) <" (rtos *TxtMask_OffsetFact* 2 2) ">: ")))
  (if (null offsetFact)
    (setq offsetFact *TxtMask_OffsetFact*)
    (setq *TxtMask_OffsetFact* offsetFact) ; Save setting
  )
  
  ;; Validate offset boundaries
  (if (or (< offsetFact 1.0) (> offsetFact 5.0))
    (progn
      (setq offsetFact 1.2)
      (setq *TxtMask_OffsetFact* 1.2)
      (prompt "\nInvalid factor. Resetting to default 1.2.")
    )
  )
  
  ;; 3. Process Selection (Allows TEXT and MTEXT)
  (prompt "\nSelect TEXT or MTEXT objects to convert/mask: ")
  (if (setq ss (ssget '((0 . "TEXT,MTEXT"))))
    (progn
      (setq i 0)
      (while (< i (sslength ss))
        (setq ent (ssname ss i))
        (setq dxf (entget ent))
        (setq objType (cdr (assoc 0 dxf)))
        
        ;; CASE 1: Object is ALREADY MTEXT
        (if (= objType "MTEXT")
          (progn
            ;; Directly update DXF group 90 (masking/frame) and 45 (offset factor)
            (if (assoc 90 dxf)
              (setq dxf (subst (cons 90 bitFlag) (assoc 90 dxf) dxf))
              (setq dxf (append dxf (list (cons 90 bitFlag))))
            )
            (if (assoc 45 dxf)
              (setq dxf (subst (cons 45 offsetFact) (assoc 45 dxf) dxf))
              (setq dxf (append dxf (list (cons 45 offsetFact))))
            )
            (entmod dxf)
          )
          
          ;; CASE 2: Object is single-line TEXT (Convert to MTEXT)
          (progn
            (setq txtStr (cdr (assoc 1 dxf)))   
            (setq pt     (cdr (assoc 10 dxf)))  
            (setq hgt    (cdr (assoc 40 dxf)))  
            (setq lay    (cdr (assoc 8 dxf)))   
            (setq sty    (cdr (assoc 7 dxf)))   
            (setq rot    (cdr (assoc 50 dxf)))  
            
            (setq obj (vlax-ename->vla-object ent))
            (vla-GetBoundingBox obj 'minPt 'maxPt)
            (setq minPt (vlax-safearray->list minPt))
            (setq maxPt (vlax-safearray->list maxPt))
            
            ;; Find geometric center
            (setq centerPt (list (/ (+ (car minPt) (car maxPt)) 2.0)
                                 (/ (+ (cadr minPt) (cadr maxPt)) 2.0)
                                 0.0))
            
            ;; Calculate explicit text box width based on original single-line width
            (setq width (- (car maxPt) (car minPt)))
            
            ;; Create brand new MText object
            (setq newObj (vla-addMText 
                            (vla-get-Block (vla-get-ActiveLayout (vla-get-ActiveDocument (vlax-get-acad-object))))
                            (vlax-3d-point centerPt)
                            width
                            txtStr
                          ))
            
            (vla-put-AttachmentPoint newObj acAttachmentPointMiddleCenter)
            (vla-put-InsertionPoint newObj (vlax-3d-point centerPt))
            (vla-put-Height newObj hgt)
            (vla-put-Layer newObj lay)
            (vla-put-StyleName newObj sty)
            (vla-put-Rotation newObj rot)
            
            ;; Apply mask/frame settings to new MText
            (setq mDxf (entget (vlax-vla-object->ename newObj)))
            
            (if (assoc 90 mDxf)
              (setq mDxf (subst (cons 90 bitFlag) (assoc 90 mDxf) mDxf))
              (setq mDxf (append mDxf (list (cons 90 bitFlag))))
            )
            
            (if (assoc 45 mDxf)
              (setq mDxf (subst (cons 45 offsetFact) (assoc 45 mDxf) mDxf))
              (setq mDxf (append mDxf (list (cons 45 offsetFact))))
            )
            
            (entmod mDxf)
            (entdel ent) ; Delete original single-line text
          )
        )
        
        (setq i (1+ i))
      )
      (prompt (strcat "\nSuccessfully processed " (itoa (sslength ss)) " text object(s)."))
    )
    (prompt "\nNo TEXT or MTEXT objects selected.")
  )
  
  (vla-EndUndoMark (vla-get-ActiveDocument (vlax-get-acad-object)))
  (princ)
)

(prompt "\nType T2TM to run the routine.")
(princ)