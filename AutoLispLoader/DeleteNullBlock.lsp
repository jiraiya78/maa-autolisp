;;; =========================================================================
;;; File:        DeleteNullBlock.lsp
;;; Command:     DelNullBlocks
;;; Description: Finds empty block definitions, removes their inserts (including nested),
;;;              and purges null blocks from the drawing.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

(defun c:DelNullBlocks (/ _DeBlock *thisdwg* nullblocks lst)
(defun _DeBlock  (bname BC)
  (if (not (member bname lst))
    (progn
      (setq lst (cons bname lst)
            obj (vla-item BC bname))
        (vlax-for itm  obj
        (if  (eq "AcDbBlockReference" (vla-get-objectname  itm))
	  (progn
           	(if (member (vla-get-name itm) nullblocks)
             		(vla-delete itm)
            		 (_DeBlock  (vla-get-name itm)  BC)
		  )))))))
(setq *thisdwg* (vla-get-activedocument (vlax-get-acad-object)))      
(setq nullblocks nil lst nil Blkcoll (vla-get-blocks *thisdwg*))
(vlax-for block (vla-get-blocks *thisdwg*) ;iterate block table
  (if (= 0 (vla-get-count block))
   	(setq nullblocks (cons (vla-get-name block) nullblocks))
  )
 )

(vlax-for itm Blkcoll
  (cond	((and
	   (eq :vlax-false (vla-get-islayout itm))
	   (eq :vlax-false (vla-get-IsXref itm))
	   (not (wcmatch (setq bn (vla-get-name itm)) "`*D*"))
	   (_DeBlock (Vla-get-name itm) Blkcoll)
	 )
	)
  )
)
(vlax-for layout (vla-get-layouts *thisdwg*)
    (vlax-for i (vla-get-block layout)
      (if  (eq (vla-get-objectname i) "AcDbBlockReference")
        (if (member (vla-get-effectivename i) nullblocks)
          	(vla-delete i))
	          )
      )
  )
   (repeat 4
  (vla-purgeall *thisdwg*)
 )
)
