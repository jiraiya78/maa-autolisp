;;; =========================================================================
;;; File:        dynblock - select smart block similar state.LSP
;;; Command:     tdb, fdb, repdb
;;; Description: Dynamic block tools: dump properties (tdb), select similar effective-name
;;;              blocks (fdb), and replace selected dynamic blocks (repdb).
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

(defun c:tdb ()
  (setq obj (vlax-ename->vla-object (car (entsel))))
  (if (= (vlax-get-property obj 'isdynamicblock) :vlax-true)
	(progn
	  (setq v (vla-getdynamicblockproperties obj))
	  (setq vval (vlax-variant-value v))
	  (setq sal (vlax-safearray->list vval))
	  (setq salnth (length sal))
	  (setq count 0)
	  (while (/= count salnth)
		(vlax-dump-object (nth count sal))
		(setq count (+ count 1))
	  )
	)
	(print "Not a dynamic block")
  )
  (setq count nil)
  (princ)
)


;;
;;----------------------------------------------------------------------
;; changes a given variable in your block

(defun chgdynprop (e propname newval / obj v vval sal tot i)

  (setq	obj	(if	(= (type e) 'vla-object) e (vlax-ename->vla-object e)))
  (if (= (vlax-get-property obj 'isdynamicblock) :vlax-true)
	(progn
	  (setq	v	 (vla-getdynamicblockproperties obj)
			vval (vlax-variant-value v)
			sal	 (vlax-safearray->list vval)
			tot	 (length sal)
			i	 0
	  )
	  (while (< i tot)
		(if	(= (vlax-get-property (nth i sal) "PropertyName") propname)
		  (progn
			(vlax-put-property (nth i sal) "Value" newval)
			(setq i tot)
		  )
		  (setq i (1+ i))
		)
	  )
	)
  )
)

;;
;;----------------------------------------------------------------------
;; reads a given variable in your block

(defun getdynprop (e propname / obj v vval sal tot i curval)
  (setq	obj	(if	(= (type e) 'vla-object) e (vlax-ename->vla-object e)))
  (if (= (vlax-get-property obj 'isdynamicblock) :vlax-true)
	(progn
	  (setq	v	 (vla-getdynamicblockproperties obj)
			vval (vlax-variant-value v)
			sal	 (vlax-safearray->list vval)
			tot	 (length sal)
			i	 0
	  )
	  (while (< i tot)
		(if	(= (vlax-get-property (nth i sal) "PropertyName") propname)
		  (progn (setq curval (vlax-get-property (nth i sal) "Value")) (setq i tot))
		  (setq i (1+ i))
		)
	  )
	)
  )
  (if curval (vlax-variant-value curval))
)



;;
;;----------------------------------------------------------------------
;; returns a selection set of blocks with the same effectivename
;; example use:
;; (setq dbselset (ssdblk "MyDynBlockName"))
;;

(defun ssdblk (effname / ssx ssf c en)

  (setq ssx (ssget "X" (list (cons 2 (strcat effname ",`*U*")))))
  (setq	ssf	(ssadd)
		c	0
  )
  (if ssx
	(repeat	(sslength ssx)
	  (setq	en (ssname ssx c)
			c  (1+ c)
	  )
	  (if (= (print (vla-get-effectivename (vlax-ename->vla-object en))) effname)
		(ssadd en ssf)
	  )
	)
  )
  ssf
)


;;
;;----------------------------------------------------------------------
;;
;;  find dynamic blocks
;;  a command line function to select all dynamic blocks
;;  with the same "effectivename"

(defun c:fdb (/ en obj effname)
  (setq en (car (entsel)))
  (if en
	(progn (setq obj (vlax-ename->vla-object en))
		   (if (vlax-property-available-p obj 'effectivename)
			 (progn	(setq effname (vlax-get-property obj "effectivename"))
					(command "Select" (ssdblk effname))
			 )
			 (prompt "\nNot a block.\n")
		   )
	)
  )
  (princ)
)

;;
;;----------------------------------------------------------------------
;;
;;
;;  replace dynamic blocks
;;  a command line function to select all dynamic blocks
;;  with the same "effectivename"

(defun c:repdb (/ en obj effname newname c)
  (setq en (car (entsel)))
  (if en
	(progn (setq obj (vlax-ename->vla-object en))
		   (if (vlax-property-available-p obj 'effectivename)
			 (progn	(setq effname (vlax-get-property obj "effectivename"))
					(setq ss (ssdblk effname) c 0)
			        (setq newname (getstring "New Block Name: "))
			        (while (< c (sslength ss))
					  (setq en (entget (ssname ss c)))
					  (echg en 2 newname)
					  (setq c (1+ c))
					  )

			 )
			 (prompt "\nNot a block.\n")
		   )
	)
  )
  (princ)
)

;;
;;----------------------------------------------------------------------
;;
;; Filters a selection set for an insert object's effective name....
;; works to return a selection set of insert objects with dynamic
;; properties that have an anonymous (e.g "*U41") for its field 2 name
;;
;; Example usage (returns a crossing selection set of objects containing
;; the dynamic block "Detail Layout Grid")

;;;(setq dtlgrid (ssget "C" llp urp '((0 . "INSERT"))))
;;;(if (setq dtlgrid (ssdynblock dtlgrid "Detail Layout Grid"))
;;;		(progn
;;;       .....
;;;         )
;;;     )


(defun ssdynblock (ss effname / blkeffname c ssfdb)
  (prompt (strcat "\nFiltering for " effname "...\r"))
  (setq c 0
		ssfdb (ssadd)
		)

  (if ss
	(while (< c (sslength ss))
	  (setq	en	(ssname ss c)
			c	(1+ c)
			obj	(vlax-ename->vla-object en)
	  )
	  (if (vlax-property-available-p obj 'effectivename)
		(progn (setq blkeffname (strcase (vlax-get-property obj "effectivename")))
			   (if (wcmatch blkeffname (strcase effname))
				 (ssadd en ssfdb)
				 )
			   )
		)
	  )
	)
  ; returns selection set filtered for the block
  ; effectivename, if it has anything in it...
  (if (> (sslength ssfdb) 0) ssfdb)
)

;;
;;----------------------------------------------------------------------
;;
 (defun ECHG (ent fld val)
  (setq ent (subst (cons fld val) (assoc fld ent) ent))
  (entmod ent) )
