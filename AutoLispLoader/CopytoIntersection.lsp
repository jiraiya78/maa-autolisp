;;; =========================================================================
;;; File:        CopytoIntersection.lsp
;;; Command:     foo
;;; Description: Copies a selected object to every intersection point found among
;;;              selected gridlines (LINE, LWPOLYLINE, or XLINE).
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

(defun c:foo (/ *error* take pointlist3d get_intersections get_intersection_points adoc ss ob pt i j ipts all_ipts)
	(defun *error* ( msg )
		(if (not (member msg '("Function cancelled" "quit / exit abort")))
			(princ)
		)
		(if (and adoc) (vla-endundomark adoc))
		(setvar 'cmdecho 1)
		(princ)
	)
	(defun take (amount lst / ret)(repeat amount (setq ret (cons (car lst) (take (1- amount) (cdr lst))))))
	(defun pointlist3d (lst / ret) (while lst (setq	ret (cons (take 3 lst) ret) lst (cdddr lst))) (reverse ret))
	(defun get_intersections	(obj1 obj2 / var)
		(setq var (vlax-variant-value (vla-intersectwith obj1 obj2 0)))
		(if (< 0 (vlax-safearray-get-u-bound var 1))(vlax-safearray->list var))
	)
	(defun get_intersection_points (obj1 obj2) (pointlist3d (get_intersections obj1 obj2)))
	(setq adoc (vla-get-activedocument (vlax-get-acad-object))) 
	(princ "\nSelect gridlines to find intersections >")
	(setq 
		ss (ssget '((0 . "LINE,LWPOLYLINE,XLINE")))
		ob (car(entsel "\nSelect object to copy over grid>"))
		pt (getpoint "\nPick attachment point for selected object >")
		i -1
	)
	(cond
		((and pt ob ss )
		(while (< (setq i (1+ i)) (sslength ss))
			(setq eo (vlax-ename->vla-object (ssname ss i)))
			(setq j -1)
			(while (< (setq j (1+ j)) (sslength ss))
				(if(/= i j)
						(foreach m (get_intersection_points eo (vlax-ename->vla-object (ssname ss j)))
							(if (not (member m all_ipts)) 
								(setq  all_ipts (cons m all_ipts))
							)
						)
				)
			)
		)
		(vla-endundomark adoc)
		(vla-startundomark adoc)
		(setvar 'cmdecho 0)
		(foreach ipt all_ipts
			(command "_.copy" ob "" pt ipt"")
		)
		(setvar 'cmdecho 1)
		(vla-endundomark adoc)
		)
	)
    (princ)
)
