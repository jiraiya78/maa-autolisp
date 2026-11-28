;;; =========================================================================
;;; File:        SelectBlockAlongLine.lsp
;;; Command:     fence_select
;;; Description: Fence-selects objects along a picked LINE or LWPOLYLINE path.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================
(defun c:fence_select (/ crossing_ename e_name)
	(setq crossing_ename (car (entsel "\n Pick crossing entity: ")))
	(cond
		(= "LWPOLYLINE" (setq e_name (cdr (assoc 0 (entget crossing_ename))))
			(setq fence_sset (ssget "_f" (mapcar 'cdr (vl-remove-if-not '(lambda (dxf_group) (= 10 (car dxf_group))) (entget crossing_ename)))))
		)
		(= "LINE" e_name
			(setq fence_sset (ssget "_f" (mapcar 'cdr (vl-remove-if-not '(lambda (dxf_group) (member (car dxf_group) '(10 11))) (entget crossing_ename)))))
		)
		(
			t
		)
	)
	(if fence_sset (sssetfirst nil (ssdel crossing_ename fence_sset)))
)