;;; =========================================================================
;;; File:        LayerControl.lsp
;;; Command:     SL, RL, cl, FL, OL, LO, ULO, fa, ta, OA, UA, openall, savelayerstate, restorelayerstate, dellayerstate
;;; Description: Quick layer utilities: set/rename/change/freeze/off/lock, bulk thaw/on/
;;;              unlock, and temporary layer-state save/restore.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

(defun c:SL () (prompt "nPick entity on the Layer you want current: ") (setq name (cdr (assoc 8 (entget (car (entsel)))))) (command "Layer" "s" name "") (princ) )

(defun c:RL () (prompt "nPick entity on the Layer you want rename: ") (setq name (cdr (assoc 8 (entget (car (entsel)))))) (command "Layer" "rename" name (getstring "Enter new name: ") "") (princ) )

(defun c:cl () (prompt "\nSelect the entities you want to change: ") (setq ss (ssget)) (prompt "\nPick an entity on the target Layer: ") (setq name (cdr (assoc 8 (entget (car (entsel)))))) (command "chprop" ss "" "La" name "") (princ) )

(defun c:FL () (prompt "\nPick entity on the Layer you want to freeze: ") (setq name (cdr (assoc 8 (entget (car (entsel)))))) (command "Layer" "f" name "") (princ) )

(defun c:OL () (prompt "\nPick entity on the Layer you want to turn off: ") (setq name (cdr (assoc 8 (entget (car (entsel)))))) (command "Layer" "off" name "") (princ) )

(defun c:LO () (prompt "\nPick entity on the Layer you want to Lock: ") (setq name (cdr (assoc 8 (entget (car (entsel)))))) (command "Layer" "lock" name "") (princ) )

(defun c:ULO () (prompt "\nPick entity on the Layer you want to UnLock: ") (setq name (cdr (assoc 8 (entget (car (entsel)))))) (command "Layer" "unlock" name "") (princ) )

(defun c:fa () (command "layer" "f" "*" ""))

(defun c:ta () (command "layer" "t" "*" ""))

(defun c:OA () (command "layer" "ON" "*" ""))

(defun c:UA () (command "layer" "UNLOCK" "*" ""))

(defun C:openall ()
	(command "layer" "t" "*" "")
	(command "layer" "ON" "*" "")
	(command "layer" "UNLOCK" "*" "")
)

	(defun C:savelayerstate ()
		(command "-layer" "A" "d" "temp" "" "")
		(command "-layer" "A" "s" "temp" "" "" "")
	)
	
		(defun C:restorelayerstate ()
		
		(command "-layer" "A" "R" "temp" "" "" "")
		(command "-layer" "A" "d" "temp" "" "" "")
	)
	(defun C:dellayerstate ()
		(command "-layer" "A" "d" "temp" "" "" "")
	)
	
