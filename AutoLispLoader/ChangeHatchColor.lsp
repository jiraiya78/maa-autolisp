;;; =========================================================================
;;; File:        ChangeHatchColor.lsp
;;; Command:     CHC
;;; Description: Changes all hatch colors in the drawing and nested
;;;              block definitions (not Xrefs) to a user-specified ACI color.
;;; Author:      M. Azri Afifi
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

(vl-load-com)
(setq *activedoc* (vla-get-activedocument (vlax-get-acad-object)))

(defun c:CHC ( / obj vlobj mainBlock childEnt vlobj num ss ent1 ent2 tstr1 tstr2)

(GetLockedLayers) 		;Get locked layers list and save
(UnlockLockedLayers)	;Unlock all layers
(setq num (getint "\nEnter color code for all hatch:"))

  (setq obj (entnext))
  (while obj
    (setq vlobj (vlax-ename->vla-object obj))
	
 (if (wcmatch (vla-get-ObjectName vlobj) "*Hatch") 	;AcDbFcf is Geometric Tolerance
       (foreach prop '(Color)
        ;; not all such entity types have all 3 properties, but all have at least one
        (if (vlax-property-available-p vlobj prop)
          (vlax-put vlobj prop num); ByLayer
        ); if
       ); foreach
      ); if
	  
     (setq obj (entnext obj))
    );setq
		

  ;-------------- Process entities within blocks ----------------------
  
  (setq mainBlock (tblnext "block" t))
  (while mainBlock
    (setq childEnt (cdr (assoc -2 mainBlock)))
		(while childEnt

		  (setq vlobj (vlax-ename->vla-object childEnt))
		  
		 	 (if (wcmatch (vla-get-ObjectName vlobj) "*Hatch")
					(foreach prop '(Color)
				;; not all such entity types have all 3 properties, but all have at least one
					(if (vlax-property-available-p vlobj prop)
						(vlax-put vlobj prop num); ByLayer=256 ByBlock=0
					); if
				); foreach

			); if

  			(setq childEnt (entnext childEnt))
	  	);end while
    (setq mainBlock (tblnext "block"))
    
	);while
  
  ; ------------------- end process entities within blocks --------------------------------
  
  (command ".regen")
  (prompt "\n--> Changing Hatch Color Completed <--")

	(princ)  

  (RelockLockedLayers)	;Relock all formerly locked layers
  
  ) ; defun
  
;; =============================================================================  
;; Routine to get locked layer list, unlock them and relock them back
;; Credits; Kent1Copper of Autodesk forum
;; https://forums.autodesk.com/t5/visUnlockLockedLayers-lisp-autolisp-and-general/create-list-of-locked-layers-lock-amp-unlock-again/m-p/9307117#M395721

(defun GetLockedLayers (/ lay); = Get Locked Layers
  (while (setq lay (tblnext "layer" (not lay)))
    (if (= (logand (cdr (assoc 70 lay)) 4) 4); locked
      (setq LockedLayers (strcat (cond (LockedLayers) ("")) (cdr (assoc 2 lay)) ","))
    ); if
  ); while
); defun

(defun UnlockLockedLayers (); = Unlock All Layers
  (command "_.layer" "_unlock" "*" "")
); defun

(defun RelockLockedLayers () ; = Relock [formerly] Locked Layers
  (command "_.layer" "_lock" LockedLayers "")
); defun

(vl-load-com) (princ)
;; =============================================================================

  (prompt "\n==========================================")
  (prompt "\n|| Change Hatch Color LISP v1.0 by Azri ||")
  (prompt "\n==========================================")
  (prompt "\n--> CHC - to start.")
 
  (princ)