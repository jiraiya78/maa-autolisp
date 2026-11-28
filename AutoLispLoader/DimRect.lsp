;;; =========================================================================
;;; File:        DimRect.lsp
;;; Command:     DR
;;; Description: Labels selected closed polyline rectangles with width x height text at
;;;              a configurable height, precision, and placement.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

(defun c:DR ( / *error* oldOsmode kw sel sel2 ent entData obj v1 v2 v3 ptList xDim yDim textStr ptSel txtHt prec loop gr code pt midPt i cnt preSel usePick)
	
	;; Error handler to safely restore OSMODE if cancelled
	(defun *error* (msg)
		(if oldOsmode (setvar "OSMODE" oldOsmode))
		(redraw) ; Clear temporary graphics on exit
		(if (and msg
			(not (member (strcase msg)
				'("FUNCTION CANCELLED" "QUIT / EXIT ABORT" "CONSOLE BREAK"))))
				(princ (strcat "\n[DR] Error: " msg))
			)
			(princ)
		)
		
		;; Initialize global session defaults
		(if (null *RectLabel_TextHeight*) (setq *RectLabel_TextHeight* 2.5))
		(if (null *RectLabel_Precision*)  (setq *RectLabel_Precision* 0))
		(if (null *RectLabel_Placement*)  (setq *RectLabel_Placement* "Middle"))
		
		;; Settings Prompt Function
		(defun update-settings ( / newHt newPrec newPlc)
			(princ (strcat "\n--- Current Settings: Height = " (rtos *RectLabel_TextHeight* 2 2) 
				" | Precision = " (itoa *RectLabel_Precision*)
				" | Placement = " *RectLabel_Placement* " ---"))
				(setq newHt (getreal (strcat "\nEnter text height <" (rtos *RectLabel_TextHeight* 2 2) ">: ")))
				(if newHt (setq *RectLabel_TextHeight* newHt))
				
				(setq newPrec (getint (strcat "\nEnter decimal precision (0-8) <" (itoa *RectLabel_Precision*) ">: ")))
				(if (and newPrec (>= newPrec 0) (<= newPrec 8))
					(setq *RectLabel_Precision* newPrec)
				)
				
				(initget "Middle Pick")
				(setq newPlc (getkword (strcat "\nText placement [Middle/Pick] <" *RectLabel_Placement* ">: ")))
				(if newPlc (setq *RectLabel_Placement* newPlc))
			)
			
			;; --- Check for pre-selection (objects selected before running the command) ---
			(setq preSel (ssgetfirst))
			(if (and preSel (car preSel) (> (sslength (car preSel)) 0))
				(progn
					(setq sel (ssadd))
					(setq i 0)
					(while (< i (sslength (car preSel)))
						(setq ent (ssname (car preSel) i))
						(if (and ent (= (cdr (assoc 0 (entget ent))) "LWPOLYLINE"))
							(ssadd ent sel)
						)
						(setq i (1+ i))
					)
					(if (= (sslength sel) 0)
						(progn
							(princ "\n[DR] Pre-selection contained no LWPOLYLINE rectangles. Ignoring.")
							(setq sel nil)
						)
						(princ (strcat "\n[DR] Using " (itoa (sslength sel)) " pre-selected rectangle(s)."))
					)
				)
			)
			
			;; Main Loop: Prompt to Select Rectangle(s) OR adjust Settings
			;; ssget does not accept keywords, so we ask for a keyword first, then fall
			;; through to ssget (which supports window/crossing box selection).
			(while (null sel)
				(initget "Settings Height Precision Placement")
				(setq kw (getkword (strcat "\nSelect rectangle(s) or [Settings/Height/Precision/Placement] <Height="
					(rtos *RectLabel_TextHeight* 2 2)
					", Prec=" (itoa *RectLabel_Precision*)
					", Place=" *RectLabel_Placement* ">: ")))
					(cond
						((or (= kw "Settings") (= kw "Height") (= kw "Precision") (= kw "Placement"))
							(update-settings))
							(t
								;; No keyword -> let user pick with ssget (supports box selection)
								(princ "\nSelect rectangles (window/crossing box supported, Enter to finish)...")
								(setq sel (ssget '((0 . "LWPOLYLINE"))))
								(if (null sel)
									(progn
										(princ "\n[DR] No rectangles selected. Exiting.")
										(setq sel nil)
										(setq kw "EXIT"))
									)
								)
							)
						)
						
						;; Determine placement mode for this run:
						;;  - Multiple rectangles -> always Middle (immediate placement)
						;;  - Single rectangle  -> honor *RectLabel_Placement* (Middle or Pick)
						(if sel
							(progn
								(if (> (sslength sel) 1)
									(setq usePick nil)
									(setq usePick (= *RectLabel_Placement* "Pick"))
								)
								
								(setq oldOsmode (getvar "OSMODE"))
								(setvar "OSMODE" 0)
								(setq i 0 cnt 0)
								
								(while (< i (sslength sel))
									(setq ent (ssname sel i))
									(if (null ent)
										(progn
											(princ (strcat "\n[DR] Skipped index " (itoa i) ": entity is nil (deleted?)."))
											(setq entData nil))
											(setq entData (entget ent))
										)
										
										(if (and entData (= (cdr (assoc 0 entData)) "LWPOLYLINE"))
											(progn
												(setq ptList (mapcar 'cdr (vl-remove-if-not '(lambda (x) (= (car x) 10)) entData)))
												
												(if (>= (length ptList) 4)
													(progn
														(setq v1 (nth 0 ptList)
															v2 (nth 1 ptList)
															v3 (nth 2 ptList))
															
															(setq xDim (rtos (distance v1 v2) 2 *RectLabel_Precision*)
																yDim (rtos (distance v2 v3) 2 *RectLabel_Precision*))
																
																(setq textStr (strcat xDim " x " yDim))
																
																;; Compute rectangle center (average of all vertices)
																(setq midPt (list
																	(/ (apply '+ (mapcar 'car  ptList)) (float (length ptList)))
																	(/ (apply '+ (mapcar 'cadr ptList)) (float (length ptList)))
																	0.0))
																	
																	(setq ptSel nil)
																	(if usePick
																		;; --- LIVE PREVIEW PLACEMENT LOOP (single rect, Pick mode) ---
																		(progn
																			(princ (strcat "\nPick insertion point for label \"" textStr "\" (hover to preview)..."))
																			(setq loop t)
																			(while loop
																				(setq gr (grread t 15 0)
																					code (car gr)
																					pt (cadr gr))
																					
																					(cond
																						;; Mouse Move (5) - Draw temporary live text preview
																						((= code 5)
																							(redraw) ; Clear previous preview frame
																							(grtext -1 (strcat " Label: " textStr))
																							(grdraw pt (polar pt 0 *RectLabel_TextHeight*) 1)
																						)
																						
																						;; Left Click (3) - Confirm Point Location
																						((= code 3)
																							(setq ptSel pt)
																							(setq loop nil))
																							
																							;; Right Click or Cancel (25, 11, etc.)
																							((or (= code 25) (= code 11) (and (= code 2) (= pt 13)))
																								(setq loop nil))
																							)
																						)
																						(redraw) ; Clear temporary graphics
																					)
																					;; --- MIDDLE PLACEMENT: use rectangle center ---
																					(setq ptSel midPt)
																				)
																				
																				;; Insert actual MTEXT entity if location selected
																				(if ptSel
																					(progn
																						(entmake
																							(list
																								'(0 . "MTEXT")
																								'(100 . "AcDbEntity")
																								'(100 . "AcDbMText")
																								(cons 10 ptSel)
																								(cons 40 *RectLabel_TextHeight*)
																								(cons 1 textStr)
																								(cons 71 5)
																								(cons 50 0.0)
																							)
																						)
																						(setq cnt (1+ cnt))
																					)
																				)
																			)
																			(princ (strcat "\n[DR] Skipped entity " (itoa i) ": only "
																				(itoa (length ptList)) " vertices (need >= 4)."))
																			)
																		)
																		(if entData
																			(princ (strcat "\n[DR] Skipped entity " (itoa i) ": not a 2D Polyline (type="
																				(cdr (assoc 0 entData)) ")."))
																			)
																		)
																		(setq i (1+ i))
																	)
																	
																	(setvar "OSMODE" oldOsmode)
																	(princ (strcat "\nSuccessfully added " (itoa cnt) " label(s)."))
																)
															)
															
															(*error* nil)
														)
														
														(princ "\nLoaded DimRect.lsp with Live Preview! Type 'DR' to run.")
														(princ)
														
