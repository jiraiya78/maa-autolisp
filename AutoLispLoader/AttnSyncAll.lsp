;;; =========================================================================
;;; File:        AttnSyncAll.lsp
;;; Command:     SyncAllAtts
;;; Description: Synchronizes attributes for every attributed block in the
;;;              drawing by running ATTSYNC on each block definition.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

(defun c:SyncAllAtts ( / tbl bName )
  (setvar "CMDECHO" 0) ; Suppress command line clutter during loop
  (princ "\nScanning drawing for blocks with attributes...")
  
  ;; Loop through the block table
  (setq tbl (tblnext "BLOCK" T)) ; Get the first block in the table
  
  (while tbl
    ;; Check if the block has attributes (bit flag 2)
    (if (= (logand (cdr (assoc 70 tbl)) 2) 2)
      (progn
        (setq bName (cdr (assoc 2 tbl))) ; Get the block name
        
        ;; Check if it's not a dynamic block sub-component (names starting with *)
        (if (not (wcmatch bName "`**"))
          (progn
            (princ (strcat "\nSyncing block: " bName))
            ;; Use standard command function with a preceding "." and "_" to ensure global execution
            (vl-cmdf "._ATTSYNC" "_Name" bName)
          )
        )
      )
    )
    (setq tbl (tblnext "BLOCK")) ; Move to the next block
  )
  
  (setvar "CMDECHO" 1)
  (princ "\n--- All attribute blocks have been synchronized! ---")
  (princ)
)

;; Shortcut loader message
(princ "\nType 'SyncAllAtts' to run the routine.")
(princ)