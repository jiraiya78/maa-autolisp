;;; =========================================================================
;;; File:        PSLTSZero.lsp
;;; Command:     PS0
;;; Description: Sets PSLTSCALE and MSLTSCALE to 0 on every paper space layout.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================
(defun c:PS0(/ tab)
  
  (foreach l (layoutlist) (setvar 'ctab l) (setvar 'psltscale 0))

  
  (foreach l (layoutlist) (setvar 'ctab l) (setvar 'msltscale 0))
  
)