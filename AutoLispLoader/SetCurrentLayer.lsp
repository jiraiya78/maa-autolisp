;;; =========================================================================
;;; File:        SetCurrentLayer.lsp
;;; Command:     SCL
;;; Description: Opens a live-search WPF dialog of drawing layers and sets the
;;;              chosen layer current (optional object-pick default).
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

(defun c:SCL ( / *error* lay layerList tmpOut wsh psCommand f selectedLayer objLay )

  ;; Error & Cleanup Handler
  (defun *error* (msg)
    (if (and tmpOut (findfile tmpOut)) (vl-file-delete tmpOut))
    (vla-endundomark (vla-get-activedocument (vlax-get-acad-object)))
    (if (and msg (not (wcmatch (strcase msg) "*CANCEL*,*QUIT*")))
      (princ (strcat "\nError: " msg))
    )
    (princ)
  )

  (vl-load-com)
  (vla-startundomark (vla-get-activedocument (vlax-get-acad-object)))

  ;; 1. Get Drawing Layers efficiently
  (setq layerList '())
  (setq lay (tblnext "LAYER" T))
  (while lay
    (setq layerList (cons (cdr (assoc 2 lay)) layerList))
    (setq lay (tblnext "LAYER"))
  )
  (setq layerList (acad_strlsort layerList))

  ;; 2. Create output temp file path
  (setq tmpOut (vl-filename-mktemp "scl_out.txt"))

  ;; 3. Build inline PowerShell command string safely
  (setq psCommand 
    (strcat
      "powershell -NoProfile -ExecutionPolicy Bypass -Command \""
      "Add-Type -AssemblyName PresentationFramework,PresentationCore,WindowsBase; "
      "$layers = @("
    )
  )
  (foreach l layerList
    (setq psCommand (strcat psCommand "'" (vl-string-subst "''" "'" l) "',"))
  )
  (setq psCommand 
    (strcat 
      psCommand 
      ");"
      "$win = New-Object System.Windows.Window;"
      "$win.Title = 'Set Current Layer (Live Search)';"
      "$win.Width = 360; $win.Height = 480;"
      "$win.WindowStartupLocation = 'CenterScreen'; $win.ResizeMode = 'NoResize';"
      "$grid = New-Object System.Windows.Controls.Grid; $grid.Margin = '12';"
      "$stack = New-Object System.Windows.Controls.StackPanel;"
      "$lbl = New-Object System.Windows.Controls.Label; $lbl.Content = 'Search Layer to Set Current:';"
      "$txt = New-Object System.Windows.Controls.TextBox; $txt.FontSize = 14; $txt.Padding = '4'; $txt.Margin = '0,0,0,10';"
      "$lb = New-Object System.Windows.Controls.ListBox; $lb.Height = 280; $lb.FontSize = 13;"
      "$lb.ItemsSource = $layers;"
      "$btn = New-Object System.Windows.Controls.Button; $btn.Content = 'Set as Current Layer';"
      "$btn.Height = 35; $btn.Margin = '0,10,0,0'; $btn.FontWeight = 'Bold';"
      "$txt.Add_TextChanged({ "
        "$filter = $txt.Text; "
        "$lb.ItemsSource = @($layers | Where-Object { $_ -like \\\"*$filter*\\\" }); "
        "if ($lb.Items.Count -gt 0) { $lb.SelectedIndex = 0 } "
      "});"
      "$selectAction = { "
        "if ($lb.SelectedItem) { "
          "Set-Content '" (vl-string-translate "\\" "/" tmpOut) "' $lb.SelectedItem; "
          "$win.DialogResult = $true; $win.Close(); "
        "} "
      "};"
      "$lb.Add_MouseDoubleClick($selectAction);"
      "$btn.Add_Click($selectAction);"
      "$win.Add_Loaded({ $txt.Focus() });"
      "$stack.Children.Add($lbl) | Out-Null;"
      "$stack.Children.Add($txt) | Out-Null;"
      "$stack.Children.Add($lb) | Out-Null;"
      "$stack.Children.Add($btn) | Out-Null;"
      "$grid.Children.Add($stack) | Out-Null;"
      "$win.Content = $grid;"
      "$win.ShowDialog() | Out-Null;"
      "\""
    )
  )

  ;; 4. Execute PowerShell directly via WScript.Shell
  (setq wsh (vlax-create-object "WScript.Shell"))
  (vlax-invoke-method wsh 'Run psCommand 0 :vlax-true)
  (vlax-release-object wsh)

  ;; 5. Read Choice & Set Active Layer
  (if (findfile tmpOut)
    (progn
      (setq f (open tmpOut "r"))
      (setq selectedLayer (read-line f))
      (close f)

      (if (and selectedLayer (/= selectedLayer ""))
        (progn
          (setq objLay (tblobjname "LAYER" selectedLayer))
          (if objLay
            (progn
              (setvar "CLAYER" selectedLayer)
              (princ (strcat "\nCurrent layer changed to: \"" selectedLayer "\"."))
            )
            (princ (strcat "\nLayer \"" selectedLayer "\" does not exist."))
          )
        )
      )
    )
    (princ "\nOperation cancelled.")
  )

  ;; Clean up temporary file
  (*error* nil)
  (princ)
)

(princ "\nType 'SCL' to run Fast Inline Set Current Layer tool.")
(princ)