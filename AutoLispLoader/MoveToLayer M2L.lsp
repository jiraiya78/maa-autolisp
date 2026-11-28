;;; =========================================================================
;;; File:        MoveToLayer M2L.lsp
;;; Command:     M2L
;;; Description: Moves selected entities to a chosen layer using a character-by-
;;;              character instant search window.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================
(defun c:M2L ( / *error* ss lay layerList tmpTxt tmpOut tmpPs1 
                 wsh f selectedLayer i ent entData srcLayer lockedLayers objLay )

  ;; Error & Cleanup Handler
  (defun *error* (msg)
    ;; Relock any layers that were temporarily unlocked
    (if lockedLayers
      (foreach layName lockedLayers
        (if (setq objLay (tblobjname "LAYER" layName))
          (entmod (subst (cons 70 (logior (cdr (assoc 70 (entget objLay))) 4))
                         (assoc 70 (entget objLay))
                         (entget objLay)))
        )
      )
    )
    (if (and tmpTxt (findfile tmpTxt)) (vl-file-delete tmpTxt))
    (if (and tmpOut (findfile tmpOut)) (vl-file-delete tmpOut))
    (if (and tmpPs1 (findfile tmpPs1)) (vl-file-delete tmpPs1))
    (vla-endundomark (vla-get-activedocument (vlax-get-acad-object)))
    (if (and msg (not (wcmatch (strcase msg) "*CANCEL*,*QUIT*")))
      (princ (strcat "\nError: " msg))
    )
    (princ)
  )

  (vl-load-com)
  (vla-startundomark (vla-get-activedocument (vlax-get-acad-object)))

  ;; 1. Select Objects
  (prompt "\nSelect entity/entities to move: ")
  (setq ss (ssget))

  (if ss
    (progn
      ;; 2. Get Drawing Layers
      (setq layerList '())
      (setq lay (tblnext "LAYER" T))
      (while lay
        (setq layerList (cons (cdr (assoc 2 lay)) layerList))
        (setq lay (tblnext "LAYER"))
      )
      (setq layerList (acad_strlsort layerList))

      ;; 3. Create Temp Files
      (setq tmpTxt (vl-filename-mktemp "lay_in.txt"))
      (setq tmpOut (vl-filename-mktemp "lay_out.txt"))
      (setq tmpPs1 (vl-filename-mktemp "lay_ui.ps1"))

      ;; Write layers to text file
      (setq f (open tmpTxt "w"))
      (foreach l layerList (write-line l f))
      (close f)

      ;; 4. Write PowerShell WPF GUI Script
      (setq f (open tmpPs1 "w"))
      (write-line "Add-Type -AssemblyName PresentationFramework,PresentationCore,WindowsBase" f)
      (write-line (strcat "$layers = @(Get-Content '" (vl-string-translate "\\" "/" tmpTxt) "')") f)
      (write-line "$win = New-Object System.Windows.Window" f)
      (write-line "$win.Title = 'Move to Layer (Live Search)'; $win.Width = 360; $win.Height = 480" f)
      (write-line "$win.WindowStartupLocation = 'CenterScreen'; $win.ResizeMode = 'NoResize'" f)
      
      (write-line "$grid = New-Object System.Windows.Controls.Grid; $grid.Margin = '12'" f)
      (write-line "$stack = New-Object System.Windows.Controls.StackPanel" f)
      
      ;; Search Box
      (write-line "$lbl = New-Object System.Windows.Controls.Label; $lbl.Content = 'Search Layer:'" f)
      (write-line "$txt = New-Object System.Windows.Controls.TextBox; $txt.FontSize = 14; $txt.Padding = '4'; $txt.Margin = '0,0,0,10'" f)
      
      ;; List Box
      (write-line "$lb = New-Object System.Windows.Controls.ListBox; $lb.Height = 280; $lb.FontSize = 13" f)
      (write-line "$lb.ItemsSource = $layers" f)
      
      ;; Select Button
      (write-line "$btn = New-Object System.Windows.Controls.Button; $btn.Content = 'Move to Selected Layer'" f)
      (write-line "$btn.Height = 35; $btn.Margin = '0,10,0,0'; $btn.FontWeight = 'Bold'" f)

      ;; --- Character-by-Character Live Filter ---
      (write-line "$txt.Add_TextChanged({" f)
      (write-line "  $filter = $txt.Text" f)
      (write-line "  $lb.ItemsSource = @($layers | Where-Object { $_ -like \"*$filter*\" })" f)
      (write-line "  if ($lb.Items.Count -gt 0) { $lb.SelectedIndex = 0 }" f)
      (write-line "})" f)

      ;; --- Selection Handling ---
      (write-line "$selectAction = {" f)
      (write-line "  if ($lb.SelectedItem) {" f)
      (write-line (strcat "    Set-Content '" (vl-string-translate "\\" "/" tmpOut) "' $lb.SelectedItem") f)
      (write-line "    $win.DialogResult = $true; $win.Close()" f)
      (write-line "  }" f)
      (write-line "}" f)

      (write-line "$lb.Add_MouseDoubleClick($selectAction)" f)
      (write-line "$btn.Add_Click($selectAction)" f)
      
      ;; Set Auto-Focus on Load
      (write-line "$win.Add_Loaded({ $txt.Focus() })" f)

      (write-line "$stack.Children.Add($lbl) | Out-Null" f)
      (write-line "$stack.Children.Add($txt) | Out-Null" f)
      (write-line "$stack.Children.Add($lb) | Out-Null" f)
      (write-line "$stack.Children.Add($btn) | Out-Null" f)
      (write-line "$grid.Children.Add($stack) | Out-Null" f)
      (write-line "$win.Content = $grid" f)
      (write-line "$win.ShowDialog() | Out-Null" f)
      (close f)

      ;; 5. Execute WPF UI hiddenly and wait for response
      (setq wsh (vlax-create-object "WScript.Shell"))
      (vlax-invoke-method wsh 'Run 
        (strcat "powershell -ExecutionPolicy Bypass -WindowStyle Hidden -File \"" tmpPs1 "\"") 
        0 :vlax-true
      )
      (vlax-release-object wsh)

      ;; 6. Read Choice & Update Layer
      (if (findfile tmpOut)
        (progn
          (setq f (open tmpOut "r"))
          (setq selectedLayer (read-line f))
          (close f)

          (if (and selectedLayer (/= selectedLayer ""))
            (progn
              (setq lockedLayers '()
                    i 0)
              
              ;; Find locked source layers and unlock them
              (repeat (sslength ss)
                (setq ent (ssname ss i))
                (setq entData (entget ent))
                (setq srcLayer (cdr (assoc 8 entData)))
                (setq objLay (tblobjname "LAYER" srcLayer))
                
                ;; Bit 4 (value 4) in DXF code 70 denotes locked layer status
                (if (and objLay (= (logand (cdr (assoc 70 (entget objLay))) 4) 4))
                  (progn
                    ;; Unlock layer bitwise
                    (entmod (subst (cons 70 (- (cdr (assoc 70 (entget objLay))) 4))
                                   (assoc 70 (entget objLay))
                                   (entget objLay)))
                    ;; Keep track of layers unlocked during operation
                    (if (not (member srcLayer lockedLayers))
                      (setq lockedLayers (cons srcLayer lockedLayers))
                    )
                  )
                )
                (setq i (1+ i))
              )

              ;; Move entities
              (setq i 0)
              (repeat (sslength ss)
                (setq ent (ssname ss i))
                (setq entData (entget ent))
                (setq entData (subst (cons 8 selectedLayer) (assoc 8 entData) entData))
                (entmod entData)
                (setq i (1+ i))
              )
              
              (princ (strcat "\nMoved " (itoa (sslength ss)) " object(s) to layer: \"" selectedLayer "\"."))
            )
          )
        )
        (princ "\nOperation cancelled.")
      )

      ;; Clean up & restore locked states
      (*error* nil)
    )
  )
  (princ)
)

(princ "\nType 'M2L' to run Move to Layer tool.")
(princ)