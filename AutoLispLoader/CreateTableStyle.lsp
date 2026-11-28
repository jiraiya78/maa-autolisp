;;; =========================================================================
;;; File:        CreateTableStyle.lsp
;;; Command:     CreateTableStyle
;;; Description: Creates or replaces a custom AutoCAD table style with user-defined
;;;              name, title/data text heights, and cell margins.
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================

(vl-load-com)
(defun c:CreateTableStyle()
    ;; Get user input for table style name and other parameters
    (setq styleKey (getstring "\nEnter table style name <MyTableStyle>: ")
          titleHeight (getreal "\nEnter text height for title row <1.5>: ")
          dataHeight (getreal "\nEnter text height for data and header rows <1.0>: ")
          cellMargin (getreal "\nEnter cell margin (both horizontal and vertical) <0.4>: "))
    
    ;; Set default values if user presses enter
    (if (or (null styleKey) (= styleKey "")) (setq styleKey "MyTableStyle"))
    (if (null titleHeight) (setq titleHeight 1.5))
    (if (null dataHeight) (setq dataHeight 1.0))
    (if (null cellMargin) (setq cellMargin 0.4))
    
    ;; Get the AutoCAD application and current document
    (setq acadApp (vlax-get-acad-object))
    (setq acadDoc (vla-get-ActiveDocument acadApp))

    ;; Get the Dictionaries collection and the TableStyle dictionary
    (setq dicts (vla-get-Dictionaries acadDoc))
    (setq dictObj (vla-Item dicts "acad_tablestyle"))
   
    ;; Check if the table style already exists and delete it
    (vl-catch-all-apply
        '(lambda ()
            (vla-Item dictObj styleKey)  ; Try to get the existing style
            (vla-Delete (vla-Item dictObj styleKey))  ; If found, delete it
            (princ (strcat "\nExisting table style '" styleKey "' deleted."))
         )
    )

    ;; Create a custom table style
    (setq custObj (vla-AddObject dictObj styleKey "AcDbTableStyle"))

    ;; Set the name and description for the style
    (vla-put-Name custObj styleKey)
    (vla-put-Description custObj (strcat "Custom table style created by " (getvar "LOGINNAME")))

    ;; Sets the bit flag value for the style
    (vla-put-BitFlags custObj 1)

    ;; Sets the direction of the table, top to bottom or bottom to top
    (vla-put-FlowDirection custObj acTableTopToBottom)

    ;; Sets the supression of the table header
    (vla-put-HeaderSuppressed custObj :vlax-false)

    ;; Sets the horizontal and vertical margin for the table cells
    (vla-put-HorzCellMargin custObj cellMargin)
    (vla-put-VertCellMargin custObj cellMargin)

    ;; Sets the supression of the table title
    (vla-put-TitleSuppressed custObj :vlax-false)

    ;; Set the alignment for the Data, Header, and Title rows
    (vla-SetAlignment custObj (+ acDataRow acTitleRow) acMiddleCenter)
    (vla-SetAlignment custObj acHeaderRow acMiddleCenter)

    ;; Set the background color for the Header and Title rows
    (setq colObj (vlax-create-object (strcat "AutoCAD.AcCmColor." (substr (getvar "ACADVER") 1 2))))
    (vla-SetRGB colObj 40 40 40)
    (vla-SetBackgroundColor custObj (+ acHeaderRow acTitleRow) colObj)

    ;; Clear the background color for the Data rows
    (vla-SetBackgroundColorNone custObj acDataRow :vlax-true)

    ;; Set the bottom grid color for the Title row
    ;(vla-SetRGB colObj 0 0 255)
    ;(vla-SetGridColor custObj acHorzBottom acTitleRow colObj)

    ;; Set the bottom grid lineweight for the Title row
    (vla-SetGridLineWeight custObj acHorzBottom acTitleRow acLnWt025)

    ;; Set the inside grid lines visible for the data and header rows
    (vla-SetGridVisibility custObj acHorzInside  (+ acDataRow acHeaderRow) :vlax-true)

    ;; Set the text height for the Title, Header and Data rows using user input values
    (vla-SetTextHeight custObj acTitleRow titleHeight)
    (vla-SetTextHeight custObj (+ acDataRow acHeaderRow) dataHeight)

    ;; Set the text style for all rows
    (vla-SetTextStyle custObj (+ acDataRow acHeaderRow acTitleRow) "Standard")

    ;; Set this table style as the default using multiple approaches to ensure it works
    (vl-catch-all-apply '(lambda () 
        (setq tables (vla-get-Tables acadDoc))
        (vla-put-TableStyleId tables (vla-get-ObjectId custObj))))
    
    (command "_.TABLESTYLE" "_S" styleKey "")
    (setvar "CTABLESTYLE" styleKey)

    ;; Release the color object
    (vlax-release-object colObj)
    
    ;; Print confirmation message with current date/time and user
    (princ (strcat "\nTable style '" styleKey "' has been created and set as default."
                   "\nCreated by: " (getvar "LOGINNAME")
                   "\nDate: " (menucmd "M=$(edtime,$(getvar,DATE),YYYY-MM-DD HH:MM:SS)")))
    (princ)
)
