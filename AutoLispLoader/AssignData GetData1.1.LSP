;;; =========================================================================
;;; File:        AssignData GetData1.1.LSP
;;; Command:     assigndata, getdata
;;; Description: Assigns LDATA to entities with optional text labels; GetData
;;;              exports data, type, length, and area for closed polylines to CSV.
;;; Author:      M.Azri Afifi
;;; Version:     1.1
;;; Date:        28-11-2026
;;; =========================================================================

; Initialize global variables for options
(setq *label-on* T)
(setq *label-height* 2.5)

; Function to display options and get user input
(defun get-options ()
  (initget "ON OFF")
  (setq *label-on* (getkword (strcat "\nSet text label [ON/OFF] <" (if *label-on* "ON" "OFF") ">: ")))
  (if (= *label-on* "OFF")
    (setq *label-on* nil)
    (setq *label-on* T)
  )
  (setq *label-height* (getreal (strcat "\nSet text label height <" (rtos *label-height* 2 2) ">: ")))
  (if (not *label-height*) (setq *label-height* 2.5))
)

(defun c:assigndata (/ ent data pt current-data user-input)
  (while T
    (progn
      ; Provide an option to change settings
      (initget "O")
      (setq user-input (getkword "\nSelect an entity or [O]ptions (Press Enter to select entity): "))
      
      ; If user chooses Options, call the get-options function
      (if (= user-input "O")
        (get-options)
        
        ; If user input is not "Options", proceed with entity selection and data assignment
        (progn
          ; Select a single entity
          (while (not (setq ent (car (entsel "\nSelect an entity: ")))))
          ; Get current data if it exists
          (setq current-data (vlax-ldata-get ent "MyKey" ""))

          ; Prompt the user to enter the data, allowing spaces and showing current data as default
          (initget 128)
          (setq data (EditEnter "Enter Data" "Key in data for this entity" current-data 25)) ;edit width

          ; If user does not enter new data, use the current data
          (if (= data "") (setq data current-data))
          ; Assign linked data to the selected entity
          (vlax-ldata-put ent "MyKey" data)

          ; If text label is ON, prompt for a point and create the text label
          (if *label-on*
            (progn
              (setq pt (getpoint "\nSelect a point for the text label: "))
              (entmake
                (list
                  (cons 0 "TEXT")            ; Entity type
                  (cons 10 pt)               ; Insertion point
                  (cons 40 *label-height*)   ; Text height
                  (cons 1 data)              ; Text string
                  (cons 7 "Standard")        ; Text style name
                  (cons 72 1)                ; Text alignment (Middle center)
                  (cons 11 pt)               ; Alignment point
                )
              )
            )
          )
          (princ)
        )
      )
    )
  )
)

(defun get-entity-length (ent)
  "Get the length of a line or polyline entity."
  (cond
    ((= (cdr (assoc 0 (entget ent))) "LINE")
     (distance (cdr (assoc 10 (entget ent)))
               (cdr (assoc 11 (entget ent)))))
    ((= (cdr (assoc 0 (entget ent))) "LWPOLYLINE")
     (vlax-curve-getDistAtParam ent (vlax-curve-getEndParam ent)))
    ((= (cdr (assoc 0 (entget ent))) "POLYLINE")
     (vlax-curve-getDistAtParam ent (vlax-curve-getEndParam ent)))
  )
)

(defun is-polyline-closed (ent)
  "Return T if polyline or lwpolyline is closed."
  (cond
    ((= (cdr (assoc 0 (entget ent))) "LWPOLYLINE")
      (= 1 (logand (cdr (assoc 70 (entget ent))) 1))
    )
    ((= (cdr (assoc 0 (entget ent))) "POLYLINE")
      (= 1 (logand (cdr (assoc 70 (entget ent))) 1))
    )
    (T nil)
  )
)

(defun get-entity-area (ent)
  "Return area for closed polylines. Otherwise nil."
  (if (and (or (= (cdr (assoc 0 (entget ent))) "LWPOLYLINE")
               (= (cdr (assoc 0 (entget ent))) "POLYLINE"))
           (is-polyline-closed ent))
    (vlax-curve-getArea ent)
    nil
  )
)

(defun write-csv (filename data)
  "Write data to a CSV file."
  (setq file (open filename "w"))
  (print (strcat "Writing to file: " filename)) ; Debug output
  (if file
    (progn
      (foreach row data
        (write-line (apply 'strcat (intersperse "," row)) file)
        (print (strcat "Writing row: " (apply 'strcat (intersperse "," row)))) ; Debug output
      )
      (close file)
      (print (strcat "Data successfully written to " filename)) ; Debug output
    )
    (print "Failed to open file for writing.") ; Debug output
  )
)

(defun intersperse (sep lst)
  "Intersperse a separator between elements of a list."
  (if lst
    (cdr (apply 'append (mapcar (function (lambda (x) (list sep x))) lst)))
    lst)
)

(defun c:getdata ()
  "Export entity data to a CSV file. Area is only for closed polylines."
  (setq ss (ssget '((0 . "LINE,LWPOLYLINE,POLYLINE"))))
  (if ss
    (progn
      (setq data (list (list "Entity Name" "Entity Type" "Entity Length" "Entity Area"))) ; add "Entity Area"
      (setq i 0)
      (repeat (sslength ss)
        (setq ent (ssname ss i))
        (setq enttype (cdr (assoc 0 (entget ent))))
        (setq entname (vlax-ldata-get ent "MyKey" "N/A"))
        (setq entlength (rtos (get-entity-length ent) 2 2))
        (setq entarea (get-entity-area ent))
        (if entarea
          (setq entarea (rtos entarea 2 2))
          (setq entarea "N/A")
        )
        (print (strcat "Entity Name: " entname " | Entity Type: " enttype " | Entity Length: " entlength " | Entity Area: " entarea))
        (setq data (append data (list (list entname enttype entlength entarea))))
        (setq i (1+ i))
      )
      (setq filename (getfiled "Save CSV file as" "" "csv" 1))
      (if filename
        (progn
          (print (strcat "Filename selected: " filename))
          (write-csv filename data)
          (princ (strcat "\nData exported to " filename))
        )
        (princ "\nNo file selected.")
      )
    )
    (princ "\nNo entities selected.")
  )
  (princ)
)

;;-------------------------=={ Popup }==----------------------;;
;;                                                            ;;
;;  Displays a pop-up message box prompting the user.         ;;
;;------------------------------------------------------------;;
;;  Author: Lee Mac, Copyright © 2012 - www.lee-mac.com       ;;
;;------------------------------------------------------------;;
;;  Arguments:                                                ;;
;;  title - Text to be displayed in the pop-up title bar      ;;
;;  msg   - Text content of the pop-up message box            ;;
;;  flags - Integer indicating icon & button appearance       ;;
;;          Reference: http://lee-mac.com/popup.html          ;;
;;------------------------------------------------------------;;
;;  Returns:  Integer indicating the button pressed to exit   ;;
;;------------------------------------------------------------;;

(defun LM:popup ( title msg flags / wsh res )
   (if (setq wsh (vlax-create-object "wscript.shell"))
       (progn
           (setq res (vl-catch-all-apply 'vlax-invoke-method (list wsh 'popup msg 0 title flags)))
           (vlax-release-object wsh)
           (if (null (vl-catch-all-error-p res))
               res
           )
       )
   )
)

;-------------------------------------------------------------------------------
; EditEnter - Dialog with edit_box using the enter key as the accept key
; Arguments: 4
;   Title$ = Title of dialog
;   Prompt$ = Prompt of dialog
;   Value$ = Text value to edit
;   EditWidth~ = Number of characters in edit_box tile
; Returns: NewValue$ from Value$ argument
;-------------------------------------------------------------------------------
(defun EditEnter (Title$ Prompt$ Value$ EditWidth~ / Dcl_Id% EditWidth$ FileName%
  NewValue$ PromptWidth$ Q$)
  (setq NewValue$ Value$)
  (if (= Title$ "")(setq Title$ "Edit Value"))
  (setq Title$ (strcat " " Title$))
  (if (= Prompt$ "")(setq Prompt$ "Value:"))
  (setq PromptWidth$ (rtos (+ (GetDclWidth Prompt$) 1.34) 2 2))
  (setq EditWidth$ (rtos (- EditWidth~ 1) 2 2))
  (if (not (findfile "C:\\Temp\\Temp.dcl"))
    (progn (vl-load-com)(vl-mkdir "C:\\Temp"))
  );if
  (setq Q$ (chr 34))
  (setq FileName% (open "C:\\Temp\\Temp.dcl" "w"))
  (write-line "dcl_settings : default_dcl_settings { audit_level = 3; }"
    FileName%)
  (write-line "Temp : dialog {" FileName%)
  (write-line (strcat "  key = "Q$"title"Q$";") FileName%)
  (write-line (strcat "  initial_focus = "Q$"Text"Q$";") FileName%)
  (write-line (strcat "  label = "Q$ Q$";") FileName%)
  (write-line (strcat "  key = "Q$"Title"Q$";") FileName%)
  (write-line "  spacer;" FileName%)
  (write-line "  : row {" FileName%)
  (write-line "    : column {" FileName%)
  (write-line (strcat "      width = " PromptWidth$ ";") FileName%)
  (write-line "      fixed_width = true;" FileName%)
  (write-line "      spacer;" FileName%)
  (write-line "      : column {" FileName%)
  (write-line "        : text {" FileName%)
  (write-line (strcat "          key = "Q$"Prompt"Q$";") FileName%)
  (write-line (strcat "          label = "Q$ Q$";") FileName%)
  (write-line "          alignment = left;" FileName%)
  (write-line "        }" FileName%)
  (write-line "      }" FileName%)
  (write-line "    }" FileName%)
  (write-line "    : edit_box {" FileName%)
  (write-line (strcat "      key = "Q$"Text"Q$";") FileName%)
  (write-line (strcat "      edit_width = " EditWidth$ ";") FileName%)
  (write-line "      fixed_width = true;" FileName%)
  (write-line "    }" FileName%)
  (write-line "  }" FileName%)
  (write-line "  : spacer { height = 0.12; }" FileName%)
  (write-line "  : ok_button {" FileName%)
  (write-line "    is_cancel = true;" FileName%)
  (write-line "  }" FileName%)
  (write-line "}" FileName%)
  (close FileName%)
  (setq Dcl_Id% (load_dialog "C:\\Temp\\Temp.dcl"))
  (new_dialog "Temp" Dcl_Id%)
  (set_tile "Title" Title$)
  (set_tile "Prompt" Prompt$)
  (set_tile "Text" Value$)
  (action_tile "Text" "(setq NewValue$ (get_tile \"Text\")) (done_dialog)")
  (start_dialog)
  (unload_dialog Dcl_Id%)
  NewValue$
);defun EditEnter

;-------------------------------------------------------------------------------
; GetDclWidth - Get the true dialog string width.
; Arguments: 1
;   Str$ = String to get the dialog string width
; Returns: Dialog string width based on the Windows default MS Sans Serif font.
;-------------------------------------------------------------------------------
(defun GetDclWidth (Str$ / Cnt# Mid$ Num# Width~)
  (setq Cnt# 1 Num# 0 Width~ 0)
  (if (= (type Str$) 'STR)
    (repeat (strlen Str$)
      (setq Mid$ (substr Str$ Cnt# 1))
      (cond
        ((member Mid$ (list "@" "W"))
          (setq Num# (+ Num# 11));11 Pixels
        );case
        ((= Mid$ "M")
          (setq Num# (+ Num# 9));9 Pixels
        );case
        ((member Mid$ (list "%" "D" "G" "H" "N" "O" "Q" "R" "U" "m" "w"))
          (setq Num# (+ Num# 8));8 Pixels
        );case
        ((member Mid$ (list "#" "A" "B" "C" "E" "K" "P" "S" "T" "V" "X" "Y" "Z" "~"))
          (setq Num# (+ Num# 7));7 Pixels
        );case
        ((member Mid$ (list "$" "&" "+" "0" "1" "2" "3" "4" "5" "6" "7" "8" "9" "<" "="
          ">" "?" "F" "L" "^" "_" "a" "b" "c" "d" "e" "g" "h" "k" "n" "o" "p" "q" "u" "v"))
          (setq Num# (+ Num# 6));6 Pixels
        );case
        ((member Mid$ (list (chr 34) "/" "J" (chr 92) "s" "x" "y" "z"))
          (setq Num# (+ Num# 5));5 Pixels
        );case
        ((member Mid$ (list "*" "{" "}"))
          (setq Num# (+ Num# 4));4 Pixels
        );case
        ((member Mid$ (list " " "!" "(" ")" "," "-" "." ":" ";" "I" "[" "]" "`" "f" "r" "t"))
          (setq Num# (+ Num# 3));3 Pixels
        );case
        ((member Mid$ (list "'" "i" "j" "l" "|"))
          (setq Num# (+ Num# 2));2 Pixels
        );case
        ((member (ascii Mid$) (list 198 230))
          (setq Num# (+ Num# 10));10 Pixels
        );case
        ((= (ascii Mid$) 169)
          (setq Num# (+ Num# 9));9 Pixels
        );case
        ((member (ascii Mid$) (list 174 188 189 190 208 209 210 211 212 213 214 216 217 218 219 220))
          (setq Num# (+ Num# 8));8 Pixels
        );case
        ((member (ascii Mid$) (list 192 193 194 195 196 197 199 200 201 202 203 221 222))
          (setq Num# (+ Num# 7));7 Pixels
        );case
        ((member (ascii Mid$) (list 128 162 163 164 165 167 171 172 175 177 181 182 187 191 215 223 224 225 226 227 228 229 231 232 233 234 235 240 241 242 243 244 245 246 247 248 249 250 251 252 254 255))
          (setq Num# (+ Num# 6));6 Pixels
        );case
        ((= (ascii Mid$) 253)
          (setq Num# (+ Num# 5));5 Pixels
        );case
        ((member (ascii Mid$) (list 170 176 186 237 238 239))
          (setq Num# (+ Num# 4));4 Pixels
        );case
        ((member (ascii Mid$) (list 127 129 130 131 132 133 134 135 136 137 138 139 140 141 142 143 144 145 146 147 148 149 150 151 152 153 154 155 156 157 158 159 160 161 168 173 178 179 180 183 184 185 204 205 206 207))
          (setq Num# (+ Num# 3));3 Pixels
        );case
        ((member (ascii Mid$) (list 166 236))
          (setq Num# (+ Num# 2));2 Pixels
        );case
        (t
          (setq Num# (+ Num# 7));7 Pixels default
        );case
      );cond
      (setq Cnt# (1+ Cnt#))
    );repeat
  );if
  (if (> Num# 0)
    (setq Width~ (atof (rtos (+ (* (1- Num#) (/ 1 6.0)) 0.09) 2 2)))
  );if
  Width~
);defun GetDclWidth

;; =============================================================================

  (prompt "\n======================================")
  (prompt "\n|| AssignData LISP v1.1 by Azri ||")
  (prompt "\n======================================")
  (prompt "\n--> Use command ASSIGNDATA or GETDATA.")
  (princ)