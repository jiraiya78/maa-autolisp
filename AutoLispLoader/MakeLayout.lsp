;;; =========================================================================
;;; File:        MakeLayout.lsp
;;; Command:     MakeLayout
;;; Description: Creates a base layout block from entities on unlocked/thawed layers,
;;;              with confirmation dialog and user-specified block name.
;;; Author:      M.Azri Afifi azri.kun@gmail.com
;;; Version:     0.2
;;; Date:        28-11-2026
;;; =========================================================================
(defun c:MakeLayout (  )              

   (if LM:popup
       (if (= 6 (LM:popup "Proceed?" "MAKE SURE THAT ALL SERVICES TO BE EXCLUDE FROM LAYOUT HAVE BEEN PUT IN LOCKED LAYERS.\n\nDo you want to proceed?" 36))
           (proceedmakelayout)
       )
       (princ "\nLM:popup function not defined - download this function from http://lee-mac.com/popup.html")
   )
   (princ)
  

  )

(defun proceedmakelayout ()
  
  ;; ----------- YES --------------
  ; prompt for block name

  (setq Blockname (EditEnter "Block Name" "Key in block name for New Layout" "00-BaseLayout" 25));edit width
  
	  (if (or (= Blockname "")
	                   (not (snvalid Blockname))
	                   (tblsearch "BLOCK" Blockname)
	                   )
	               (progn
			 (alert "Invalid block name, or its already existed! Process Aborted!")
			 (exit)
			 )
	             Blockname)
 
  (command "-layer" "m" "00-BaseLayout" "c" "8" "00-BaseLayout" "")		; create layer 00-BaseLayout
  (setq current_layer (getvar "clayer"))		; save current layer
  (setvar "clayer" "00-BaseLayout")		  	; change to baselayout layer
  (makelayout)
  (setvar "clayer" current_layer)			;change back to previous layer

  (if Blockname (setq ss (ssget "X" (list (cons 2 Blockname)))))
  (command "draworder" ss "" "b")
  (command "-layer" "lo" "00-BaseLayout" "")
  (command "-layer" "s" "0" "")
  (command "regen")
  
  ; prompt if user want to change layout to byblock and single color
  ; ---yes---- > enter block editor > go to cleanup block function > save block and exit editor > purge

  (prompt "\n--> Process completed!")			  ; prompt process completed
    
) ; ================================ end c:makelayout


  (prompt "\n======================================")
  (prompt "\n||   Make Layout Routine by Azri    ||")
  (prompt "\n======================================")
  (prompt "\n--> Make sure that all services to be exclude from block have been put in locked layers.")
  (prompt "\n--> Type MAKELAYOUT to start.\n")

(princ)

(defun makelayout ( / MySS)
  
  (setq MySS (ssget "_A") )                ; Make a selection set - a selection of everything (ssget) with a filter "_A" - excluding locked layers
  (command "block" Blockname "0,0,0" MySS "")
  (command "insert" Blockname "0,0,0" "1" "1" "0")
  ;(command "erase" MySS "")
  
); end function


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