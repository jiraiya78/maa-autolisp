;;; =========================================================================
;;; File:        SaveSelection.lsp
;;; Command:     SSS
;;; Description: Stores, recalls, or removes named selection sets for reuse during
;;;              the drawing session.
;;; Author:      Alan J. Thompson
;;; Version:     1.0
;;; Date:        28-11-2026
;;; =========================================================================
(defun c:SSS (/ #Choice #Name #SS)
 (vl-load-com)
 (or *SSS:Option* (setq *SSS:Option* "Store"))
 (initget 0 "Recall rEmove Store")
 (if (vl-consp *SSS:Sets*)
   (setq *SSS:Option*
          (cond ((getkword (strcat "\nStore Selection Sets\nSpecify option. [Recall/rEmove/Store] <"
                                   *SSS:Option*
                                   ">: "
                           ) ;_ strcat
                 ) ;_ getkword
                )
                (*SSS:Option*)
          ) ;_ cond
   ) ;_ setq
   (setq *SSS:Option* "Store")
 ) ;_ if
 (cond
   ((eq *SSS:Option* "Recall")
    (if (vl-consp *SSS:Sets*)
      (and (setq #Choice (car (AT:ListSelect
                                "Recall Stored Selection Sets"
                                "Select Selection Set:"
                                "10"
                                "10"
                                "false"
                                (vl-sort (mapcar 'car *SSS:Sets*) '<)
                              ) ;_ AT:ListSelect
                         ) ;_ car
           ) ;_ setq
           (if (vl-position (getvar 'cmdactive) '(1 2))
             (and (setq SSS (cdr (assoc #Choice *SSS:Sets*)))
                  (or *AcadDoc* (setq *AcadDoc* (vla-get-activedocument (vlax-get-acad-object))))
                  (vla-sendcommand *AcadDoc* "!SSS ")
             ) ;_ and
             (sssetfirst nil (cdr (assoc #Choice *SSS:Sets*)))
           ) ;_ if
      ) ;_ and
      (alert "No selection sets stored!")
    ) ;_ if
   )
   ((eq *SSS:Option* "rEmove")
    (if (vl-consp *SSS:Sets*)
      (and (setq #Choice (AT:ListSelect
                           "Remove Stored Selection Sets"
                           "Select Selection Set(s):"
                           "10"
                           "10"
                           "true"
                           (vl-sort (mapcar 'car *SSS:Sets*) '<)
                         ) ;_ AT:ListSelect
           ) ;_ setq
           (progn
             (foreach x #Choice (setq *SSS:Sets* (vl-remove (assoc x *SSS:Sets*) *SSS:Sets*)))
             (print #Choice)
             (princ (strcat "\n" (itoa (length #Choice)) " stored selection set(s) removed."))
           ) ;_ progn
      ) ;_ and
      (alert "No selection sets stored!")
    ) ;_ if
   )
   ((eq *SSS:Option* "Store")
    (and
      (/= ""
          (setq
            #Name (strcase
                    (getstring
                      t
                      (strcat (if (vl-consp *SSS:Sets*)
                                (strcat "\nStored Selection Sets: "
                                        (vl-princ-to-string (vl-sort (mapcar 'car *SSS:Sets*) '<))
                                ) ;_ strcat
                                ""
                              ) ;_ if
                              "\nSelection set name: "
                      ) ;_ strcat
                    ) ;_ getstring
                  ) ;_ strcase
          ) ;_ setq
      ) ;_ /=
      (or (not (vl-position #Name (mapcar (function car) *SSS:Sets*)))
          (alert (strcat "Sorry, \"" #Name "\" is already a stored selection set."))
      ) ;_ or
      (setq #SS (ssget))
      (setq *SSS:Sets* (cons (cons #Name #SS) *SSS:Sets*))
      (princ (strcat "Selection set \"" #Name "\" stored."))
    ) ;_ and
   )
 ) ;_ cond
 (princ)
) ;_ defun


;list select dialog
;create a temp DCL multi-select list dialog from provided list
;value is returned in list form, DCL file is deleted when finished
;example: (setq the_list (AT:listselect "This is my list title" "Select items to make a list" "25" "30" "true" (list "object 1" "object 2" "object 3"))
;if mytitle is longer than defined width, the width will be ignored and it will fit to title string
;if mylabel is longer than defined width, mylabel will be truncated
;myheight and mywidth must be strings, not numbers
;mymultiselect must either be "true" or "false" (true for multi, false for single)
;created by: alan thompson, 9.23.08
;some coding borrowed from http://www.jefferypsanders.com (thanks for the DCL examples)

(defun AT:ListSelect  ( mytitle       ;title for dialog box
           mylabel       ;label right above list box
           myheight      ;height of dialog box !!*MUST BE STRING*!!
           mywidth       ;width of dialog box !!*MUST BE STRING*!!
           mymultiselect ;"true" for multiselect, "false" for single select
           mylist        ;list to display in list box
           / retlist readlist count item savevars fn fo valuestr dcl_id )
(defun saveVars(/ readlist count item)
 (setq retList(list))
 (setq readlist(get_tile "mylist"))
 (setq count 1)
 (while (setq item (read readlist))
   (setq retlist(append retList (list (nth item myList))))
   (while
     (and
       (/= " " (substr readlist count 1))
       (/= ""   (substr readlist count 1))
     )
     (setq count (1+ count))
   )
   (setq readlist (substr readlist count))
 )
);defun
(setq fn (vl-filename-mktemp "" "" ".dcl"))
(setq fo (open fn "w"))
(setq valuestr (strcat "value = \"" mytitle "\";"))
(write-line (strcat "list_select : dialog {
           label = \"" mytitle "\";") fo)
(write-line 
(strcat "          : column {
           : row {
             : boxed_column {
              : list_box {
                 label =\"" mylabel "\";
                 key = \"mylist\";
                 allow_accept = true;
                 height = " myheight ";
                 width = " mywidth ";
                 multiple_select = " mymultiselect ";
                 fixed_width_font = false;
                 value = \"0\";
               }
             }
           }
           : row {
             : boxed_row {
               : button {
                 key = \"accept\";
                 label = \" Okay \";
                 is_default = true;
               }
               : button {
                 key = \"cancel\";
                 label = \" Cancel \";
                 is_default = false;
                 is_cancel = true;
               }
             }
           }
         }
}") fo)
(close fo)
(setq dcl_id (load_dialog fn))
(new_dialog "list_select" dcl_id)
 (start_list "mylist" 3)
 (mapcar 'add_list myList)
 (end_list)
 (action_tile "cancel" "(setq ddiag 1)(done_dialog)")
 (action_tile "accept" "(setq ddiag 2)(saveVars)(done_dialog)")
 (start_dialog)
 (if (= ddiag 1)
    (setq retlist nil)
 )
(unload_dialog dcl_id)
(vl-file-delete fn)
retlist
);defun