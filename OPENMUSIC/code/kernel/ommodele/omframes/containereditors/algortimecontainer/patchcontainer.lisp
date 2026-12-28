;=========================================================================
;  OpenMusic: Visual Programming Language for Music Composition
;
;  Copyright (C) 1997-2009 IRCAM-Centre Georges Pompidou, Paris, France.
; 
;    This file is part of the OpenMusic environment sources
;
;    OpenMusic is free software: you can redistribute it and/or modify
;    it under the terms of the GNU General Public License as published by
;    the Free Software Foundation, either version 3 of the License, or
;    (at your option) any later version.
;
;    OpenMusic is distributed in the hope that it will be useful,
;    but WITHOUT ANY WARRANTY; without even the implied warranty of
;    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;    GNU General Public License for more details.
;
;    You should have received a copy of the GNU General Public License
;    along with OpenMusic.  If not, see <http://www.gnu.org/licenses/>.
;
; Authors: Gerard Assayag, Augusto Agon, Jean Bresson, Karim Haddad
;=========================================================================

;DocFile
;Patch editor definition.
;Last Modifications :
;18/10/97 first date.
;DocFile

(in-package :om)

;---------------------------------------------------------------------
;EDITOR
;---------------------------------------------------------------------

(defclass patchEditor (relationEditor)  ()
   (:documentation "This is the class for windows containing a patchPanel, so windows for Patch's editors.#enddoc#
#seealso# (patchPanel OMPatch) #seealso#"))


(defmethod get-editor-panel-class ((self patchEditor))  'patchPanel)

(defmethod key-event-around ((self patchEditor) char) 
   (let ((container (panel self)))
     (if (text-view self)
       t
       (case char
         (#\y (select-a-picture container) nil)
         (otherwise t)))))


(defmethod editor-make-new-icon-window ((self patchEditor) &optional type) nil)

;---------------------------------------------------------------------
;PANEL
;---------------------------------------------------------------------

(defclass patchPanel (relationPanel) 
  ((undo-values :initform nil :accessor undo-values)  ; see om-value-copies in undo.lisp
   (undo-inner :initform nil :accessor undo-inner))   ; see om-inner-signature in undo.lisp

  #+(and win32 (not ml-maquette)) 
  (:default-initargs :draw-pinboard-objects :local-buffer)

   (:documentation "Patch editors are instance of this class.
Elements of patchPanels are instace of the boxframe class.#enddoc#
#seealso# (OMPatch boxframe) #seealso#"))

(defmethod patchpanel-p ((self t)) nil)
(defmethod patchpanel-p ((self patchpanel)) t)

(defmethod find-the-view-of-patch ((self patchPanel))
   (let (rep)
     (loop for box in (get-subframes self)
           while (not rep) do
           (when (and (has-mini-pict? (object box))
                      (view-of-patch (object box)))
             (setf rep box)))
     rep))

(defmethod find-the-box-view-of-patch ((self OMPatch))
   (let (rep)
     (loop for box in (boxes self)
           while (not rep) do
           (when (and (has-mini-pict? box)
                      (view-of-patch box))
             (setf rep box)))
     rep))

;pour empecher les micro scroll sous linux
;#+linux
;(defmethod om-set-scroll-position ((self patchpanel) pos) nil)


;(defmethod set-field-size ((self patchpanel)) 
;  (om-set-field-size self (panel-size (editor self))))

#|
(defmethod om-char-spec-callback ((self patchpanel) x y spec)
  (om-char-spec-callback (om-view-window self) x y spec)
  ;(capi::set-pane-focus self); to permit interaction of tty shortcut interaction
  )
|#

(defmethod om-view-click-handler :before ((self patchPanel) where)
   (declare (ignore where))
   (modify-patch self))

(defmethod get-patchpanel ((self t)) (panel self))

;(defparameter *current-panel* nil)


(defmethod om-view-click-handler ((view patchPanel) where)
  (unless (and (get-selected-picts view)
               (handle-patch-pictures view (car (get-selected-picts view)) where))
    (cond (*adding-a-box*
        ;;; a box is being added ...
        (progn
          (when (equal (window view) (second *adding-a-box*))
            (let* ((window (second *adding-a-box*))
                   (item (first *adding-a-box*))
                   (thepatch (get-patchpanel (editor window)))
                   (newbox (omNG-make-new-boxcall item (om-make-point 22 22) (mk-unique-name thepatch (name item))))
                   pospanel pos)
              (if *new-obj-initial-pos*
                  ;;; CASE 1 : a box is added from context-menu 
                  (progn
                    (setf (frame-position newbox) *new-obj-initial-pos*)
                    (omG-add-element thepatch (make-frame-from-callobj newbox))
                    )
                ;;; CASE 2 : a box is added from window menu 
                (progn (setf pospanel (om-mouse-position thepatch)
                             pos (om-mouse-position window))
                  (when (om-point-in-rect-p pos (om-pts-to-rect (om-make-point 0 0) (om-view-size window)))
                    (setf (frame-position newbox) (borne-position pospanel))
                    (omG-add-element thepatch (make-frame-from-callobj newbox)))
                  ))))
          (setf *adding-a-box* nil)
          (setf *new-obj-initial-pos* nil)
          ))
          ((and (om-shift-key-p) (om-option-key-p) (om-command-key-p)) ;maybe conflict!
           (let ((selected (get-actives view)))
             (create-x-append-box view selected where)))
          ;;; adding "list/x-append box" and autoconnect with selected boxes
          ((and (om-shift-key-p) (om-command-key-p))
           (let ((selected (get-actives view)))
             (create-list-box view selected where)))
          (t (call-next-method))))
  (om-invalidate-view view t) ;;Solution (linux only?)
  ;(setf *current-panel* view)
   )


(defmethod om-view-doubleclick-handler ((Self patchPanel) Where)
  (when (equal self (call-next-method))
    (make-undefined-box self where)
    ))

#|
;no!
(defmethod do-click-event-handler ((self patchPanel) where)
  (unless (om-option-key-p); (om-shift-key-p) 
    (mapc #'(lambda (control) 
              (omG-unselect control)) (get-actives self)))
  (control-actives self where)
  self)
|#

(defvar *patchhelp1* '(("lrud" "Move")
                       ("shift+lrud" "Move faster")
                       ("del" "Delete")
                       (("v") "eVal")
                       (("o") "Open selected Boxes")
                       (("b") "lock or change eval mode Button")
                       (("l") "Lambda mode")
                       (("O") "eval-Once mode")
                       (("i") "Itself mode")
                       ((">" "<") "add/remove One optional input")
                       ("alt+lr" "add/remove All optional inputs")
                       (("k" "K") "add/remove Keyword inputs")
                       (("z") "toggle connections style")
                      ; #+(or linux win32)("ctrl+alt" "auto-connect outputs/inputs")
                      ; #+macosx("alt+cmd" "auto-connect outputs/inputs")
                      ; ("alt+clic" "connect output of selected box")
                       ("alt+clic" "auto-connect outputs/inputs")
                       ("1-9" "connect/disconnect nth input of selected box")
                      ; #+(or linux win32)("ctrl+alt" "auto-connect outputs/inputs")
                      ; #+macosx("alt+cmd" "auto-connect outputs/inputs")
                      ;("shift+alt" "auto-connect all inputs")
                       #+(or linux win32)("shift+ctrl+alt" "disconnect all inputs")
                       #+macosx("shift+alt+cmd" "disconnect all inputs")
                       ;(("X") "auto-connect all inputs")
                       ("alt+shift+clic" "auto-connect all inputs")
                       (("0") "disconnect all inputs")
                       ("shift+box" "create new box and auto-connect it from output")
                       ;#+(or linux win32)
                       ("shift+ctrl+lrud" "resize box")
                       ;#+macosx("shift+cmd+lrud" "resize box")
                       (("I") "reInitialize size/connection")
                       ("alt+box" "box and connection selection")
                       #-macosx("alt+1-9" "Insert box in selected connection")
                       #+macosx("cmd+1-9" "Insert box in selected connection")
                       ))

(defvar *patchhelp2* '(
                       #-macosx("box+shiftctrlclic" "connect sel. boxes to list func.")
                       #+macosx("box+shiftcmdclic" "connect sel. boxes to list func.")
                       #-macosx("box+shiftctrlaltclic" "connect sel. boxes to new x-append")
                       #+macosx("box+shiftcmdaltclic" "connect sel. boxes to new x-append")
                       (("'" "|") "Zoom in/out Class Boxes")
                       (("d") "show Documentation")
                       (("e") "Edit lisp code")
                       (("g") "output lisp expression in listener")
                       (("t") "show Tutorial patch")
                       #+om-reactive(("r") "reactive box on/off")
                       (("f") "add function or class")
                       (("c") "add / edit comment box editor")
                       (("x") "add a comment box")
                       (("C") "Change comment/connections Color")
                       (("F") "change Font style")
                       (("A") "Align")
                       (("R") "Reinitialize value")
                       (("m") "show/hide Miniview")
                       (("M") "show/hide all Miniviews")
                       (("n") "show/hide Name")
                       (("a") "internalize patch Abstraction")
                       (("y") "activate/switch bg picture")
                       (("E" "U") "Encapsulation/de-encap.")
                       ("space" "Play / Pause")
                       (("p" "s") "Play / Stop")
                       ("esc" "Load Sound miniview")
                       ))


(defmethod get-help-list ((self t)) nil)

(defmethod get-help-list ((self editorview)) 
  (get-help-list (panel self)))


(defmethod get-help-list ((self patchpanel)) 
  (list *patchhelp1* *patchhelp2*))

(defmethod editor-show-documentation ((self patcheditor))
  (mapc 'show-big-doc (get-actives (panel self))))

(defmethod editor-show-infowindow ((self patcheditor))
  (mapc 'show-info-window (get-actives (panel self))))

(defmethod editor-show-tutorial ((self patcheditor))
  (mapc 'show-online-tutorial (get-actives (panel self))))

(defmethod help-items ((self patcheditor)) 
  (append
   (list (unless (maquette-p (object self))
           (list 
            (om-new-leafmenu "Documentation" #'(lambda() (editor-show-documentation self)) "D")
            (om-new-leafmenu "Tutorial Patch" #'(lambda() (editor-show-tutorial self)) "T")
            ))
         (list 
          (om-new-leafmenu "Abort Evaluation" #'(lambda() 
                                                  (om-abort-eval-process)
                                                  (om-listener-echo "Aborted")
                                                  (clear-ev-once (panel self))) 
                           "A")
          ))
   (call-next-method)))


;;;;;;;;;;;;;;;;;;;;;;HANDLE-KEY-EVENT;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun char-num-p (char)
"Same as char-is-figure in scoreeditors.lisp necessary 
because digit-char-p will not accept backspace and special om keys!"
   (or (equal char #\1) (equal char #\2) (equal char #\3) (equal char #\4) (equal char #\5)
       (equal char #\6) (equal char #\7) (equal char #\0)))

(defvar *cur-eval-panel* nil)

(defmethod handle-key-event ((self patchPanel) char) 
  (modify-patch self)
  (let* ((actives (get-actives self))
         (connections (get-actives-connections self))
         (activeboxes (mapcar 'object actives))
         (boxes
          (remove-if-not #'(lambda (item) (or (boxframe-p item) (boxeditorframe-p item))) actives)))
    ;;;auto connections
    (cond 
     ((and (char-num-p char) actives (not (equal char #\0))  
           #+linux(om-option-key-p) #-linux(om-command-key-p))
      (insert-connect-box (car actives) (car connections) (digit-char-p char)))
     ;((and (char-num-p char) connections (not actives)) 
     ; (switch-input-connection (car connections) char))
     ((and actives (equal char #\0))
      (loop for i in boxes
            do (loop for box in (inputframes i)
                     do (disconnect-box i box))))
     ((and (char-num-p char) actives (not (equal char #\0)))
      (loop for i in boxes
            do (let ((input (nth (1- (digit-char-p char)) (inputframes i))))
                 (when input
                   (if (connected? (object input))
                       (unless (member *target-out* (outframes i))
                         (disconnect-box i input))
                     (connect-box *target-out* input))))))
     (t nil))
    
    ;;;;;;;
    (when (and (om-command-key-p) (not actives)) 
      (scroll-pane self char))

    (case char
      (:om-key-delete (delete-general self))
      (#\' (resize-box-down actives))
      (#\\ (resize-box-up actives))
      (#\" (resize-box-down-plus actives))
      (#\| (resize-box-up-plus actives))
      (#\f (make-undefined-funct-box self (om-mouse-position self)))
      (#\c (if actives (edit-comment-box actives)
             (make-comment-box self (om-mouse-position self))))
      (#\x (create-comment-box self (om-mouse-position self)))
      (#\X (loop for box in boxes
                 do (loop for i in (inputframes box)
                          do (connect-box *target-out* i))))
      (#\d  (mapc 'show-big-doc actives))
      (#\D (mapc 'update-doc actives))
      (#\C  (patch-color self))
      (#\F (font-comments self))
      (#\e (mapc 'show-fun-code actives))
      (#\g (getdacode self))
      (#\v  (om-eval-enqueue 
             `(progn
                (setf *cur-eval-panel* ,self)
                (mapc 'eval-box ',actives)
                (clear-ev-once ,self))
             ))
      (#\h  (show-help-window (format nil "Commands for ~A Editor" 
                                      (string-upcase (class-name (class-of (object (editor self))))))
                              (get-help-list (editor self)) 460)) 
      (#\H (mapc 'open-helpfile actives))
      ;;; in the menu
      (#\k (mapc 'add-keywords actives))
      (#\K (mapc 'erase-keywords actives))
      (#\I (mapc 'reinit-size actives) 
           (reinit-connections self)
           (reinit-bg-picts self))
      (#\R (mapc 'reinit-contents actives))
      (#\o
       (loop for i in actives do (openobjecteditor (object i))))
      (#\b (mapc 'add-rem-lock-button actives))
      (#\l (mapc 'add-rem-lambda-button actives))
      (#\O (mapc 'add-rem-evonce-button actives))
      (#\i (mapc 'add-rem-itself-button actives))
      (#\a (mapc 'internalize-patch actives))
      (#\A (mapc 'align-one-boxframe actives)
           (make-move-after self actives))

      (#\p (play-boxes activeboxes) (mapcar 'om-invalidate-view actives))
      (#\s (stop-boxes activeboxes) (mapcar 'om-invalidate-view actives))      
      (#\Space (if (idle-p *general-player*)
                   (play-boxes activeboxes)
                 (stop-all-boxes))
               (mapcar 'om-invalidate-view actives))
      
      (#\t (mapc 'show-online-tutorial actives))
      
      (#\m (mapc 'change-edit-mode actives))
      (#\n (mapc 'set-show-box-name actives))
      (#\M (change-edit-mode-all (get-subframes self)))
      (#\z (toggle-connection-mode self))
      (:om-key-up 
       (if (and (om-command-key-p) (om-shift-key-p))
           (mapc 'box-resize-y-minus actives)
         (progn
           (mapc #'(lambda (item) (move-frame-delta item 0)) actives)
           (make-move-after self actives))))
      (:om-key-down 
       (if (and (om-command-key-p) (om-shift-key-p))
           (mapc 'box-resize-y-plus actives)
         (progn
           (mapc #'(lambda (item) (move-frame-delta item 1)) actives)
           (make-move-after self actives))))
      (:om-key-left
       (cond
        ((and (om-option-key-p) connections (not actives))
         (switch-input-connection connections -1))
        ((om-option-key-p)
         (mapc #'(lambda (item) (delete-all-inputs item) t) actives))
        ((and (om-command-key-p) (om-shift-key-p))
         (mapc 'box-resize-x-minus actives))
        (t
         (progn
           (mapc #'(lambda (item) (move-frame-delta item 3)) actives)
           (make-move-after self actives)
           ))
        ))
      (:om-key-right 
       (cond
        ((and (om-option-key-p) connections (not actives))
         (switch-input-connection connections 1))
        ((om-option-key-p)
         (mapc #'(lambda (item) (add-all-inputs item)) actives))
        ((and (om-command-key-p) (om-shift-key-p))
         (mapc 'box-resize-x-plus actives))
        (t
         (progn (mapc #'(lambda (item) (move-frame-delta item 2)) actives)
           (make-move-after self actives)))))
      (:om-key-esc 
       (loop for i in actives do
               (load-sound-miniview i)))
      (#\< (mapc #'(lambda (item) (delete-one-input item)) actives))
      (#\> (mapc #'(lambda (item) (add-one-input item)) actives))
      
      (#\r #+om-reactive(mapc #'(lambda (boxframe) 
                                  (set-active (object boxframe) (not (active (object boxframe))))
                                  (om-invalidate-view boxframe))
                              actives))
      
      (#\E (om-encapsulate self actives))
      (#\U (om-unencapsulate self actives))
      
      (otherwise (loop
		    with hotbox = nil
		    for box in activeboxes
                           
                    do (when (find-method #'handle-key-event '() (list (class-of box)
                                                                       (find-class t)) nil)
                         (setf hotbox t)  
                         (handle-key-event box char))
                    finally
                    ;do 
                      (unless hotbox 
                        (om-beep)			    ;no boxes have specialized handle-key-event methods
                        ))))))




;--------------Shortcuts
;Open the little view allowing create a box in 'self' by name, 'pos' is the position of the view.
(defmethod make-undefined-box ((self patchPanel) pos)
   (let* ((thename (mk-unique-name self "undefined"))
          (new-box (omNG-make-new-boxcall 'undefined pos thename))
          (new-frame (make-frame-from-callobj new-box)))
     (om-select-window (window self))
     (omG-add-element self new-frame)
     (open-ttybox (iconview new-frame)) 
     ))

(defmethod delete-general :before ((self patchPanel))
  (setf (undo (editor self)) (append (list 'remove)
                                   (loop for box in (get-actives self) collect
                                         (object box)))))

(defmethod allow-remove (box panel) t)

(defmethod delete-general ((self patchPanel))
   "Remove the selected boxes from 'self'."
   (let ((actives (remove nil (mapcar #'(lambda (box) (when (allow-remove box self) box)) (get-actives self))))
         (connections (get-actives-connections self)))
    (real-make-delete-before self actives)
    (mapc #'(lambda (connec) 
              (let* ((thebox (thebox connec))
                     (thein (nth (index connec) (inputs (object thebox)))))
                (remove-connection thebox (index connec))
                (setf (connected? thein) nil))) connections)
    (om-with-delayed-update (panel self)
      (mapc #'(lambda (box) 
                (omg-remove-element self box)) actives))
    (om-invalidate-view self)))


(defmethod patch-color ((self patchPanel))
  (if (get-actives-connections self)
      (color-connections self)
    (color-comments self)))

(defmethod color-connections ((self patchPanel))
   "Set a new color to the selected connections in 'self'."
   (let ((connections (get-actives-connections self)))
     (mapc #'(lambda (connec) 
               (new-color-connection connec)) connections)))

(defmethod color-comments ((self patchPanel))
   "Set a new color to the selected comment boxes in 'self'."
   (let ((active-comments (loop for frame in (get-actives self)
                             when (commentframep frame) collect frame)))
     (when active-comments
       (let ((newcolor (om-choose-color-dialog :color (textcolor (object (car active-comments))))))
         (when newcolor
           (mapc #'(lambda (frame) 
                     (comment-new-color frame newcolor)) active-comments))))))

(defmethod font-comments ((self patchPanel))
  "Set a new font to the selected comment boxes in 'self'."
  (let ((active-comments (loop for frame in (get-actives self)
                            when (commentframep frame) collect frame)))
    (when active-comments
      (let ((newfont (om-choose-font-dialog :font (textstyle (object (car active-comments))))))
	(when newfont
          (mapc #'(lambda (frame) 
                    (comment-new-style frame newfont)
                    (reinit-size frame)) active-comments))))))

(defmethod edit-bold ((self patcheditor))
  (let* ((container (panel self))
         (subframes (get-actives container))
         (comments (loop for frame in subframes when (commentframep frame) collect frame)))
    (when comments
      (comment-style comments :bold))))

(defmethod edit-italics ((self patcheditor))
  (let* ((container (panel self))
         (subframes (get-actives container))
         (comments (loop for frame in subframes when (commentframep frame) collect frame)))
    (when comments
      (comment-style comments :italic))))


(defmethod reinit-connections ((self patchPanel))
   "Set the color to black and the edited points to nil for selected connections in 'self'."
   (let ((connections (get-actives-connections self))
         correct)
     (mapc #'(lambda (self) 
               (setf (ccolor self) 0)
               (when (nth 3 (connected? (object (nth (index self) (inputframes (thebox self))))))
                 (setf (nth 3 (connected? (object (nth (index self) (inputframes (thebox self)))))) 0))
               (setf (nth 2 (connected? (nth (index self) (inputs (object (thebox self)))))) nil)
               (push (thebox self) correct)) connections)
     (mapc #'(lambda (box) 
               (redraw-connections box)) (remove-duplicates correct :test 'equal))))



(defmethod make-undefined-funct-box ((self patchPanel) pos)
  "this is only for 'f' shortcut"
  (let* ((thename (mk-unique-name self "undefined"))
          (new-box (omNG-make-new-boxcall 'undefined pos thename))
          (new-frame (make-frame-from-callobj new-box)))
    (omG-add-element self new-frame)
    (make-tty-win (om-view-container self) (iconview new-frame) pos)
    (om-modal-dialog *tty-window*)
    ))


(defmethod create-comment-box ((self patchPanel) pos)
  "this is for 'x' shortcut, for comments."
  (let* ((newbox (omNG-make-new-boxcall 'comment pos "comment"))
         (new-frame (make-frame-from-callobj newbox)))
    (om-select-window (window self))
    (omG-add-element self new-frame)
    ))


(defun setfref (newbox text)
  (setf (reference (object (om-view-container newbox))) text))

(defun setcomfontstyle (newbox font)
  (comment-new-style (om-view-container newbox) font))

(defun setcomfontcolor (newbox color)
  (comment-new-color (om-view-container newbox) 
                     (make-instance 'oa::omcolor :c color)))

(defmethod make-comment-box ((self patchPanel) pos)
  "this is for 'c' shortcut, for comments editor."
  (let* ((thename (mk-unique-name self "comment"))
         (newbox (omNG-make-new-boxcall 'comment pos thename))
         (new-frame (make-frame-from-callobj newbox))
         (init (progn (setf om-edit::*comment-text* "")
                   (setf om-edit::*def-comment-edit-font* *comment-style*)
                   (setf om-edit::*comment-color* (oa::om-color-to-capi *comment-color*))))
         (ept (om-edit::open-comment-editor-pane (iconview new-frame))))
    (omG-add-element self new-frame)
    (setf (om-edit::intfunc ept) #'om::setfref)
    (setf (om-edit::fontfunc ept)  #'om::setcomfontstyle)
    (setf (om-edit::fontcolfunc ept)  #'om::setcomfontcolor)
    (setf om-edit::*comment-frame* new-frame)
    (setf (om-edit::resizefunc ept) #'om::reinit-size)
    ept))

;No multiple method, because we can only edit comments one by one for the moment
(defmethod edit-comment-box ((self t)) 
  "this is for 'o' shortcut, for editing comments."
  (when (commentframep (car self)) 
      (let* ((obj (object (car self)))
             (text (reference obj))
             (color (textcolor obj))
             (init (progn 
                     (setf om-edit::*comment-text* text)
                     ;(setf (om-edit::fontfunc ept)  #'om::setcomfontstyle)
                     (setf om-edit::*comment-color* (om-color-to-capi color))))
             (view (iconview (car (frames obj))))
             (ept (om-edit::open-comment-editor-pane view)))
        (setf (om-edit::intfunc ept) #'om::setfref)
        (setf (om-edit::fontfunc ept)  #'om::setcomfontstyle)
        (setf (om-edit::fontcolfunc ept)  #'om::setcomfontcolor)
      (setf om-edit::*comment-frame* (car self))
      (setf (om-edit::resizefunc ept) #'om::reinit-size)
      ept)))

;shortcut for selected boxes connexion with a list box
#|
(defmethod create-list-box ((self patchPanel) boxes pos)
  "Select boxes, then shift+click to connect them to a list object"
  (when boxes
    (let* ((newbox (omNG-make-new-lispboxcall 'list pos "list")) 
           (new-frame (make-frame-from-callobj newbox)))   
      (om-select-window (window self))
      (omG-add-element self new-frame)

      (loop for i from 1 to (length boxes)
            do (add-one-input new-frame))
      (let ((inputs (reverse (first-n (om-subviews (car (frames newbox))) (length boxes)))))
        (loop for i in boxes
              for n in inputs 
              do (if (boxeditorframe-p i)
                       (connect-box (last-elem (outframes i)) n)
                   (connect-box (car (outframes i)) n)))
      (mapcar 'omg-unselect boxes)
      ))))
|#


(defmethod create-list-box ((self patchPanel) boxes pos)
  "Select boxes, then shift+click to connect them to a list object.
The order of listed boxes is spatial, ie. from left to right."
  (when boxes
    (let* ((newbox (omNG-make-new-lispboxcall 'list pos "list")) 
           (new-frame (make-frame-from-callobj newbox))
           (order (mapcar 'second 
                          (sort-list 
                           (loop for i in boxes 
                                 collect 
                                   (list (oa::vx i) i))
                           :test '< :key 'car))))  
      (om-select-window (window self))
      (omG-add-element self new-frame)
      (loop for i from 1 to (length boxes)
            do (add-one-input new-frame))
      (let ((inputs (first-n (om-subviews (car (frames newbox))) (length boxes))))
        (loop for i in order 
              for n in inputs 
              do (if (boxeditorframe-p i)
                       (connect-box (last-elem (outframes i)) n)
                   (connect-box (car (outframes i)) n)))
        (mapcar 'omg-unselect boxes)
        ))))

(defmethod create-x-append-box ((self patchPanel) boxes pos) 
  "Select boxes, then cmd+shift+click to connect them to a list object.
The order of listed boxes is spatial, ie. from left to right."
  (when (> (length boxes) 1)
    (let* ((newbox (omng-make-new-boxcall (make-instance 'omgenericfunction 
                                                         :name 'x-append
                                                         :icon 235 ) pos "x-append")) 
           (new-frame (make-frame-from-callobj newbox))
           (order (mapcar 'second 
                          (sort-list 
                           (loop for i in boxes 
                                 collect 
                                   (list (oa::vx i) i))
                           :test '< :key 'car))))  
      (om-select-window (window self))
      (omG-add-element self new-frame)
      (loop for i from 1 to (length boxes)
            do (add-one-input new-frame))
      (let ((inputs (first-n (om-subviews (car (frames newbox))) (length boxes))))
        (loop for i in order 
              for n in inputs 
              do (if (boxeditorframe-p i)
                       (connect-box (last-elem (outframes i)) n)
                   (connect-box (car (outframes i)) n)))
        (mapcar 'omg-unselect boxes)
        ))))
;------------------------------

(defmethod reset-connections ((self patchPanel))
   "Updates  connections shape."
   (let* ((connections (get-connections self)))
     (mapc #'(lambda (box) 
               (reinit-connection box)) connections)
     (capi::update-drawing-with-cached-display self)
     (om-invalidate-view self t)
     ))


(defmethod toggle-connection-mode ((self patchPanel))
  (cond
   ((= 0 *connection-style*)
    (setf *straight-connections* nil)
    (setf *curved-connections* t)
    (setf *connection-style* 1)
    (reset-connections self))
   ((= 1 *connection-style*)
    (setf *straight-connections* t)
    (setf *curved-connections* nil)
    (setf *connection-style* 2)
    (reset-connections self))
   
   (t (setf *curved-connections* nil)
      (setf *straight-connections* nil)
      (setf *connection-style* 0)
      (reset-connections self))))      

;------------------------------

(defmethod clear-ev-once ((self patchPanel))
   "After one evaluation this methods set the ev-once flag of all boxes in ev-once mode to nil."
   (mapc #'(lambda (box)
             (clear-ev-once (object box))) (get-subframes self))
   (setf *cur-eval-panel* nil))

(defmethod save-connections ((self patchPanel) (source patchPanel) list)
   "Save the connections beetwen boses of 'self' as a list."
   (declare (ignore source))
   (mk-connection-list list))

(defmethod remake-draggeds-connections ((self patchPanel) (source patchPanel) listobj list) 
   "Used to remake connections when you drag and drop a subset of boxes from 'self' to 'source'."
   (when (move-and-not-action source self)
     (let (boxes)
       (loop for item in listobj do
             (loop for input in (inputs item) do
                   (setf (connected? input) nil)))
       (remk-connections listobj (loop for con in list collect (load-connection con)))
       (setf boxes (get-elements (object self)))
       (mapc #'(lambda (elem)
                 (update-graphic-connections elem boxes)) (mapcar #'(lambda (x) (car (frames x))) listobj)))))

(defmethod modify-patch ((self patchPanel))
   "Set differents flag ON to say that the patch was modified."
   (setf (compiled? (object self)) nil)
   (setf (saved? (object self)) nil)
   (when (direct-window-p self)
     (om-set-window-title (window self) (string+ "^" (name (object self))))))

(defmethod add-window-buttons ((self patchPanel))
   "Add the input and output buttons at the top-button in 'self'."
   (when *patch-show-win-buttons*
     (om-add-subviews self (om-make-view 'om-icon-button
                                         :icon1 (if (add-output-enabled self 'out) "out" "out-disable")
                                         :icon2 (if (add-output-enabled self 'out) "out-pushed" nil)
                                         :position (om-make-point 5 5)
                                         :size (om-make-point 24 24)
                                         :action
                                         #'(lambda (item) (declare (ignore item)) 
                                             (modify-patch self)
                                             (add-output self nil))
                                         )
                      (om-make-view 'om-icon-button
                                    :icon1 (if (add-input-enabled self 'in) "in" "in-disable")
                                    :icon2 (if (add-input-enabled self 'in) "in-pushed" nil)
                                    :position (om-make-point 30 5)
                                       :size (om-make-point 24 24)
                                       :action #'(lambda (item) (declare (ignore item)) 
                                                   (modify-patch self)
                                                   (add-input self nil))
                                       ))))
   


(defmethod add-input-enabled ((self patchpanel) type) t)
(defmethod add-output-enabled ((self patchpanel) type) t)


(defmethod add-input ((self patchpanel) position)
  (when (add-input-enabled self 'in)
    (let* ((boxes (get-subframes self)) 
           (i (length (list+ (find-class-boxes boxes 'selfInFrame) (find-class-boxes boxes 'InFrame))))
           (pos (or position (om-make-point (+ 5 (* i 50)) 45))))
      (omG-add-element self
                       (make-frame-from-callobj 
                        (make-new-patch-input (mk-unique-name self "input") i pos)))
      (set-field-size self)
      t)
    ))

(defmethod add-output ((self patchpanel) position)
   (when (add-output-enabled self 'out)
     (let* ((boxes (get-subframes self)) 
            (i (length (list+ (find-class-boxes boxes 'tempOutFrame) (find-class-boxes boxes 'outFrame))))
            (pos (or position (om-make-point (+ 5 (* i 50)) 240))))
       (omG-add-element self
                        (make-frame-from-callobj 
                         (make-new-output (mk-unique-name self "output") i pos)))
       (set-field-size self)
       )))

;for calling objects slots modifiers
(defmethod add-slots-enabled ((self patchpanel) type) t)

#|
;standby
(defmethod add-slots ((self patchpanel) position)
   (when (add-slots-enabled self 'note-slots)
     (let* ((pos (or position (om-make-point (+ 5 (* i 50)) 240)))
            (newslots (make-note-slots pos))
            )
       (omG-add-element self (make-frame-from-callobj newslots))
       (set-field-size self)
       )))
|#

(defmethod scroll-pane ((self patchpanel) char)
  (let* ((pos (om-scroll-position self))
         (vpos (om-point-v pos))
         (hpos (om-point-h pos))
         (inc (if (om-shift-key-p) 500 50)))
    (case char 
      (:om-key-right 
       (om-move-scroll-position self (om-make-point (+ hpos inc) vpos))
       (om-set-h-scroll-position self  (om-point-h (om-scroll-position self))))
      (:om-key-left
       (om-move-scroll-position self (om-make-point (- hpos inc) vpos))
       (om-set-h-scroll-position self  (om-point-h (om-scroll-position self))))
      (:om-key-up
       (om-move-scroll-position self (om-make-point hpos (- vpos inc)))
       (oa::om-set-v-scroll-position self  (om-point-v (om-scroll-position self))))
      (:om-key-down
       (om-move-scroll-position self (om-make-point hpos (+ vpos inc)))
       (oa::om-set-v-scroll-position self  (om-point-v (om-scroll-position self))))
      (:om-key-esc 
       (om-move-scroll-position self (om-make-point 0 0))
       (oa::om-set-h-scroll-position self 0)
       (oa::om-set-v-scroll-position self 0))
      )
    (om-invalidate-view self t)
    ;(capi::update-drawing-with-cached-display self);linux
    ))

;--------------------------------
;Tools
;--------------------------------

(defun mk-connection-list (boxlist)
   "Save the connection beetwen boxes in 'boxlist' as a list.
Elements of the list are list as (source-position source-output target-position target-input connection-points connection-color)."
  (let (rep)
    (loop for box in boxlist
          for i from 0 to (length boxlist) do
          (let ((inputs (inputs box))
                (j 0))
            (mapc #'(lambda (input)
                      (when (connected? input)
                        (let ((posi (position (first (connected? input)) boxlist :test 'equal)))
                          (when posi
                            (push (list posi (second (connected? input)) i j 
                                        (om-save-point-list (third (connected? input))) 
                                        (fourth (connected? input))) rep))))
                      (incf j))
                  inputs)))
    (reverse rep)))


(defun remk-connections (listobj list)
   "Make connections beetwen box of 'listobj' connections are specified by 'list'."
   (loop for item in list do
         (when (and (nth (first item) listobj) (nth (third item) listobj))
           (omNG-connect (nth (first item) listobj)
                         (second item)
                         (nth (third item) listobj)
                         (fourth item)
                         (fifth item)
                         (sixth item)))))


(defun dup-connections (list id new-id)
  "make new connection specifiers based on 'list', where id is replace with new-id.
   usage might be: (remk-connections boxes (dup-connections (mk-connection-list boxes) id new-id))"
  (loop for conn in list
        collect `(,(if (= (first conn) id) new-id (first conn))
                  ,(second conn)
                  ,(if (= (third conn) id) new-id (third conn))
                  ,@(nthcdr 3 conn))))


(defun find-box-with-name (list name)
   "Return the box in 'list' named 'name'."
   (find-if #'(lambda (box) (string-equal (name box) name)) list))


(defun change-edit-mode-all (boxes)
   "Set the minipict mode of ALL editors ON or OFF."
   (let (firstval curval)
     (loop for item in boxes do
           (when (has-mini-pict? (object item))
             (unless firstval
               (setf firstval t
                     curval (showpict (object item))))
             (when (equal  curval (showpict (object item)))
               (change-edit-mode item))))))

;==========================================================================
;NEXT METHODS WERE ADDED FOR PICT MANAGEMENT
;==========================================================================


(defmethod om-draw-contents :before ((self patchPanel))
   (om-with-focused-view self
     (loop for item in (pictu-list (object self)) do
               (draw-pict-patch item self)))
   ) 

(defmethod select-a-picture ((self patchPanel))
   (let ((list (pictu-list (object self)))
         selected)
     (when list
       (loop for item in list
             for i = 0 then (+ i 1)
             while (not selected) do
             (when (selected-p item)
               (setf (selected-p item) nil)
               (invalidate-picture item self)
               (setf selected i)))
       (cond
        ((null selected) (setf selected 0))
        ((= selected (- (length list) 1)) (setf selected 0))
        (t (setf selected (+ selected 1))))
       (setf (selected-p (nth selected list)) t)
       (invalidate-picture (nth selected list) self))))

(defmethod get-selected-picts ((self patchPanel))
   (let ((list (pictu-list (object self))))
         (loop for item in list
               when (selected-p item) collect item)))
             
(defvar *pict-mov-size* nil)
(defvar *pict-mov-delta* nil)
(defvar *initial-rectangle* nil)

(defmethod handle-patch-pictures ((self patchPanel) sel where)
  (let ((w (om-point-h (pict-size sel)))
        (h (om-point-v (pict-size sel)))
        (x0 (om-point-h (pict-pos sel)))
        (y0 (om-point-v (pict-pos sel))))
    (let ((r (om-make-rect x0 y0 (+ x0 w) (+ y0 h)))
          (resizerect (om-make-rect (+ x0 w -8) (+ y0 h -8) (+ x0 w) (+ y0 h))))
      (modify-patch self)
      (if (om-point-in-rect-p where resizerect)
          (progn
            (setf *pict-mov-size* (pict-size sel))
            (setf *pict-mov-delta* where)
            (setf *initial-rectangle* r)
            (om-init-motion-click self where :motion-action 'draw-resize-bg-pict :release-action 'draw-update-bg-pict)
            t)
        (if (om-point-in-rect-p where r) 
            (progn
              (setf *pict-mov-size* (pict-size sel))
              (setf *pict-mov-delta* (om-make-point (- (om-point-h where) x0) (- (om-point-v where) y0)))
              (setf *initial-rectangle* r)
              (om-init-motion-click self where :motion-action 'draw-move-bg-pict :release-action 'draw-update-bg-pict)
              t)
          (progn
            (setf (selected-p sel) nil)
            (invalidate-picture sel self)
            nil))))))


(defmethod draw-move-bg-pict ((self patchPanel) pos prev-pos)
  (let ((sel (car (get-selected-picts self))))
    (when sel
      (if (om-view-contains-point-p self pos)
          (let ((newp (om-make-point (- (om-point-h pos) (om-point-h *pict-mov-delta*))
                                     (- (om-point-v pos) (om-point-v *pict-mov-delta*)))))
           (unless (om-points-equal-p (pict-pos sel) newp)
             (setf (pict-pos sel) newp)
             (when *initial-rectangle*
               (om-invalidate-corners self (om-rect-topleft *initial-rectangle*) 
                                      (om-add-points (om-rect-bottomright *initial-rectangle*) (om-make-point 4 4)))
               (invalidate-picture sel self)
               )
             ))
         (om-beep)))))

(defmethod draw-resize-bg-pict ((Self patchPanel) pos prev-pos)
  (let ((sel (car (get-selected-picts self))))
     (when sel
       (if (om-view-contains-point-p self pos)
         (let ((newp (om-make-point (+ (om-point-h *pict-mov-size*) (- (om-point-h pos) (om-point-h *pict-mov-delta*)))
                                    (+ (om-point-v *pict-mov-size*) (- (om-point-v pos) (om-point-v *pict-mov-delta*))))))
           (unless (om-points-equal-p (pict-size sel) newp)
             (setf (pict-size sel) newp)
             (when *initial-rectangle*
               (om-invalidate-corners self (om-rect-topleft *initial-rectangle*) 
                                      (om-add-points (om-rect-bottomright *initial-rectangle*) (om-make-point 4 4)))
               (invalidate-picture sel self)
               )
             ))
         (om-beep)))))

(defmethod draw-update-bg-pict ((self patchpanel) initpos pos)
  (om-invalidate-view self))

(defmethod invalidate-picture ((self patch-picture) view)
  (om-invalidate-corners view (pict-pos self) (om-make-point (+ (om-point-h (pict-pos self)) (om-point-h (pict-size self)) 4)
                                                             (+ (om-point-v (pict-pos self)) (om-point-v (pict-size self)) 4))))

(defmethod delete-general :around ((self patchPanel))
   (let ((sel (car (get-selected-picts self))))
     (if sel
       (progn
         (setf (pictu-list (object self)) (remove sel (pictu-list (object self)) :test 'equal))
         (om-kill-picture (thepict sel))
         (om-invalidate-view self))
       (call-next-method))))


(defmethod reinit-bg-picts ((self patchpanel))
  (let ((selpic (car (get-selected-picts self))))
    (when (and selpic (thepict selpic)) 
        (let ((init-size (pict-size selpic)))
          (setf (pict-size selpic) (om-get-picture-size (thepict selpic)))
          (om-invalidate-corners self (pict-pos selpic) (om-make-point (+ (om-point-h (pict-pos selpic)) (max (om-point-h init-size) (om-point-h (pict-size selpic))) 4)
                                                                       (+ (om-point-v (pict-pos selpic)) (max (om-point-v init-size) (om-point-v (pict-size selpic))) 4)))))))

(defmethod om-view-cursor ((self patchPanel))
  (if (and *adding-a-box* (equal (window self) (second *adding-a-box*)))
    *om-box-cursor* 
    (let ((sel (car (get-selected-picts self))))
       (if (and sel (om-point-in-rect-p (om-mouse-position self)
                                        (om-make-rect (+ (om-point-h (pict-pos sel)) (om-point-h (pict-size sel)) -8) 
                                                      (+ (om-point-v (pict-pos sel)) (om-point-v (pict-size sel)) -8) 
                                                      (+ (om-point-h (pict-pos sel)) (om-point-h (pict-size sel))) 
                                                      (+ (om-point-v (pict-pos sel)) (om-point-v (pict-size sel))))))
           *om-resize-cursor*
         (call-next-method)))))


(defun add-special-box (type pos container)
  (let ((box (get-new-box-from-type type pos container)))
    (when box
      (omG-add-element container (make-frame-from-callobj box)))))



;;; In basic project there is a particular action defined 
;;; for creating a picture object from a patch-picture...
(defmethod get-pict-menu-context ((object t) patch) nil)


(defmethod make-bg-pict ((self patchpanel) pos)
    (let* ((pict-info (choose-resource-dialog :pict :kernel nil :user t))
           (patchpict (make-instance 'patch-picture))
           name src)
      (when (consp pict-info)
        ;(setf name (intern (string+ (string (third pict-info)) "-" (string (first pict-info)))))
        (setf name (first pict-info)
              src (third pict-info))
        (setf (thepict patchpict) (om-get-picture name src))
        (setf (pict-pos patchpict) pos)
        (setf (name patchpict) name)
        (setf (source patchpict) src)
        (setf (pict-size patchpict) (om-get-picture-size (thepict patchpict)))
        (push patchpict (pictu-list (object self)))
        (setf (selected-p patchpict) t)
        (om-invalidate-view self)
        )
      ))

(defmethod om-get-menu-context ((self PatchPanel))
  (let ((posi (om-mouse-position self))
        (sel (car (get-selected-picts self))))
    (if sel
        (get-pict-menu-context sel self)
      (list 
       (om-new-leafmenu "Comment" #'(lambda () 
                                      (let ((newbox (omNG-make-new-boxcall 'comment posi "comment")))
                                        (when newbox
                                          (omG-add-element self (make-frame-from-callobj newbox))
                                          (reinit-size (car (frames  newbox)))))))
       (om-new-leafmenu "Picture" #'(lambda () 
                                      (make-bg-pict self posi)))
       (list 
        (om-package-fun2menu *om-package-tree* nil #'(lambda (f) (add-box-from-menu f posi)))
        (om-package-classes2menu *om-package-tree* nil #'(lambda (c) (add-box-from-menu c posi)))
        )
       (list 
        (om-new-menu "Internal..." 
                     (om-new-leafmenu "Patch" #'(lambda () (omG-add-element self (make-frame-from-callobj 
                                                                                  (omNG-make-new-boxcall 
                                                                                   (make-instance 'OMPatchAbs :name "mypatch" :icon 210)
                                                                                   posi (mk-unique-name self "mypatch"))))))
                     (om-new-leafmenu "Maquette" #'(lambda () (omG-add-element self (make-frame-from-callobj 
                                                                                     (omNG-make-new-boxcall 
                                                                                      (make-instance 'OMMaqAbs :name "mymaquette" :icon 265)
                                                                                      posi (mk-unique-name self "mymaquette"))))))
                     (om-new-leafmenu "Loop" #'(lambda () (add-box-from-menu (fdefinition 'omloop) posi)))
                     (om-new-leafmenu "Lisp Function" #'(lambda () (omG-add-element self 
                                                                                    (make-frame-from-callobj 
                                                                                     (omNG-make-new-boxcall 
                                                                                      (make-instance 'OMLispPatchAbs :name "lispfunction" :icon 123)
                                                                                      posi (mk-unique-name self "lispfunction"))))))))
       (list
        (om-new-leafmenu "Input" #'(lambda () (add-input self posi)) nil (add-input-enabled self 'in))
        (om-new-leafmenu "Output" #'(lambda () (add-output self posi)) nil (add-output-enabled self 'out))
        (om-new-menu "TemporalBoxes" 
                     (om-new-leafmenu "Self Input" #'(lambda () (add-special-box 'tempin posi self)) nil (add-input-enabled self 'tempin))
                     (om-new-leafmenu "Maq. Self Input" #'(lambda () (add-special-box 'maq-tempin posi self)) nil (add-input-enabled self 'maq-tempin))
                     (om-new-leafmenu "Temporal Output" #'(lambda () (add-special-box 'tempout posi self)) nil (add-output-enabled self 'tempout)))
        )
       (om-new-leafmenu "Last Saved"  #'(lambda () (window-last-saved (editor self))) nil (if (and 
                                                                                               (mypathname (object self))
                                                                                               (not (subtypep (class-of self) 'methodpanel))) t nil))
       ))))



;;;===============================================
;;;===============================================
;;; BUG FIX MCL ONLY :
;;; quand on passe vite sur un input
;;;===============================================
;;;===============================================
(defmethod window-update-cursor ((self EditorWindow) where)
   (if (editor-update-cursor (editor self) where)
     (call-next-method)))

(defmethod editor-update-cursor ((self EditorView) where) t)

;;; undefined functions in om-package: dialog-item-text, subviews, view-contains-point-p
;; 
;; (defmethod editor-update-cursor ((self patchEditor) where)
;;    (if (subviews self)
;;      (let ((container (panel self)))
;;        (if (and container (text-view self)
;;                 (equal (class-name (class-of (text-view self))) 'text-enter-view)
;;                 (view-contains-point-p (text-view self) where))
;;          (progn
;;            (exit-from-dialog (text-view self) (dialog-item-text (text-view self))) nil)
;;          t))
;;      t))
;;;===============================================
;;;===============================================
;;;===============================================

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;;;;;;;;;;;;;;;;;;;;RESIZE BOXFRAME;;;;;;;;;;;;;;;;;;;;;;;;;;
;resizes box classes

(defmethod get-frame-size ((self omboxeditcall))
  (frame-size self))

(defmethod get-frame-size ((self t)) nil)

(defmethod resize-box-up ((self list))
             (loop for ob in self
                   do
                     (let* ((siz (get-frame-size (object ob))))
                      (when siz
                        (let* ((x (round (* (om-point-x siz) 1.1)))
                               (y (round (* (om-point-y siz) 1.1))))
                     (change-boxframe-size (car (frames (object ob))) (om-make-point x y)))))))


(defmethod resize-box-down ((self list))
             (loop for ob in self
                   do
                     (let* ((siz (get-frame-size (object ob))))
                      (when siz
                        (let* ((x (round (* (om-point-x siz) 0.9)))
                               (y (round (* (om-point-y siz) 0.9))))
                     (change-boxframe-size (car (frames (object ob))) (om-make-point x y)))))))

(defmethod resize-box-up-plus ((self list))
             (loop for ob in self
                   do
                     (let* ((siz (get-frame-size (object ob))))
                      (when siz
                        (let* ((x (round (* (om-point-x siz) 1.2)))
                               (y (round (* (om-point-y siz) 1.2))))
                     (change-boxframe-size (car (frames (object ob))) (om-make-point x y)))))))


(defmethod resize-box-down-plus ((self list))
             (loop for ob in self
                   do
                     (let* ((siz (get-frame-size (object ob))))
                      (when siz
                        (let* ((x (round (* (om-point-x siz) 0.8)))
                               (y (round (* (om-point-y siz) 0.8))))
                     (change-boxframe-size (car (frames (object ob))) (om-make-point x y)))))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;



