;=========================================================================
;  OpenMusic: Visual Programming Language for Music Composition
;
;  Copyright (c) 1997-... IRCAM-Centre Georges Pompidou, Paris, France.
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

;;multiple undo for curveeditors

(in-package :om)

;;; CURVES

(defmethod om-plus--undo-owner ((self bpfeditor)) self)
;;; the 2D views of the 3DC editor only show temporary curves
(when (find-class 'internalbpceditor nil)
  (eval '(defmethod om-plus--undo-owner ((self internalbpceditor)) nil)))

(defmethod om-plus--undo-refresh ((self bpfeditor))
  (let* ((panel (panel self)) (obj (object self)) (old (currentbpf panel))
         (dec (value (precisionitem (control self)))))
    (setf (selection? panel) nil)
    (setf (currentbpf panel)
          (cond ((not (multibpf? self)) obj)
                ((member old (bpf-list obj) :test 'eq) old)
                (t (or (nth (selected-bpf obj) (bpf-list obj)) (car (bpf-list obj))))))
    (when (multibpf? self)
      (setf (selected-bpf obj) (or (position (currentbpf panel) (bpf-list obj)) 0)))
    (unless (eql dec (decimals obj))
      (update-precision self (decimals obj))
      (adapt-coor-system panel (- (decimals obj) dec)))
    (do-after-move panel)
    (update-panel panel t)
    (om-invalidate-view self t)))

;;; Hooks

(defmacro om-plus--undo-hooks (editor-class panel-class)
  `(progn
     ;; the state at the opening of the window
     (defmethod initialize-instance :around ((self ,editor-class) &rest args)
       (declare (ignore args))
       (prog1 (call-next-method) (om-plus--edit-checkpoint self)))
     (defmethod om-view-click-handler :around ((self ,panel-class) where)
       (declare (ignore where))
       (om-plus--edit-checkpoint (editor self))
       (call-next-method))
     (defmethod om-view-doubleclick-handler :around ((self ,panel-class) where)
       (declare (ignore where))
       (om-plus--edit-checkpoint (editor self))
       (call-next-method))
     (defmethod handle-key-event :around ((self ,panel-class) char)
       (declare (ignore char))
       (om-plus--edit-checkpoint (editor self))
       (call-next-method))
     ;; menus, dialogs, number boxes, inspector, drag & drop...
     (defmethod report-modifications :around ((self ,editor-class))
       (multiple-value-prog1 (call-next-method) (om-plus--edit-checkpoint self t)))
     (defmethod do-undo :around ((self ,editor-class))
       (if (and *om-plus-undo-enabled* (om-plus--undo-owner self))
           (om-plus--edit-step self :undo)
           (call-next-method)))
     (defmethod get-menubar :around ((self ,editor-class))
       (om-plus--undo-menu self (call-next-method)))))

(defun om-plus-redo-in-editor (editor)
  (if (and *om-plus-undo-enabled* (om-plus--undo-owner editor))
      (om-plus--edit-step editor :redo)
      (om-beep)))

(defun om-plus--menu-title (m) (ignore-errors (om-menu-item-title m)))

(defun om-plus--undo-menu (editor menus)
  "Add Redo to the Edit menu, after Undo (added too in the BPF editor, which has none)."
  (ignore-errors
    (let ((edit (find "Edit" menus :key #'om-plus--menu-title :test #'equal)))
      (when (and edit (om-plus--undo-owner editor))
        (let* ((items (coerce (om-menu-items edit) 'list))
               (undo (if (equal (om-plus--menu-title (first items)) "Undo")
                         (pop items)
                         (om-new-leafmenu "Undo" (lambda () (do-undo editor)) "z")))
               (redo (om-new-leafmenu "Redo" (lambda () (om-plus-redo-in-editor editor)) "Z")))
          (setf menus (substitute (apply #'om-new-menu "Edit" undo redo items) edit menus))))))
  menus)

(om-plus--undo-hooks bpfeditor bpfpanel)


;;; While a whole curve is dragged, OM reports a modification at every mouse move:
;;; nothing is recorded until the button is released.
(defmethod make-scroll-bpf :around ((self bpfpanel) pos prev-pos)
  (declare (ignore pos prev-pos))
  (let ((*om-plus-restoring* t)) (call-next-method)))
