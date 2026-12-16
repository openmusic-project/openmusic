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

;;multiple undo for scoreeditors

(in-package :om)

;;; SCORES

(defmethod om-plus--undo-owner ((self scoreeditor))
  ;; internal editors edit a part of the score: one history, the one of the score
  (or (and (editorview-p (ref self)) (om-plus--undo-owner (ref self)))
      (and (slot-exists-p self 'att-ed)
           (editorview-p (slot-value self 'att-ed))
           (om-plus--undo-owner (slot-value self 'att-ed)))
      self))

;;; the graces are only put in the score when the window is closed
(defmethod om-plus--undo-owner ((self graceeditor)) self)
(defmethod om-plus--undo-owner ((self scaleeditor)) nil)

(defun om-plus--undo-redraw-score (ed root updateref)
  "Keep what is still in the score in the selection, and redraw."
  (let ((panel (panel ed)))
    (when (listp (selection? panel))
      (setf (selection? panel)
            (remove-if-not (lambda (x) (and (typep x 'simple-container) (om-plus--in-object-p x root)))
                           (selection? panel))))
    (when (edit-cursor panel)
      (let ((chord (ignore-errors (assoc-chord (edit-cursor panel)))))
        (when (and chord (not (om-plus--in-object-p chord root)))
          (setf (edit-cursor panel) nil))))
    (update-panel panel updateref)
    (when (title-bar ed) (om-invalidate-view (title-bar ed)))))

(defun om-plus--undo-refresh-internals (ed root)
  "The windows opened from ED: redraw them, or close them if their object is gone."
  (when (listp (attached-editors ed))
    ;; OM leaves the closed windows in this list
    (setf (attached-editors ed)
          (remove-if (lambda (win) (and (typep win 'editorwindow) (not (om-window-open-p win))))
                     (attached-editors ed)))
    (dolist (win (copy-list (attached-editors ed)))
      (let ((int (ignore-errors (editor win))))
        (when (and int (typep int 'scoreeditor) (not (graceeditor-p int)))
          (if (om-plus--in-object-p (object int) root)
              (progn (om-plus--undo-redraw-score int root nil)
                     (om-plus--undo-refresh-internals int root))
              (om-close-window win)))))))

(defmethod om-plus--undo-refresh ((self scoreeditor))
  (om-plus--undo-redraw-score self (object self) t)
  (om-plus--undo-refresh-internals self (object self)))

(om-plus--undo-hooks scoreeditor scorepanel)

;;; OM's own undo clones the whole score before the keys that edit: not needed any more.
(defmethod record-undo :around ((self scoreeditor))
  (if (and *om-plus-undo-enabled* (om-plus--undo-owner self))
      (om-plus--edit-checkpoint self)
      (call-next-method)))
