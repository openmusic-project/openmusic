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

;;; Authors: Karim Haddad and Claude

;;; Multi-level undo / redo for the maquette editor. Companion of undo.lisp.
;;;
;;; How it works
;;;   As in undo.lisp, the maquette is looked at before every click, key, paste, cut
;;;   or deletion; if it changed since the last look, the previous state goes on the
;;;   undo stack.
;;;   The boxes are not copied (omng-copy loses the values of the temporal boxes): a
;;;   state is the list of the boxes of the maquette, with the values of their slots
;;;   (position, size, stretch, color, connections, marker links...). Undo writes these
;;;   values back INTO THE SAME BOXES, and removes or puts back the boxes which differ.
;;;   Removing a temporal box empties its internal patch (remove-extra): what it
;;;   destroys is recorded at that moment, and restored with the box.
;;;
;;; Limits
;;;   - The history belongs to the editor window: closing the window forgets it.
;;;   - An evaluation is a step only if it changes the length of a box. The value of the
;;;     box is then restored too.
;;;   - Not recorded: what is edited inside a box (patch, score...), the settings of the
;;;     maquette (rulers, grid, background), its evaluation function, and the
;;;     connections in the parent patches to a deleted input or output.
;;;   - A persistent patch is not renamed by undo.
;;;
;;; Switch: with (om-undo nil), only one level is kept.

(in-package :om)

;;; What is recorded

(defparameter *maq-undo-slots*
  '(name offset extend strech-fact posy sizey colorframe mute lock allow-lock
    show-name showpict value                                   ; temporal boxes
    tempojlist                                                 ; markers
    indice defval frame-name                                   ; inputs and outputs
    reference frame-position frame-size textstyle textcolor))  ; comments

(defun maq-undo-slot-p (box slot)
  (and (slot-exists-p box slot)
       (slot-boundp box slot)
       (case slot
         (value (temporalbox-p box))
         ((reference frame-position frame-size) (typep box 'omboxcomment))
         (name (not (and (temporalbox-p box) (have-persistant-patch? box))))
         (t t))))

(defun maq-box-record (box)
  "((slot . value)...), the first one being (:inputs (value connection)...)."
  (cons (cons :inputs (mapcar #'(lambda (in) (list (value in) (copy-tree (connected? in))))
                              (inputs box)))
        (loop for slot in *maq-undo-slots*
              when (maq-undo-slot-p box slot)
              collect (cons slot (let ((v (slot-value box slot)))
                                   (if (eq slot 'value)
                                       (if (listp v) (copy-list v) v)
                                       (copy-tree v)))))))

(defun maq-same-inputs-p (a b)
  "Inputs added or removed by an edition of the internal patch are not a change here."
  (loop while (and a b)
        unless (om-undo-same-p (pop a) (pop b)) return nil
        finally (return (notany 'second (or a b)))))

(defun maq-record-changes (old new)
  "The slots which are not the same in the records OLD and NEW."
  (loop for (slot . v) in new
        for o = (assoc slot old)
        unless (and o (if (eq slot :inputs)
                          (maq-same-inputs-p (cdr o) v)
                          (om-undo-same-p (cdr o) v)))
        collect slot))

;;; States

(defstruct maq-state boxes records)     ; records = list of box records, same order

(defun maq-capture (maq)
  (let ((boxes (copy-list (get-elements maq))))
    (make-maq-state :boxes boxes :records (mapcar 'maq-box-record boxes))))

(defun maq-state-changed-p (old new)
  (let ((records (make-hash-table :test 'eq)))
    (loop for b in (maq-state-boxes old) for r in (maq-state-records old)
          do (setf (gethash b records) r))
    (or (/= (length (maq-state-boxes old)) (length (maq-state-boxes new)))
        (loop for b in (maq-state-boxes new) for r in (maq-state-records new)
              for o = (gethash b records)
              ;; a new value alone (evaluation) is not a step
              thereis (or (null o) (remove 'value (maq-record-changes o r)))))))

;;; What remove-extra destroys

(defun maq-box-contents (box)
  "(box reference attached? picture boxes contents-of-boxes)"
  (let* ((ref (and (slot-exists-p box 'reference) (reference box)))
         (attached (and ref (slot-exists-p ref 'attached-objs)
                        (member box (attached-objs ref) :test 'eq) t))
         (pict (and (temporalbox-p box) (pictu box)))
         (inside (and (temporalbox-p box) (patch-p ref)
                      (not (have-persistant-patch? box))
                      (boxes ref))))
    (list box ref attached
          (and pict (thepict pict) (list pict (thepict pict) (name pict)))
          (copy-list inside)
          (mapcar 'maq-box-contents inside))))

(defun maq-restore-contents (contents)
  (destructuring-bind (box ref attached pict inside sub) contents
    (when attached
      (pushnew box (attached-objs ref) :test 'eq))
    (when pict
      (setf (thepict (first pict)) (second pict)
            (name (first pict)) (third pict)))
    (when inside
      (setf (boxes ref) (copy-list inside))
      (mapc 'maq-restore-contents sub))))

;;; History (one per editor)

(defstruct (maq-history (:include om-history))
  (contents (make-hash-table :test 'eq)))        ; removed box -> maq-box-contents

(defun maq-history (editor)
  (or (maq-undo-history editor)
      (setf (maq-undo-history editor) (make-maq-history))))

(defun maq-forget-contents (h)
  "Forget the removed boxes which are no longer in any state."
  (when (plusp (hash-table-count (maq-history-contents h)))
    (let ((known (make-hash-table :test 'eq)))
      (dolist (state (list* (maq-history-cur h)
                            (append (maq-history-undo h) (maq-history-redo h))))
        (dolist (b (maq-state-boxes state)) (setf (gethash b known) t)))
      (loop for b in (loop for k being the hash-keys of (maq-history-contents h) collect k)
            unless (gethash b known) do (remhash b (maq-history-contents h))))))

(defun maq-checkpoint (pan)
  "If the maquette changed since the last look, push the previous state on the undo stack."
  (unless *om-restoring*
    (handler-case
        (let* ((h (maq-history (editor pan)))
               (cur (maq-history-cur h))
               (new (maq-capture (object pan)))
               (levels (if *om-undo-enabled* *om-undo-levels* 1)))
          (setf (maq-history-cur h) new)
          (when (and cur (maq-state-changed-p cur new))
            (push cur (maq-history-undo h))
            (when (> (length (maq-history-undo h)) levels)
              (setf (maq-history-undo h) (subseq (maq-history-undo h) 0 levels)))
            (setf (maq-history-redo h) nil)
            (maq-forget-contents h)))
      (error (e) (setf *om-last-error* e) nil))))

;;; Restore

(defun maq-write-record (box record)
  "Put the values of RECORD back in BOX. Return the slots which changed."
  (let ((changes (maq-record-changes (maq-box-record box) record)))
    (dolist (slot changes)
      (let ((v (cdr (assoc slot record))))
        (case slot
          (:inputs (loop for in in (inputs box)
                         for (val con) in v
                         do (setf (value in) val
                                  (connected? in) (copy-tree con))))
          (value (setf (slot-value box 'value) (if (listp v) (copy-list v) v)))
          (name (let ((ref (and (temporalbox-p box) (reference box))))
                  ;; an internal patch has the name of its box
                  (when (and (patch-p ref) (equal (name ref) (name box)))
                    (setf (name ref) v))
                  (setf (slot-value box 'name) v)
                  (when (car (frames box)) (setf (name (car (frames box))) v))))
          (t (setf (slot-value box slot) (copy-tree v))))))
    changes))

(defun maq-update-value-editor (box)
  "The value of BOX was restored: update its editor, as an evaluation does."
  (let ((ed (editorframe box)))
    (when (and ed (editorview-p ed))
      (if (equal (type-of (object ed)) (type-of (get-mus-ob box)))
          (update-editor-after-eval ed (get-mus-ob box))
        (om-close-window (window ed))))))

(defun maq-restore (pan state)
  (let* ((*om-restoring* t)
         (maq (object pan))
         (contents (maq-history-contents (maq-history (editor pan))))
         (target (maq-state-boxes state))
         (removed (set-difference (get-elements maq) target :test 'eq))
         (added (set-difference target (get-elements maq) :test 'eq))
         (moved nil) (connected added) (rebuilt nil))
    (setf (selected-mark-lines pan) nil)
    (mapc 'omg-unselect (get-actives pan))
    ;; 1. remove the boxes which are not in the state
    (when removed
      (let ((frames (loop for b in removed when (car (frames b)) collect it)))
        (real-make-delete-before pan frames)
        (om-with-delayed-update pan
          (dolist (f frames) (omg-remove-element pan f)))))
    ;; 2. the slots
    (loop for b in target for r in (maq-state-records state) do
          (let ((changes (maq-write-record b r)))
            (unless (member b added :test 'eq)
              (when (member :inputs changes) (push b connected))
              (cond ((or (intersection changes '(allow-lock showpict reference textstyle textcolor
                                                 frame-position frame-size))
                         (and (typep b '(or omin omout)) (intersection changes '(name frame-name))))
                     (push b rebuilt))
                    ((intersection changes '(offset extend strech-fact posy sizey value))
                     (push b moved)))
              (when (member 'value changes) (maq-update-value-editor b)))))
    ;; 3. put back the missing boxes
    (when added
      (om-with-delayed-update pan
        (dolist (b (reverse added))
          (let ((c (gethash b contents)))
            (when c
              (maq-restore-contents c)
              (remhash b contents)))
          (omg-add-element pan (make-frame-from-callobj b)))))
    (setf (boxes maq) (copy-list target))
    ;; 4. the frames
    (dolist (b rebuilt)
      (when (car (frames b))
        (add-subview-extra (redraw-frame (car (frames b))))))
    (dolist (b moved)
      (when (car (frames b))
        (init-size&position (car (frames b)) pan)))
    ;; displaying a box of length 0 cuts its link to an end marker
    (loop for b in target for r in (maq-state-records state)
          when (marker-p b)
          do (setf (tempojlist b) (copy-tree (cdr (assoc 'tempojlist r)))))
    ;; 5. the connections
    (dolist (b (union connected rebuilt :test 'eq))
      (when (car (frames b))
        (update-graphic-connections (car (frames b)) target)))
    (make-move-after pan (loop for b in (append moved rebuilt added)
                               when (car (frames b)) collect it))
    (modify-patch pan)
    (om-invalidate-view pan)))

(defun maq-step (editor direction)
  "DIRECTION :undo or :redo. Restore the state on top of that stack."
  (let ((pan (panel editor)) (h (maq-history editor)))
    (maq-checkpoint pan)
    (let ((state (if (eq direction :undo)
                     (pop (maq-history-undo h))
                     (pop (maq-history-redo h))))
          (cur (maq-history-cur h)))
      (if (null state)
          (progn (om-beep) nil)
          (progn
            (if (eq direction :undo)
                (push cur (maq-history-redo h))
                (push cur (maq-history-undo h)))
            (handler-case (maq-restore pan state)
              (error (e) (setf *om-last-error* e) (om-beep)))
            (setf (maq-history-cur h) (maq-capture (object pan)))
            t)))))

;;; Hooks
;;; Paste and cut: om-checkpoint (undo.lisp) calls maq-checkpoint.

;;; Clicks and keys have their own methods here, because om-plus replaces those of
;;; undo.lisp by its own, which ignore the maquettes.
(macrolet ((click-hooks (&rest classes)
             `(progn
                ,@(loop for class in classes collect
                        `(defmethod om-view-click-handler :around ((self ,class) where)
                           (declare (ignore where))
                           (let ((pan (om-panel-of self)))
                             (when (typep pan 'maquettepanel) (maq-checkpoint pan)))
                           (call-next-method))))))
  (click-hooks maquettepanel tempobjframe input-tempobj-frame outtempobj
               maq-resize-box-class bandera maqinoutframe))

;; the state at the opening of the window
(defmethod initialize-instance :around ((self MaquetteEditor) &rest args)
  (declare (ignore args))
  (prog1 (call-next-method)
    (when (panel self) (maq-checkpoint (panel self)))))

(defmethod handle-key-event :around ((self MaquettePanel) char)
  (declare (ignore char))
  (maq-checkpoint self)
  (call-next-method))

(defmethod delete-general :around ((self MaquettePanel))
  (maq-checkpoint self)
  (call-next-method))

(defmethod omg-remove-element :around ((self MaquettePanel) frame)
  (let ((box (object frame)))
    (setf (gethash box (maq-history-contents (maq-history (editor self))))
          (maq-box-contents box)))
  (call-next-method))

(defmethod do-undo ((self MaquetteEditor))
  (maq-step self :undo))

(defmethod get-menubar :around ((self MaquetteEditor))
  "Add Redo to the Edit menu, after Undo."
  (let* ((menus (call-next-method))
         (edit (find "Edit" menus :key #'(lambda (m) (ignore-errors (om-menu-item-title m)))
                     :test 'equal)))
    (if edit
        (let ((items (coerce (om-menu-items edit) 'list)))
          (substitute (apply 'om-new-menu "Edit" (first items)
                             (om-new-leafmenu "Redo" #'(lambda () (maq-step self :redo)) "Z")
                             (rest items))
                      edit menus))
      menus)))
