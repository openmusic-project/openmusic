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

;;; Authors: Carlo Laurenzi and Claude 

;;; Multi-level undo / redo for OpenMusic patch editors (12 dec. 2026).
;;;
;;; OM's own undo keeps ONE copy of the previous state, and in a patch it is
;;; only recorded when boxes are deleted. Here every change can be undone:
;;; moving, adding, deleting, connecting, disconnecting, editing a value,
;;; resizing, renaming, locking...
;;;
;;; How it works
;;;   Before every click, key, paste or cut in a patch editor, om-plus looks
;;;   at the patch. If it changed since the last look, the previous state is
;;;   pushed on the undo stack and a copy of the new state is kept. The copy
;;;   uses OM's own copy/paste machinery (omng-copy, save-connections,
;;;   remake-draggeds-connections), so it restores what copy/paste restores.
;;;   Cmd+Z puts back the previous state, Cmd+Shift+Z (Edit > Redo) goes forward.
;;;
;;; Limits (v0.1)
;;;   - Only plain patch editors. Maquettes, loops and patches that contain
;;;     input/output boxes (abstractions) keep OM's original undo: removing and
;;;     re-adding an input box would cut the connections in the parent patches.
;;;   - Undo restores the patch, not the results already computed in the boxes:
;;;     a restored box may need to be evaluated again.
;;;   - Edits made inside an object editor (score, BPF...) use that editor's undo.
;;;
;;; Switch:  (om-plus-undo nil) back to OM's undo, (om-plus-undo t) on again.

(in-package :om)

(defparameter *om-plus-undo-enabled* t)
(defparameter *om-plus-undo-levels* 50 "Undo steps kept per patch.")

(defstruct om-plus-history cur undo redo)   ; cur = (signature . snapshot)

(defvar *om-plus-histories* (make-hash-table :test 'eq :weak-kind :key))
(defvar *om-plus-restoring* nil)
(defvar *om-plus-last-error* nil "Last error caught by om-plus (never shown in a dialog).")

(defun om-plus-undo (&optional (on t))
  "(om-plus-undo t) multi-level undo in patches; (om-plus-undo nil) OM's original undo."
  (setf *om-plus-undo-enabled* (and on t))
  (format t "~%;; om-plus: multi-level undo ~:[OFF (OM's undo)~;ON~]~%" *om-plus-undo-enabled*)
  *om-plus-undo-enabled*)

;;; Which editors 

(defun om-plus--panel-p (pan)
  "A plain patch editor panel (not a maquette, a loop or another variant)."
  (and *om-plus-undo-enabled*
       (eq (type-of pan) 'patchpanel)
       (typep (object pan) 'ompatch)
       (notany (lambda (b) (typep b '(or omin omout))) (get-elements (object pan)))))

(defun om-plus--panel-of (view)
  "The patch panel containing VIEW (a box, an input, the panel itself), or NIL."
  (loop repeat 8
        for v = view then (ignore-errors (om-view-container v))
        while v
        when (typep v 'patchpanel) return v))

;;; Signature: a cheap description of the patch, to detect changes 

(defun om-plus--xy (p) (and p (list (om-point-x p) (om-point-y p))))

(defun om-plus--box-sig (b boxes)
  (list (type-of b)
        (ignore-errors (name b))
        (ignore-errors (reference b))
        (om-plus--xy (ignore-errors (frame-position b)))
        (om-plus--xy (ignore-errors (frame-size b)))
        (mapcar (lambda (in)
                  (let ((c (ignore-errors (connected? in))))
                    (if c
                        (list :connected (position (first c) boxes) (second c))
                        (ignore-errors (value in)))))
                (ignore-errors (inputs b)))
        (ignore-errors (allow-lock b))
        (ignore-errors (showpict b))
        (ignore-errors (show-name b))
        (when (typep b '(or omboxtypecall omboxcomment))
          (ignore-errors (value b)))))

(defun om-plus--signature (boxes)
  (mapcar (lambda (b) (om-plus--box-sig b boxes)) boxes))

;;; Snapshot and restore (OM's copy/paste machinery) 

(defun om-plus--copy (box) (eval (omng-copy box)))

(defun om-plus--snapshot (pan)
  (let ((boxes (get-elements (object pan))))
    (list (mapcar #'om-plus--copy boxes)
          (save-connections pan pan boxes))))

(defun om-plus--restore (pan snap)
  "Replace the contents of the patch shown in PAN by a fresh copy of SNAP."
  (let ((*om-plus-restoring* t))
    (let ((frames (get-subframes pan)))
      (when frames
        (mapc #'omg-select frames)
        (delete-general pan)))
    (let ((boxes (mapcar #'om-plus--copy (first snap))))
      (dolist (b (reverse boxes))          ; omg-add-element pushes in front
        (omg-add-element pan (make-frame-from-callobj b)))
      (remake-draggeds-connections pan pan boxes (second snap))
      (mapc #'omg-unselect (get-subframes pan))
      (ignore-errors (om-invalidate-view pan))
      (length boxes))))

;;; History 

(defun om-plus--history (patch)
  (or (gethash patch *om-plus-histories*)
      (setf (gethash patch *om-plus-histories*) (make-om-plus-history))))

(defun om-plus--checkpoint (pan)
  "If the patch changed since the last look, push the previous state on the undo stack."
  (unless *om-plus-restoring*
    (handler-case
        (when (om-plus--panel-p pan)
          (let* ((h (om-plus--history (object pan)))
                 (sig (om-plus--signature (get-elements (object pan))))
                 (cur (om-plus-history-cur h)))
            (cond ((null cur)
                   (setf (om-plus-history-cur h) (cons sig (om-plus--snapshot pan))))
                  ((not (equalp sig (car cur)))
                   (push cur (om-plus-history-undo h))
                   (when (> (length (om-plus-history-undo h)) *om-plus-undo-levels*)
                     (setf (om-plus-history-undo h)
                           (subseq (om-plus-history-undo h) 0 *om-plus-undo-levels*)))
                   (setf (om-plus-history-redo h) nil
                         (om-plus-history-cur h) (cons sig (om-plus--snapshot pan)))))))
      (error (e) (setf *om-plus-last-error* e) nil))))

(defun om-plus--step (pan direction)
  "DIRECTION :undo or :redo. Restore the state on top of that stack."
  (om-plus--checkpoint pan)
  (let* ((h (om-plus--history (object pan)))
         (stack (if (eq direction :undo) (om-plus-history-undo h) (om-plus-history-redo h))))
    (if (null stack)
        (progn (om-beep) nil)
        (handler-case
            (let ((state (first stack))
                  (cur (om-plus-history-cur h)))
              (om-plus--restore pan (cdr state))
              (if (eq direction :undo)
                  (setf (om-plus-history-undo h) (rest stack)
                        (om-plus-history-redo h) (cons cur (om-plus-history-redo h)))
                  (setf (om-plus-history-redo h) (rest stack)
                        (om-plus-history-undo h) (cons cur (om-plus-history-undo h))))
              (setf (om-plus-history-cur h)
                    (cons (om-plus--signature (get-elements (object pan))) (cdr state)))
              (ignore-errors (report-modifications (object pan)))
              t)
          (error (e) (setf *om-plus-last-error* e) (om-beep) nil)))))

(defun om-plus-undo-step (pan) (om-plus--step pan :undo))
(defun om-plus-redo-step (pan) (om-plus--step pan :redo))

;;; Hooks 
;;; :around methods on classes where OM defines none (checked on OM 8.0).

(defmethod om-view-click-handler :around ((self om-graphic-object) where)
  (declare (ignore where))
  (let ((pan (om-plus--panel-of self)))
    ;; a click outside a comment being edited ends the editing (comments.lisp)
    (when (fboundp 'om-plus-finish-comment-editing) (funcall 'om-plus-finish-comment-editing))
    (when pan (om-plus--checkpoint pan)))
  (call-next-method))

;;; Keys: the handle-key-event :around method on patchpanel is in arrange.lisp
;;; (it calls om-plus--checkpoint before every key, and handles the arrange keys).

(defmethod editor-paste :around ((self relationeditor))
  (ignore-errors (om-plus--checkpoint (panel self)))
  (call-next-method))

(defmethod editor-cut :around ((self relationeditor))
  (ignore-errors (om-plus--checkpoint (panel self)))
  (call-next-method))

;;; Cmd+Z (Edit > Undo)
(defmethod do-undo :around ((self patcheditor))
  (let ((pan (ignore-errors (panel self))))
    (if (and pan (om-plus--panel-p pan))
        (om-plus-undo-step pan)
        (call-next-method))))

;;; Edit > Redo (Cmd+Shift+Z), added after Undo in plain patch editors
(defmethod get-menubar :around ((self patcheditor))
  (let ((menus (call-next-method)))
    (when (eq (type-of self) 'patcheditor)
      (ignore-errors
        (let ((edit (find-if (lambda (m) (and (typep m 'capi:menu)
                                              (search "Edit" (capi:menu-title m))))
                             menus)))
          (when edit
            (let ((items (capi:menu-items edit))
                  (redo (om-new-leafmenu "Redo"
                                         (lambda ()
                                           (let ((pan (ignore-errors (panel self))))
                                             (if (and pan (om-plus--panel-p pan))
                                                 (om-plus-redo-step pan)
                                                 (om-beep))))
                                         "Z")))
              (setf (capi:menu-items edit)
                    (append (list (first items) redo)
                            (rest items)
                            (when (fboundp 'om-plus--arrange-menu)
                              (list (funcall 'om-plus--arrange-menu self))))))))))
    menus))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;;;;;;;;In editors ;;;;;;;;;;;;;;;;;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;; Authors: Karim Haddad and Claude 

;;; Multi-level undo / redo for the object editors: scores (note, chord,
;;; chord-seq, multi-seq, measure, voice, poly, grace notes) and curves
;;; (BPF, BPC, BPF-lib, BPC-lib). Companion of undo.lisp (patch editors).
;;;
;;; OM's own undo keeps ONE clone of the object, made before some of the edits.
;;; Here every change can be undone, and redone, one step at a time.
;;;
;;; How it works
;;;   Same principle as undo.lisp: look at the object before every click and key
;;;   and after every reported modification; if it changed since the last look,
;;;   the previous state goes on the undo stack.
;;;   The difference is what a "state" is. The object is not cloned: a state is
;;;   the list of the instances that make the object (voices, measures, chords,
;;;   notes, extras, points...) with the values of their slots. Undo writes these
;;;   values back INTO THE SAME INSTANCES. So:
;;;     - the box, the selection, the internal editors and the score patches keep
;;;       pointing to the right objects;
;;;     - nothing is lost or recomputed, as it can be by CLONE;
;;;     - two successive states share everything that did not change.
;;;
;;; Adding another editor: write its methods om-plus--undo-owner and
;;;   om-plus--undo-refresh (see "Which editors"), call om-plus--undo-hooks on its
;;;   editor and panel classes, and add its data to *om-plus-undo-classes*.
;;;
;;; Limits
;;;   - The history belongs to the editor window: closing the window forgets it.
;;;   - Boxes placed in a score (patch mode) are not recorded.
;;;   - In a poly, "/" (untie) where there is nothing to untie can make a step that
;;;     shows nothing: OM rewrites the time units (15/30 -> 1/2).
;;;   - Not covered, OM's behavior is kept: 3DC, class-array, sound, MIDI and
;;;     sheet editors, scale editor.
;;;
;;; Needs undo.lisp, loaded before (switch, number of levels, last error).
;;; Switch: the one of undo.lisp, (om-plus-undo nil) / (om-plus-undo t).


(defparameter *om-plus-undo-merge-time* 0.5
  "Changes reported at less than this interval (seconds) without any click or key
in the panel, e.g. while dragging a number box, make one undo step.")

;;; What is recorded

(defparameter *om-plus-undo-classes*
  '(simple-container internalbpf bpf-lib      ; scores and curves
    extra-o grace-notes                       ; dynamics, texts, slurs..., graces
    abstract-analysis segment kant-data       ; analysis
    tonalite tonal-prop)
  "Instances of these classes are recorded, slot by slot. Anything else found in a
slot (number, string, color, picture, box...) is a plain value.")

(defparameter *om-plus-undo-ignored-slots*
  '(associated-box graphic-frame selected-p selected selected-bpf mus-patch approx)
  "Links to the interface and display settings: not part of the object. (The
display itself changes the approx of the groups.)")

(defparameter *om-plus-undo-link-slots*
  '(parent object thechord analysis-object container-analysis)
  "Recorded, but not followed: they lead back up in the structure.")

(defun om-plus--undo-computed-slot-p (class slot)
  "Recorded, but a change here alone is not an undo step: OM computes these values
from the rest (tonal functions of the notes, total length of a voice or a sequence)."
  (or (eq slot 'tonal-values)
      (and (member slot '(extent qvalue))
           (member (class-name class) '(chord-seq voice multi-seq poly)))))

(defvar *om-plus-undo-class-slots* (make-hash-table :test 'eq)
  "class -> :none, or the vector of the slots to record, links first.")

(defun om-plus--undo-class-slots (class)
  "The slots to record for CLASS (links first) and the number of links; or NIL."
  (let ((info (or (gethash class *om-plus-undo-class-slots*)
                  (setf (gethash class *om-plus-undo-class-slots*)
                        (if (some (lambda (name)
                                    (let ((c (find-class name nil))) (and c (subtypep class c))))
                                  *om-plus-undo-classes*)
                            (let* ((names (set-difference
                                           (mapcar #'slot-definition-name (class-instance-slots class))
                                           *om-plus-undo-ignored-slots*))
                                   (links (intersection names *om-plus-undo-link-slots*)))
                              (cons (length links)
                                    (coerce (append links (set-difference names links)) 'simple-vector)))
                            :none)))))
    (if (eq info :none) nil (values (cdr info) (car info)))))

(defun om-plus--undo-instance-p (x)
  (and (typep x 'standard-object) (om-plus--undo-class-slots (class-of x)) t))

(defun om-plus--undo-same-p (a b)
  "Is the slot value A the same as B? Instances are compared by identity."
  (loop
    (cond ((eq a b) (return t))
          ((consp a)
           (unless (and (consp b) (om-plus--undo-same-p (car a) (car b))) (return nil))
           (setf a (cdr a) b (cdr b)))
          ((numberp a) (return (eql a b)))
          ((stringp a) (return (and (stringp b) (string= a b))))
          ((typep a 'structure-object) (return (equalp a b)))          ; points
          ((and (om-color-p a) (om-color-p b))
           (return (and (= (om-color-r a) (om-color-r b))
                        (= (om-color-g a) (om-color-g b))
                        (= (om-color-b a) (om-color-b b)))))
          (t (return (equal a b))))))

;;; States
;;; A record is a vector: the instance, its class, then the values of its slots.
;;; (The class, because OM turns a chord into a continuation-chord when it ties it.)

(defstruct om-plus-state
  root         ; the object of the editor
  records      ; list of records
  (count 0)
  table)       ; instance -> record; only kept in the current state

(defun om-plus--undo-record (x slots old)
  "The record of X: OLD itself if nothing changed since."
  (let ((n (length slots)) (class (class-of x)))
    (flet ((live (i) (let ((s (svref slots i)))
                       (if (slot-boundp x s) (slot-value x s) '%unbound))))
      (if (and old
               (eq (svref old 1) class)
               (loop for i below n
                     always (om-plus--undo-same-p (live i) (svref old (+ i 2)))))
          old
          (let ((new (make-array (+ n 2))))
            (setf (svref new 0) x (svref new 1) class)
            (dotimes (i n new)
              ;; lists are copied: OM may modify them in place
              (setf (svref new (+ i 2)) (copy-tree (live i)))))))))

(defun om-plus--undo-capture (root prev)
  "The present state of ROOT, and T if it is not the same as the state PREV."
  (let ((table (make-hash-table :test 'eq
                                :size (if prev (+ 16 (om-plus-state-count prev)) 256)))
        (old-table (and prev (om-plus-state-table prev)))
        (records nil) (count 0) (changed nil))
    (labels ((follow (v)
               (loop while (consp v) do (follow (pop v)))
               (when (and v (typep v 'standard-object)) (visit v)))
             (visit (x)
               (unless (gethash x table)
                 (multiple-value-bind (slots links) (om-plus--undo-class-slots (class-of x))
                   (when slots
                     (let* ((old (and old-table (gethash x old-table)))
                            (rec (om-plus--undo-record x slots old)))
                       (unless (eq rec old) (setf changed t))
                       (setf (gethash x table) rec)
                       (push rec records)
                       (incf count)
                       (loop for i from links below (length slots)
                             do (follow (svref rec (+ i 2))))))))))
      (visit root))
    (values (make-om-plus-state :root root :records records :count count :table table)
            (or changed (null prev)
                (not (eq root (om-plus-state-root prev)))
                (/= count (om-plus-state-count prev))))))

(defun om-plus--undo-equivalent-p (s1 s2)
  "Do S1 and S2 describe the same music with other instances? OM often rebuilds all
the measures of a voice, even when the command finally changed nothing."
  (let ((t1 (om-plus-state-table s1)) (t2 (om-plus-state-table s2))
        (pairs (make-hash-table :test 'eq)))
    (labels ((equiv (a b)
               (loop
                 (cond ((consp a)
                        (unless (and (consp b) (equiv (car a) (car b))) (return nil))
                        (setf a (cdr a) b (cdr b)))
                       (t (let ((ra (gethash a t1)) (rb (gethash b t2)))
                            (return (if (and ra rb) (equiv-records a b ra rb) (om-plus--undo-same-p a b))))))))
             (equiv-records (a b ra rb)
               (let ((known (gethash a pairs)))
                 (cond (known (eq known b))
                       ((not (eq (svref ra 1) (svref rb 1))) nil)
                       (t (setf (gethash a pairs) b)
                          (multiple-value-bind (slots links) (om-plus--undo-class-slots (svref ra 1))
                            (loop for i from links below (length slots)
                                  always (or (om-plus--undo-computed-slot-p (svref ra 1) (svref slots i))
                                             (equiv (svref ra (+ i 2)) (svref rb (+ i 2)))))))))))
      (equiv (om-plus-state-root s1) (om-plus-state-root s2)))))

(defun om-plus--undo-write (state)
  "Put the recorded values back in the instances of STATE."
  (dolist (rec (om-plus-state-records state))
    (let* ((x (svref rec 0)) (class (svref rec 1))
           (slots (om-plus--undo-class-slots class)))
      (unless (eq (class-of x) class) (change-class x class))
      (dotimes (i (length slots))
        (let ((s (svref slots i)) (v (svref rec (+ i 2))))
          (cond ((eq v '%unbound) (slot-makunbound x s))
                ((and (slot-boundp x s) (om-plus--undo-same-p (slot-value x s) v)) nil)
                (t (setf (slot-value x s) (copy-tree v)))))))))

;;; History (one per editor)

(defstruct om-plus-edit-history
  cur undo redo
  (event t)      ; a click or a key happened since the last recorded change
  (time 0))      ; of the last recorded change

(defvar *om-plus-edit-histories* (make-hash-table :test 'eq :weak-kind :key))

(defun om-plus--edit-history (ed)
  (or (gethash ed *om-plus-edit-histories*)
      (setf (gethash ed *om-plus-edit-histories*) (make-om-plus-edit-history))))

(defun om-plus--edit-checkpoint (editor &optional reported)
  "If the object of EDITOR changed since the last look, push the previous state on
the undo stack. REPORTED: called after a modification, not before a click or a key."
  (unless (or *om-plus-restoring* (not *om-plus-undo-enabled*))
    (handler-case
        (let ((ed (om-plus--undo-owner editor)))
          (when (and ed (om-plus--undo-instance-p (object ed)))
            (let* ((h (om-plus--edit-history ed))
                   (cur (om-plus-edit-history-cur h)))
              ;; another type of object came in the editor: the old states are useless
              (when (and cur (not (eq (class-of (om-plus-state-root cur)) (class-of (object ed)))))
                (setf cur nil (om-plus-edit-history-undo h) nil (om-plus-edit-history-redo h) nil))
              (multiple-value-bind (new changed) (om-plus--undo-capture (object ed) cur)
                (when (and changed cur (om-plus--undo-equivalent-p cur new))
                  (setf (om-plus-edit-history-cur h) new changed nil))
                (when changed
                  (let ((now (/ (get-internal-real-time) internal-time-units-per-second)))
                    (when cur
                      (unless (and reported
                                   (not (om-plus-edit-history-event h))
                                   (om-plus-edit-history-undo h)
                                   (< (- now (om-plus-edit-history-time h)) *om-plus-undo-merge-time*))
                        (setf (om-plus-state-table cur) nil)
                        (push cur (om-plus-edit-history-undo h))
                        (when (> (length (om-plus-edit-history-undo h)) *om-plus-undo-levels*)
                          (setf (om-plus-edit-history-undo h)
                                (subseq (om-plus-edit-history-undo h) 0 *om-plus-undo-levels*))))
                      (setf (om-plus-edit-history-redo h) nil))
                    (setf (om-plus-edit-history-cur h) new
                          (om-plus-edit-history-event h) nil
                          (om-plus-edit-history-time h) now)))
                (unless reported (setf (om-plus-edit-history-event h) t))))))
      (error (e) (setf *om-plus-last-error* e) nil))))

(defun om-plus--edit-step (editor direction)
  "DIRECTION :undo or :redo."
  (om-plus--edit-checkpoint editor)
  (let* ((ed (om-plus--undo-owner editor))
         (h (om-plus--edit-history ed))
         (cur (om-plus-edit-history-cur h))
         (state (if (eq direction :undo)
                    (pop (om-plus-edit-history-undo h))
                    (pop (om-plus-edit-history-redo h)))))
    (if (null state)
        (progn (om-beep) nil)
        (let ((*om-plus-restoring* t))
          (setf (om-plus-state-table cur) nil)
          (if (eq direction :undo)
              (push cur (om-plus-edit-history-redo h))
              (push cur (om-plus-edit-history-undo h)))
          (handler-case
              (progn
                (om-plus--undo-write state)
                ;; the box was evaluated since then: its value was another object
                (unless (eq (object ed) (om-plus-state-root state))
                  (setf (object ed) (om-plus-state-root state))
                  (when (typep (ref ed) '(or ombox ominstance))
                    (set-value (ref ed) (object ed))))
                (om-plus--undo-refresh ed))
            (error (e) (setf *om-plus-last-error* e) (om-beep)))
          ;; looked at again after the redisplay, which may complete some slots
          (setf (om-plus-edit-history-cur h) (values (om-plus--undo-capture (object ed) nil))
                (om-plus-edit-history-event h) t)
          t))))

(defun om-plus--in-object-p (x root)
  "Is the instance X still somewhere in ROOT?"
  (loop for y = x then (ignore-errors (parent y))
        for p = (and y (ignore-errors (parent y)))
        while y
        when (eq y root) return t
        when (and p (listp (ignore-errors (inside p))) (not (member y (inside p) :test 'eq)))
          return nil))

;;; Which editors

(defgeneric om-plus--undo-owner (editor)
  (:documentation "The editor whose object is recorded when EDITOR is used (EDITOR
itself, or the one it was opened from); NIL = keep OM's undo."))
(defgeneric om-plus--undo-refresh (editor)
  (:documentation "Redisplay EDITOR after its object was restored, and tell its box."))

(defmethod om-plus--undo-owner ((self t)) nil)


;;; om-plus loads its source files without compiling them. These functions run at
;;; every click and key: interpreted, a look at a large poly takes 2 s, not 15 ms.
(dolist (f '(om-plus--undo-class-slots om-plus--undo-instance-p om-plus--undo-same-p
             om-plus--undo-computed-slot-p om-plus--undo-record om-plus--undo-capture
             om-plus--undo-equivalent-p om-plus--undo-write
             om-plus--edit-checkpoint om-plus--edit-step om-plus--in-object-p))
  (unless (compiled-function-p (fdefinition f)) (compile f)))
