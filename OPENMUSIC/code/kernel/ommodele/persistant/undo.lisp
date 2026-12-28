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
;;;   - Only plain patch editors (for maquettes see maquette-undo.lisp). Loops and patches that contain
;;;     input/output boxes (abstractions) keep OM's original undo: removing and
;;;     re-adding an input box would cut the connections in the parent patches.
;;;   - Undo restores the patch, not the results already computed in the boxes:
;;;     a restored box may need to be evaluated again.
;;;   - Edits made inside an object editor (score, BPF...) use that editor's undo.
;;;
;;; Switch:  (om-undo nil) back to OM's undo, (om-undo t) on again.

(in-package :om)

(defparameter *om-undo-enabled* t)
(defparameter *om-undo-levels* 50 "Undo steps kept per patch.")

(defstruct om-history cur undo redo)   ; cur = (signature . snapshot)

(defvar *om-histories* (make-hash-table :test 'eq #+lispworks :weak-kind #+sbcl :weakness #+(or lispworks sbcl) :key))
(defvar *om-restoring* nil)
(defvar *om-last-error* nil "Last error caught by om (never shown in a dialog).")

(defun om-undo (&optional (on t))
  "(om-undo t) multi-level undo in patches; (om-undo nil) OM's original undo."
  (setf *om-undo-enabled* (and on t))
  (format t "~%;; om: multi-level undo ~:[OFF (OM's undo)~;ON~]~%" *om-undo-enabled*)
  *om-undo-enabled*)

;;; Which editors 

(defun om-panel-p (pan)
  "A plain patch editor panel (not a maquette, a loop or another variant)."
  (and *om-undo-enabled*
       (eq (type-of pan) 'patchpanel)
       (typep (object pan) 'ompatch)
       (notany (lambda (b) (typep b '(or omin omout))) (get-elements (object pan)))))

(defun om-panel-of (view)
  "The patch panel containing VIEW (a box, an input, the panel itself), or NIL."
  (loop repeat 8
        for v = view then (ignore-errors (om-view-container v))
        while v
        when (typep v 'patchpanel) return v))

;;; Signature: a cheap description of the patch, to detect changes 

(defun om-xy (p) (and p (list (om-point-x p) (om-point-y p))))

(defun om-box-sig (b boxes)
  (list (type-of b)
        (ignore-errors (name b))
        ;; a red patch rebuilt by undo has a new reference, but it is the same box
        (if (typep b 'OMBoxAbsPatch) :red-patch (ignore-errors (reference b)))
        (om-xy (ignore-errors (frame-position b)))
        (om-xy (ignore-errors (frame-size b)))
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

(defun om-signature (boxes)
  (mapcar (lambda (b) (om-box-sig b boxes)) boxes))

;;; Loops and red patches: their boxes belong to the box, and are copied with it.
;;; What changes inside is not an undo step here, but the snapshot must have it.

(defun om-inner-patch (b)
  "The patch inside the box B (omloop, red patch...), or NIL."
  (cond ((typep b 'box-with-patch) (ignore-errors (patch b)))
        ((typep b 'OMBoxAbsPatch) (ignore-errors (reference b)))))

(defun om-all-boxes (boxes)
  "BOXES, and the boxes inside them, at all levels."
  (loop for b in boxes
        for in = (om-inner-patch b)
        collect b
        when in nconc (om-all-boxes (ignore-errors (boxes in)))))

(defun om-inner-signature (boxes)
  "Describes what is inside the loops and red patches of BOXES, at all levels."
  (loop for b in boxes
        for in = (om-inner-patch b)
        when in
          collect (let ((inside (ignore-errors (boxes in))))
                    (list b
                          (ignore-errors (lisp-exp in))
                          (mapcar (lambda (x)
                                    (list (om-box-sig x inside)
                                          (ignore-errors (frame-name x))
                                          (ignore-errors (indice x))
                                          (ignore-errors (defval x))
                                          (ignore-errors (docu x))
                                          (ignore-errors (numouts x))
                                          ;; points and colors of the connections
                                          (mapcar (lambda (i)
                                                    (mapcar (lambda (e)
                                                              (if (listp e)
                                                                  (mapcar (lambda (p) (if (om-point-p p) (om-xy p) p)) e)
                                                                  e))
                                                            (cddr (ignore-errors (connected? i)))))
                                                  (ignore-errors (inputs x)))))
                                  inside)
                          (om-inner-signature inside)))))

;;; Snapshot and restore (OM's copy/paste machinery) 

(defun om-copy (box) (eval (omng-copy box)))

(defun om-snapshot (pan)
  (let* ((boxes (get-elements (object pan)))
         (*box-value-copies* (om-value-copies pan (om-all-boxes boxes))))
    (setf (undo-inner pan) (om-inner-signature boxes))
    (list (mapcar #'om-copy boxes)
          (save-connections pan pan boxes))))

(defun om-restore (pan snap)
  "Replace the contents of the patch shown in PAN by a fresh copy of SNAP."
  (let ((*om-restoring* t)
        (boxes (mapcar #'om-copy (first snap))))
    ;; one update for the whole rebuild, as editor-paste does
    (om-with-delayed-update pan
      (let ((frames (get-subframes pan)))
        (when frames
          (mapc #'omg-select frames)
          (delete-general pan)))
      (dolist (b (reverse boxes))          ; omg-add-element pushes in front
        (omg-add-element pan (make-frame-from-callobj b))))
    (remake-draggeds-connections pan pan boxes (second snap))
    (mapc #'omg-unselect (get-subframes pan))
    (ignore-errors (om-invalidate-view pan))
    (length boxes)))

;;; Incremental restore
;;; Rebuilding every box frame is slow (make-frame-from-callobj: ~2 s for 283
;;; boxes on LispWorks) and the patch is seen emptied and refilled. Here only
;;; what differs is changed: boxes that are the same apart from their position
;;; and their connections are kept (and moved back if needed), the others are
;;; deleted or rebuilt, and only the connections that differ are remade.

(defun om-box-key (s)
  "Signature S of a box without its position and its connections."
  (list* (first s) (second s) (third s) (fifth s)
         (mapcar (lambda (in) (if (and (consp in) (eq (car in) :connected)) :connected in))
                 (sixth s))
         (nthcdr 6 s)))

(defun om-input-table (conns)
  "(target-index . input) -> connection, from a mk-connection-list."
  (let ((tab (make-hash-table :test 'equal)))
    (dolist (c conns tab) (setf (gethash (cons (third c) (fourth c)) tab) c))))

(defun om-restore-incremental (pan target-sig snap)
  "Make the patch of PAN like SNAP (its signature TARGET-SIG), changing only what differs."
  (let* ((*om-restoring* t)
         (patch (object pan))
         (live (get-elements patch))
         (live-sig (om-signature live))
         (n (length target-sig))
         (result (make-array n :initial-element nil))
         (free (make-hash-table :test 'equalp))      ; key -> unmatched live boxes
         (moved nil) (new nil))
    ;; 1. match: same key and same position first, then same key
    (loop for b in live for s in live-sig
          do (push (cons b (fourth s)) (gethash (om-box-key s) free)))
    (maphash (lambda (k v) (setf (gethash k free) (nreverse v))) free)
    (dolist (exact '(t nil))
      (loop for s in target-sig for i from 0
            unless (aref result i)
              do (let* ((k (om-box-key s))
                        (cands (gethash k free))
                        (c (if exact
                               (find (fourth s) cands :key #'cdr :test #'equalp)
                               (first cands))))
                   (when c
                     (setf (aref result i) (car c)
                           (gethash k free) (remove c cands :test #'eq))))))
    (let ((removed (loop for v being the hash-values of free nconc (mapcar #'car v))))
      (om-with-delayed-update pan
        ;; 2. delete the live boxes that are not in the target
        (when removed
          (mapc #'omg-unselect (get-actives pan))
          (dolist (c (get-connections pan)) (setf (selected? c) nil))
          (dolist (b removed)
            (let ((fr (car (frames b)))) (when fr (omg-select fr))))
          (delete-general pan))
        ;; 3. rebuild the missing boxes, without connections
        (loop for i below n
              unless (aref result i)
                do (let ((b (om-copy (nth i (first snap)))))
                     (dolist (in (inputs b)) (setf (connected? in) nil))
                     (omg-add-element pan (make-frame-from-callobj b))
                     (setf (aref result i) b)
                     (push b new))))
      ;; 4. move back the kept boxes
      (loop for s in target-sig for i from 0
            for b = (aref result i)
            for xy = (fourth s)
            for fr = (and (not (member b new :test #'eq)) (car (frames b)))
            when (and xy fr (not (equalp xy (om-xy (frame-position b)))))
              do (omGMoveObject fr (om-make-point (first xy) (second xy)))
                 (push fr moved))
      ;; 5. boxes in the order of the target state (signatures and snapshots agree)
      (let ((boxes (coerce result 'list)))
        (setf (boxes patch) boxes)
        ;; 6. remake the connections that differ
        (let ((want (om-input-table (second snap)))
              (have (om-input-table (mk-connection-list boxes)))
              (touched nil))
          (loop for b in boxes for k from 0
                do (loop for j from 0 below (length (inputs b))
                         for w = (gethash (cons k j) want)
                         for h = (gethash (cons k j) have)
                         unless (equalp w h)
                           do (when h
                                (remove-connection (car (frames b)) j)
                                (setf (connected? (nth j (inputs b))) nil))
                              (when w
                                (let ((c (load-connection (copy-tree w)))) ; modifies its list
                                  (omNG-connect (nth (first c) boxes) (second c)
                                                b (fourth c) (fifth c) (sixth c))))
                              (pushnew b touched)))
          (dolist (b touched)
            (update-graphic-connections (car (frames b)) boxes)))
        (when moved (make-move-after pan moved))
        (mapc #'omg-unselect (get-subframes pan))
        (ignore-errors (om-invalidate-view pan))
        n))))

;;; History 

(defun om-history (patch)
  (or (gethash patch *om-histories*)
      (setf (gethash patch *om-histories*) (make-om-history))))

(defun om-checkpoint (pan)
  "If the patch changed since the last look, push the previous state on the undo stack."
  (when (typep pan 'maquettepanel)
    (return-from om-checkpoint (maq-checkpoint pan)))         ; maquette-undo.lisp
  (unless *om-restoring*
    (handler-case
        (when (om-panel-p pan)
          (let* ((h (om-history (object pan)))
                 (sig (om-signature (get-elements (object pan))))
                 (cur (om-history-cur h)))
            (cond ((null cur)
                   (setf (om-history-cur h) (cons sig (om-snapshot pan))))
                  ((not (equalp sig (car cur)))
                   (push cur (om-history-undo h))
                   (when (> (length (om-history-undo h)) *om-undo-levels*)
                     (setf (om-history-undo h)
                           (subseq (om-history-undo h) 0 *om-undo-levels*)))
                   (setf (om-history-redo h) nil
                         (om-history-cur h) (cons sig (om-snapshot pan))))
                  ;; only a score, a curve, a loop or a red patch was edited inside: not an
                  ;; undo step of this patch, but if its box is deleted now, undo must bring
                  ;; it back as it is
                  ((om-contents-changed-p pan (get-elements (object pan)))
                   (setf (om-history-cur h) (cons sig (om-snapshot pan)))))))
      (error (e) (setf *om-last-error* e) nil))))

(defun om-step (pan direction)
  "DIRECTION :undo or :redo. Restore the state on top of that stack."
  (om-checkpoint pan)
  (let* ((h (om-history (object pan)))
         (stack (if (eq direction :undo) (om-history-undo h) (om-history-redo h))))
    (if (null stack)
        (progn (om-beep) nil)
        (handler-case
            (let ((state (first stack))
                  (cur (om-history-cur h)))
              ;; only what differs; if that fails, rebuild the whole patch
              (handler-case (om-restore-incremental pan (car state) (cdr state))
                (error (e) (setf *om-last-error* e) (om-restore pan (cdr state))))
              (if (eq direction :undo)
                  (setf (om-history-undo h) (rest stack)
                        (om-history-redo h) (cons cur (om-history-redo h)))
                  (setf (om-history-redo h) (rest stack)
                        (om-history-undo h) (cons cur (om-history-undo h))))
              ;; a new snapshot, not the one of STATE: the boxes that were kept may
              ;; contain scores edited since then
              (setf (om-history-cur h)
                    (cons (om-signature (get-elements (object pan))) (om-snapshot pan)))
              (ignore-errors (report-modifications (object pan)))
              t)
          (error (e) (setf *om-last-error* e) (om-beep) nil)))))

(defun om-undo-step (pan) (om-step pan :undo))
(defun om-redo-step (pan) (om-step pan :redo))

;;; Hooks 
;;; :around methods on classes where OM defines none (checked on OM 8.0).

(defmethod om-view-click-handler :around ((self om-graphic-object) where)
  (declare (ignore where))
  (let ((pan (om-panel-of self)))
    ;; a click outside a comment being edited ends the editing (comments.lisp)
    (when (fboundp 'om-finish-comment-editing) (funcall 'om-finish-comment-editing))
    (when pan (om-checkpoint pan)))
  (call-next-method))

;;; Keys. (The arrange.lisp of om-plus replaces this method by its own, which looks
;;; at the patch too, for the history of om-plus, and handles the arrange keys.)
(defmethod handle-key-event :around ((self patchpanel) char)
  (declare (ignore char))
  (om-checkpoint self)
  (call-next-method))

(defmethod editor-paste :around ((self relationeditor))
  (ignore-errors (om-checkpoint (panel self)))
  (call-next-method))

(defmethod editor-cut :around ((self relationeditor))
  (ignore-errors (om-checkpoint (panel self)))
  (call-next-method))

;;; Cmd+Z (Edit > Undo)
(defmethod do-undo :around ((self patcheditor))
  (let ((pan (ignore-errors (panel self))))
    (if (and pan (om-panel-p pan))
        (om-undo-step pan)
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
                                             (if (and pan (om-panel-p pan))
                                                 (om-redo-step pan)
                                                 (om-beep))))
                                         "Z")))
              (setf (capi:menu-items edit)
                    (append (list (first items) redo)
                            (rest items)
                            (when (fboundp 'om-arrange-menu)
                              (list (funcall 'om-arrange-menu self))))))))))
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
;;; Adding another editor: write its methods om-undo-owner and
;;;   om-undo-refresh (see "Which editors"), call om-undo-hooks on its
;;;   editor and panel classes, and add its data to *om-undo-classes*.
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
;;; Switch: the one of undo.lisp, (om-undo nil) / (om-undo t).


(defparameter *om-undo-merge-time* 0.5
  "Changes reported at less than this interval (seconds) without any click or key
in the panel, e.g. while dragging a number box, make one undo step.")

;;; What is recorded

(defparameter *om-undo-classes*
  '(simple-container internalbpf bpf-lib      ; scores and curves
    extra-o grace-notes                       ; dynamics, texts, slurs..., graces
    abstract-analysis segment kant-data       ; analysis
    tonalite tonal-prop)
  "Instances of these classes are recorded, slot by slot. Anything else found in a
slot (number, string, color, picture, box...) is a plain value.")

(defparameter *om-undo-ignored-slots*
  '(associated-box graphic-frame selected-p selected selected-bpf mus-patch approx)
  "Links to the interface and display settings: not part of the object. (The
display itself changes the approx of the groups.)")

(defparameter *om-undo-link-slots*
  '(parent object thechord analysis-object container-analysis)
  "Recorded, but not followed: they lead back up in the structure.")

(defun om-undo-computed-slot-p (class slot)
  "Recorded, but a change here alone is not an undo step: OM computes these values
from the rest (tonal functions of the notes, total length of a voice or a sequence)."
  (or (eq slot 'tonal-values)
      (and (member slot '(extent qvalue))
           (member (class-name class) '(chord-seq voice multi-seq poly)))))

(defvar *om-undo-class-slots* (make-hash-table :test 'eq)
  "class -> :none, or the vector of the slots to record, links first.")

(defun om-undo-class-slots (class)
  "The slots to record for CLASS (links first) and the number of links; or NIL."
  (let ((info (or (gethash class *om-undo-class-slots*)
                  (setf (gethash class *om-undo-class-slots*)
                        (if (some (lambda (name)
                                    (let ((c (find-class name nil))) (and c (subtypep class c))))
                                  *om-undo-classes*)
                            (let* ((names (set-difference
                                           (mapcar #'slot-definition-name (class-instance-slots class))
                                           *om-undo-ignored-slots*))
                                   (links (intersection names *om-undo-link-slots*)))
                              (cons (length links)
                                    (coerce (append links (set-difference names links)) 'simple-vector)))
                            :none)))))
    (if (eq info :none) nil (values (cdr info) (car info)))))

(defun om-undo-instance-p (x)
  (and (typep x 'standard-object) (om-undo-class-slots (class-of x)) t))

(defun om-undo-same-p (a b)
  "Is the slot value A the same as B? Instances are compared by identity."
  (loop
    (cond ((eq a b) (return t))
          ((consp a)
           (unless (and (consp b) (om-undo-same-p (car a) (car b))) (return nil))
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

(defstruct om-state
  root         ; the object of the editor
  records      ; list of records
  (count 0)
  table)       ; instance -> record; only kept in the current state

(defun om-undo-record (x slots old)
  "The record of X: OLD itself if nothing changed since."
  (let ((n (length slots)) (class (class-of x)))
    (flet ((live (i) (let ((s (svref slots i)))
                       (if (slot-boundp x s) (slot-value x s) '%unbound))))
      (if (and old
               (eq (svref old 1) class)
               (loop for i below n
                     always (om-undo-same-p (live i) (svref old (+ i 2)))))
          old
          (let ((new (make-array (+ n 2))))
            (setf (svref new 0) x (svref new 1) class)
            (dotimes (i n new)
              ;; lists are copied: OM may modify them in place
              (setf (svref new (+ i 2)) (copy-tree (live i)))))))))

(defun om-undo-capture (root prev)
  "The present state of ROOT, and T if it is not the same as the state PREV."
  (let ((table (make-hash-table :test 'eq
                                :size (if prev (+ 16 (om-state-count prev)) 256)))
        (old-table (and prev (om-state-table prev)))
        (records nil) (count 0) (changed nil))
    (labels ((follow (v)
               (loop while (consp v) do (follow (pop v)))
               (when (and v (typep v 'standard-object)) (visit v)))
             (visit (x)
               (unless (gethash x table)
                 (multiple-value-bind (slots links) (om-undo-class-slots (class-of x))
                   (when slots
                     (let* ((old (and old-table (gethash x old-table)))
                            (rec (om-undo-record x slots old)))
                       (unless (eq rec old) (setf changed t))
                       (setf (gethash x table) rec)
                       (push rec records)
                       (incf count)
                       (loop for i from links below (length slots)
                             do (follow (svref rec (+ i 2))))))))))
      (visit root))
    (values (make-om-state :root root :records records :count count :table table)
            (or changed (null prev)
                (not (eq root (om-state-root prev)))
                (/= count (om-state-count prev))))))

(defun om-undo-equivalent-p (s1 s2)
  "Do S1 and S2 describe the same music with other instances? OM often rebuilds all
the measures of a voice, even when the command finally changed nothing."
  (let ((t1 (om-state-table s1)) (t2 (om-state-table s2))
        (pairs (make-hash-table :test 'eq)))
    (labels ((equiv (a b)
               (loop
                 (cond ((consp a)
                        (unless (and (consp b) (equiv (car a) (car b))) (return nil))
                        (setf a (cdr a) b (cdr b)))
                       (t (let ((ra (gethash a t1)) (rb (gethash b t2)))
                            (return (if (and ra rb) (equiv-records a b ra rb) (om-undo-same-p a b))))))))
             (equiv-records (a b ra rb)
               (let ((known (gethash a pairs)))
                 (cond (known (eq known b))
                       ((not (eq (svref ra 1) (svref rb 1))) nil)
                       (t (setf (gethash a pairs) b)
                          (multiple-value-bind (slots links) (om-undo-class-slots (svref ra 1))
                            (loop for i from links below (length slots)
                                  always (or (om-undo-computed-slot-p (svref ra 1) (svref slots i))
                                             (equiv (svref ra (+ i 2)) (svref rb (+ i 2)))))))))))
      (equiv (om-state-root s1) (om-state-root s2)))))

(defun om-undo-write (state)
  "Put the recorded values back in the instances of STATE."
  (dolist (rec (om-state-records state))
    (let* ((x (svref rec 0)) (class (svref rec 1))
           (slots (om-undo-class-slots class)))
      (unless (eq (class-of x) class) (change-class x class))
      (dotimes (i (length slots))
        (let ((s (svref slots i)) (v (svref rec (+ i 2))))
          (cond ((eq v '%unbound) (slot-makunbound x s))
                ((and (slot-boundp x s) (om-undo-same-p (slot-value x s) v)) nil)
                (t (setf (slot-value x s) (copy-tree v)))))))))

;;; History (one per editor)

(defstruct om-edit-history
  cur undo redo
  (event t)      ; a click or a key happened since the last recorded change
  (time 0))      ; of the last recorded change

(defvar *om-edit-histories* (make-hash-table :test 'eq #+lispworks :weak-kind #+sbcl :weakness #+(or lispworks sbcl) :key))

(defun om-edit-history (ed)
  (or (gethash ed *om-edit-histories*)
      (setf (gethash ed *om-edit-histories*) (make-om-edit-history))))

(defun om-edit-checkpoint (editor &optional reported)
  "If the object of EDITOR changed since the last look, push the previous state on
the undo stack. REPORTED: called after a modification, not before a click or a key."
  (unless (or *om-restoring* (not *om-undo-enabled*))
    (handler-case
        (let ((ed (om-undo-owner editor)))
          (when (and ed (om-undo-instance-p (object ed)))
            (let* ((h (om-edit-history ed))
                   (cur (om-edit-history-cur h)))
              ;; another type of object came in the editor: the old states are useless
              (when (and cur (not (eq (class-of (om-state-root cur)) (class-of (object ed)))))
                (setf cur nil (om-edit-history-undo h) nil (om-edit-history-redo h) nil))
              (multiple-value-bind (new changed) (om-undo-capture (object ed) cur)
                (when (and changed cur (om-undo-equivalent-p cur new))
                  (setf (om-edit-history-cur h) new changed nil))
                (when changed
                  (let ((now (/ (get-internal-real-time) internal-time-units-per-second)))
                    (when cur
                      (unless (and reported
                                   (not (om-edit-history-event h))
                                   (om-edit-history-undo h)
                                   (< (- now (om-edit-history-time h)) *om-undo-merge-time*))
                        (setf (om-state-table cur) nil)
                        (push cur (om-edit-history-undo h))
                        (when (> (length (om-edit-history-undo h)) *om-undo-levels*)
                          (setf (om-edit-history-undo h)
                                (subseq (om-edit-history-undo h) 0 *om-undo-levels*))))
                      (setf (om-edit-history-redo h) nil))
                    (setf (om-edit-history-cur h) new
                          (om-edit-history-event h) nil
                          (om-edit-history-time h) now)))
                (unless reported (setf (om-edit-history-event h) t))))))
      (error (e) (setf *om-last-error* e) nil))))

(defun om-edit-step (editor direction)
  "DIRECTION :undo or :redo."
  (om-edit-checkpoint editor)
  (let* ((ed (om-undo-owner editor))
         (h (om-edit-history ed))
         (cur (om-edit-history-cur h))
         (state (if (eq direction :undo)
                    (pop (om-edit-history-undo h))
                    (pop (om-edit-history-redo h)))))
    (if (null state)
        (progn (om-beep) nil)
        (let ((*om-restoring* t))
          (setf (om-state-table cur) nil)
          (if (eq direction :undo)
              (push cur (om-edit-history-redo h))
              (push cur (om-edit-history-undo h)))
          (handler-case
              (progn
                (om-undo-write state)
                ;; the box was evaluated since then: its value was another object
                (unless (eq (object ed) (om-state-root state))
                  (setf (object ed) (om-state-root state))
                  (when (typep (ref ed) '(or ombox ominstance))
                    (set-value (ref ed) (object ed))))
                (om-undo-refresh ed))
            (error (e) (setf *om-last-error* e) (om-beep)))
          ;; looked at again after the redisplay, which may complete some slots
          (setf (om-edit-history-cur h) (values (om-undo-capture (object ed) nil))
                (om-edit-history-event h) t)
          t))))

(defun om-in-object-p (x root)
  "Is the instance X still somewhere in ROOT?"
  (loop for y = x then (ignore-errors (parent y))
        for p = (and y (ignore-errors (parent y)))
        while y
        when (eq y root) return t
        when (and p (listp (ignore-errors (inside p))) (not (member y (inside p) :test 'eq)))
          return nil))

;;; Which editors

(defgeneric om-undo-owner (editor)
  (:documentation "The editor whose object is recorded when EDITOR is used (EDITOR
itself, or the one it was opened from); NIL = keep OM's undo."))
(defgeneric om-undo-refresh (editor)
  (:documentation "Redisplay EDITOR after its object was restored, and tell its box."))

(defmethod om-undo-owner ((self t)) nil)


;;; Snapshots of patches (om-snapshot): the scores and curves in the boxes
;;; Copying a large poly takes 0.3 s, and the snapshot is taken in a click: the
;;; drag of a box started late. The copy made for the previous snapshot is used
;;; again as long as the object is the same. Snapshots can share it: a restored
;;; box always gets its own copy.

(defvar *om-value-class-slots* (make-hash-table :test 'eq)
  "As *om-undo-class-slots*, with the slots that om-value-state compares.")

(defun om-value-state (value prev)
  "om-undo-capture, but approx and mus-patch count too: a copy must have them."
  (let ((*om-undo-ignored-slots* '(associated-box graphic-frame selected-p selected selected-bpf))
        (*om-undo-class-slots* *om-value-class-slots*))
    (om-undo-capture value prev)))

(defun om-comparable-p (x)
  "NIL if X contains something that could be modified without om-value-state seeing it."
  (loop while (consp x)
        do (unless (om-comparable-p (pop x)) (return-from om-comparable-p nil)))
  (typecase x
    ((or symbol number string character) t)
    (ompatch t)                       ; mus-patch: a copy has the same one, not a copy of it
    (standard-object (or (om-color-p x) (om-undo-instance-p x)))
    (t (or (om-point-p x) (om-color-p x)))))

(defun om-values-changed-p (pan boxes)
  "Was a score or a curve of BOXES edited or replaced since the last snapshot?"
  (loop for b in boxes
        for v = (ignore-errors (value b))
        thereis (and (om-undo-instance-p v)
                     (let ((old (assoc v (undo-values pan) :test 'eq)))
                       (or (null old)
                           (nth-value 1 (om-value-state v (second old))))))))

(defun om-contents-changed-p (pan boxes)
  "Did something change inside BOXES since the last snapshot?"
  (or (not (equalp (undo-inner pan) (om-inner-signature boxes)))
      (om-values-changed-p pan (om-all-boxes boxes))))

(defun om-value-copies (pan boxes)
  "List of (value . copy) for the scores and curves of BOXES. New copies only of
those that changed since the previous call."
  (let ((known (undo-values pan)) (new nil))  ; lists of (value state [copy]), no copy if not comparable
    (dolist (b boxes)
      (let ((v (ignore-errors (value b))))
        (when (and (om-undo-instance-p v) (not (assoc v new :test 'eq)))
          (let ((old (assoc v known :test 'eq)))
            (multiple-value-bind (state changed) (om-value-state v (second old))
              (push (cond ((not changed) old)
                          ((loop for rec in (om-state-records state)
                                 always (loop for i from 2 below (length rec)
                                              always (om-comparable-p (svref rec i))))
                           (list v state (eval (omng-copy v))))
                          (t (list v state)))
                    new))))))
    (setf (undo-values pan) new)
    (loop for e in new when (cddr e) collect (cons (first e) (third e)))))

;;; om loads its source files without compiling them. These functions run at
;;; every click and key: interpreted, a look at a large poly takes 2 s, not 15 ms.
(dolist (f '(om-undo-class-slots om-undo-instance-p om-undo-same-p
             om-undo-computed-slot-p om-undo-record om-undo-capture
             om-undo-equivalent-p om-undo-write
             om-edit-checkpoint om-edit-step om-in-object-p
             om-value-state om-comparable-p om-values-changed-p om-value-copies
             om-inner-signature om-all-boxes om-contents-changed-p))
  (unless (compiled-function-p (fdefinition f)) (compile f)))
