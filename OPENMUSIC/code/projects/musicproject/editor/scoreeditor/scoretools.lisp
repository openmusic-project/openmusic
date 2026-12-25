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
;=========================================================================
;;; Music package 
;;; authors G. Assayag, C. Agon, J. Bresson, K. Haddad
;=========================================================================

(in-package :om)

;====================GLOBALS========================


;====================KEYS========================
(defclass OMkey ()
   ((key :initform (key-g ) :initarg :key :accessor key)
    (octave :initform nil :initarg :octave :accessor octave)
    (keyline :initform 2 :initarg :keyline :accessor keyline)))

(defmethod draw-key ((self Omkey) x y ls)
  (om-draw-char x (round y) (key self))
   (when (octave self)
     (om-draw-string x (round (+ y (* ls (second (octave self)))))
                  (chif2sstr (car (octave self))))))

(defvar *g-key* (make-instance 'OMkey))
(defvar *f-key* (make-instance 'OMkey :key #\? :keyline 4))
(defvar *f-key-down* (make-instance 'OMkey :key (code-char 64) :keyline 4))
(defvar *g2-key* (make-instance 'OMkey :octave '(15 -4.5)))
(defvar *f2-key* (make-instance 'OMkey :octave '(15 4) :key #\? :keyline 4))
(defvar *g-key-8-down* (make-instance 'OMkey :key #\%))
(defvar *g-key-8-up* (make-instance 'OMkey :key #\'))
(defvar *c1-key* (make-instance 'OMkey :key #\B :keyline 1))
(defvar *c3-key* (make-instance 'OMkey :key #\B :keyline 3))
(defvar *c4-key* (make-instance 'OMkey :key #\B :keyline 4))

;(setf *f-key* (make-instance 'OMkey :key #\? :keyline 1))

;====================STAFF========================
(defclass OMStaff ()
   ((key-obj :initform nil :initarg :key-obj :accessor key-obj)
    (posy :initform nil :initarg :posy :accessor posy)
    (range :initform nil :initarg :range :accessor range)
    (staff-h :initform 1 :initarg :staff-h :accessor staff-h)
    (numlines :initform 5 :initarg :numlines :accessor numlines)))

;draw a staff and return de miny et maxy position in pixels.


(defmethod draw-staff ((self OMStaff) x top xsize fontsize deltay &optional stempo name)
  (let* ((linespace (/ fontsize 4))
         (mytop (line2pixel (posy self) top linespace)))
    (draw-tempo 4 stempo (+ x 15)  (- (+  deltay mytop) (round fontsize 2))  fontsize name)
    (loop for i from 0 to (- (numlines self) 1) do
          (om-draw-line x (+  deltay (* i (round linespace)) mytop)
                        (+ x xsize) (+  deltay (* i (round linespace)) mytop)))
    (when (key-obj self)
      (om-with-font (get-font-to-draw 2)
                    (draw-key (key-obj self) (+ x linespace) 
                              (+ deltay (* (- (numlines self) (keyline (key-obj self))) linespace) mytop) linespace)))
    (list (+  deltay  mytop)
          (round (+  deltay (* 4 linespace) mytop)))))

(defmethod draw-one-staff ((self OMStaff) x y xsize fontsize select &optional (limits nil))
  (let* ((linespace (/ fontsize (- (numlines self) 1))))
    (loop for i from 0 to (- (numlines self) 1) do
          ;(print (list x (round  (+  y (* i linespace))) (+ x xsize) (round (+  y (* i linespace)))))
          ;(om-fill-rect 0 0 40 40)
          (om-draw-line x (round  (+  y (* i linespace)))
                        (+ x xsize) (round (+  y (* i linespace)))))
    (when (key-obj self)
      (om-with-font (get-font-to-draw 2)            
                    (draw-key (key-obj self) (+ x linespace) 
                              (round (+ y (* (- (numlines self) (keyline (key-obj self))) linespace))) linespace)))
    (when limits
      (om-with-fg-color nil (if select *select-color* (om-make-color 0.92 0.92 0.92))
        (om-fill-rect (+ x linespace) (round y)  xsize (* fontsize (staff-h self)))))
    ))


(defmethod get-staff-starts ((self OMStaff) top fontsize deltay)
  (let* ((linespace (/ fontsize 4))
         (mytop (line2pixel (posy self) top linespace)))
    (+  deltay  mytop)))


;====================SYSTEM========================

(defclass OMSystem ()
   ((staff-list :initform nil :initarg :staff-list :accessor staff-list)
    (deltax :initform 2 :initarg :deltax :accessor deltax)
    (sysname :initform nil :initarg :sysname :accessor sysname)
    (top-in-midi :initform 120  :initarg :top :accessor top-in-midi)
    (armure :initform nil :initarg :armure :accessor armure)
    (color :initform nil :initarg :color :accessor color)
    ))


(defmethod system? ((self OMSystem)) t)
(defmethod system? ((self t)) nil)

(defmethod get-system-starts ((self OMSystem) fontsize deltay)
   (get-staff-starts (car (staff-list self)) (top-in-midi self) fontsize deltay))

(defmethod get-deltax ((self OMSystem))
   (+ (deltax self) (if (armure self) 2 0)))

(defmethod reference ((self OMSystem)) self)

; pb persistence : a mettre dans les edition-params ?
(defmethod set-mus-color ((self omsystem) color)
  ;(setf (color self) color)
  (om-beep))

;draw a system and return de miny et maxy position in pixels.
(defmethod draw-system ((self OMSystem) x  xsize fontsize deltay selected &optional showtempo name)
  (om-with-fg-color nil (if selected *select-color* (or (color self) *system-color*))
     (let (y0 y1)
       (loop for staff in (staff-list self) do
             (let ((y (draw-staff staff x (top-in-midi self) xsize fontsize deltay (unless y0 showtempo) (unless y0 name))))
               (when *om-tonalite* 
                 (draw-armure staff (armure self) x (top-in-midi self) xsize fontsize deltay))
               (unless y0 (setf y0 (first y)))
               (setf y1 (second y))))
       (list y0 y1))))

(defmethod draw-one-system ((self OMSystem) x y width fontsize showtempo name select)
  (om-with-fg-color nil (if select *select-color* (or (color self) *system-color*))
    (when  showtempo
      (if (listp showtempo)
          (draw-tempo (car showtempo) (second showtempo) (+ x 15)  (- y (round fontsize 2)) fontsize name)
        (draw-tempo 1/4 showtempo (+ x 15)  (- y (round fontsize 2)) fontsize name)))
    (let ((startpos (posy (car (staff-list self)))))
      (loop for staff in (staff-list self) do
            (draw-one-staff staff (+ 6 x)  (+ y  (round (* fontsize (- (posy staff) startpos)) 4))
                            width fontsize  select (= (numlines staff) 0))
            (when *om-tonalite* 
              (draw-armure staff (armure self) x (top-in-midi self) width fontsize (- y (round (* fontsize startpos) 4)))))
      (unless (= (numlines (car (staff-list self))) 0)
        (om-draw-line (+ 6 x) (round y) (+ 6 x) (round (+ y (get-system-size self fontsize))))
        ;(om-draw-line (- width 1) (round y) (- width 1) (round (+ y (get-system-size self fontsize))))
        ))))

;A LINE
(defun draw-score-line (line score x y width size showtempo name select)
  (when line
    (let ((line (list! line)))
      (let ((posy y))
        (loop for system in line
              for i = 0 then (+ i 1)
              do
              (when (staff-list system)
                (draw-one-system system x posy width size (nth i showtempo) name (member i select)))
              (setf posy (round (+ posy (get-delta-system system size score i))))
              )
        (let ((space (or (nth (- (length line) 1) (score-system-space score)) 0)))
          (setf posy (round (- posy (* size space))))
          (when (> (length line) 1)
            (om-with-fg-color nil *om-black-color*
              (om-with-line-size 3
                (om-draw-line x y (+ x 4) (- y 4))
              (om-draw-line x y x posy)
              (om-draw-line x posy (+ x 4) (+ posy 4))
              )))
          )
        ))))

;A PAGE only de staffs
(defun draw-score-page (line howmany score x y width size showtempo name)
  (let ((posy y))
    (loop for i from 0 to (- howmany 1) do
          (draw-score-line  line score x posy width size (and (= i 0) showtempo) name nil)
          (setf posy (+ posy (get-delta-line line size score))))))


;;; MOVE SYSTEMS ON PAGE

(defmethod score-move-a  ((self omsystem) panel trans)
  (if (om-option-key-p) (switch-score-staff self trans panel)
    (let* ((dir (if (minusp trans) 1 -1))
           (spacelist (score-system-space panel))
           (spacehead (score-top-margin panel))
           (pos (position self (list! (staff-sys panel)) :test 'equal)))
      (if (zerop pos) (setf spacehead  (max 2 (+ spacehead dir)))
        (setf (nth (- pos 1) spacelist) (max 1 (+ (nth (- pos 1) spacelist) dir))))
      (score-system-space panel spacelist)
      (score-top-margin panel spacehead)
      (om-invalidate-view panel t))))

(defmethod switch-score-staff  ((self omsystem) trans (panel t)) nil)


(defmethod switch-score-staff  ((self omsystem) trans (panel multiseqpanel))
  (let* ((dir (if (minusp trans) 1 -1))
         (obj (object (editor panel)))
         (pos (or (position self (list! (staff-sys panel)) :test 'equal) 0))
         (newpos (+ pos dir)))
    (if (and (minusp dir) (>= newpos 0))
        (setf (staff-sys panel)
              (append (subseq (staff-sys panel) 0 newpos) 
                      (list (nth pos (staff-sys panel)) (nth newpos (staff-sys panel)))
                      (subseq (staff-sys panel) (1+ pos)))
              (inside obj) (append (clone (subseq (inside obj) 0 newpos))
                                   (list (clone (nth pos (inside obj))) (clone (nth newpos (inside obj))))
                                   (clone (subseq (inside obj) (1+ pos)))))
      (if (<= newpos (1- (length (list! (staff-sys panel)))))
          (setf (staff-sys panel)
              (append (subseq (staff-sys panel) 0 pos) 
                      (list (nth newpos (staff-sys panel)) (nth pos (staff-sys panel)))
                      (subseq (staff-sys panel) (1+ newpos)))
              (inside obj) (append (clone (subseq (inside obj) 0 pos))
                                   (list (clone (nth newpos (inside obj))) (clone (nth pos (inside obj))))
                                   (clone (subseq (inside obj) (1+ newpos)))))
        ))))   
              




        
    
        

;---------------------------
;computing sizes (in pixels)
;---------------------------

;calcule la taille d'une system -an instance of the class OMSystem
(defun get-system-size (system size)
  (cond ((or (null system) 
             (null (remove nil (staff-list system)))) 0)
        ((= 1 (length  (staff-list system))) 
         (round (* size (staff-h (car (staff-list system))))))
        (t (+ size (round (* size (- (posy (car (last (staff-list system)))) 
                                 (posy (car (staff-list system)))))
                   4)))))

;size of the system plus system-space
(defun get-delta-system (system size score i)
  ;;; added (or ... 0) because (nth i (score-system-space score)) is sometimes NIL ! (not good)
  (round (+ (get-system-size system size) (* size (or (nth i (score-system-space score)) 0)))))

;calcule la taille d'une ligne -line est une liste of OMSystem
(defun get-line-size (line score size)
  (let ((rep 0))
    (loop for system in line
          for i = 0 then (+ i 1) do
          (let ((inter-system (* size (nth i (score-system-space score)))))
            (setf rep (+ rep  (get-system-size system size) inter-system))))
    rep))

;size of the line plus inter-line
(defun get-delta-line (line size score )
  (+ (get-line-size (list! line) score size) (round (* size (score-line-space score)))))
;------------

(defmethod system-size-in-lines ((self OMSystem))
   (let ((lis (staff-list self)))
     (+ (- (posy (car (last lis))) (posy (car lis))) 4)))

(defmethod system-size-in-pix ((self OMSystem) size)
   (round (* (/ size 4) (system-size-in-lines self))))

(defmethod system-offset-in-pix ((self OMSystem) size)
   (round (* (/ size 4) (posy (car (staff-list self))))))

(defmethod top-in-midi ((self cons))
   (top-in-midi (car self)))

(defmethod top-in-midi ((self t)) 120)

(defmethod system-offset-in-pix ((self list) size)
   (system-offset-in-pix (car self) size))

(defmethod system-size-in-pix ((self list) size)
   (let ((rep 0))
     (loop for item in self do
           (setf rep (+ rep (system-size-in-pix item size))))
     rep))

(defmethod omng-copy ((self OMSystem))
   `(get-staff-system ',(sysname self)))

;change de y position for a system
(defmethod move-system-in-y ((self OMSystem) &optional (up nil))
   (setf (top-in-midi self) (+ (top-in-midi self) (if up -12 12)))
   (loop for item in (staff-list self) do
         (setf (posy item) (+ (posy item) (if up -3.5 3.5)))))

(defmethod midicenter ((self OMSystem))
  (let ((max (car (range (first (staff-list self)))))
        (min (second (range (car (last (staff-list self)))))))
    (+ min (round (- max min) 2))))
   
(defmethod get-staff-system ((symbol symbol))
  (make-instance 'OMSystem
                 :sysname symbol
                 :staff-list
                 (cond
                  ((equal symbol 'F) (list (make-instance 'OMstaff :key-obj  *f-key* :posy 17.5 :range '(43 57))))
                  ((equal symbol 'F_8) (list (make-instance 'OMstaff :key-obj  *f-key-down* :posy 21 :range '(31 46))))
                  ((equal symbol 'G) (list (make-instance 'OMstaff :key-obj  *g-key* :posy 11.5 :range'(64 77))))
                  ((equal symbol 'C1) (list (make-instance 'OMstaff :key-obj  *c1-key* :posy 12.5 :range'(61 74))))
                  ((equal symbol 'C3) (list (make-instance 'OMstaff :key-obj  *c3-key* :posy 14.5 :range'(53 67))))
                  ((equal symbol 'C4) (list (make-instance 'OMstaff :key-obj  *c4-key* :posy 15.5 :range'(53 61))))
                  ((equal symbol 'G_8) (list (make-instance 'OMstaff :key-obj *g-key-8-down* :posy 15 :range'(52 65))))
                  ((equal symbol 'G^8) (list (make-instance 'OMstaff :key-obj *g-key-8-up* :posy 8 :range'(76 89))))
		  ((equal symbol 'G2) (list (make-instance 'OMstaff :key-obj  *g2-key*  :posy 4.5 :range'(88 101))))
                  ((equal symbol 'F2) (list (make-instance 'OMstaff  :key-obj  *f2-key* :posy 24.5 :range '(19 33))))
                  ((equal symbol 'GF) (list (make-instance 'OMstaff :key-obj  *g-key* :posy 11.5 :range'(64 77))
                                            (make-instance 'OMstaff  :key-obj  *f-key* :posy 17.5 :range '(43 57))))
                  ((equal symbol 'GG) (list (make-instance 'OMstaff :key-obj  *g-key-8-up* :posy 4.5 :range'(88 101))
                                            (make-instance 'OMstaff :key-obj  *g-key* :posy 11.5 :range'(64 77))))
                  ((equal symbol 'FF) (list (make-instance 'OMstaff :key-obj  *f-key* :posy 17.5 :range '(43 57))
                                            (make-instance 'OMstaff :key-obj  *f-key-down* :posy 24.5 :range '(19 33))))
                  ((equal symbol 'GFF) (list (make-instance 'OMstaff :key-obj  *g-key* :posy 11.5 :range'(64 77))
                                             (make-instance 'OMstaff :key-obj  *f-key* :posy 17.5 :range '(43 57))
                                             (make-instance 'OMstaff :key-obj  *f-key-down* :posy 24.5 :range '(19 33))))
                  ((equal symbol 'GGF) (list (make-instance 'OMstaff :key-obj  *g-key-8-up* :posy 4.5 :range'(88 101))
                                             (make-instance 'OMstaff :key-obj  *g-key* :posy 11.5 :range'(64 77))
                                             (make-instance 'OMstaff :key-obj  *f-key* :posy 17.5 :range '(43 57))))
                  ((equal symbol 'GGFF) (list (make-instance 'OMstaff :key-obj  *g-key-8-up*  :posy 4.5 :range'(88 101))
                                              (make-instance 'OMstaff  :key-obj  *g-key*  :posy 11.5 :range'(64 77))
                                              (make-instance 'OMstaff :key-obj  *f-key*  :posy 17.5 :range '(43 57))
                                              (make-instance 'OMstaff  :key-obj  *f-key-down* :posy 24.5 :range '(19 33))))
                  ((equal symbol 'track) (list (make-instance 'OMstaff :key-obj  nil :posy 11.5 :range'(64 77) :numlines 0 :staff-h 3)))
                  ((equal symbol 'empty) (list (make-instance 'OMstaff  :key-obj  nil  :posy 11.5 :range'(64 77) :numlines 0)
                                               )))))


(defmethod get-staff-system ((self list))
  (loop for staff in self collect (get-staff-system staff)))




;======================CONVERSIONS=============================
(defvar *onesec* 3 "one sec = 3 times de font size")

(defun line2pixel (line top linespace) 
   (round (* line linespace)))

(defun ms2pixel (ms linespace zoom)
   (let ((onesec (* linespace 4 *onesec*)))
     (round (* ms onesec zoom) 1000)))

(defun pixel2ms (pix linespace zoom)
   (let ((onesec (* linespace 4 *onesec*)))
     (round (* (/ pix onesec)  1000) zoom)))


(defun midi2pixel (midi top linespace scale)
  (scale-midi2pixel scale midi top linespace))

(defun lines-from-do (x scale tone)
   (setf tone (round tone))
   (if (and (zerop x) 
            (= 0 (car (lines-list scale))))   ;;; !!!! pour les echelles qui commencent pas par 0 ex : *7#-scale*
       0  
     (let ((pos (nth (mod (round (- tone x)) tone) (lines-list scale))))
       (if pos (- 3.5 (/ pos 2))
         0))))


(defun delta-to-name (ssize y1 startmidic) 
   (setf startmidic (approx-m startmidic 2))
   (let* ((start-octave (floor (/ startmidic 1200 ) ) )
          (start-list-pos (position (round (mod startmidic 1200) 100)  '( 0 1 2 3 4 4 5 6 7 8 9 10 11 11 )))
          (demi-tons-graphiques (round (/ (* y1 16) ssize)))
          (demi-tons-graphiques-dans-octave (mod demi-tons-graphiques 14 )) 
          (delta-octaves (floor (/ demi-tons-graphiques 14 ))) 
          (delta-pos (mod (+ start-list-pos demi-tons-graphiques-dans-octave) 14 ))
          (extra-octave (floor (/ (+ start-list-pos demi-tons-graphiques-dans-octave) 14))))
     (+  (* (nth delta-pos  '( 0 1 2 3 4 4 5 6 7 8 9 10 11 11)) 100 ) 
         (* (+ delta-octaves start-octave extra-octave) 1200 ))))




;===================
; UTILS FROM OMXMULTI LIB
; By YC
;===================

; --------------------------------------------------------------------
;        posy-to-midic (N)
; -YCNEW Computes a midi value using basically an y position within 
;        the OMsystem sys, a staff-size & a upper margin (constants). 
;        Output values are computed according to 'sys' key preferences 
;        (G, FF, GGFF, etc.), as a single system may contain various
;        staves.
;        In somes cases, sys is not the only system in the score and
;        of course, it may not be the first: use yOffset to describe
;        the height (>=0) of the eventual previous systems.
; --------------------------------------------------------------------
(defmethod posy-to-midic (score-topmargin staffsize y (sys omsystem) yOffset)
  (let* ((up (round (* score-topmargin staffsize)) )
         (midic (delta-to-name staffsize (- (* -1 (- y up))
                                            (- (* (posy (car (staff-list sys))) (/ staffsize 4)) yOffset)
                                         )
                               (* 100 (- (top-in-midi sys) 3)))))
    midic)
)


;======================Placing notes in a chord=============================
(defvar *alt-tolerance* 6)

(defmethod note-diatone ((self note) list)
   (+ (* 7 (+ (truncate (/ (midic self) 1200)) (third list))) (first list)))

(defmethod note-alteration ((self note) list) (second list))


(defmethod scale-list ((self note) scale)
   (give-alteration scale (approx-scale scale (midic self))))

(defmethod make-alt-groups ((self chord) scale)
  (let ((notes (inside self))
        (group-length 1)
        alt-now big-alt-temp)
    (while notes 
           (while (and notes (not (note-alteration (car notes) (scale-list (car notes) scale)))) (pop notes))
           (if notes (setq alt-now (note-diatone (car notes) (scale-list (pop notes) scale))))
           (while (and notes (not (note-alteration (car notes) (scale-list (car notes) scale)))) (pop notes))
           (while (and notes 
                       (< (-  (note-diatone (car notes) (scale-list (car notes) scale)) alt-now) *alt-tolerance*))
                  (incf group-length)
                  (pop notes)
                  (while (and notes (not (note-alteration (car notes) (scale-list (car notes) scale)))) (pop notes)))
           (push group-length big-alt-temp)
           (setq group-length 1))
    (nreverse big-alt-temp)))

(defmethod make-alt-zig-zag ((self chord) scale)
  (let ((alt-groups (make-alt-groups self scale))
        (x-shift 1)
        x-values left right alt-group-temp 
        x-now  left? )
    (while (setq alt-group-temp (pop alt-groups))
           (setq left (* x-shift (truncate (/ (1+  alt-group-temp) 2)))) 
           (setq right (- left x-shift))
           (setq x-now 0)
           (setq left? ())
           (push  x-now x-values)
           (repeat (1- alt-group-temp)
             (if left?
               (push (incf x-now right) x-values)
               (push (decf x-now left) x-values))
             (setq left? (not left?))))
    x-values))

(defmethod make-diatone-groups ((self chord) scale)
  (let ((notes (sort (copy-list (inside self)) '< :key 'midic))
        (group-length 1) (dia-tolerance 2)
        dia-now big-dia-temp)
    (while notes
           (setq dia-now (note-diatone (car notes) (scale-list (pop notes) scale)))
           (while (and notes 
                       (< (abs (- dia-now (note-diatone (car notes) (scale-list (car notes) scale)))) dia-tolerance))
                  (incf group-length)
                  (pop notes))
           (push group-length big-dia-temp)
           (setq group-length 1))
    (nreverse big-dia-temp)))

(defmethod make-chord-zig-zag ((self chord) scale)
  (let ((dia-groups (make-diatone-groups self scale))
        (x-shift 1.15)
        x-values left right dia-group-temp
         x-now left?)
    (while (setq dia-group-temp (pop dia-groups))
      (setq left (* x-shift (truncate (/ (1+  dia-group-temp) 2)))) 
      (setq right (- left x-shift))
      (setq x-now 0)
      (setq left? ())
      (push  x-now x-values)
      (repeat (1-  dia-group-temp)
        (if left?
          (push (decf x-now right) x-values)
          (push (incf x-now left) x-values))
        (setq left? (not left?))))
     (nreverse x-values)))



;============================
;============================GRAPHIC-CONTAINERS=====================
;============================

(defclas simple-graph-container ()
   ((reference :initform nil)
    (parent :initform nil)
    (rectangle :initform (list 1000000000 100000000 1000000000 100000000))
    (selected :initform nil)
    (main-point :initform nil)
    (extras :initform nil)
    (boxes-from-patch :initform nil)
    ;; (main-point . rectangle) as built, before spacing: see snapshot-layout
    (layout0 :initform nil)
    ;; (father . ms): onset of the reference in FATHER, see graphic-onset
    (onset-cache :initform nil)))

;;; Onset (ms) of a graphic object's reference relative to FATHER, computed once
;;; per graphic object: get-temporal-objects (spacing) and collect-bpftime-objects
;;; both need it, on every object, at every layout. Graphic objects are rebuilt
;;; whenever rhythm can change (update-panel); the partial rebuild
;;; (update-panel-for-objects) is only used after pitch edits, which keep onsets.
(defun graphic-onset (self father)
  (let ((cache (onset-cache self)))
    (if (and cache (eq (car cache) father))
        (cdr cache)
      (let ((ms (offset->ms (reference self) father)))
        (setf (onset-cache self) (cons father ms))
        ms))))

;;; redefine this to set a specific selection color in specific contexts
(defmethod get-object-selection-color ((self t) (in t)) nil)

(defmethod draw-rectangle ((self simple-graph-container) system size &optional fill )
  ;(om-draw-hilite-rect (- (car (rectangle self)) 4) (- (cadr (rectangle self)) 4)
  ;                        (+ (caddr (rectangle self)) 4) (+ (cadddr (rectangle self)) 4))
  (draw-h-rectangle (list (- (car (rectangle self)) 4) (- (cadr (rectangle self)) 4)
                          (+ (caddr (rectangle self)) 4) (+ (cadddr (rectangle self)) 4)) 
                    :fill fill
                    :color (get-object-selection-color (reference self) (get-root-parent (reference self)))
                    ))

;debe ser mas complicado si esta eb modo linear o no
(defmethod get-rendered-rectangle ((self simple-graph-container) x y zoom)
   (let ((rec (rectangle self)))
     (list (+ x (* zoom (car rec))) (+ y (second rec))
           (+ x (* zoom (third rec))) (+ y (fourth rec)))))

(defmethod x   ((self simple-graph-container)) (first (main-point self)))
(defmethod y   ((self simple-graph-container)) (second (main-point self)))

(defmethod make-graphic-extras ((self simple-graph-container))
   (setf (extras self)
         (remove nil (loop for item in (extra-obj-list (reference self)) collect
                           (progn
                             (setf (object item) (reference self))
                             (make-graph-extra-obj item self))))))

(defmethod draw-extras ((self simple-graph-container) view size staff zoom)
   (loop for item in (extras self) collect
         (draw-graph-extra-obj item view size staff zoom)))


;=========================================
(defclas grap-container (simple-graph-container)
   ((inside :initform nil)))

(defmethod draw-object ((self grap-container) view x y zoom minx maxx miny maxy slot size linear? staff grille-p chnote)
   (loop for item in (inside self) do
         (draw-object item view x y zoom minx maxx miny maxy slot size linear? staff grille-p chnote))
   (draw-extras self view size staff zoom))


(defmethod set-parent ((self grap-container) list)
   (loop for item in list do
         (setf (parent item) self)))


(defmethod draw-score-selection ((self grap-container) selection system size)
   (loop for item in (extras self) do
           (draw-score-selection item selection system size))
   (if (member (reference self) selection :test 'equal)
       (draw-rectangle self system size t)
     (loop for item in (inside self) do
           (draw-score-selection item selection system size))))

(defmethod draw-score-selection ((self simple-graph-container) selection system size)
   (if (member (reference self) selection :test 'equal)
     (draw-rectangle self system size t)
     (loop for item in (extras self) do
           (draw-score-selection item selection system size))))


(defmethod draw-score-selection ((self t) selection system size) t)





;=========================================
; stem = stem height (if stem)
; chordpos = real chord position (without alterations)
(defclas grap-chord (grap-container) 
         ((stem :initform nil)
          (chordpos :initform nil)))

;----main

(defmethod make-graph-form-obj ((self chord)  x top linespace mode scale sel system stem)
  (let* ((thenotes (copy-list (inside self)))
         (thenotes (cond 
                    ((or (= mode 3) (=  mode 4)) thenotes)
                    ((= mode 2) (sort thenotes '> :key 'midic))
                    (t (sort thenotes '< :key 'midic))))
         (offsets (Loffset self))
         (zigzag-list (make-alt-zig-zag self scale))
         (note-head-list (make-chord-zig-zag self scale))
         (grap-notes (loop for item in thenotes
                           for pos in note-head-list
                           for i = 0 then (+ i 1)
                           collect
                           (let (notegrap)
                             (cond
                              ((= mode 0)
                               (setf notegrap (make-graph-form-obj item (+ x (* linespace pos)) top linespace 0 scale sel system stem))
                               (setf (delta-head notegrap) pos)
                               (when (natural-alt-char notegrap)
                                 (setf (alteration notegrap) (correct-alteration notegrap (pop zigzag-list)))          
                                 )
                               )
                              ((= mode 4)
                               (let* ((off (round (* (pop offsets) *onesec* 4 linespace) 1000)))
                                 (setf notegrap (make-graph-form-obj item (+ x off) top linespace 0 scale sel system stem))
                                 (when (natural-alt-char notegrap)
                                   (setf (alteration notegrap) (correct-alteration notegrap (pop zigzag-list))))
                                 ))
                              (t (setf notegrap (make-graph-form-obj item (+ x (* 8 linespace i)) top linespace 0 scale sel system stem))
                                 (when (alt-char notegrap)
                                   (setf (alteration notegrap) -1))))
                              
                             notegrap)))
         (newchord (make-instance 'grap-chord
                                  :reference self
                                  :main-point (list x 0)
                                  :rectangle (list 0 0 0 0)
                                  :stem (if (and stem (or (= mode 0) (= mode 4)) (lmidic self)) 
                                            (cond 
                                             ((equal *chord-stem-dir* "up") (round (* 3 linespace)))
                                             ((equal *chord-stem-dir* "down") (- (round (* 3 linespace))))
                                             (t (if (< (list-min (lmidic self)) 
                                                       (* 100 (om-mean (range (car (staff-list system))))))
                                                    (round (* 3 linespace))
                                                  (- (round (* 3 linespace)))
                                                  )))
                                          )
                                  :selected (member self sel :test 'equal)
                                  :inside grap-notes))
         )
    (set-parent newchord grap-notes)
    (make-graphic-extras newchord)
    newchord))



(defmethod draw-object ((self grap-chord) view x y zoom minx maxx miny maxy slot size linear? staff grille-p chnote)
  
  (when (x self)
    (setf (chordpos self) (round (+ x (* zoom (x self))))))

  (loop for item in (inside self) do
        (draw-object item view x y zoom minx maxx miny maxy slot size linear? staff nil chnote))
  
  (when *om-tonalite*
    (draw-chiffrage self x y zoom size))
     
  (let ((stem-up-limit 7100))
    (when (and (not grille-p) (stem self) (chordpos self))
      (if (plusp (stem self)) ; (< (list-min (lmidic (reference self))) stem-up-limit)
          (draw-stem self (+ (chordpos self) (/ size 3.5)) y (selected self) (stem self))
        (draw-stem self (chordpos self) y (selected self) (stem self))
        )))
  (collect-rectangles self)
  (draw-extras self view size staff zoom)
  )

(defmethod draw-stem ((self grap-chord) x y sel stemsize)
  (if (not *hide-stems*)
      (when (inside self)
        (let* ((thenotes (copy-list (inside self)))
               (thenotes (sort thenotes '< :key 'y))
               (y-min (y (car thenotes)))
               (y-max (y (car (last thenotes))))
               (stemsize (* stemsize *stem-size-fact*))
               )
          (if (plusp stemsize)
              (setf y-min (- y-min stemsize))
            (setf y-max (- y-max stemsize)))
          #+win32 (setf x (+ x 2)) 
          (om-with-fg-color nil (mus-color (reference self))
            (om-draw-line x (+ y y-min) x (+ y y-max)))
      
          )
        )))



;-----Others

;=========================================
(defclas grap-note (simple-graph-container) 
   ((alteration :initform nil)
    (alt-char :initform nil)
    (auxlines :initform nil)
    (headchar :initform (head-1/4))
    (delta-head :initform 0)))

;----Main

(defmethod points ((self grap-note) ) 0)
(defmethod ties ((self grap-note) ) nil)


(defmethod get-next-tied-noted ((self grap-note) )
   (and (parent self)
        (let ((next-chord (next-figure (parent self))))
          (and next-chord (grap-ryth-chord-p next-chord) 
               (find (midic (reference self)) (inside next-chord) :key #'(lambda (x) (midic (reference x))))))))

(defmethod get-last-tied-noted ((self grap-note) )
   (and (parent self)
        (let ((previous (previous-figure (parent self))))
          (and previous (grap-ryth-chord-p previous)
               (find (midic (reference self)) (inside previous) :key #'(lambda (x) (midic (reference x))))))))
 


;;;============================================================================================
;;; methodes redefinies dans HarmonicProject pour quand on donne manuellement des enharmonies
;;;============================================================================================

(defmethod get-special-alterat ((self note) armure) nil)

(defmethod get-alt-char ((self note) scale armure) 
  (or (and *om-tonalite*
           (get-special-alterat self armure))
      (note-alteration self (scale-list self scale))))

;;; 0, -1, etc. au lieu de -1, -2, etc..
(defun get-alteration-n (alt-char)
  (cond ((characterp alt-char) 0)
        ((stringp alt-char) (- (- (length alt-char) 1)))
        (t nil)))

;;; rajoute un ecart quand on a plusieurs alterations
(defmethod correct-alteration ((self grap-note) alteration)
  alteration)

;;; dit si c'est une alteration d'echelle
(defmethod natural-alt-char ((self grap-note))
  (alt-char self))

(defmethod get-graphic-pos ((self note) top linespace scale)
  (midi2pixel (midic self) top linespace scale))

;;;============================================================================================

(defmethod make-graph-form-obj ((self note) x top linespace mode scale sel system stem)
  (declare (ignore mode))
  (when (midic self)
    (let* ((ypos (get-graphic-pos self top linespace scale))
           (alt-char (and system (get-alt-char self scale (armure system))))
           alteration rep)
      (when alt-char (setf alteration (get-alteration-n alt-char)))
      (setf rep (make-instance 'grap-note
			       :reference self
			       :alt-char alt-char
			       :alteration alteration
			       :rectangle (list x (- ypos (round linespace 2)) (round (+ x linespace)) (+ ypos (round linespace 2)))
			       :main-point (list x (- ypos (/ linespace 2)))
			       :selected (member self sel :test 'equal)
			       :auxlines (get-aux-lines self system top scale linespace ypos)))
      (make-graphic-extras rep)
      rep)))

(defmethod draw-rectangle ((self grap-note) system size &optional fill )
   (when (rectangle self)
     (let* ((rec (rectangle self))
            (rec (list (- (car rec) 4) (- (second rec) 2) (+ (third rec) 4 ) (+ (fourth rec) 2))))
       (if fill
          ; (om-draw-hilite-rect (car rec) (second rec) (- (third rec) (car rec) ) (- (fourth rec) (second rec)) *om-select-color*)
         (draw-h-rectangle rec :fill fill)
         (om-with-fg-color nil (om-choose-color-dialog :color *om-select-color*)
           (om-draw-rect (car rec) (second rec) (- (third rec) (car rec) ) (- (fourth rec) (second rec))))
         ))))


(defun draw-liason-begin (left top right bot direction)
 (if (string-equal direction "down")
     (om-draw-ellipse-arc left top (- right left) (round (- bot top) 2) pi  (/ pi 2) )
   (om-draw-ellipse-arc left top (- right left) (round (- bot top) 2) (/ pi 2)  (/ pi 2) )))

(defun draw-liason-end (left top right bot direction) 
 (if (string-equal direction "down")
     (om-draw-ellipse-arc left top   (- right left)    (round (- bot top) 2) (* 3 (/ pi 2))  (/ pi 2) )
   (om-draw-ellipse-arc left top   (- right left)    (round (- bot top) 2) 0  (/ pi 2) )))

(defmethod get-note-color ((note note) view chnote)
  (if chnote (nth (1- (chan note)) *16-color-list*) (get-mus-color note)))

(defmethod draw-object ((self grap-note) view x y zoom minx maxx miny maxy slot size linear? staff grille-p chnote)
  (declare (ignore minx maxx miny maxy linear? grille-p))
  (let* ((realrealpos (+ 1 #+linux 0 x (* (/ size 4) (delta-head self)) (* zoom (- (x self) (* (/ size 4) (delta-head self))))))
         (realpos (round realrealpos))
         (altpos (if (alteration self) 
                     (round (- (+ realrealpos (* (- (alteration self) 1) (/ size 3))) (* (/ size 4) (delta-head self))))
                   realpos))
         (extra-head (get-extra-head (reference self)))
         (str (or extra-head (headchar self)))
         (headsizex (round size 2)) ;(get-name-size str (om-make-font *heads-font* size)))
         (note (reference self))
         (altstr (string (alt-char self)))  
         tie)
    
    (om-with-fg-color nil (get-note-color (reference self) view chnote)
      
      (om-draw-string realpos (+ y (y self)) str)
      
      (write-note-points self (+ headsizex realpos) (+ y (y self)) size) 

      (when (alteration self)
        (om-with-font (get-font-to-draw 1)
                      (om-draw-string altpos (+ y (y self)) altstr)))
      
      (setf (rectangle self) (list altpos (+ y (- (y self) (round size 8)))
                                   (+ realpos (round size 3)) (+ y (round size 8) (y self))))
      
      ;si on veut voir le degre des notes
      ;(when *om-tonalite*
      ;  (draw-degre self realpos y size))
      
      (setf tie (tie (reference self))) 
      (when tie
	(let* ((direction (get-tie-direction self staff))
               (toptie (if (string-equal direction "down") (+ y (y self)) (- (+ y (y self)) (round size 3))))
               (bottie (if (string-equal direction "down") (+ y (y self) (round size 3)) (+ y (y self))))
               othernote)
          (om-with-line-size 1
          (when (or (equal tie 'begin) (equal tie 'continue))
            (setf othernote (get-next-tied-noted self))
            (when othernote
              (draw-liason-begin  (+ realpos (round size 3)) toptie 
                                 (round (+ realpos (* zoom (abs (- (x othernote) (x self))))))
                                 bottie direction)))
          (when (or (equal tie 'end) (equal tie 'continue))
            (setf othernote (get-last-tied-noted self))
            (when othernote
              (draw-liason-end (round (- (+ realpos (round size 3))  (* zoom (abs (- (x self) (x othernote))))))
                               toptie realpos bottie direction))))) ))
    (draw-auxiliar-lines self x y  size realpos headsizex)
    (write-note-slot self realpos 
                     (+ y (y self)) slot size zoom)
    (draw-extras self view size staff zoom)
    ))

;;; PHR
;;; FLOOR (not ROUND) so the step is never larger than the auxlines gap (size/4).
;;; With ROUND, sizes where (round size 4) > size/4 (e.g., 27, 30, 31, 35) lose all aux lines.
;;;necessary change since leggers will note show under certain zoom sizes!

(defun draw-auxiliar-lines (self x y  size realpos headsizex)
  (when (auxlines self)
    (om-with-fg-color nil *system-color*
      (let ((dir (car (auxlines self)))
            (topy (+ (- y (round size 8)) (second (auxlines self))))
            (limy (+ (- y (round size 8)) (third (auxlines self)))))
        (if (equal dir 'dw)
          (progn
            (setf topy (+ topy (floor size 4)));here
            (loop while (<= topy limy) do
                  (om-draw-line (- realpos (round size 8)) topy
                                (+  headsizex  realpos) topy)
                  (setf topy (+ topy (floor size 4)))));here
          (progn
            (setf topy (- topy (floor size 4)));here
            (loop while (>= topy limy) do
                  (om-draw-line (- realpos (round size 8)) topy
                                (+  headsizex  realpos) topy)
                  (setf topy (- topy (floor size 4))))))))));here


(defmethod get-tie-direction ((self grap-note) staff)
  (let* ((note (midic (reference self)))
         (center-note-staff (* (midicenter staff) 100))
	 (list (sort (lmidic (parent (reference self))) '<))
	 (note-pos (position note list :test 'equal)))
    (cond ((= (length list) 1) (if (> note center-note-staff) "up" "down"))
	  ((when note-pos (if (>= note-pos (/ (length list) 2))
	       "up" "down" ; not quite right: if odd number of notes, then "majority away from stem"
	       ))))))

(defun write-note-points (self x y  size)
  (loop for i from 1 to (points self) do
        (om-with-font (get-font-to-draw 7)
                      (om-draw-char  (+ x (* (- i 1) (round size 4))) y  #\.) ) ) )


;;;===========================
;;; DYNAMICS
;;;===========================

(defparameter *dynamics-symbols-list* 
  `((:ppp ,(dyn-ppp) 20) (:pp ,(dyn-pp) 40) (:p ,(dyn-p) 55)
    (:mp ,(dyn-mp) 60) (:mf ,(dyn-mf) 85)
    (:f ,(dyn-f) 100) (:ff ,(dyn-ff) 115) (:fff ,(dyn-fff) 127)))

;;; previously *dynamic-list*
(defun set-dynamics-velocities (list)
  (setf *dynamics-symbols-list*
        (loop for dyn in *dynamics-symbols-list*
              for newvel in list collect 
              (list (car dyn) (cadr dyn) newvel))))

(defun dyn-list () (mapcar 'car *dynamics-symbols-list*))
(defun dyn-chars () (mapcar 'cadr *dynamics-symbols-list*))
(defun dyn-vels () (mapcar 'caddr *dynamics-symbols-list*))

(defun dyn-to-char (dyn-symbol)
  (cadr (find dyn-symbol *dynamics-symbols-list* :key 'car :test 'equal)))

(defun get-dyn-from-vel (vel)
  (or (car (find vel *dynamics-symbols-list* :key 'third :test '<=))
      (third (last *dynamics-symbols-list*))))     

(defun get-vel-from-dyn (dyn)
  (caddr (find dyn *dynamics-symbols-list* :key 'car :test 'equal)))
  

;;;===========================

(defun write-note-slot (self realpos y slot size zoom) 
  (unless (equal slot 'midic)
    (om-with-fg-color nil (nth (mod (- (chan (reference self)) 1) 16) *16-color-list*) 
      (cond
       ((equal slot 'midic) nil)
       ((equal slot 'chan)
        (om-with-font (get-font-to-draw 3)
                      (om-draw-string  (+ realpos (round size 4) 3) y (format () "~D" (chan (reference self))))))
       ((equal slot 'port)
        (om-with-font (get-font-to-draw 3)
                      (om-draw-string  (+ realpos (round size 4) 3) y (if (port (reference self))
                                                                          (format () "~D" (port (reference self)))
                                                                        ""))))
       ((equal slot 'dur)
        (let ((xpos (if (and (parent self) (chordpos (parent self))) (chordpos (parent self)) realpos)))
          (om-fill-rect xpos y
                        (ms2pixel (dur (reference self)) (round size 4) zoom)
                        (round size 12))))
       ((equal slot 'dyn)
        (om-with-font (get-font-to-draw 4)
                      (om-draw-string  realpos (+ y (round size 1.5)) 
                                       (string (dyn-to-char (get-dyn-from-vel (vel (reference self)))))
                                       )))
       ))))



;-----Others
   

(defmethod get-aux-lines ((self note) system top scale ls ypos)
   (let ((midi (round (midic self) 100))
         (staffs (staff-list system))
         (dir 'up) rep)
     (when staffs
       (cond
        ((> midi (second (range (first staffs)))) 
         (setf dir 'up rep (midi2pixel (* 100 (second (range (first staffs)))) top ls scale)))
        ((< midi (first (range (car (last staffs))))) 
         (setf dir 'dw rep (midi2pixel (* 100 (first (range (car (last staffs))))) top ls scale)))
        (t (let ((x0 (first (range (car staffs)))))
             (loop for item in (cdr staffs)
                   for i = 1 then (+ i 1) do
                   (if (and (< midi x0) (> midi (second (range item))))
                     (setf rep  (midi2pixel (* 100 (second (range item))) top ls scale)))
                   (setf x0 (first (range item)))))))
       (when rep (setf rep (list dir rep ypos))))
     rep))

(defmethod get-aux-lines ((self note) system top scale ls ypos)
   (get-aux-lines-midic (round (midic self) 100) system top scale ls ypos))


(defun get-aux-lines-midic (midi system top scale ls ypos)
   (let ((staffs (staff-list system))
         (dir 'up) rep)
     (when staffs
       (setf scale *2-tone-chromatic-scale*)
       (cond
        ((> midi (second (range (first staffs)))) 
         (setf dir 'up rep (midi2pixel (* 100 (second (range (first staffs)))) top ls scale)))
        ((< midi (first (range (car (last staffs))))) 
         (setf dir 'dw rep (midi2pixel (* 100 (first (range (car (last staffs))))) top ls scale)))
        (t (let ((x0 (first (range (car staffs)))))
             (loop for item in (cdr staffs)
                   for i = 1 then (+ i 1) do
                   (if (and (< midi x0) (> midi (second (range item))))
                     (setf rep  (midi2pixel (* 100 (second (range item))) top ls scale)))
                   (setf x0 (first (range item)))))))
       (when rep (setf rep (list dir rep ypos))))
     rep))

;=========================================
(defclas grap-chord-seq (grap-container) ())


;------main

(defmethod make-graph-form-obj ((self chord-seq)  x top linespace mode scale sel system stem)
   (let* ((chordlist (loop for item in (chords self)
                           for off in (notEndLOnset self) collect
                           (make-graph-form-obj item (+ x (/ (* off linespace 4 *onesec*) 1000)) top linespace mode scale sel system stem)))
          (newc-s (make-instance 'grap-chord-seq
                    :reference self
                    :inside chordlist)))
     (set-parent newc-s chordlist)
     (make-graphic-extras newc-s)
     newc-s))

(defmethod draw-object ((self grap-chord-seq) view x y zoom minx maxx miny maxy slot size linear? staff grille-p chnote)
  (let* ((namedir (if (= 0 *staff-name-dir*) 6 0))
         endxms previous)
    (om-with-font (get-font-to-draw 0)
       (loop for i from 0 to (- (length (inside self)) 1)
             do (let ((cur-chord (nth i (inside self)))
                      (next-chord (nth (+ i 1) (inside self))))
                  (when (or (null next-chord)
                            (and (x next-chord) (x cur-chord)
                                 (>= (round (* zoom (x next-chord)) ) minx)
                                 (<= (round (* zoom (x cur-chord) )) maxx)))
                    (draw-object cur-chord view x y zoom minx maxx miny maxy slot size nil staff grille-p chnote)
                    (when (and *om-tonalite* (not *draw-mini-pict*))
                      (draw-modulation self cur-chord previous x y zoom size view) ))
                  (setf previous cur-chord))))
    (when (and grille-p (> (ms2pixel grille-p (/ size 4) zoom) 1))
      (setf endxms (* (ceiling (pixel2ms (- maxx x)  (/ size 4) zoom) 1000) 1000))
      (om-with-fg-color view *om-gray-color* 
        #|
        (om-with-line '(2 2)
          (loop for i from 0 to endxms  by grille-p do
                (let ((posx (+ x (ms2pixel i (/ size 4) zoom))))
                  (om-draw-line posx  miny  posx  maxy))))
        |#
        (om-with-line '(2 2)
          (loop for time from 0 to endxms by grille-p do
                (let ((posx (time-to-pixels view time)))
                  (om-with-fg-color view *om-black-color*
                  (om-with-font (get-font-to-draw 6) (om-draw-string posx 10 (number-to-string time))))
                  (om-draw-line posx  miny  posx  maxy))))
        ))
    (when (and (name (reference self)) (stringp (name (reference self))))
      (om-with-font (get-font-to-draw 6)
                    (om-draw-string (+ (- x 12) (om-h-scroll-position view)) (+ y (line2pixel (+ namedir (posy (last-elem (staff-list staff))))
                                                              t (/ size 4)) 
                                                (/ size -8))
                                    (name (reference self)))))
    (collect-rectangles self)
    (draw-extras self view size staff zoom)))


(defmethod draw-rectangle ((self grap-chord-seq) system size &optional fill) 
  (let* ((rec (rectangle self))
         (mesrect (rectangle (car (inside self))))
         (rect
          (list (- (car rec) 4) 
                (- (second mesrect) 4)
                (+ (third rec) 4) 
                (+ (fourth rec) 4) 
                )))
    (draw-h-rectangle rect 
                      :fill fill
                      :color (get-object-selection-color (reference self) (get-root-parent (reference self)))
                      )))

;=========================================
(defclas grap-multiseq (grap-container) ())


;------main

(defmethod make-graph-form-obj ((self multi-seq)  x top linespace mode scale sel system stem)
   (declare (ignore top))
   (let* ((cslist (loop for item in (inside self)
                        for i = 0 then (+ i 1)
                        collect
                        (make-graph-form-obj item x (top-in-midi (nth i system)) linespace  
                                             mode scale sel (nth i system) stem)))
          (newmulti (make-instance 'grap-multiseq
                      :reference self
                      :inside cslist)))
     (set-parent newmulti cslist)
     (make-graphic-extras newmulti)
     newmulti))
     


(defmethod draw-object ((self grap-multiseq) view x y zoom minx maxx miny maxy slot size linear? staff grille-p chnote)
  (let* ((posy y))
      (loop for item in (inside self)
            for i = 0 then (+ i 1)
            for system in staff do
            (draw-object item view x (- posy (* (posy (car (staff-list system))) (/ size 4))) 
                         zoom minx maxx miny maxy slot size linear? (nth i staff) grille-p chnote)
            (setf posy (+ posy (get-delta-system system size view i))))
      (collect-rectangles self)
      (draw-extras self view size staff zoom)))



;=================================RYTHM CLASSES===================================


;-------------predicates------------------

(defmethod figure-?  ((self t)) 
   (not (group-p (parent (reference self)))))

(defmethod first-of-figure?  ((self t))
   (and (figure-? (parent self))
        (first-of-group? self)))

(defmethod first-of-group?  ((self t)) 
  (if (parent self)
   (equal self (car (inside (parent self))))
    t))

(defmethod last-of-group?  ((self t)) 
   (equal self (car (last (inside (parent self))))))



;;=========================================

;;; aligned: cache of (cdr (get-aligne-measures (reference self))).
;;; The graphic tree is rebuilt by update-panel after every edit, so the cache
;;; lives exactly as long as the layout it describes.
;;; build-key: editor parameters the tree was built with (see score-build-key);
;;; a partial rebuild is only valid if they did not change.
(defclas grap-poly (grap-container)
         ((aligned :initform nil)
          (build-key :initform nil)))

;;; (minx . maxx) of the visible band of the score panel being drawn, or NIL
;;; meaning "draw everything" (miniviews, sheets, pages).
(defvar *score-visible-x* nil)


(defmethod make-graph-form-obj ((self poly) x top linespace mode scale sel system stem)
  (let ((graph-obj (make-graph-ryth-obj self top system linespace  scale sel nil nil nil)))
    graph-obj))

; 

(defmethod make-graph-ryth-obj ((self poly) top staffsys linespace scale sel pere durtot &optional ryth)
  (declare (ignore ryth durtot))
  (let* ((thepoly (make-instance 'grap-poly :reference self :parent pere))
         (voicelist (loop 
                     for item in (inside self)
                     for i = 0 then (+ i 1) collect
                     (let ((system (or (nth i staffsys) (car staffsys))))
                       (make-graph-ryth-obj item (top-in-midi system) system linespace  scale sel thepoly nil)
                       ))
                    ))
    (setf (inside thepoly) voicelist)
    (make-graphic-extras thepoly)
    thepoly))


(defun get-staff-pos&size (stafflist interlinea)
   (let* ((posy 0) rep)
     (loop for curstaff in stafflist  do
           (push posy rep)
           (setf posy (+ posy (/ (system-size-in-lines curstaff) 4) interlinea)))
     (cons (- posy interlinea) (reverse rep))))


(defmethod draw-object ((self grap-poly) view x y zoom minx maxx miny maxy slot size linear? staff grille-p chnote)
   (let* ( (posy y) 
            positions
            (meas-list (or (aligned self)
                           (setf (aligned self) (cdr (get-aligne-measures (reference self))))))
            (*score-visible-x* (if (typep view 'scorePanel) (cons minx maxx) *score-visible-x*)))
     (om-with-fg-color nil *system-color* ;measure bars and num always in black!
      (loop for item in (inside self)
            for i = 0 then (+ i 1) 
            for system in staff do
            (push posy positions)
            
            (draw-object item view x (- posy (* (posy (car (staff-list system))) (/ size 4)))
                         zoom minx maxx miny maxy slot size linear? system grille-p chnote)
            
            (setf posy (+ posy (get-delta-system system size view i)))
            )
      (setf positions (reverse positions))
      (collect-rectangles self)
      (last-aling-measures self  minx maxx zoom)
      (draw-aligned-measures self meas-list staff size  positions)
      (draw-extras self view size staff zoom)
      )))

#|
(defmethod last-aling-measures ((self grap-poly) minx maxx zoom)
  (loop for item in (inside self) do
        (loop for mes in (inside item)
              for nextmes in (cdr (inside item)) do
              (when  (and nextmes
                          (> (round (* zoom (x nextmes) )) minx)
                          (< (round (* zoom (x mes) )) maxx))
                (setf (nth 2 (rectangle mes))
                      (first (rectangle nextmes)))))))
|#

;maybe this simpler and safer??
(defmethod last-aling-measures ((self grap-poly) minx maxx zoom)
  (loop for item in (inside self) do
          (loop for mes in (inside item)
                for nextmes in (cdr (inside item)) do

                      (setf (nth 2 (rectangle mes))
                            (first (rectangle nextmes))))))


;;; For each distinct measure onset (ms), in increasing order, the list of
;;; (measure-index voice-index) starting there, voices in increasing order.
;;; Hash-table version: O(n log n) instead of the quadratic
;;; remove-duplicates + position scan.
(defmethod get-aligne-measures ((self poly))
  (let ((table (make-hash-table :test 'eql)) keys)
    (loop for voice in (inside self)
          for i from 0 do
            (loop for mes in (inside voice)
                  for pos from 0
                  for ms = (offset->ms mes)
                  when (and ms (not (find i (gethash ms table) :key 'second))) do
                    (unless (gethash ms table) (push ms keys))
                    (push (list pos i) (gethash ms table))))
    (loop for k in (sort keys '<) collect (reverse (gethash k table)))))

(defun make-aligned-groups (list)
  (let (rep temp)
    (loop for i from 0 to (- (length list) 1) do
          (let ((cur (nth i list)))
            (if (null temp) (push cur temp)
                (if (= (second cur) (+ (second (car temp)) 1))
                  (push cur temp)
                  (progn
                    (push (reverse temp) rep)
                    (setf temp (list cur)) )))))
    (when temp (push (reverse temp) rep))
    (reverse rep)))
    

;;; Rectangles of all aligned measures are still aligned (selection and clicks
;;; rely on them), but barlines and numbers are only drawn inside the visible
;;; band *score-visible-x* (NIL = draw all).  Voices are accessed through
;;; vectors, and the measure number is the index already stored in the group.
(defmethod draw-aligned-measures ((self grap-poly) list staff size positions)
  (let* ((voices (map 'vector #'(lambda (v) (coerce (inside v) 'vector)) (inside self)))
         (minx (car *score-visible-x*))
         (maxx (cdr *score-visible-x*))
         (margin (* 4 size)))
    (flet ((get-mes (item) (svref (svref voices (second item)) (first item))))
      (loop for group in list do
              (let* ((measures (mapcar #'get-mes group))
                     (min (loop for item in measures minimize (first (rectangle item)))))
                (loop for item in measures do
                        (setf (nth 0 (rectangle item)) min))
                (when (or (null *score-visible-x*)
                          (and (>= min (- minx margin)) (<= min (+ maxx margin))))
                  (loop for bar in (make-aligned-groups group) do
                          (let* ((firstm (car bar))
                                 (lastm (car (last bar)))
                                 (realmes (get-mes firstm))
                                 (bx (car (rectangle realmes)))
                                 (numstr (format () "~D" (+ (first firstm) 1)))
                                 (ys (round (or (nth (second firstm) positions) 0)))
                                 (ysf (round (or (nth (second lastm) positions) 0))))
                            (if (= *on-all-staves* 0)
                                (om-with-font (get-font-to-draw 5)
                                              (om-draw-string (- bx (round size 4)) (- ys (round size 4)) numstr))
                              (om-with-font (get-font-to-draw 5)
                                            (loop for p in positions
                                                  do (om-draw-string (+ 15 (- bx (round size 4))) (- p (round size 4)) numstr))))
                            (om-draw-line bx ys bx (+ ysf (get-system-size (nth (second lastm) staff) size)))))))))))

;=========================================
(defclas grap-voice (grap-container)  
   ((show-chifrage :initform nil  )))

(defmethod grap-voice-p ((self grap-voice)) t)
(defmethod grap-voice-p ((self t)) nil)


(defun draw-tempo (fig num x y size name)
  (let ((textsize (round size 2)))
    (when num
      (om-with-font (get-font-to-draw 8)
                    (om-draw-string x y (get-string-for-tempo fig)))
      (om-with-font (get-font-to-draw 6) 
                    (om-draw-string (+ x (round size 3)) y (format nil "= ~D" num))))
    (when name
      (om-with-font (get-font-to-draw 6) 
                    (om-draw-string (+ x (round size 2)) (if num (- y (round size 1.8)) y) name)))))

(defun get-string-for-tempo (num)
   (case num
     (3/2 (string+ (fig-1) (omicronpoint) ))
     (1  (fig-1) )
     (3/4 (string+ (fig-1/2) (omicronpoint) ))
     (1/2 (fig-1/2))
     (3/8 (string+ (fig-1/4) (omicronpoint) ))
     (1/4 (fig-1/4))
     (3/16 (string+ (fig-1/8) (omicronpoint) ))
     (1/8 (fig-1/8))
     (3/32 (string+ (fig-1/16) (omicronpoint) ))
     (1/16 (fig-1/16))
     (otherwise (omicronpoint))))


(defmethod make-graph-form-obj ((self voice)  x top linespace mode scale sel system stem)
   (let ((graph-obj (make-graph-ryth-obj self top system linespace scale sel nil nil nil)))
     graph-obj))


(defmethod make-graph-ryth-obj ((self voice) top staffsys linespace  scale sel pere durtot &optional ryth)
   (declare (ignore ryth durtot))
   (let* ((thevoice (make-instance 'grap-voice :reference self :parent pere))
          (meslist (loop for item in (inside self) collect
                           (make-graph-ryth-obj item  top 
                                                (or staffsys (make-instance 'omsystem))
                                                linespace  scale sel thevoice nil))))
     (setf (inside thevoice) meslist)
     (loop for (prev mes) on meslist
           while mes
           when (and (grap-measure-p prev) (grap-measure-p mes))
             do (setf (prev-mes mes) prev))
     (make-graphic-extras thevoice)
     thevoice))



;draw all
(defmethod draw-object ((self grap-voice) view x y zoom minx maxx miny maxy slot size linear? staff grille-p chnote)
  (let* ((posy y)
         (thetempi (get-voice-tempilist (reference self)))
         (namedir (if (= 0 *staff-name-dir*) 6 0))
         dynamicpos)
    (om-with-fg-color nil *system-color* ;measure bars and num always in black! 
    (loop for (cur-mes next-mes) on (inside self)
          for i from 0
          do (progn
               (when (or (null next-mes) (and (x next-mes)
                                              (> (round (* zoom (x next-mes) )) minx)
                                              (< (round (* zoom (x cur-mes) )) maxx)))
                 (om-with-font (get-font-to-draw 0)
                               (draw-object-ryth cur-mes view x y zoom minx maxx miny maxy slot size linear? staff chnote)
                 )
                 (unless (or (parent self) (= i 0))
                   (om-with-font (get-font-to-draw 6)
                                 (om-draw-string  (car (rectangle cur-mes)) (+ y (line2pixel (posy (car (staff-list staff))) nil (/ size 4)) (/ size -8)) 
                                                  (format () "~D" (+ i 1)))))))))
    (collect-rectangles self)
    (remake-measures (inside self))
    (when thetempi
      (loop for mes in (inside self)
            for i from 0 do
            (setf dynamicpos (draw-tempi-in-mes self i (copy-list thetempi) mes size staff y dynamicpos (car (rectangle mes))))
            ))
    (when (and (name (reference self)) (stringp (name (reference self))))
      (om-with-font (get-font-to-draw 6)
                    (om-draw-string (+ (- x 10) (om-h-scroll-position view)) (+ y (line2pixel (+ namedir (posy (last-elem (staff-list staff))))
                                                              t (/ size 4)) (/ size -8))
                                    (name (reference self)))))
    (draw-extras self view size staff zoom)))

;;; GRILLE
(defmethod draw-object :before ((self grap-voice) view x y zoom minx maxx miny maxy slot size linear? staff grille-p chnote)
  (when (and grille-p (> (time-to-pixels view grille-p) 1))
    (let ((endxms (* (ceiling (pixels-to-time view (round (- maxx x))) 1000) 1000)))
    (om-with-fg-color view *om-gray-color* 
      (om-with-line '(2 2)
        (loop for time from 0 to endxms by grille-p do
                (let ((posx (time-to-pixels view time)))
                  (om-with-fg-color view *om-black-color*
                    (om-with-font (get-font-to-draw 6) (om-draw-string posx 10 (number-to-string time))))
                  (om-draw-line posx  miny  posx  maxy))))))))



(defmethod draw-object-ryth ((self t) view x y zoom minx maxx miny maxy slot size linear?  staff chnote)
   (draw-object self view x y zoom minx maxx miny maxy slot size linear? staff nil chnote)
   (draw-extras self view size staff zoom)
  )

(defmethod draw-object-ryth ((self grap-container) view x y zoom minx maxx miny maxy slot size linear? staff chnote)
   (loop for item in (inside self) do
         (draw-object-ryth item view x y zoom minx maxx miny maxy slot size linear? staff chnote)))


(defmethod draw-object-ryth ((self voice) view x y zoom minx maxx miny maxy slot size linear? staff chnote)
   (call-next-method)
   (remake-measures (inside self))
   (draw-extras self view size staff zoom)
  )


(defmethod draw-rectangle ((self grap-voice) system size &optional fill)
  (let* ((rec (rectangle self))
         (mesrect (rectangle (car (inside self))))
         (rect
          (list (- (car mesrect) 4) 
                (- (second mesrect) 4)
                (+ (third rec) 4 ) 
                (+ (fourth mesrect) 4) 
                )))
    (draw-h-rectangle rect 
                      :fill fill
                      :color (get-object-selection-color (reference self) (get-root-parent (reference self)))
                      )))

#|
(defmethod draw-rectangle ((self grap-voice) system size &optional fill )
  (draw-h-rectangle (list (- (car (rectangle self)) 8) 
                          (- (+ (fourth (rectangle self)) 0) 60)
                          (+ (third (rectangle self)) 8) 
                          (+ (fourth (rectangle self)) 0)) 
                    :fill fill
                    :color (get-object-selection-color (reference self) (get-root-parent (reference self)))
                    ))
 |#   
;=========================================
;;; prev-mes: the previous grap-measure in the same voice, set by
;;; make-graph-ryth-obj (voice) so that get-chiffrage-space does not have to
;;; search the voice for it (quadratic on long voices).
(defclas grap-measure (grap-container)
   ((metric :initform nil)
    (prev-mes :initform nil)))

(defmethod grap-measure-p ((self grap-measure)) t)
(defmethod grap-measure-p ((self t)) nil)

(defmethod make-graph-form-obj ((self measure)  x top linespace mode scale sel system stem)
   (let ((graph-obj (make-graph-ryth-obj self top system linespace scale sel nil nil nil)))
     graph-obj))

(defmethod make-graph-ryth-obj ((self measure) top staffsys linespace  scale sel pere durtot &optional ryth)
   (declare (ignore ryth))
   (let* ((tree (tree self))
          (real-beat-val (/ 1 (fdenominator (first tree))))
          (symb-beat-val (/ 1 (find-beat-symbol (fdenominator (first tree)))))
          (themes (make-instance 'grap-measure
                    :reference self
                    :metric (list (fnumerator (first tree))
                                  (fdenominator (first tree)))
                    :parent pere))
          ;; reuse TREE bound above: (tree self) recomputes approx + grace tree
          ;; on each call, and gives the same result here
          (inside (flat (loop for item in (inside self)
                        for subtrees = (cadr tree) then (cdr subtrees)
                        collect
                        (let* ((dur-obj-noire (/ (extent item) (qvalue item)))
                               (factor (/ (* 1/4 dur-obj-noire) real-beat-val)))
                          (make-graph-ryth-obj item  top staffsys linespace  scale sel themes
                                               (* symb-beat-val factor) (list real-beat-val (car subtrees))))))))
     (setf (inside themes) inside)
     (make-graphic-extras themes)
     themes))


;draw all

(defmethod draw-object ((self grap-measure) view x y zoom minx maxx miny maxy slot size linear? staff grille-p chnote)
  (let* ((posy y)
         (thetempi (get-voice-tempilist (reference self)))
         (atoms (cons-gchord&rest-list self))
         dynamicpos)
    ;notes
    (om-with-font (get-font-to-draw 0)
                  (draw-object-ryth self view x y zoom minx maxx miny maxy slot size linear? staff chnote))
    (collect-rectangles self)
    (remake-measures (inside self))
    ;extra tempo
    
    (when thetempi
      (loop for i from 0 to (- (length atoms) 1)  
            do
              (setf dynamicpos (draw-tempi-for-mes self i (copy-list thetempi) (nth i atoms) size staff y dynamicpos (car (rectangle (nth i atoms)))))))
    (when (and (name (reference self)) (stringp (name (reference self))))
      (om-with-font (get-font-to-draw 6)
                    (om-draw-string (- x 10) (+ y (line2pixel (+ 8 (posy (last-elem (staff-list staff))))
                                                              t (/ size 4)) (/ size -8))
                                    (name (reference self)))))
    
    (draw-extras self view size staff zoom)))

(defun draw-tempi-for-mes (self mesnum tempilist cur-mes size staff y dynamicpos last-dyn-x)
  (let ((pos (position mesnum tempilist :key 'caar))
        showtempo dynamic?)
     (loop while pos do
            (let* ((changeitem (nth pos tempilist))
                   (chordpos (caar changeitem))
                   (figlist (cons-gfig-tempo-list cur-mes ))
                   (thechord (car figlist));(nth chordpos figlist)) 
                   ypos)
              (setf dynamic? (third (second changeitem)))
              (when dynamicpos
                (draw-dynamic-line last-dyn-x (- dynamicpos (/ size 4))  (car (rectangle thechord)) ))
              (cond
               ((and dynamic? (not dynamicpos))
                (setf ypos (compute-next-dynamic-pos self tempilist staff size y))
                (setf dynamicpos ypos))
               ((and (not dynamic?) dynamicpos)
                (setf ypos (setf ypos dynamicpos))
                (setf dynamicpos nil))
               ((not dynamic?) (setf ypos (+ (min (+ y (line2pixel (posy (car (staff-list staff))) nil (/ size 4)))
                                                  (second (rectangle thechord))) (/ size -2)))
                (setf dynamicpos nil))
               (dynamicpos (setf ypos dynamicpos)))
              (setf showtempo (second (nth pos tempilist)))
              (draw-tempo (car showtempo) (second showtempo)  (car (rectangle thechord)) 
                          ypos size nil)
              (when dynamic?
                (setf last-dyn-x (+ (third (rectangle thechord)) (round size 2))))
              (setf tempilist (remove changeitem tempilist :test 'equal))
              (setf pos (position mesnum tempilist :key 'caar))))
    (when dynamic?
      (draw-dynamic-line last-dyn-x (- dynamicpos (/ size 4)) (third (rectangle cur-mes))  ))
    dynamicpos))


;;; GRILLE
(defmethod draw-object :before ((self grap-measure) view x y zoom minx maxx miny maxy slot size linear? staff grille-p chnote)
  (when (and grille-p (> (time-to-pixels view grille-p) 1))
      (let ((endxms (* (ceiling (pixels-to-time view (round (- maxx x))) 1000) 1000)))
      (om-with-fg-color view *om-gray-color* 
        (om-with-line '(2 2)
          (loop for time from 0 to endxms by grille-p do
                (let ((posx (time-to-pixels view time)))
                  (om-with-font (get-font-to-draw 6) (om-draw-string posx 10 (number-to-string time)))
                  (om-draw-line posx  miny  posx  maxy))))))))




(defmethod measure-number ((self measure))
   (+ 1 (position self (inside (parent self)) :test 'equal)))


(defmethod show-chifrage ((self grap-measure))
   (and (parent self) (show-chifrage (parent self))))

;(defmethod get-chifrage-space ((self grap-measure) size)
;   (if (or (show-chifrage self) (first-of-group? self)) size
;       (let ((previous-mes (nth (- (position self (inside (parent self)) :test 'equal) 1) (inside (parent self)))))
;         (if (equal (metric self) (metric previous-mes))
;            (round size 1.5) (round size 0.75)))))

(defmethod mesure-space ((self simple-graph-container) size &optional metric) 0)

(defmethod mesure-space ((self grap-voice) size &optional metric) size)

(defmethod mesure-space ((self grap-measure) size &optional metric) 
  (if metric size (round size 1)))


(defun previous-grap-measure (self)
  "Measure before SELF in its parent; uses the PREV-MES link when valid."
  (let ((prev (prev-mes self)))
    (if (and prev (eq (parent prev) (parent self)))
        prev
      (nth (- (position self (inside (parent self)) :test 'equal) 1) (inside (parent self))))))

(defmethod get-chiffrage-space ((self grap-measure) size)
   (if (or (show-chifrage self) (first-of-group? self)) size
     (let ((previous-mes (previous-grap-measure self)))
       (mesure-space self size (not (equal (metric self) (metric previous-mes)))))))


(defmethod draw-object-ryth ((self grap-measure) view x y zoom minx maxx miny maxy slot size linear?  staff chnote)
  (let ((space (get-chiffrage-space self size))
        (deltachiff (round size 5))
        (poly-p (poly-p (GET-ROOT-PARENT (reference self)))))
    (let ((previous nil))
      (loop for item in (inside self) do
            (draw-object-ryth item view (+ x space) y zoom minx maxx miny maxy slot size linear? staff chnote)
            ;;;=================
            (when (and *om-tonalite* (not *draw-mini-pict*))
              (setf previous (draw-modulation (parent self) item previous x y zoom size view)))
            ;;;=================
            ))
    (collect-rectangles self)
    (setf (nth 0 (rectangle self)) (- (nth 0 (rectangle self)) space))
    (om-with-fg-color nil *system-color*
      (loop for thestaff in (staff-list staff) do
            (let ((ys (+ y (line2pixel (posy thestaff) nil (/ size 4)))))
              (setf (nth 1 (rectangle self)) (min (nth 1 (rectangle self)) ys))
              (setf (nth 3 (rectangle self)) (max (nth 3 (rectangle self)) (+ ys (system-size-in-pix staff size))))
              (om-with-font (get-font-to-draw 2)
                            (cond 
                             ((first-of-group? self)
                              (om-draw-string  (+ (car (rectangle self)) deltachiff) (+ (round size 4) ys) (format () "~D" (caar (tree (reference self)))))
                              (om-draw-string  (+ (car (rectangle self)) deltachiff) (+ ys (round size 4) (round size 2)) (format () "~D" (cadar (tree (reference self)))))
                              )
                             ((show-chifrage self) 
                              (om-draw-string  (+ (car (rectangle self)) deltachiff) (+ (round size 4) ys) (format () "~D" (caar (tree (reference self)))))
                              (om-draw-string  (+ (car (rectangle self)) deltachiff) (+ ys (round size 4) (round size 2)) (format () "~D" (cadar (tree (reference self)))))
                              )
                             (t (let ((previous-mes (previous-grap-measure self)))
                                  (unless (equal (metric self) (metric previous-mes))
                                    (om-draw-string  (+ (car (rectangle self)) deltachiff) (+ (round size 4) ys) (format () "~D" (caar (tree (reference self)))))
                                    (om-draw-string  (+ (car (rectangle self)) deltachiff) (+ ys (round size 4) (round size 2)) (format () "~D" (cadar (tree (reference self)))))
                                    )))))
              
              
              (unless (or (first-of-group? self) (subtypep (type-of view) 'polypanel)) ;; poly-p
                (om-draw-line  (car (rectangle self))  ys 
                               (car (rectangle self)) (+ ys size))))))
    
    
    (draw-extras self view size staff zoom)
    ))


(defun remake-measures (list)
  (loop for (cur next) on list
        while next do
        (setf (nth 2 (rectangle cur)) (nth 0 (rectangle next)))))



(defmethod draw-rectangle ((self grap-measure) system size &optional fill)
  (let* ((rec (rectangle self))
         (mesrect (rectangle (car (inside self))))
         (rect
          (list (- (car mesrect) 4) 
                (- (second mesrect) 4)
                (+ (third rec) 4 ) 
                (+ (fourth mesrect) 4) 
                )))
    (draw-h-rectangle rect 
                      :fill fill
                      :color (get-object-selection-color (reference self) (get-root-parent (reference self)))
                      )))



;=========================================
(defclas grap-ryth-note (grap-note) 
   ((points :initform nil)
    (tie :initform nil)
    (durtot :initform 1/4)))


(defmethod make-graph-ryth-obj ((self note) top staffsys linespace scale sel pere durtot &optional ryth)
   (declare (ignore ryth))
   (let* (;(ypos (midi2pixel (midic self) top linespace scale)) 
          (ypos (get-graphic-pos self top linespace scale))
          (alt-char (get-alt-char self scale (armure staffsys)))
          alteration thenote)
     (when alt-char (setf alteration (get-alteration-n alt-char)))
     (setf thenote
           (make-instance 'grap-ryth-note
             :reference self
             :parent pere
             :alt-char alt-char
             :alteration alteration
             :durtot durtot
             :main-point (list 0 (- ypos (/ linespace 2)))
             :selected (member self sel :test 'equal)
             :auxlines (get-aux-lines self staffsys top scale linespace ypos)))
     (make-graphic-extras thenote)
     thenote))

;=========================================
(defclas grap-rest (simple-graph-container) 
   ((durtot :initform 1/4)
    (stemdir :initform "up")
    (headchar :initform (rest-1/4))
    (bigrest :initform nil)
    (beams-num :initform 0)
    (propre-group :initform nil)
    (points :initform nil)
    (grap-grace-notes :initform nil)))

(defmethod is-rest-? ((self grap-rest)) t)
(defmethod is-rest-? ((self t)) nil)

(defun default-rest-position (system)
   (if (and system (staff-list system))
     (let ((max (car (range (first (staff-list system)))))
           (min (second (range (first (staff-list system))))))
       (* 100 (+ min (round (- max min) 2))))
     7200))

;;; Width of rest strings, memoized per font: only a handful of distinct
;;; strings exist, but om-string-size goes to the font system on every call.
(defvar *rest-size-cache* (make-hash-table :test 'eq))

(defun cached-name-size (str font)
  (when (> (hash-table-count *rest-size-cache*) 32) (clrhash *rest-size-cache*))
  (let ((table (or (gethash font *rest-size-cache*)
                   (setf (gethash font *rest-size-cache*) (make-hash-table :test 'equal)))))
    (or (gethash str table)
        (setf (gethash str table) (get-name-size str font)))))

(defmethod make-graph-ryth-obj ((self rest) top staffsys linespace scale sel pere durtot &optional ryth)
  (declare (ignore head ryth))
  (let* ((ypos (midi2pixel (default-rest-position staffsys) top linespace scale))
         (symb-info (note-head-and-points (abs durtot) t))
         (str (first symb-info))
         (str (if (listp str) (string+ (rest-4) (num2sstr (car str)) (rest-4)) str)) 
         delta-y sizex  beams beams-num obj onlyhead)
    (setf onlyhead (first symb-info))
    (loop for i from 1 to (second symb-info) do
          (setf str (string+ str ".")))
    (setf sizex (cached-name-size str (get-font-to-draw 0)))
    (setf beams (get-number-of-beams durtot))
    (setf beams-num (if (listp beams) (car beams) beams))
    (setf delta-y (if (< beams-num 1) (list (round linespace -2) 0) (list 0 0))) 
    (setf obj (make-instance 'grap-rest
                             :reference self
                             :durtot durtot
                             :headchar (first symb-info)
                             :points (second symb-info)
                             :beams-num beams-num
                             :propre-group (if (listp beams) (second beams))
                             :main-point (list 0 (round (+ (car delta-y) ypos)))
                             :parent pere
                             :rectangle (list 0 0 sizex (apply '+ delta-y))
                             :selected (member self sel :test 'equal)))
    (when (listp  onlyhead)
      (setf (bigrest obj) (car onlyhead))
      (setf (headchar obj) (rest-4)))
    (when (gnotes self)
      (setf (grap-grace-notes obj)
            (make-graces-from-list (gnotes self) top staffsys linespace scale sel pere obj))
      (set-graces-dir-after (grap-grace-notes obj) obj staffsys linespace))   ;calculer le dir pour le graces en fait mettre l'opose pour obj
    (make-graphic-extras obj)
    (if (gnotes self)
        (list (grap-grace-notes obj) obj)
      obj)))


(defun delta-beams-rest (i)
  (cond
   ((<= i 0) 0)
   ((or (= i 1) (= i 2)) 3)
   (t (+ 3 i))))


(defun draw-long-silence (self size x y num points)
  (let ((str (num2sstr num))
        (x0 x))
    (om-draw-line x (- y (round size 8)) x (+ y (round size 4)))
    (om-fill-rect    x y (round size 1.5) (round size 8))
    (setf x (+ x (round size 1.5) (round size 16)))
    (om-with-font (get-font-to-draw 2)
                  (om-draw-string  x (+ y (round size 4)) str))
    (setf x (+ x (get-name-size str (get-font-to-draw 0)) (round size 16)))
    (om-fill-rect    x y (round size 1.5) (round size 8))
    (setf x (+ x (round size 1.5)))
    (om-draw-line x (- y (round size 8)) x (+ y (round size 4)))
    (setf x (+ x (round size 8)))
    (om-with-font (om-make-music-font *heads-font* (round (* size 1.7)))  ;otro que queda
                  (loop for i from 1 to points do
                        (om-draw-char  (+ x (* (- i 1) (round size 4))) (+ y (round size 2))  #\.)))
    (setf (rectangle self) (list x0 (- y (round size 4)) x (+ y (round size 4))))
    ))


(defun delta-beams-rest (i)
  (if (= i 1) 2 i))

(defun delta-beams-up (i)
  (cond ((<= i 0) 0)
        ((> i 5) (- i 4))
        (t 1)))

(defun delta-beams-dwn (i)
  (cond ((<= i 0) 0)
        ((> i 5) (- i 3))
        (t 2)))

(defun delta-rect-dwn (i)
  (cond ((<= i 1) 0)
        ((> i 5) (- i 3))
        (t 2)))


(defmethod draw-object-ryth ((self grap-rest) view x y zoom minx maxx miny maxy slot size linear?  staff chnote)
  (declare (ignore linear? maxy slot staff miny minx maxx))
  (let* ((realpos (round (+ x  (* zoom (x self)))))
         (str (headchar self))
         (line (when (equal (sysname staff) 'empty);only if staff = empty!
                  (cond
                   ((equal (elt str 0) (code-char 90)) 0)
                   ((or (equal (elt str 0) (code-char 91))
                        (equal (elt str 0) (code-char 92))
                        (equal (elt str 0) (code-char 93))) (round size 4)))))
         (strsizex (get-name-size str (get-font-to-draw 0))) ;c'est cher
         delta-y delta-h )
    (cond
     ((equal (elt str 0) (code-char 93)) (setf delta-y (round size 4)
                                               delta-h (round size 4)))
     
     ((or (equal (elt str 0) (code-char 91)) (equal (elt str 0) (code-char 92)))  (setf delta-y (round size 4)
                                                                                        delta-h 0))
     ((equal (elt str 0) (code-char 90)) (setf delta-y (round size 8)
                                               delta-h (round size 8)))
     ((equal (elt str 0) (code-char 89)) (setf delta-y (round size 2) 
                                               delta-h (round size 2)))
     (t (setf delta-y (* (round size 4) (delta-beams-rest (beams-num self)))
              delta-h (if (= (beams-num self) 1) (round size 4) (round size 2)))))
    (draw-one-rest self str strsizex size realpos (+ y (y self)) line delta-y delta-h)
    (draw-extras self view size staff zoom)))
     

(defmethod draw-one-rest ((self grap-rest) str strsizex size xpos ypos line delta-y delta-h) ;ypos = y + (y self) xpos = realpos
  (setf ypos (round ypos))
  (om-with-fg-color nil (mus-color (reference self))
    (if (bigrest self)
      (draw-long-silence self size xpos ypos (bigrest self) (points  self))
      (progn
        (om-draw-string xpos ypos str)
        (write-note-points self  (+ (round size 2) xpos) ypos size)
        (when line
          (om-draw-line (- xpos (round size 8)) (- ypos line) (+ xpos (round size 12/5)) (- ypos line)))
        (setf (rectangle self) (list xpos (- ypos delta-y) (+ xpos strsizex) (+ ypos delta-h)))))
    ))



;=========================================
(defclas grap-ryth-chord (grap-chord) 
  ((durtot :initform 1/4)
   (points :initform 4 )
   (beams-num :initform 4 )
   (stemdir :initform "up")
   (propre-group :initform nil)
   (bigchord :initform nil)
   (stemhigh :initform 1)
   (grap-grace-notes :initform nil)))


;-----------------------------------------

(defmethod grap-ryth-chord-p  ((self grap-ryth-chord)) t)
(defmethod grap-ryth-chord-p  ((self t)) nil)

(defmethod make-graph-ryth-obj ((self chord) top staffsys linespace scale sel pere durtot &optional ryth)
  (let* ((thenotes (sort (copy-list (inside self)) '< :key 'midic))
         (onlyhead (note-head-and-points durtot))  ;(onlyhead (/ (second ryth) (first ryth))))
         (points (second onlyhead))
         (onlyhead (first onlyhead))
         (beams (get-number-of-beams durtot)) 
         (beams-num (if (listp beams) (car beams) beams))
         (zigzag-list (make-alt-zig-zag self scale))
         (note-head-list (make-chord-zig-zag self scale))
         (new-chr (make-instance 'grap-ryth-chord
                    :reference self
                    :parent pere
                    :durtot durtot
                    :stem ;(and 
                           (not (or (listp onlyhead) (equal onlyhead (head-4)) (equal onlyhead (head-8)) 
                                    (equal onlyhead (head-2)) (equal onlyhead (head-1))))
                           ;(round (* 3 linespace))) ;;;; JB: stem must be a size for draw-object....??
                    :selected (member self sel :test 'equal)))
         (maxw 0) )
    (when (listp  onlyhead)
      (setf (bigchord new-chr) (car onlyhead))
      (setf onlyhead (head-8)))
    (setf (inside new-chr)
          (loop for item in thenotes
                for pos in note-head-list
                for i = 0 then (+ i 1)
                collect
                (let ((notegrap (make-graph-ryth-obj item top staffsys linespace scale sel new-chr durtot ryth))
                      (alt-char (get-alt-char item scale (armure staffsys)))
                      notew)
                  (setf (delta-head notegrap) pos)
                  (setf (points notegrap) points)
                  (setf (headchar notegrap) onlyhead)
                  (when alt-char
                    (setf (alt-char notegrap) alt-char))
                  (when (natural-alt-char notegrap)
                    (setf (alteration notegrap) (correct-alteration notegrap (pop zigzag-list))))
                  (setf notew (round (* 2 (max (+ (* linespace points) (* linespace pos))
                                               (* linespace (if (alteration notegrap) (* -1 (- (alteration notegrap) 1)) 0))))))
                  (setf (rectangle notegrap) (list 0 0 notew (round linespace)))
                  (setf (nth 0 (main-point notegrap)) (round (* linespace pos)))
                  (setf maxw (max maxw notew))
                  notegrap)))
    
    ;=======  grace-notes
    (unless (graces? pere)
      (when (gnotes self)
        (setf (grap-grace-notes new-chr)
              (make-graces-from-list (gnotes self) top staffsys linespace scale sel pere new-chr))))
    
    (setf (beams-num new-chr) beams-num)
    (setf (propre-group new-chr) (if (listp beams) (second beams)))
    (when (and (stem new-chr) (not (group-p (parent self))))
      (setf (stemdir new-chr) (chord-direction new-chr (midicenter staffsys)))
      (setf (stemhigh new-chr) (round (* 3 linespace))))
    
    ;======== grace notes
    (when  (grap-grace-notes new-chr) 
      (set-graces-dir-after (grap-grace-notes new-chr) new-chr staffsys linespace))
    
    (setf (rectangle new-chr)  (list 0 0 maxw 0))
    (make-graphic-extras new-chr)
    (if (gnotes self)
        (list (grap-grace-notes new-chr) new-chr)
      new-chr)))



(defmethod chord-direction ((self grap-ryth-chord) staff-center)
   (let* ((thenotes (Lmidic (reference self)))
          (thenotes (sort thenotes '<))
          (moyen (round (+ (car (last thenotes)) (car thenotes) ) 2)))
     (cond 
      ((equal *chord-stem-dir* "up") "up")
      ((equal *chord-stem-dir* "down") "dw")
      (t (if (< moyen (* staff-center 100)) "up" "dw"))
      )
     ))

  

(defmethod get-edit-param ((self scorepanel) param)
  (get-edit-param (editor self) param))

(defmethod get-edit-param ((self miniview) param)
  (get-edit-param (object (om-view-container self)) param))


(defmethod draw-object-ryth ((self grap-ryth-chord) view x y zoom minx maxx miny maxy slot size linear? staff chnote)
  (om-with-fg-color nil (mus-color (reference self))
    (let* ((dir (stemdir self))
           (thenotes (copy-list (inside self)))
           (offsets (and (scorepanel-p view) (get-edit-param view 'mode) (= (get-edit-param view 'mode) 4))))
      (loop for item in thenotes do
            (if offsets
                ;;; show offsets
                (draw-object-ryth item view (+ x (* zoom (offset (reference item)))) y zoom minx maxx miny maxy slot size linear? staff chnote)
              ;;; not show
              (draw-object-ryth item view x y zoom minx maxx miny maxy slot size linear? staff chnote)
              ))
      (collect-rectangles self)
      (when (bigchord self) 
        (om-with-font (om-make-font *signs-font* (round size 1.6))  ;a faire
                      (om-draw-string  (+ (car (rectangle self)) (round size 7)) 
                                       (+ (round size 4) (fourth (rectangle self))) 
                                       (format nil "~D" (bigchord self)))))
      (when (figure-? self) 
        (when (stem self)
          (draw-chord-beams self x y zoom (beams-num self) dir size)
          ))
      (draw-extras self view size staff zoom))
    (when *om-tonalite*
      (draw-chiffrage self x y zoom size))))

(defmethod draw-chord-beams ((self grap-ryth-chord) x0 y0 zoom numbeams  dir size)
   (when (x self) ;; security...
     #+win32 (setf x0 (+ x0 2))
     (let* ((domaine (om+ y0 (get-min-max self)))
          (taille (round (max (+ (/ size 4) (* (- numbeams 1) (/ size 3))) (* size 7/8)))) 
          (yfin  (if (string-equal dir "up") 
                   (- (car domaine)  taille)
                   (+ (second domaine)  taille)))
          (ystart (if (string-equal dir "up") (second domaine) (car domaine)))
          (xpos (if (string-equal dir "up") 
                  (round (+  x0 (/ size 3.5) (* zoom (x self))))
                  (round (+  x0  (* zoom (x self)))))))
     (when (propre-group self)
       (draw-propre-group  xpos ystart (chif2sstr (propre-group self)) (selected self) dir size))
     (draw-stem-no-group  xpos (selected self)  ystart  yfin)
     (loop for i from 0 to (- numbeams 1) do
           (cond 
            ((equal *chord-stem-dir* "up") (draw-beam-string  xpos (round (+ (+ yfin (* 1/4 size)) (* 3/12 i size))) (beam-up) (selected self)))
            ((equal *chord-stem-dir* "down") (draw-beam-string  xpos (round (- yfin (* 3/14 i size))) (beam-dwn) (selected self)))
            (t (if  (string-equal dir "up")
                   (draw-beam-string  xpos (round (+ (+ yfin (* 1/4 size)) (* 3/12 i size))) (beam-up) (selected self))
                 (draw-beam-string  xpos (round (- yfin (* 3/14 i size))) (beam-dwn) (selected self))
                 )))
              ))))



(defun draw-propre-group (x y str sel dir size)
   " x (left) y (top) str (string) sel (selected?)"
   (if  (string-equal dir "up")
       (progn
         (om-draw-line (- x (round size 3.5)) (+ y (round size 4)) (- x (round size 3.5)) (+ y (round size 3)))
         (om-draw-line (- x (round size 3.5)) (+ y (round size 3)) (- x (round size 10)) (+ y (round size 3)))
         (om-draw-string (- x (round size 10)) (+ y (round size 2)) str))
       (progn
         (progn
         (om-draw-line x (- y (round size 4)) x (- y (round size 3)))
         (om-draw-line x (- y (round size 3)) (+ x (round size 4.5)) (- y (round size 3)))
         (om-draw-string (+ x (round size 4)) (- y (round size 5)) str)))))

(defun draw-beam-string (x y str sel)
   " x (left) y (top) str (string) sel (selected?)"
   (om-draw-string x y str))  

(defun draw-beam (x y w h sel)
  (om-fill-rect x y w h))

(defun draw-stem-no-group (x sel ystart yfin)
   " x (x pos in pixel)  sel (if chord is selected) ystart (debut de la line) yfin (fin de la line)"
   (om-draw-line x ystart x yfin))


(defmethod get-min-max ((self grap-ryth-chord))
   "Get the min and max y note position in pixels"
   (let* ((thenotes (copy-list (inside self)))
          (thenotes (sort thenotes '< :key 'y))
          (y-min (y (car thenotes)))
          (y-max (y   (car (last thenotes)))))
     (list y-min y-max)))

;=========================================


;=========================================
(defclas grap-group (grap-container)  
   ((durtot :initform 1/4)
    (numdenom :initform nil)
    (chiflevel :initform nil)
    (dirgroup :initform nil)))


;----Main
(defmethod make-graph-ryth-obj ((self group)   top staffsys linespace  scale sel pere durtot &optional ryth)
   (let* ((group-ratio (get-group-ratio self))
          (num (or group-ratio (extent self)))
          (denom (find-denom num durtot))
          (num (if (listp denom) (car denom) num))
          (denom (if (listp denom) (second denom) denom))
          (unite (/ durtot denom))
          (sympli (/ num denom))
          new-group direstart)
     
     (setf new-group (make-instance 'grap-group
                       :reference self
                       :parent pere))
     
     (setf (numdenom new-group) (cond
                                 ((not group-ratio) nil)
                                 ((= sympli 1) nil)
                                 (t  (reduce-num-den (list num denom)))))   ;;; kh 10/2016 add reduce-num-den
     
     (setf (inside new-group) (flat ;;; FLAT or not flat ?
                               (loop for item in (inside self) 
                                    for i = 0 then (+ i 1)
                                    collect
                                    (let ((newchord (make-graph-ryth-obj 
                                                     item top staffsys linespace  scale sel new-group 
                                                     (if (not group-ratio) 
                                                                           
                                                         (let* ((dur-obj (/ (/ (extent item) (qvalue item)) 
                                                                            (/ (extent self) (qvalue self)))))
                                                           (* dur-obj durtot))
                                                                           
                                                       (let* ((operation (/ (/ (extent item) (qvalue item)) 
                                                                            (/ (extent self) (qvalue self))))
                                                              (dur-obj (numerator operation)))
                                                         (setf dur-obj (* dur-obj (/ num (denominator operation))))
                                                         (* dur-obj unite))
                                                       )
                                                    (unless (atom (second ryth))                     
                                                     (list (/ (car (second ryth)) (first ryth))
                                                           (nth i 
                                                                ;;; dirty fix when 0 (grace notes) are misplaced in the tree..
                                                                (remove 0
                                                                        (cadr (second ryth)))))))))
                                      newchord))
                               )
           )
     (when (numdenom new-group)
       (setf (chiflevel new-group) (calcule-chiff-level new-group)))
     (when (figure-? new-group)
       (setf direstart (calcule-dir-et-start new-group (midicenter staffsys)))
       (set-dir-and-high new-group (car direstart) linespace)
       ;;; grace notes
       (loop for item in (get-chord&rest-not-graces new-group) do
             (when  (grap-grace-notes item)
               (set-graces-dir-after (grap-grace-notes item) item staffsys linespace)))
       )
     (make-graphic-extras new-group)
     new-group))

(defmethod set-dir-and-high ((self grap-group) dir linespace)
   (setf (dirgroup self) dir)
   (loop for item in (inside self) do
         (set-dir-and-high item dir linespace)))


(defmethod set-dir-and-high ((self grap-ryth-chord) dir linespace)
   (setf (stemdir self)  dir)
   (setf (stemhigh self) (round (max (* 3 linespace) (+ (* 2 linespace) (* (/ (beams-num self) 2)  linespace))))))

(defmethod set-dir-and-high ((self grap-rest) dir linespace)
   (setf (stemdir self)  dir)
   (setf (rectangle self) (list (first (rectangle self)) (second (rectangle self)) 
                                (third (rectangle self)) (round (* 2 linespace)))))

(defmethod draw-object-ryth ((self grap-group) view x y zoom minx maxx miny maxy slot size linear?  staff chnote)
   (om-without-interrupts  
    (call-next-method)
    (collect-rectangles self))
   (setf x (+ x 1))
   (om-with-fg-color nil (mus-color (reference self))
     (let ((dire (dirgroup self)))
       (when (figure-? self)
         (group-draw-stems self dire (- x 1) y (rectangle self) zoom size)
         (draw-beams-note-in-group self dire x -1 (rectangle self) zoom size)
         (draw-num-denom-s self x size (rectangle self)))))
   (draw-extras self view size staff zoom))


(defmethod draw-num-denom-s ((self t) x size recttop) t)

(defmethod draw-num-denom-s ((self grap-group) x size recttop)
  (let ((dire (dirgroup self)) deltachif top)
    (when (numdenom self)
      (if (string= dire "up")
        (progn
          (setf deltachif (* -1 (- (chiflevel self) 1) (round size 2)))
          (setf top (- (second recttop) (round size 16))))
        (progn
          (setf deltachif (* (- (chiflevel self) 1) (round size 2)))
          (setf top (+ (fourth recttop) (round size 16)))))
      (draw-num-denom  (round (+ deltachif top)) (numdenom self)
                       (car (rectangle self)) 
                       (round (third (rectangle self))) size dire)))
  (loop for item in (inside self) do (draw-num-denom-s item x size recttop)))



(defmethod get-atoms-in-group ((self grap-chord)) (list self))

(defmethod get-atoms-in-group ((self grap-group))
  (loop for item in (inside self)
        append (get-atoms-in-group item)))

(defmethod get-atoms-in-group ((self grap-rest)) (list self))

(defun set-shared-from-prev (prev-atom cur-atom)
  (if (or (last-of-group? prev-atom) (first-of-group? cur-atom))  
    (min 1 (beams-num prev-atom) (beams-num cur-atom))
    (min (beams-num prev-atom) (beams-num cur-atom))))

(defun draw-court-beams (cur-atom propres-beams dir x y shared-beams rect zoom size)
   (draw-n-court-beams  cur-atom propres-beams
                        dir x (if  (string-equal dir "up")
                                (+ y (* shared-beams (inter-beam-space size)))
                                (- y (* shared-beams (inter-beam-space size))))
                        rect zoom size))


(defmethod draw-beams-note-in-group ((self grap-group) dir x y rect zoom size)
  #+(or win32 linux) (setf x (+ x 1))
  (let ((atoms (get-atoms-in-group self)))
    (loop for i from 0 to (- (length atoms) 1) do
          (let* ((cur-atom (nth i atoms))
                 (next-atom (nth (+ i 1) atoms))
                 (prev-atom (unless (zerop i) (nth (- i 1) atoms)))
                 ;; local: two editors may draw at the same time
                 shared-beams propres-beams)
            (cond
             ((or (= i 0) (first-of-group? cur-atom))
              (setf shared-beams (if next-atom (set-shared-from-prev cur-atom next-atom) 0))
              (setf propres-beams (- (beams-num cur-atom) shared-beams))
              (when (and next-atom (x next-atom) (x cur-atom))
                (draw-n-long-beams  cur-atom shared-beams dir x (ceiling (* zoom  (- (x next-atom) (x cur-atom))))  y rect zoom size))
              (draw-court-beams cur-atom propres-beams dir x y shared-beams rect zoom size))
             ((= i (- (length atoms) 1))
              (setf shared-beams (if prev-atom (set-shared-from-prev prev-atom cur-atom) 0))
              (setf propres-beams (- (beams-num cur-atom) shared-beams))
              (draw-court-beams cur-atom propres-beams dir (- x (* size 1/4)) y shared-beams rect zoom size))
             (t
              (cond 
               ((or (last-of-group? cur-atom) (first-of-group? next-atom)) 
                (setf shared-beams (if prev-atom (set-shared-from-prev prev-atom cur-atom) 0))
                (setf propres-beams (- (beams-num cur-atom) shared-beams))
                (draw-court-beams cur-atom propres-beams dir (- x (* size 1/4)) y shared-beams rect zoom size)
                (setf shared-beams (min 1 (beams-num next-atom) (beams-num cur-atom)))
                (when (and (x next-atom) (x cur-atom))
                  (draw-n-long-beams cur-atom shared-beams dir x (ceiling (* zoom  (- (x next-atom) (x cur-atom)))) y rect zoom size)))              
               (t
                (setf shared-beams (if next-atom (set-shared-from-prev cur-atom next-atom) 0))
                (setf propres-beams (- (beams-num cur-atom) shared-beams))
                (when (and (x next-atom) (x cur-atom))
                  (draw-n-long-beams  cur-atom shared-beams  
                                      dir x  (ceiling (* zoom  (-  (x next-atom) (x cur-atom) )))  y rect zoom size))
                (if (and (<= (beams-num next-atom) (beams-num prev-atom)) (not (last-of-group? prev-atom))) 
                  (draw-court-beams cur-atom propres-beams dir (- x (* size 1/4)) y shared-beams rect zoom size)
                  (draw-court-beams cur-atom propres-beams dir x y shared-beams rect zoom size)
                  )))))))))



;==================================
(defun inter-beam-space (size)
   (+ 1 (round (* 3 (/ size 16 )))))

(defun drawNlong-beams (self n dir x sizex y rect zoom size)
   (let* ((ygroup (+ y (if (string-equal dir "up") (second rect) (fourth rect) )))
          (xpos (if (string-equal dir "up")
                  (round (+  x (/ size 3.5) (* zoom (x self))))
                  (round (+  x  (* zoom (x self))))))
          (spacesize (inter-beam-space size)))
     (loop for i from 0 to (- n 1) do
           (if  (string-equal dir "up")
             (draw-beam    xpos (+ ygroup (* spacesize i))
                           sizex (round size 8) (selected self))
             (draw-beam  xpos (- ygroup (* spacesize i))
                         sizex (round size 8) (selected self))))))

(defmethod draw-n-long-beams ((self grap-ryth-chord) n dir x sizex y rect zoom size)
   (drawNlong-beams self n dir x sizex y rect zoom size))

(defmethod draw-n-long-beams ((self grap-rest) n dir x sizex y rect zoom size)
   (drawNlong-beams self n dir x sizex y rect zoom size))

;==================================
(defun drawNcourt-beams (self n dir x y rect zoom size)
  (when (x self)
    (let* ((ygroup (+ y (if (string-equal dir "up") (second rect) (fourth rect) )))
           (xpos (if (string-equal dir "up")
                     (round (+  x (/ size 3.5) (* zoom (x self))))
                   (round (+  x  (* zoom (x self))))))
           (spacesize (inter-beam-space size)))
     
     (loop for i from 0 to (- n 1) do
           (if  (string-equal dir "up")
             (draw-beam  xpos (+ ygroup (* spacesize i))
                         (round (* size 1/4)) (round size 8) (selected self))
             (draw-beam xpos (- ygroup (* spacesize i))
                         (1+ (ceiling (* size 1/4))) 
                         (round size 8) (selected self)))))))


(defmethod draw-n-court-beams ((self grap-rest) n dir x y rect zoom size)
   (drawNcourt-beams self n dir x y rect zoom size))

(defmethod draw-n-court-beams ((self grap-ryth-chord) n dir x y rect zoom size)
   (drawNcourt-beams self n dir x y rect zoom size))


(defmethod group-draw-beams ((self grap-ryth-chord) dir x  y rect zoom size)
   (let* ((ygroup (+ y (if (string-equal dir "up") (second rect) (fourth rect) )))
          (xpos (if (string-equal dir "up")
                  (round (+  x (/ (* size 8) 3.5) (* zoom (x self))))
                  (round (+  x  (* zoom (x self)))))
                ))
     (loop for i from 0 to (- (beams-num self) 1) do
           (if  (string-equal dir "up")
             (draw-beam  xpos (+ ygroup (round (* 3/2 i size)))
                         (round (* size 10/5)) size (selected self))
             (draw-beam  xpos (- ygroup (round (* 3/2 i size)))
                         (round (* size 10/5)) size (selected self))))))


(defmethod group-draw-stems ((self t) dir x y rect zoom size) t)
(defmethod group-draw-stems ((self grap-group) dir x y rect zoom size)
   (loop for item in (inside self) do
         (group-draw-stems item dir x y rect zoom size)))

(defmethod group-draw-stems ((self grap-ryth-chord) dir x y rect zoom size)
  ""
  (when (and (stem self) (x self))
    (let* ((note-min-max (om+ y (get-min-max self)))
           (ystart (if (string-equal dir "up") (second note-min-max) (first note-min-max)))
           (ygroup (if (string-equal dir "up") (second rect) (fourth rect) )))
      (setf y 0)
      #+(or linux win32) (setf x (+ x 2))
      (draw-stem-no-group (if (string-equal dir "up") 
                              (round (+  x (/ size 3.5) (* zoom (x self))))
                            (round (+  x (* zoom (x self))))) 
                          (selected self)
                          (+ y ystart)
                          (+ y ygroup)))))

(defmethod group-draw-stems ((self grap-rest) dir x y rect zoom size)
   ""
   (let* ((ystart (if (string-equal dir "up") (if (>= (beams-num self) 1) 
                                                (+ (second (rectangle self)) (round (* (- (fourth (rectangle self)) 
                                                                                          (second (rectangle self))) 0.4)))
                                                (second (rectangle self))) 
                      (if (>= (beams-num self) 1) 
                        (- (fourth (rectangle self)) (round (* (- (fourth (rectangle self)) 
                                                                  (second (rectangle self))) 0.4)))
                        (fourth (rectangle self)))))
          (ygroup (if (string-equal dir "up") (second rect) (fourth rect) )))
     (draw-stem-no-group  (if (string-equal dir "up") 
                            (round (+  x (/ size 3.5) (* zoom (x self))))
                            (round (+  x (* zoom (x self))))) 
                          (selected self) 
                          ystart
                          ygroup)))

(defmethod group-draw-stems ((self grap-rest) dir x y rect zoom size)
   ""
   (let* ((ystart (if (string-equal dir "up") (second (rectangle self)) (fourth (rectangle self))))
          (ygroup (if (string-equal dir "up") (second rect) (fourth rect) )))
     (draw-stem-no-group  (if (string-equal dir "up") 
                            (round (+  x (/ size 3.5) (* zoom (x self))))
                            (round (+  x  (* zoom (x self))))) 
                          (selected self) 
                          ystart
                          ygroup)))


;-----Others
;Calcule la profondeur du num and dem d'un group
(defmethod calcule-chiff-level ((self t)) 0)

(defmethod calcule-chiff-level ((self grap-group))
  (+ (if (numdenom self) 1 0) 
     (loop for item in (inside self)
           maximize (calcule-chiff-level item))))


;;Direction ("up" or "dw") and start (in midic) of the group
(defmethod calcule-dir-et-start ((self grap-group) midicenter)
  (let ((notes (get-graph-type-obj self 'grap-note)) )
    (if notes
        (let ((aux 0) (max 0) (min 100000))
          (loop for item in notes do
                (let ((midic (round (midic (reference item)) 100)))
                  (setf aux (+ aux midic))
                  (setf min (min min midic))
                  (setf max (max max midic))))
          (setf aux (round aux (length notes)))
          (cond 
           ((equal *chord-stem-dir* "up") (list "up" max ))
           ((equal *chord-stem-dir* "down") (list "dw"  min ))
           (t (if (< aux midicenter)
                  (list "up" max ) (list "dw"  min )))))
      (list "up" 60 ))))


#|
;get the start y position (in pixels) of the root group
(defmethod get-most-group-start ((self t)) nil)

(defmethod get-most-group-start ((self grap-group)) 
   (if (figure-? self)
     self;(third (rectangle self))
     (get-most-group-start (parent self))))
|#



;-------------------DRAW----------------------

(defun draw-num-denom (y numdenom x x1 size dir)
 (let* ((ls (round size 4))
        (str (if (listp numdenom)
                 (if (is-binaire? (/ 1 (second numdenom)))
                     (format nil " ~D " (car numdenom) )
                   (format nil "~D:~D" (car numdenom) (second numdenom)))
               (format nil " ~D " numdenom)))   ;(chif2sstr numdenom))
        (strspace (get-name-size str (get-font-to-draw 5)))
        (xm (- (+ x (/ (- x1 x) 2)) (/ strspace 2))))
   (om-with-font (get-font-to-draw 5)
                 (if (string= dir "up")
                     (progn
                       (om-draw-line  x (- y (round ls 4)) x (- y ls))
                       (om-draw-line  x (- y ls) (max x xm) (- y ls))
                       (om-draw-line  (min x1 (- (+ xm  strspace ) ls)) (- y ls) x1 (- y ls))
                       (om-draw-string xm  (- y (round ls 2)) str)  
                       (om-draw-line  x1 (- y ls) x1 (- y (round ls 4))))
                   (progn
                     (om-draw-line  x (+ y (round ls 4)) x (+ y ls))
                     (om-draw-line  x (+ y ls) (max x xm) (+ y ls))
                     (om-draw-line  (min (- (+ xm  strspace ) ls) x1) (+ y ls) x1 (+ y ls))
                     (om-draw-string xm  (+ y ls ls) str) 
                     (om-draw-line  x1 (+ y ls) x1 (+ y (round ls 4))))))))



;-----------------------
;for spacing
;-----------------------

(defmethod measures-first ((a grap-measure) b)  t)
(defmethod measures-first ((a t) b) nil)

  
(defun put-maxdur (list dur)
  (loop for item in list
        collect (append item (list dur))))

(defmethod get-temporal-objects ((self t)) nil)

(defmethod get-temporal-objects ((self grap-container))
  (sort (collect-temporal-objects self (reference self)) '< :key 'car ))

(defmethod collect-temporal-objects ((self grap-container) father)
   (loop for item in (inside self)
         append (collect-temporal-objects item father)))

;(defmethod collect-temporal-objects ((self grap-chord) father)
;   (list (list (offset->ms (reference self) father) self)))

(defmethod collect-temporal-objects ((self grap-chord) father)
  (if (or (and (typep (reference self) 'grace-chord)
           (typep (parent self) 'g-grap-grace-notes))
          (typep self 's-grap-grace-notes))
      (list (list (get-grace-offset self father) self))
    (list (list (graphic-onset self father) self))))

(defmethod collect-temporal-objects ((self grap-rest) father)
   (list (list (graphic-onset self father) self)))

(defmethod collect-temporal-objects ((self grap-measure) father)
   (cons (list (graphic-onset self father) self)
         (loop for item in (inside self)
               append (collect-temporal-objects item father))))


;---------------------------
;a list of list of objects having the same onset
(defun group-space-objects (list)
  (let (last temp rep)
    (loop for item in list do
          (if (equal last (car item))
              (push item temp)
            (progn
              (when temp
                (push (reverse temp) rep))
              (setf last (car item))
              (setf temp (list item)))))
    (when temp
      (push (reverse temp) rep))
    (reverse rep)))

(defmethod space-objects ((self t) size ) t)

(defmethod space-objects ((self grap-measure) size ) 
  (do-space-objects (get-temporal-objects self) size))

(defmethod space-objects ((self grap-voice) size ) 
  (do-space-objects (get-temporal-objects self) size))

(defmethod space-objects ((self grap-poly) size ) 
  (do-space-objects (get-temporal-objects self) size))

(defun do-space-objects (list  size)
  ;; walk packets pairwise instead of (nth i packet-list): linear, not quadratic
  (let ((packet-list  (group-space-objects list))
        (count 0))
    (loop for (packet next) on packet-list do
          (let ((nextdur (if (caar next)
                             (- (caar next) (caar packet))
                           2000)))
            (setf count (space-packet packet count nextdur size))))))

;for each class
(defmethod do-space-object ((self grap-measure) count maxpixelclef maxpixelmeasure maxpixelgraces maxpixelsize size)
  (setf (main-point self) (list (+ count maxpixelclef) (second (main-point self)))))


(defmethod do-space-object ((self grap-chord)  count maxpixelclef maxpixelmeasure maxpixelgraces maxpixelsize size)
  (setf (main-point self) (list (+ count maxpixelmeasure maxpixelclef maxpixelgraces) (second (main-point self))))
  (loop for item in (inside self) do
      ;  (setf (main-point item) (list (+ count (first (main-point item)) maxpixelclef maxpixelmeasure maxpixelgraces) (second (main-point item))))
        (setf (main-point item) (list (+ count maxpixelclef maxpixelmeasure maxpixelgraces (car (main-point item))) (second (main-point item))))))

(defmethod do-space-object ((self grap-ryth-chord)  count  maxpixelclef maxpixelmeasure maxpixelgraces maxpixelsize size)
  (setf (main-point self) (list (+ count  maxpixelclef maxpixelmeasure maxpixelgraces) (second (main-point self))))
  (loop for item in (inside self) do
        ;(setf (main-point item) (list (+ count (first (main-point item)) maxpixelclef maxpixelmeasure maxpixelgraces) (second (main-point item))))
        (setf (main-point item) (list (+ count  maxpixelclef maxpixelmeasure maxpixelgraces (car (main-point item))) (second (main-point item)))))
  (when (grap-grace-notes self) 
    (set-main-point (grap-grace-notes self) count)))

(defmethod do-space-object ((self grap-rest)  count maxpixelclef maxpixelmeasure maxpixelgraces maxpixelsize size)
  (setf (main-point self) (list (+ count  maxpixelclef maxpixelmeasure maxpixelgraces) (second (main-point self))))
  (when (grap-grace-notes self) 
    (set-main-point (grap-grace-notes self) count)))

;-----------
;return (list (pixels for key) (pixels for signature) (pixel taked by grace notes ou others) (pixel taked by the object))
(defmethod space-size&offset ((self grap-measure) size) 
  (list (if (first-of-group? self) 0 (round size 2)) (get-chiffrage-space self size) 0 (round size 2)))

(defmethod space-size&offset ((self grap-chord) size) 
  (let ( minalteration maxhead ) 
    (setf minalteration 
          (loop for item in (inside self) maximize 
                (if (alteration item) (abs (* (- (alteration item) 1) (/ size 3))) 0)))
    (setf maxhead 
          (loop for item in (inside self) maximize 
                (if (delta-head item) (* (/ size 4) (delta-head item)) 0)))
    (list 0 0  minalteration maxhead)))


(defmethod space-size&offset ((self grap-ryth-chord) size)
  (let ((gspace 0)
        minalteration maxhead ) 
    (setf minalteration 
          (loop for item in (inside self) maximize 
                (if (alteration item) (abs (* (- (alteration item) 1) (/ size 3))) 0)))
    (setf maxhead 
          (loop for item in (inside self) maximize 
                (if (delta-head item) (* (/ size 4) (delta-head item)) 0)))
    (when (points (car (inside self)))
      (setf maxhead (+ maxhead (*  (+ 1 (points (car (inside self))))  (/ size 2)))))
    (when (grap-grace-notes self) 
      (setf gspace (grace-notes-space (grap-grace-notes self) size)))
    (list 0 0 (+ gspace minalteration) maxhead))) 

(defmethod space-size&offset ((self grap-rest) size) 
 (let ((gspace 0))
   (when (grap-grace-notes self) 
     (setf gspace (grace-notes-space (grap-grace-notes self) size)))
   (list 0 0 gspace (third (rectangle self)))))

(defmethod space-size&offset ((self t) size)  (list 0 0 0 (round size 4))) 
 

;----------------------

(defun space-packet (list count nextdur size)
  (let ((pack (sort list 'measures-first :key 'second))
        (maxpixelclef 0)
        (maxpixelmeasure 0) 
        (maxpixelgraces 0) 
        (maxpixelsize 0))
    (loop for item in pack do 
          (let* ((info (space-size&offset (second item) size)))
            (setf maxpixelclef (max maxpixelclef (first info)))
            (setf maxpixelmeasure (max maxpixelmeasure (second info)))
            (setf maxpixelgraces (max maxpixelgraces (third info)))
            (setf maxpixelsize (max maxpixelsize (fourth info) (round size 4)))))
    (loop for item in pack do
          (do-space-object (second item) count maxpixelclef maxpixelmeasure maxpixelgraces maxpixelsize size))
    (+ count maxpixelclef maxpixelmeasure maxpixelgraces (max maxpixelsize  (round size 4) (* size (ryhtm2pixels nextdur))))
    ))

;===============
 
(defmethod collect-bpftime-objects ((self grap-container) father size)
   (loop for item in (inside self)
         append (collect-bpftime-objects item father size)))

(defmethod collect-bpftime-objects ((self grap-rest) father size)
   (list (list (graphic-onset self father) (car (main-point self)))))

(defmethod collect-bpftime-objects ((self grap-ryth-chord) father size)
   (list (list (graphic-onset self father) (car (main-point self)))))

(defmethod collect-bpftime-objects ((self grap-chord) father size)
   (list (list (graphic-onset self father)  (car (main-point self)))))

(defmethod collect-bpftime-objects ((self grap-measure) father size)
   (loop for item in (inside self)
         append (collect-bpftime-objects item father (car (main-point item)))))

;===============

(defvar *factor-spacing* 3/2)

(defun ryhtm2pixels (ms)
  (max 0.25 (expt *factor-spacing* (log (/ ms 1000) 2))))


;===============measure is i

;------before a measure
(defmethod space-girl ((obji+1 grap-measure) (onseti+1 integer) (obji grap-measure) (onseti integer) count size maxdur) 
   (setf (main-point obji) (list count (second (main-point obji))))
   count)

;------before a chord or a rest
(defmethod space-girl ((obji+1 t) (onseti+1 integer) (obji grap-measure) (onseti integer) count size maxdur) 
   (setf (main-point obji) (list count (second (main-point obji))))
   (+ count (round size 4) (get-chiffrage-space obji size )))

;===============chord is i
;------last element
(defmethod space-girl ((obji+1 null) onseti+1 (obji grap-ryth-chord)  onseti  count size maxdur)
  (setf (main-point obji) (list (+ count  maxdur) (second (main-point obji))))
  (loop for item in (inside obji) do
        (setf (main-point item) (list (+ count (first (main-point item))  maxdur) (second (main-point item)))))
  (+ count  size ))

;------before a measure
(defmethod space-girl ((obji+1 grap-measure) (onseti+1 integer) (obji grap-ryth-chord) (onseti integer) count size maxdur) 
   (setf (main-point obji) (list (+ count  maxdur) (second (main-point obji))))
   (loop for item in (inside obji) do
         (setf (main-point item) (list (+ count (first (main-point item)) maxdur ) (second (main-point item))))
         )
   (if (zerop (- onseti+1 onseti))
     (+ count  (round size 2)) 
     (+ count (* maxdur 2)  (round (* size (ryhtm2pixels (- onseti+1 onseti)))) (round size 4))))

;------before a chord or a rest
(defmethod space-girl ((obji+1 t) (onseti+1 integer) (obji grap-ryth-chord) (onseti integer) count size maxdur) 
   (setf (main-point obji) (list (+ count  maxdur) (second (main-point obji))))
   (loop for item in (inside obji) do
         (setf (main-point item) (list (+ count (first (main-point item)) maxdur ) (second (main-point item)))))
   (if (zerop (- onseti+1 onseti))
     count
     (+ count (* maxdur 2) (round (* size (ryhtm2pixels (- onseti+1 onseti)))) (round size 4))))


;===============rest is i
;------last element
(defmethod space-girl ((obji+1 null) onseti+1 (obji grap-rest)  onseti  count size maxdur)
  (setf (main-point obji) (list (+ count  maxdur) (second (main-point obji))))
  (+ count  size ))

;------before a measure
(defmethod space-girl ((obji+1 grap-measure) (onseti+1 integer) (obji grap-rest) (onseti integer) count size maxdur) 
   (setf (main-point obji) (list (+ count  maxdur) (second (main-point obji))))
   (if (zerop (- onseti+1 onseti))
     (+ count  (round size 2)) ;maxnotedur pero sin decalar
     (+ count (* maxdur 2)  (round (* size (ryhtm2pixels (- onseti+1 onseti)))) (round size 4))))

;------before a chord or a rest
(defmethod space-girl ((obji+1 t) (onseti+1 integer) (obji grap-rest) (onseti integer) count size maxdur) 
   (setf (main-point obji) (list (+ count  maxdur) (second (main-point obji))))
   (if (zerop (- onseti+1 onseti))
     count
     (+ count (* maxdur 2) (round (* size (ryhtm2pixels (- onseti+1 onseti)))) (round size 4))))



;==================================================================================

(defmethod space-size ((self grap-measure)) 0) 

(defmethod space-size ((self grap-ryth-chord)) 
   (loop for item in (inside self) maximize  (third (rectangle item))))

(defmethod space-size ((self grap-rest))   (third (rectangle self)) )

(defmethod space-size ((self t) ) 0)     


;==================================================================================
;setting bounds

(defmethod collect-rectangles ((self grap-container) )
   (let ((rect (loop for item in (inside self) 
                     maximize (fourth (rectangle item)) into y1
                     maximize (third (rectangle item)) into x1
                     minimize (first (rectangle item)) into x
                     minimize (second (rectangle item)) into y
                     finally (return (list x y x1 y1)))))
     (setf (rectangle self) rect)))


(defmethod collect-rectangles ((self grap-chord))
   (let ((rect (loop for item in (inside self) 
                     maximize (fourth (rectangle item)) into y1
                     maximize (third (rectangle item)) into x1
                     minimize (first (rectangle item)) into x
                     minimize (second (rectangle item)) into y
                     finally (return (list x y x1 y1)))))
     (if (stem self)
         (if (plusp (stem self))
             (setf (rectangle self) (list (car rect) (- (second rect) (stem self)) (third rect) (fourth rect)))
           (setf (rectangle self) (list (car rect) (second rect) (third rect) (- (second rect) (stem self)))))
       (setf (rectangle self) (list (car rect) (second rect)  (third rect) (fourth rect))))))


(defmethod collect-rectangles ((self grap-ryth-chord))
   (let ((rect (loop for item in (inside self) 
                     maximize (fourth (rectangle item)) into y1
                     maximize (third (rectangle item)) into x1
                     minimize (first (rectangle item)) into x
                     minimize (second (rectangle item)) into y
                     finally (return (list x y x1 y1)))))
     (if (string-equal (stemdir self) "up")
       (setf (rectangle self) (list (car rect) (- (second rect) (stemhigh self)) (third rect) (fourth rect)))
       (setf (rectangle self) (list (car rect) (second rect) (third rect) (+ (fourth rect) (stemhigh self))))
       )))

(defmethod collect-rectangles ((self grap-rest)) (rectangle self) )

(defmethod collect-rectangles ((self grap-ryth-note)) (rectangle self) )

(defmethod collect-rectangles ((self grap-note))  (rectangle self) )



;--------------------------------------

(defun only-rest-p (list ) 
   (let ((rep t))
     (loop for item in list
           while rep do
           (unless (is-rest-? item) (setf rep nil)))
     rep))



(defmethod move-silence-in-group ((self grap-group))
   (let ((atoms (get-atoms-in-group self))
         (dir (dirgroup self))
         moyen)
     (unless (only-rest-p atoms)
       (setf moyen (loop for item in atoms
                         when (not (is-rest-? item)) 
                         maximize (if (string-equal dir "up") (fourth (rectangle item)) (second (rectangle item))) into ymin
                         when (not (is-rest-? item)) 
                         minimize (if (string-equal dir "up") (fourth (rectangle item)) (second (rectangle item))) into ymax
                         finally (return (list ymin ymax))))
       (when moyen 
         (setf moyen (+ (min (car moyen) (second moyen)) (round (abs (- (car moyen) (second moyen))) 2))))
       #|
       (loop for item in atoms do
             (when (is-rest-? item)
               (when moyen
                 (if (string-equal dir "up") 
                   (progn
                     (setf (nth 1 (main-point item)) moyen)
                     (setf (nth 3 (rectangle item)) (nth 1 (main-point item)))
                     (setf (nth 1 (rectangle item)) (nth 1 (main-point item))))
                   (progn
                     (setf (nth 1 (main-point item)) moyen)
                     (setf (nth 3 (rectangle item)) moyen)
                     (setf (nth 1 (rectangle item)) (nth 1 (main-point item))))))))
       |#
       )))


(defmethod set-graph-rectangles ((self grap-container)) 
   (loop for item in (inside self) do (set-graph-rectangles item))
   (collect-rectangles self))

(defmethod set-graph-rectangles ((self grap-group) )
   (loop for item in (inside self) do (set-graph-rectangles item))
   (move-silence-in-group self)
   (collect-rectangles self)
   )
   
(defmethod set-graph-rectangles ((self grap-rest) ) 
   (setf (rectangle self) (list (car (main-point self)) (second (main-point self)) 
                                (+ (car (main-point self)) (third (rectangle self))) 
                                (+ (second (main-point self)) (fourth (rectangle self))))))

(defmethod set-graph-rectangles ((self grap-ryth-note) )
   (setf (rectangle self) (list (car (main-point self)) (second (main-point self)) 
                                (+ (car (main-point self)) (third (rectangle self))) 
                                (+ (second (main-point self)) (fourth (rectangle self))))))

(defmethod set-graph-rectangles ((self grap-note) )
   (rectangle self))


;;;==================================================================================
;;; INCREMENTAL LAYOUT SUPPORT
;;; space-objects and set-graph-rectangles are not idempotent: they turn the
;;; relative positions/widths stored by make-graph-ryth-obj into absolute ones.
;;; To re-layout a graphic tree that was already laid out (and drawn), every
;;; object's main-point and rectangle are recorded right after it is built
;;; (snapshot-layout) and put back before the next layout (restore-layout).
;;; Used by update-panel-for-objects (scoreeditors.lisp) to rebuild only the
;;; voices of a poly that were edited.

(defun map-graphic-tree (fn g)
  "Call FN on graphic object G and on every graphic object below it."
  (funcall fn g)
  (when (typep g 'grap-container)
    (dolist (item (inside g)) (map-graphic-tree fn item)))
  (when (and (typep g '(or grap-rest grap-ryth-chord)) (grap-grace-notes g))
    (map-graphic-tree fn (grap-grace-notes g))))

(defun snapshot-layout (g)
  (map-graphic-tree
   #'(lambda (o) (setf (layout0 o) (cons (copy-tree (main-point o)) (copy-tree (rectangle o)))))
   g))

(defun restore-layout (g sel)
  "Put back the as-built geometry of G's tree, and recompute the selection flags
the builders derive from SEL."
  (map-graphic-tree
   #'(lambda (o)
       (let ((l0 (layout0 o)))
         (when l0
           (setf (main-point o) (copy-tree (car l0))
                 (rectangle o) (copy-tree (cdr l0)))))
       (when (and (typep o '(or grap-chord grap-note grap-rest))
                  (not (typep o 's-grap-grace-notes)))
         (setf (selected o) (member (reference o) sel :test 'equal))))
   g))

(defun rebuild-poly-voices (g dirty staffsys linespace scale sel)
  "G: a grap-poly built and snapshotted earlier. Rebuild the graphic voices
whose indexes are in DIRTY, restore the as-built geometry of the others.
Same arguments as make-graph-ryth-obj (poly). The caller then lays out G."
  (let ((poly (reference g)))
    (setf (inside g)
          (loop for voice in (inside poly)
                for old in (inside g)
                for i from 0
                collect (if (member i dirty)
                            (let* ((system (or (nth i staffsys) (car staffsys)))
                                   (new (make-graph-ryth-obj voice (top-in-midi system) system
                                                             linespace scale sel g nil)))
                              (snapshot-layout new)
                              new)
                          (progn (restore-layout old sel) old))))
    (let ((l0 (layout0 g)))
      (when l0
        (setf (main-point g) (copy-tree (car l0))
              (rectangle g) (copy-tree (cdr l0)))))
    (setf (aligned g) nil)
    g))



;=========DRAW
(defmethod real-x0-note ((self grap-note))
   (car (rectangle self)))

(defmethod real-y0-note ((self grap-note) size)
   (+ (second (rectangle self)) (round size 8) ))


;;;========================
;;; CLIC IN OBJ DETECTION
;;;========================
(defmethod recursive-get-x ((obj t) &optional (child 'car)) (x obj))
(defmethod recursive-get-x ((obj grap-container) &optional (child 'car)) 
  (or (x obj) (and (inside obj) (recursive-get-x (funcall child (inside obj))))))

(defmethod grap-obj-visible ((obj grap-container) panel)
  (let ((x0 (om-h-scroll-position panel))
        (zoom (staff-zoom panel))
        (xx (and (x obj) (max 0 (x obj))))) ;;; added max 0 because sometimes (?) (car (main-point obj)) happens to be negative...
    
    (if (x obj)
        (and (>= (+ (* xx zoom)) x0)
             (<= (* xx zoom) (+ x0 (w panel))))
      (and (inside obj)
           (let ((x1 (recursive-get-x (car (inside obj)) 'car))
                 (x2 (recursive-get-x (last-elem (inside obj)) 'last-elem)))
             (and x1 x2 
                  (or (and (>= (* x1 zoom) x0)
                           (<= (* x1 zoom) (+ x0 (w panel))))
                      (and (>= (* x2 zoom) x0)
                           (<= (* x2 zoom) (+ x0 (w panel))))
                      (and (<= (* x1 zoom) x0)
                           (>= (* x2 zoom) (+ x0 (w panel))))))))
      )))

(defmethod grap-obj-visible (obj panel)
  (let ((x0 (om-h-scroll-position panel))
        (zoom (staff-zoom panel))
        (xx (x obj)))
    (or (null (x obj))
        (and (>= (* xx zoom) x0)
             (<= (* xx zoom) (+ x0 (w panel)))))))

(defmethod click-in-obj ((self grap-container) type where view)
  
  (if (subtypep (type-of self) type)
     
      (let* ((rect (rectangle self)))
        
        (when (and (grap-obj-visible self view)
                  (point-in-rectangle-p where (second rect) (first rect) (fourth rect) (third rect)))
          self))
    
    (let (rep)
       (loop for item in (inside self)
             while (not rep) do
             (setf rep (click-in-obj item type where view)))
       rep)
    ))

(defmethod click-in-obj ((self grap-group) type where view)
   (if (subtypep  (type-of self) type)
     (let* ((rect (rectangle self)) rep)
       (loop for item in (inside self)
             while (not rep) do
             (setf rep (click-in-obj item type where view)))
       (or rep (when (and (grap-obj-visible self view)
                         (point-in-rectangle-p where (second rect) (first rect) (fourth rect) (third rect)))
                 self)))
     (call-next-method)))

(defmethod click-in-obj ((self grap-note) type where view)
  (if (subtypep (type-of self) type)
       (let* ((rect (rectangle self)))
       (when (and (grap-obj-visible self view)
                  (point-in-rectangle-p where (second rect) (first rect) (fourth rect) (third rect)))
         self))))

(defmethod click-in-obj ((self grap-rest) type where view)
   (if (or (equal type 'grap-chord)
           (equal type 'grap-note))
     (let* ((rect (rectangle self)))
       (when (and (grap-obj-visible self view)
                  (point-in-rectangle-p where (second rect) (first rect) (fourth rect) (third rect)))
         self))))

(defmethod click-in-obj ((self grap-rest) type where view)
   (when (equal type 'grap-chord)
     (let* ((rect (rectangle self)))
       (when (and (grap-obj-visible self view)
                  (point-in-rectangle-p where (second rect) (first rect) (fourth rect) (third rect)))
         self))))

;;; click in score :
;;; on cherche en profondeur quel objet est clique

;;; pour eviter les repetion dans la liste selection? :
;;; on ne peut pas selectionner un sous objet d'un objet deja selectionne
;;; quand on selectionne un grap-obj, deselectionne inside

;;; mENU CONTEXT

;;; VOICE = MESURE, CHORD , ou NOTE
(defmethod click-in-obj ((self grap-voice) (type (eql 'contex)) where view)
  (call-next-method)
  (let (repm repc repn)
    (loop for item in (inside self)
          while (not repm) do
          (setf repm (click-in-obj item (grap-class-from-type "measure") where view))
          )
    (when repm
      (loop for obj in (inside repm)
            while (not repc) do
            (setf repc (click-in-obj obj (grap-class-from-type "chord") where view)))
      (when (and repc (not (is-rest-? repc)))
        (loop for note in (inside repc)
              while (not repn) do
              (setf repn (click-in-obj note (grap-class-from-type "note") where view)))))
    (or repn repc repm)))

;;; CONTAINER = CHORD OU NOTE
(defmethod click-in-obj ((self grap-container) (type (eql 'contex)) where view)
  (let (repc repn)
    (loop for item in (inside self)
          while (not repc) do
          (setf repc (click-in-obj item (grap-class-from-type "chord") where view)))
    (when (and repc (not (is-rest-? repc)))
      (loop for note in (inside repc)
            while (not repn) do
            (setf repn (click-in-obj note (grap-class-from-type "note") where view))))
    (or repn repc)))

(defmethod click-in-obj ((self grap-chord) (type (eql 'contex)) where view)
  (let (repn)
    (loop for note in (inside self)
            while (not repn) do
            (setf repn (click-in-obj note (grap-class-from-type "note") where view)))
    (or repn (click-in-obj self (grap-class-from-type "chord") where view))))

(defmethod click-in-obj ((self grap-note) (type (eql 'contex)) where view)
  (click-in-obj self (grap-class-from-type "note") where view))

;;; N'iMPORTE

;;; CONTAINER = CHORD OU NOTE
(defmethod click-in-obj ((self grap-container) (type (eql 'any)) where view)
  (let (repc repn)
    (loop for item in (inside self)
          while (not repc) do
          (setf repc (click-in-obj item (grap-class-from-type "chord") where view)))
    (when (and repc (not (selected repc)) (not (is-rest-? repc)) (> (length (inside repc)) 1))
      (loop for note in (inside repc)
            while (not repn) do
            (setf repn (click-in-obj note (grap-class-from-type "note") where view))))
    (or repn repc)))

(defmethod click-in-obj ((self grap-chord) (type (eql 'any)) where view)
  (let (repn)
    (loop for note in (inside self)
          while (not repn) do
          (setf repn (click-in-obj note (grap-class-from-type "note") where view)))
    (or repn (click-in-obj self (grap-class-from-type "chord") where view))))


;;; SIMPLE-CONTAINER = SELF OU NIL
;(defmethod click-in-obj ((self simple-graph-container) (type (eql 'any)) where view)
;  (let* ((rect (rectangle self)))
;       (when (point-in-rectangle-p where (second rect) (first rect) (fourth rect) (third rect))
;         self)))



;-----------------------

(defmethod click-in-extra-p ((self grap-container) where)
   (let (rep)
     (loop for item in (extras self)
           while (not rep) do
           (let ((rect (extra-rectangle-selection item)))
             (when (and rect (point-in-rectangle-p where (second rect) (first rect) (fourth rect) (third rect)))
               (setf rep item))))
     (if rep rep
         (progn
           (loop for item in (inside self)
                 while (not rep) do
               (setf rep (click-in-extra-p item where)))
           rep))))

(defmethod click-in-extra-p ((self simple-graph-container) where)
   (let (rep)
     (loop for item in (extras self)
           while (not rep) do
           (let ((rect (extra-rectangle-selection item)))
             (when (and rect (point-in-rectangle-p where (second rect) (first rect) (fourth rect) (third rect)))
               (setf rep item))))
     rep))

;--------------------------------------------------------

(defmethod get-graph-type-obj ((self grap-container) type)
   "Get the list of selected objects in self"
   (if (subtypep (type-of self) type) (list self)
       (loop for item in (inside self)
                 append (get-graph-type-obj item type))))

(defmethod get-graph-type-obj ((self grap-group) (type (eql 'grap-group)))
   (cons self (loop for item in (inside self)
                    append (get-graph-type-obj item type))))

(defmethod get-graph-type-obj ((self t) type )
   (if (subtypep (type-of self) type) (list self)))

(defmethod get-graph-type-obj ((self grap-rest) (type (eql 'grap-chord))) (list self))

;==================
;get the list of selected graphic objects
#|
(defmethod select-grap-objs ((self grap-container) type objlist)
   (if (subtypep (type-of self) type) (list self)
   (if (subtypep (type-of (car (inside self))) type)
     (loop for item in (inside self)
           when (member (reference item) objlist :test 'equal) collect item)
     (loop for item in (inside self)
           append (select-grap-objs item type objlist)))))
|#

(defmethod select-grap-objs ((self grap-container) type objlist) 
   (if (subtypep (type-of self) type) 
       (list self)
     (loop for item in (inside self)
           append (select-grap-objs item type objlist))))


(defmethod select-grap-objs ((self grap-voice) (type (eql 'grap-voice)) objlist)
   (if (member (reference self) objlist :test 'equal)
     (list self)
     (loop for item in (inside self)
           when (equal (type-of item) type) append (select-grap-objs item type objlist))))

(defmethod select-grap-objs ((self grap-measure) (type (eql 'grap-measure)) objlist)
   (if (member (reference self) objlist :test 'equal)
     (list self)
     (loop for item in (inside self)
           when (equal (type-of item) type) append (select-grap-objs item type objlist))))


(defmethod select-grap-objs ((self grap-group) (type (eql 'grap-group)) objlist)
   (if (member (reference self) objlist :test 'equal)
     (list self)
     (loop for item in (inside self)
           when (equal (type-of item) type) append (select-grap-objs item type objlist))))

;missing:
(defmethod select-grap-objs ((self grap-chord) (type (eql 'grap-chord)) objlist)
   (if (member (reference self) objlist :test 'equal)
     (list self)
     (loop for item in (inside self)
           when (equal (type-of item) type) append (select-grap-objs item type objlist))))

(defmethod select-grap-objs ((self grap-note) type objlist)
   (when (member (reference self) objlist :test 'equal) (list self)))

(defmethod select-grap-objs ((self t) type objlist) 
   (when (member (reference self) objlist :test 'equal) (list self)))


;==================
;get correspond grap-object
(defmethod get-correspond-grap ((self grap-container) obj)
   (if (equal (reference self) obj) self
       (let (rep)
         (loop for item in (inside self)
               while (not rep) do
               (setf rep (get-correspond-grap item obj)))
         rep)))

(defmethod get-correspond-grap ((self t) obj) 
   (when (equal (reference self) obj) self))

  

(defmethod get-previous-grap-cont ((self grap-container))
  "not used but could be useful"
  (let* ((parent (parent self))
         (ins (inside parent))
         (pos (position self ins)))
    (if (= 0 pos) nil
      (nth (- pos 1) ins))))
;===========FOR PRINT

#|
;X
(defmethod how-many-pgh ((self t) sizex)
   (declare (ignore sizex)) 1)

(defmethod how-many-pgh ((self grap-chord) sizex)
   (let* ((last (loop for note in (inside self)
                      maximize (third (rectangle note)))))
     (ceiling last sizex)))

(defmethod how-many-pgh ((self grap-chord-seq) sizex )
   (ceiling (third (rectangle (car (last (inside self))))) sizex))

(defmethod how-many-pgh ((self grap-multiseq) sizex )
   (loop for ch-seq in (inside self) maximize (how-many-pgh ch-seq sizex )))

(defmethod how-many-pgh ((self grap-voice) sizex )
   (ceiling (third (rectangle (car (last (inside self))))) sizex))

(defmethod how-many-pgh ((self grap-poly) sizex )
   (loop for voice in (inside self) do (how-many-pgh voice sizex )))


;Y
(defmethod how-many-pgv ((self t) sizey zoom size up widt sizeh)
   (declare (ignore sizey zoom size up widt sizeh)) 1)

(defmethod how-many-pgv ((self grap-chord-seq) sizey zoom size up widt sizeh)
   (let* ((lastchord (car (last (inside self))))
          (staffnumber (floor (* zoom (x lastchord)) widt)))
     (ceiling (+ (* staffnumber sizeh) sizeh up) sizey)))


(defmethod how-many-pgv ((self grap-multiseq) sizey zoom size up widt sizeh)
   (let* ((last (car (last (inside self)))))
     (how-many-pgv last sizey zoom size up widt sizeh)))
|#


;======================

(defmethod first-figure ((self t)) nil)
(defmethod first-figure ((self simple-graph-container)) nil)
(defmethod first-figure ((self grap-rest)) self)
(defmethod first-figure ((self grap-chord)) self)
(defmethod first-figure ((self grap-container)) 
  (first-figure (car (inside self))))

(defmethod last-figure ((self t)) nil)
(defmethod last-figure ((self simple-graph-container)) nil)
(defmethod last-figure ((self grap-rest)) self)
(defmethod last-figure ((self grap-chord)) self)

#|
(defmethod last-figure ((self grap-container))
  (let ((max 0) rep)
    (loop for item in (inside self) do
          (let ((last (last-figure item)))
            (if (and last (> (offset->ms last self) max))
              (setf max (offset->ms last self)
                    rep last))))
    rep))
|#

(defmethod last-figure ((self grap-container)) 
  (last-figure (car (last (inside self)))))

(defmethod next-figure ((self t) &optional list)  nil)
(defmethod next-figure ((self simple-graph-container) &optional list)
  (if list (car list)
      (let ((brothers (and (parent self) (nthcdr (1+ (position self (inside (parent self)))) (inside (parent self))))))
        (cond
         (brothers (first-figure (car brothers)))
         (t (next-figure (parent self)))))))

(defmethod previous-figure ((self t))  nil)
(defmethod previous-figure ((self simple-graph-container)) 
  (let ((brothers (and (parent self) (reverse (subseq (inside (parent self))  0  (position self (inside (parent self))))))))
    (cond
     (brothers (last-figure (car brothers)))
     (t (previous-figure (parent self))))))


(defmethod cons-gchord&rest-list ((self t)) nil)
;(defmethod cons-gchord&rest-list ((self grap-chord)) (list self))
;pour eviter les grace-notes pour le tempo!
(defmethod cons-gchord&rest-list ((self grap-chord)) (unless (grace-chord-p (reference self))(list self)))
(defmethod cons-gchord&rest-list ((self grap-rest)) (list self))
(defmethod cons-gchord&rest-list ((self grap-container)) 
   (loop for item in (inside self) append (cons-gchord&rest-list item)))


(defmethod click-in-grap-measure? ((self grap-group) where)
   (let ((x (om-point-h where))
         (y (om-point-v where))rep)
     (loop for item in (inside self)
           while (not rep) do
           (let ((x0 (car (rectangle item)))
                 (x1 (third (rectangle item))))
             (when (and (> x x0) (< x x1) (> y (second (rectangle item))) (< y (fourth (rectangle item))))
               (setf rep item))))
     rep))


(defmethod click-in-grap-measure? ((self grap-measure) where)
   (let ((x (om-point-h where))
         (y (om-point-v where))rep)
     (loop for item in (inside self)
           while (not rep) do
           (let ((x0 (car (rectangle item)))
                 (x1 (third (rectangle item))))
             (when (and (> x x0) (< x x1) (> y (second (rectangle item))) (< y (fourth (rectangle item))))
               (setf rep item))))
     rep))


(defmethod click-in-grap-measure? ((self grap-voice) where)
   (let ((x (om-point-h where))
         (y (om-point-v where))rep)
     (loop for item in (inside self)
           while (not rep) do
           (let ((x0 (car (rectangle item)))
                 (x1 (third (rectangle item))))
             (when (and (> x x0) (< x x1) (> y (second (rectangle item))) (< y (fourth (rectangle item))))
               (setf rep item))))
     rep))


(defmethod click-in-grap-measure? ((self grap-poly) where)
   (let (rep)
     (loop for item in (inside self)
           while (not rep) do
           (setf rep (click-in-grap-measure? item where)))
     rep))

;======
;get the chord or rest le plus pret pour un x donne (en pixels)
; pour chord-seq (multi) voice (poly) en mode linear (page)
;tres valores (objeto deltax deltay)
(defmethod get-near-obj-from-pixel ((self grap-poly) type point)
  (get-near-obj-from-pixel (car (inside self)) type point))

(defmethod get-near-obj-from-pixel ((self grap-multiseq) type point)
  (get-near-obj-from-pixel (car (inside self)) type point))

(defmethod get-near-obj-from-pixel ((self grap-voice) type point)
  (let ((pixel (om-point-h point)))
    (cond
     ((<= pixel (car (rectangle (car (inside self)))))
      (if (equal type 'measure) 
          (car (inside self))
        (first (cons-gfig-tempo-list (car (inside self))))))
     ((>= pixel (third (rectangle (car (last (inside self))))))
      (if (equal type 'measure) 
        (car (last (inside self)))
        (car (last (cons-gfig-tempo-list (car (last (inside self))))))))
     (t (let (rep)
          (loop for item in (inside self)
              while (not rep) do
              (setf rep (get-near-obj-from-pixel item type point)))
          rep)))))

(defmethod get-near-obj-from-pixel ((self grap-chord-seq) type point)
  (let ((pixel (om-point-h point)))
    (cond
     ((<= pixel (car (rectangle (car (inside self)))))
      (car (inside self)))
     ((>= pixel (third (rectangle (car (last (inside self))))))
      (car (last (cons-gfig-tempo-list (car (last (inside self)))))))
     (t  (get-the-near-chord (inside self)  pixel)))))

(defmethod get-near-obj-from-pixel ((self grap-measure) type point)
  (let ((pixel (om-point-h point)) 
        (rep nil))
    (if (and (>= pixel (car (rectangle self))) (<= pixel (third (rectangle self))))
        (if (equal type 'measure)
            (setf rep self)
          (let ((chords (cons-gfig-tempo-list self)))
            (setf rep (get-the-near-chord chords pixel)))))
    rep))

(defun get-the-near-chord (chords pixel)
  (let ( prev cur)
    (loop for item in chords
          while (not cur)
          for i = 0 then (+ i 1) do
          (when (>= (car (rectangle item)) pixel)
            (setf cur item)
            (unless (zerop i)
              (setf prev (nth (- i 1) chords)))))
    (cond
     ((and (null cur) (null prev)) (car (last chords)))
     ((null prev) cur)
     (t
      (if (< (abs (- pixel (car (rectangle cur)))) (abs (- pixel (car (rectangle prev)))))
          cur
        prev)))))


(defmethod get-near-obj-from-pixel ((self grap-chord) type point)
  (get-the-near-note (inside self) point))

(defun get-the-near-note (notes point)
  (let ((pixel (om-point-v point))
        (mindist nil)
        (nearest nil))
    (loop for item in notes do
          (let* ((curcenter (/ (+ (second (rectangle item)) (fourth (rectangle item))) 2))
                (curdist (abs (- curcenter pixel))))
            (when (or (not mindist)
                      (< curdist mindist))
              (setf mindist curdist
                    nearest item)
              )))
    nearest))

;get the chord or rest le plus pret pour un x donne (en pixels)
; pour chord-seq (multi) voice (poly) en mode linear (page)
;tres valores (objeto deltax deltay)


(defmethod init-grap-for-pos ((self grap-multiseq))
  (car (inside self)))

(defmethod init-grap-for-pos ((self grap-poly))
  (car (inside self)))

(defmethod init-grap-for-pos ((self t))
  self)

(defmethod get-near-obj-pos-from-pixel ((self grap-poly) type pixel)
  ( get-near-obj-pos-from-pixel (car (inside self))  type pixel))

(defmethod get-near-obj-pos-from-pixel ((self grap-multiseq) type pixel)
  ( get-near-obj-pos-from-pixel (car (inside self))  type pixel))

(defmethod get-near-obj-pos-from-pixel ((self grap-voice) type pixel)
  (cond
   ((<= pixel (car (rectangle (car (inside self)))))
    (if (equal type 'measure) 
        (list '(0) (car (inside self)))
      (list '(0 0) (first (cons-gfig-tempo-list (car (inside self)))))))
   ((>= pixel (third (rectangle (car (last (inside self))))))
    (if (equal type 'measure) 
       (list (list (- (length (inside self)) 1))  (car (last (inside self))))
      (let ((chords (cons-gfig-tempo-list (car (last (inside self))))))
        (list (list (- (length (inside self)) 1) (- (length chords) 1))
              (car (last chords))))))
   (t (let (rep)
        (loop for item in (inside self)
              for i = 0 then (+ i 1)
              while (not rep) do
              (setf rep (get-near-obj-pos-from-pixel-mes item type pixel i)))
        rep))))

(defmethod get-near-obj-pos-from-pixel ((self grap-chord-seq) type pixel)
  (cond
   ((<= pixel (car (rectangle (car (inside self)))))
     (list '(0) (car (inside self))))
   ((>= pixel (third (rectangle (car (last (inside self))))))
    (list (list (- (length (inside self)) 1))  (car (last (inside self))))
    )
   (t  (let ((thechord (get-the-near-chord (inside self)  pixel)))
         (list (list (position thechord (inside self) :test 'equal)) thechord)))))

(defmethod get-near-obj-pos-from-pixel-mes ((self grap-measure) type pixel mesnum)
  (let (rep)
    (if (and (>= pixel (car (rectangle self))) (<= pixel (third (rectangle self))))
        (if (equal type 'measure)
            (setf rep (list (list mesnum) self))
          (let* ((chords (cons-gfig-tempo-list self))
                (thechord (get-the-near-chord chords pixel)))
            (setf rep (list (list mesnum (position thechord chords :test 'equal))
                            thechord)))))
    rep))

;;;==================================
;;; SAVE THE EDITOR AS A PICT FILE
;;;==================================

(defmethod obj-to-pict ((object score-element) pict-path size w h)
  (let* ((scored (om-make-view (get-editor-class object) :object object))
         (scorepanel (panel scored))
         (pict-size (om-make-point w h)))
    (om-set-view-size scorepanel pict-size)
    (let ((pict (om-record-pict nil pict-size 
                  (draw-mini-obj object scorepanel size pict-size))))
      (om-save-picture pict pict-path :png)
      )))
