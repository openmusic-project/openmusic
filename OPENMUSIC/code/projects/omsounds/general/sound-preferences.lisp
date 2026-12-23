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
;===========================================================================
; Authors: G. Assayag, C. Agon, J. Bresson, K. Haddad
;===========================================================================


(in-package :om)


;;;;=================================================
;;;;SND PREFERENCES MODULE  icon 287
;;;;=================================================

(defvar *sys-console* nil)
(defvar *audio-res* 16)
(defvar *automatic-rename* nil)
(defvar *delete-inter-file* t)
(defvar *def-snd-format* #+cocoa :aiff #-cocoa :wav)
(defvar *normalize* t)
(defvar *normalize-level* 0.0)

(defvar *normalizer* :om)
(defvar *loaded-normalizers* '(:om))

;;; redefined in general-mixer.lisp
(defvar *general-mixer-presets* nil)
(defun default-genmixer-values () nil)

(defparameter *audio-sr* 44100)
(defparameter *audio-out-n-channels* 2)
(defparameter *audio-driver* nil)
(defparameter *audio-out-device* nil)

;;; these values depend on the selected device
(defvar *audio-sr-options* '(44100))
(defvar *audio-out-chan-options* '(2))

#-linux
(defparameter *om-audio-editors*
  '("Audacity" "iZotope RX" "TwistedWave" "ocenaudio" "Sonic Visualiser" "SPEAR" "Partiels"
    "AudioSculpt" "Adobe Audition" "REAPER" "WaveLab" "Peak")
  "Audio editors looked for in /Applications (the first word(s) of the application name).")

#+linux
(defparameter *om-audio-editors*
  '(("Audacity" "audacity") ("Tenacity" "tenacity") ("ocenaudio" "ocenaudio")
    ("Sonic Visualiser" "sonic-visualiser") ("Partiels" "Partiels" "partiels")
    ("REAPER" "reaper") ("mhWaveEdit" "mhwaveedit") ("Kwave" "kwave") ("Sweep" "sweep"))
  "Audio editors looked for on Linux: (name shown, then the possible names of the program).")

(defparameter *om-audio-editor* "Default app")

;; redefined by player
(defmethod player-apply-setup (player) nil)

(defmethod put-preferences ((id (eql :audio)))
  (let ((modulepref (find-pref-module id))
        (defpref (get-def-vals id)))
    
    (setf *sys-console* (get-pref modulepref :sys-console))
    (setf *def-snd-format* (get-pref modulepref :audio-format)) 
    (setf *delete-inter-file* (get-pref modulepref :delete-tmp))
    (setf *automatic-rename* (get-pref modulepref :auto-rename))
    (setf *normalize* (get-pref modulepref :normalize))
    (setf *normalize-level* (get-pref modulepref :normalize-level))
    
    (when (get-pref modulepref :normalizer)
      (if (find (get-pref modulepref :normalizer) *loaded-normalizers* :test 'equal)
          (setf *normalizer* (get-pref modulepref :normalizer))
        (print (string+ "Normalize module " (string (get-pref modulepref :normalizer)) " not loaded. Default module (" (string *normalizer*) ") will be used."))
        ))

    (let ((new-sr (get-pref modulepref :audio-sr)))
      (when new-sr
        (if (and (integerp new-sr) (> new-sr 0) (<= new-sr 1000000))
            (setf *audio-sr* new-sr)
          (progn 
            (om-beep-msg "Bad value for AUDIO SAMPLE RATE. The default value will be restored.")
            (set-pref modulepref :audio-sr 44100)
            ))))
    
    (let ((new-res (get-pref modulepref :audio-res)))
      (when new-res
        (if (and (integerp new-res) (>= new-res 4) (<= new-res 4096))
            (setf *audio-res* new-res)
          (progn 
            (om-beep-msg "Bad value for AUDIO RESOLUTION. The default value will be restored.")
            (set-pref modulepref :audio-res 16)
            ))))

    (setf *audio-driver* (get-pref modulepref :audio-driver))
    (setf *audio-out-device* (get-pref modulepref :audio-device))
    (setf *audio-out-n-channels* (get-pref modulepref :audio-n-channels))
    
    (player-apply-setup :om-audio)
    
    ;;; after setup these parameters might have been force-changed
    (set-pref modulepref :audio-device *audio-out-device*)
    (set-pref modulepref :audio-n-channels  *audio-out-n-channels*)
    (set-pref modulepref :audio-sr *audio-sr*)
    
    (setf *multiplayer-out-port* (get-pref modulepref :multi-out))
    (setf *multiplayer-in-port* (get-pref modulepref :multi-in))
    (setf *multiplayer-path* (get-pref modulepref :multip-path))

    (setf *om-audio-editor* (get-pref modulepref :om-audio-editor))
    
    t))


(defmethod save-pref-module ((iconID (eql :audio)) values)
  (list iconID `(list
		 :audio-format ',*def-snd-format*
		 :sys-console ,*sys-console*
		 :audio-sr ,*audio-sr*
		 :audio-res ,*audio-res*
		 :auto-rename ,*automatic-rename* 
		 :delete-tmp ,*delete-inter-file* 
		 :normalize ,*normalize*
		 :normalize-level ,*normalize-level*
		 :normalizer ,*normalizer*
		 #+multiplayer ,@`(:multi-out ,*multiplayer-out-port* :multi-in ,*multiplayer-in-port*
					    :multip-path ,(when *multiplayer-path* (om-save-pathname *multiplayer-path*)))
		 :audio-driver ,*audio-driver*
		 :audio-device ,*audio-out-device*
		 :audio-n-channels ,(if (> *audio-out-n-channels* 0) *audio-out-n-channels* 2)
                 :om-audio-editor ,*om-audio-editor*
		 ;;:audio-presets ',(get-audio-mixer-presets)
		 ) *om-version*))

(defmethod get-def-vals ((iconID (eql :audio)))
  (list :audio-format #+cocoa :aiff #-cocoa :wav :sys-console t :audio-sr 44100 :audio-res 16
        :auto-rename nil :delete-tmp t :normalize t :normalize-level 0.0 :normalizer :om
        :multi-out 7071 :multi-in 7072 :multi-host "127.0.0.1" 
        :multip-path (when (and (boundp '*multiplayer-path*) *multiplayer-path*) (probe-file *multiplayer-path*))
        :audio-driver *audio-driver*
	:audio-device *audio-out-device* ;; use default
	:audio-n-channels 2
        :om-audio-editor *om-audio-editor*
        ))


(defmethod get-def-normalize-value ((self t)) 0.0)
(defmethod get-module-name ((self t)) "...")

;;;(defvals (get-pref-by-icon 287 *pref-item-list*))
;;; *om-outfiles-folder*

(defparameter *audio-editor-path* nil)

(defmethod make-new-pref-scroll ((num (eql :audio)) modulepref)
  (let* ((thescroll (om-make-view 'preference-pane
                                 :pref-id num
                                 :name "Audio"
                                 :size (get-pref-scroll-size)
                                 :position (om-make-point 66 0)
                                 :scrollbars nil ;:v 
                                 :retain-scrollbars t
                                 :bg-color *om-light-gray-color*
                                 ))
        
        (audio-drivers (player-get-drivers :om-audio))
	(audio-devices (player-get-devices :om-audio))
        (apps (om-installed-audio-editors))
        (current (get-pref modulepref :om-audio-editors))
        (labels (append (list "Default app")
                        (mapcar #'om-app-name apps)
                        ;(when (and current (not (member current apps :test #'equal)))
                        ;  (list (om-app-name current)))
                        (list "Other application...")))
        (paths (append (list nil) apps
                       (when (and current (not (member current apps :test #'equal))) (list current))))
	(l1 20) (l2 (round (om-point-h (get-pref-scroll-size)) 2))
        normtext normval useval usetext
        noutlist srlist
        (pos 0)
	(dy #-linux 30 #+linux 33))
     
    (om-add-subviews thescroll
		     (om-make-dialog-item 'om-static-text (om-make-point 20 (incf pos 20)) (om-make-point 300 30)
					  "Audio Player"
					  :font *om-default-font3b*)
                     
                     (om-make-dialog-item 'om-static-text (om-make-point (+ 20 0) (incf pos dy)) (om-make-point 170 dy) 
                                          "Driver"
                                          :font *controls-font*)
		     
		     (om-make-dialog-item 'om-pop-up-dialog-item (om-make-point 190 pos) 
                                          (om-make-point 160 20)
                                          ""
                                          :di-action (om-dialog-item-act item
						       (set-pref modulepref :audio-driver
								 (om-get-selected-item item)))
                                          :font *controls-font* 
                                          :range audio-drivers
                                          :value (get-pref modulepref :audio-driver)
                                          )
		     
		     (om-make-dialog-item 'om-static-text (om-make-point (+ 20 0) (incf pos dy)) (om-make-point 170 dy) 
                                          "Device"
                                          :font *controls-font*)

                     (om-make-dialog-item 'om-pop-up-dialog-item (om-make-point 190 pos) 
                                          (om-make-point 160 20)
                                          ""
                                          :di-action (om-dialog-item-act item
                                                       (set-pref modulepref :audio-device
                                                                 (om-get-selected-item item))
                                                       )
                                          :font *controls-font* 
                                          :range audio-devices
                                          :value (get-pref modulepref :audio-device)
                                          )
                     
                     (om-make-dialog-item 'om-static-text (om-make-point (+ 20 0) (incf pos dy)) (om-make-point 170 dy) 
                                          "Outputs"
                                          :font *controls-font*)

                     (om-make-dialog-item 'om-pop-up-dialog-item (om-make-point 190 pos) 
                                          (om-make-point 140 20)
                                          ""
                                          :di-action (om-dialog-item-act item
                                                       (set-pref modulepref :audio-n-channels
                                                                 (read-from-string (om-get-selected-item item))))
                                          :font *controls-font* 
                                          :range (mapcar 'number-to-string *audio-out-chan-options*) 
                                          :value (number-to-string (get-pref modulepref :audio-n-channels))
                                          )

		     (om-make-dialog-item 'om-static-text (om-make-point 20 (incf pos dy)) (om-make-point 170 dy)
					  "Player Sample Rate (Hz)"
					  :font *controls-font*)
                         
                     (om-make-dialog-item 'om-pop-up-dialog-item (om-make-point 190 pos) 
                                          (om-make-point 140 20)
                                          ""
                                          :di-action (om-dialog-item-act item
                                                       (set-pref modulepref :audio-sr
                                                                 (read-from-string (om-get-selected-item item))))
                                          :font *controls-font* 
                                          :range (mapcar 'number-to-string *audio-sr-options*) 
                                          :value (number-to-string (get-pref modulepref :audio-sr))
                                          )
                     
                     (om-make-dialog-item 'om-static-text  (om-make-point 20 (incf pos dy)) (om-make-point 350 dy) 
					  "(Also used as default SR for sound synthesis)"
					  :font *om-default-font1*)

                     (om-make-dialog-item 'om-static-text (om-make-point 20 (incf pos (+ 20 dy))) (om-make-point 300 30)
                                          "External Sound Editor" :font *om-default-font2b*)
                     (om-make-dialog-item 'om-static-text (om-make-point 20 (incf pos dy)) (om-make-point 170 30)
                                          "Open sounds with")
                     (om-make-dialog-item
                      'om-pop-up-dialog-item (om-make-point 170  (- pos 5)) (om-make-point 190 20) ""
                      :range labels
                      :value *om-audio-editor*
                      :di-action (lambda (item)
                                   (let ((i (om-get-selected-item-index item)))
                                     (set-pref modulepref :om-audio-editor   (nth (om-get-selected-item-index item) labels))
                                     (setf *audio-editor-path* (nth i paths)))))
                     )
                      
    (om-add-subviews thescroll
                     (om-make-dialog-item 'om-static-text (om-make-point l2 (setf pos 20)) (om-make-point 280 dy) 
                                          "Synthesis / Processing outputs"
                                          :font *om-default-font3b*)

                     (om-make-dialog-item 'om-static-text (om-make-point (+ l2 0) (incf pos dy)) (om-make-point 170 dy) "Default Audio Format"
                                          :font *controls-font*)
                     (om-make-dialog-item 'om-pop-up-dialog-item (om-make-point (+ l2 170) pos) 
                                          (om-make-point 100 20)
                                          ""
                                          :di-action (om-dialog-item-act item
                                                       (set-pref modulepref :audio-format
                                                                 (nth (om-get-selected-item-index item) '(:aiff :wav))))
                                          :font *controls-font* 
                                          :range '("AIFF" "WAV") 
                                          :value (case (get-pref modulepref :audio-format)
						   (:wav "WAV")
						   (t  "AIFF"))
                                          )

                         
                     (om-make-dialog-item 'om-static-text (om-make-point (+ l2 0) (incf pos dy)) (om-make-point 170 dy) "Default Resolution (b)"
                                          :font *controls-font*)
                     (om-make-dialog-item 'om-pop-up-dialog-item (om-make-point (+ l2 170) pos) 
                                          (om-make-point 100 20)
                                          ""
                                          :di-action (om-dialog-item-act item
                                                       (set-pref modulepref :audio-res
                                                                 (nth (om-get-selected-item-index item) '(8 16 24 32))))
                                          :font *controls-font*
                                          :range '("8" "16" "24" "32") 
                                          :value (case (get-pref modulepref :audio-res)
                                                   (8 "8") (16 "16") (24 "24") (32 "32")
                                                   (t "16"))
                                          )
                         
                     (om-make-dialog-item 'om-static-text (om-make-point (+ l2 0) (incf pos dy)) (om-make-point 190 dy) "If Output File Exists..."
                                          :font *controls-font*)
                     (om-make-dialog-item 'om-pop-up-dialog-item (om-make-point (+ l2 170) pos) (om-make-point 100 20) ""
                                          :font *controls-font*
                                          :range '("Replace" "Auto-rename") 
                                          :di-action (om-dialog-item-act item 
                                                       (if (= 0 (om-get-selected-item-index item))
                                                           (set-pref modulepref :auto-rename nil)
                                                         (set-pref modulepref :auto-rename t)
                                                         ))
                                          :value (if (get-pref modulepref :auto-rename) "Auto-rename" "Replace"))
                     (om-make-dialog-item 'om-static-text (om-make-point (+ l2 0) (incf pos dy)) (om-make-point 190 dy) "Delete Temporary Files"
                                          :font *controls-font*)
                     (om-make-dialog-item 'om-check-box (om-make-point (+ l2 170) pos) (om-make-point 20 20) ""
                                          :font *controls-font*
                                          :di-action (om-dialog-item-act item 
                                                       (set-pref modulepref :delete-tmp (om-checked-p item)))
                                          :checked-p (get-pref modulepref :delete-tmp))

                     (om-make-dialog-item 'om-static-text (om-make-point (+ l2 0) (incf pos dy)) (om-make-point 190 dy) "Normalize Output (default)"
                                          :font *controls-font*)

                     (om-make-dialog-item 'om-check-box (om-make-point (+ l2 170) pos) (om-make-point 20 20) ""
                                          :font *controls-font*
                                          :di-action (om-dialog-item-act item 
                                                          
                                                       (if (om-checked-p item)
                                                           (let ((text (om-dialog-item-text normval))
                                                                 (number nil))
                                                             (set-pref modulepref :normalize t)
                                                             (set-pref modulepref :normalize-level
                                                                       (unless (string= "" text)
                                                                         (setf number (read-from-string text))
                                                                         (if (numberp number)
                                                                             number
                                                                           (progn 
                                                                             (om-beep)
                                                                             (let ((defval (get-def-normalize-value (get-pref modulepref :normalizer))))
                                                                               (om-set-dialog-item-text normval (format nil "~D" defval))
                                                                               defval))))))
                                                         (set-pref modulepref :normalize nil))
                                                                    
                                                       (om-enable-dialog-item normval (om-checked-p item))
                                                       (om-enable-dialog-item normtext (om-checked-p item))
                                                       (om-enable-dialog-item useval (om-checked-p item))
                                                       (om-enable-dialog-item usetext (om-checked-p item))
                                                       )
                                          :checked-p (get-pref modulepref :normalize))

                     (setf usetext (om-make-dialog-item 'om-static-text (om-make-point (+ l2 200) pos) (om-make-point 40 dy) "Use:"
                                                        :font *controls-font*
                                                        :enable (get-pref modulepref :normalize)))
                         
                     (setf useval (om-make-dialog-item 'om-pop-up-dialog-item (om-make-point (+ l2 230) (- pos (/ dy 4))) (om-make-point 120 dy) ""
                                                       :font *controls-font*
                                                       :range (mapcar 'get-module-name *loaded-normalizers*)  
                                                       :di-action (om-dialog-item-act item 
                                                                    (set-pref modulepref :normalizer (nth (om-get-selected-item-index item) *loaded-normalizers*))
                                                                    )
                                                       :value (get-module-name (get-pref modulepref :normalizer))
                                                       :enable (get-pref modulepref :normalize)))

                     (setf normtext (om-make-dialog-item 'om-static-text (om-make-point (+ l2 200) (incf pos dy)) (om-make-point 60 dy) 
                                                         "Level (dB)"
                                                             ;(if (equal (get-pref modulepref :normalizer) :supervp) "Level (dB)" "Gain")
                                                         :font *controls-font*
                                                         :enable (get-pref modulepref :normalize)))
                         
                     (setf normval (om-make-dialog-item 'om-editable-text 
                                                        (om-make-point (+ l2 280) pos) 
                                                        (om-make-point 50 30)
                                                        (let ((val (get-pref modulepref :normalize-level)))
                                                          (format nil "~D" (if (numberp val) val (get-def-normalize-value (get-pref modulepref :normalizer)))))
                                                        :enable (get-pref modulepref :normalize)
                                                        :modify-action (om-dialog-item-act item
                                                                         (let ((text (om-dialog-item-text item))
                                                                               number)
                                                                           (unless (string= "" text)
                                                                             (setf number (ignore-errors (read-from-string text)))
                                                                             (if (numberp number)
                                                                                 (set-pref modulepref :normalize-level number)
                                                                               ))))
                                                        :font *om-default-font2*))



                     (om-make-dialog-item 'om-static-text (om-make-point (+ l2 0) (incf pos dy)) (om-make-point 190 dy) 
                                          "Print System Outputs"
                                          :font *controls-font*)
                         
                     (om-make-dialog-item 'om-check-box (om-make-point (+ l2 170) pos) (om-make-point 20 20) ""
                                          :font *controls-font*
                                          :di-action (om-dialog-item-act item 
                                                       (set-pref modulepref :sys-console (om-checked-p item)))
                                          :checked-p (get-pref modulepref :sys-console))
                     (om-make-dialog-item 'om-static-text  (om-make-point (+ l2 0) (incf pos 20)) (om-make-point 350 22) 
                                          "(Redirects outputs to the OM Listener)"
                                          :font *om-default-font1*)
                     )
        ;(setf pos 180)

    thescroll))

;;;TOOLS for External Audio Editors

#+linux
(defun om-audio-program-dirs ()
  "Folders (strings ending with /) where the programs are looked for: the usual ones, then PATH."
  (let* ((home (string-right-trim "/" (namestring (user-homedir-pathname))))
         ;(path (or (ignore-errors (lw:environment-variable "PATH")) ""))
         (path  "")
         (dirs (append (list "/usr/bin" "/usr/local/bin" "/snap/bin"
                             "/opt/ocenaudio/bin" "/opt/REAPER" "/opt/Partiels")
                       (mapcar (lambda (d) (concatenate 'string home d))
                               '("/.local/bin" "/bin" "/opt/REAPER"))
                       (loop for start = 0 then (1+ end)
                             for end = (position #\: path :start start)
                             collect (subseq path start end)
                             while end))))
    (remove-duplicates
     (loop for d in dirs
           when (and (plusp (length d)) (char= (char d 0) #\/))
           collect (concatenate 'string (string-right-trim "/" d) "/"))
     :test #'string= :from-end t)))

(defun om-audio-version-number (name)
  "The first number in NAME (\"iZotope RX 11 Audio Editor\" -> 11), or -1."
  (let ((i (position-if #'digit-char-p name)))
    (if i (parse-integer name :start i :junk-allowed t) -1)))

#+linux
(defun om-installed-audio-editors ()
  "Path of the installed audio editors: for each, the first program found."
  (let ((dirs (om-audio-program-dirs)))
    (loop for (nil . programs) in *om-audio-editors*
          for found = (loop for d in dirs
                            thereis (loop for p in programs
                                          for path = (concatenate 'string d p)
                                          for file = (ignore-errors (probe-file path))
                                          ;; a name: a file, not a folder
                                          when (and file (pathname-name file)) return path))
          when found collect found)))

#-linux
(defun om-installed-audio-editors ()
  "Path of the installed audio editors: for each, the application named exactly
like it, or else its highest version."
  (let ((apps (mapcar (lambda (p) (string-right-trim "/" (namestring p)))
                      (ignore-errors (directory "/Applications/*.app")))))
    (loop for ed in *om-audio-editors*
          for found = (remove-if-not (lambda (a) (let ((n (om-app-name a)))
                                                    (and (>= (length n) (length ed))
                                                         (string-equal ed n :end2 (length ed)))))
                                     apps)
          for best = (or (find ed found :key #'om-app-name :test #'string-equal)
                         (first (sort (copy-list found) #'> :key (lambda (a) (om-audio-version-number (om-app-name a))))))
          when best collect best)))

(defun om-app-name (path)
  (let ((n (car (last (pathname-directory (concatenate 'string path "/"))))))
    #-linux (if (and n (> (length n) 4) (string-equal ".app" n :start2 (- (length n) 4))) (subseq n 0 (- (length n) 4)) n)
    #+linux (or (car (find-if (lambda (ed) (member n (cdr ed) :test #'equal)) *om-audio-editors*))
                n)))

(defun om-ext-sound-editor (&optional (app nil app-p))
  "The path for the external editor of sounds (path of an application, or NIL: the default app of the system).
With APP: set it."
  *audio-editor-path*) 

(defun om-open-sound-with-editor (sound &optional (app (om-ext-sound-editor)))
  (let ((file (ignore-errors (filename sound))))
    (if (not (and file (probe-file file)))
        (om-message-dialog "om-plus: this sound has no file (save it first).")
      (sys:run-shell-command (if app
                                 ;; xdg-open cannot choose the application: run it directly
                                 #+linux (list app (namestring file))
                                 #-linux (list "/usr/bin/open" "-a" app (namestring file))
                               (list #-linux "/usr/bin/open" 
                                     #+linux "/bin/xdg-open"
                                     (namestring file)))
                             :wait nil))))


(defun om-choose-app ()
  (let ((p (capi:prompt-for-file "Choose the application that will open the sounds"
                                 :pathname #-linux "/Applications/" #+linux "/usr/bin/"
                                 :filter #-linux "*.app" #+linux "*"
                                 :operation :open)))
    (and p (string-right-trim "/" (namestring p)))))

(defun om-mark (title on)
  ;; plain ASCII: a check sign (U+2713) in a menu title froze OM's menus
  (if on (concatenate 'string "* " title) title))

(defun om-sound-editor-menu (sound)
  (let ((current (om-ext-sound-editor)))
    (list
     (om-new-leafmenu (format nil "Open with external editor (~A)"
                              (if current (om-app-name current) "default app"))
                      (lambda () (om-open-sound-with-editor sound)))
     (apply #'om-new-menu "External editor"
            (append
             (loop for app in (om-installed-audio-editors)
                   collect (let ((a app))
                             (om-new-leafmenu (om-mark (om-app-name a) (equal a current))
                                              (lambda () (om-ext-sound-editor a) (om-open-sound-with-editor sound a)))))
             (list (om-new-leafmenu (om-mark "Default app" (null current))
                                    (lambda () (om-ext-sound-editor nil) (om-open-sound-with-editor sound nil)))
                   (om-new-leafmenu "Other application..."
                                    (lambda () (let ((a (om-choose-app)))
                                                 (when a (om-ext-sound-editor a) (om-open-sound-with-editor sound a)))))))))))



;;;;;;;;

;;; appele juste apres la creation du workspace
(defun add-snd-prefs ()
  (push-pref-module (list :audio (get-def-vals :audio))))

(add-init-user-func 'add-snd-prefs)








