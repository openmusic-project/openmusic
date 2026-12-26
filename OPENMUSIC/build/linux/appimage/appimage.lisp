;;; Loaded at startup from the init/ folder of the AppImage only.
;;; The dynamic linker has already read LD_LIBRARY_PATH: give the programs
;;; launched by OM (LilyPond, browser, players...) the user's own value back.
(let ((host (lispworks:environment-variable "OM_HOST_LD_LIBRARY_PATH")))
  (setf (lispworks:environment-variable "LD_LIBRARY_PATH")
        (if (equal host "") nil host)))
