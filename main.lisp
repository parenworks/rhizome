;;; Main entry point for Rhizome
;;;
;;; Usage:
;;;   1. Start river (nested in WSLg or on a TTY)
;;;   2. Run: sbcl --load rhizome.asd --eval '(rhizome:run)'
;;;
;;; Or as a script:
;;;   ./rhizome.lisp
;;;
;;; Send commands to a running WM via the IPC socket:
;;;   rhizome-cmd switch-layout :even
;;;   rhizome-cmd "(* 2 21)"        ; any Lisp form, evaluated live

(in-package #:rhizome)

(defparameter *rhizome-version* nil
  "The version string baked into a deployed binary at build time
(the Makefile's binary target sets it from the .asd before saving
the image - the deployed image has no ASDF registry to look it up
at runtime).")

(defun rhizome-version ()
  "The version we report: the baked-in one, else the source tree's."
  (or *rhizome-version*
      (ignore-errors
        (asdf:component-version (asdf:find-system :rhizome)))
      "dev"))

(defun main ()
  "Entry point for standalone execution (the deployed binary).
argv dispatch: no arguments (or a non-option) runs the WM; --bar
runs the bar process (the WM spawns us that way - see
bar-launch-argv); -V or --rhizome-version prints the version.
NOTE: plain --version is consumed by the SBCL runtime itself
(before the core boots - runtime.c print_version), so it reports
SBCL's version; ours is deliberately a different flag."
  (let ((args (cdr sb-ext:*posix-argv*)))
    (cond ((member "--bar" args :test #'string=)
           (handler-case
               (run-bar)
             (error (e)
               (format t "~&; Rhizome: bar fatal error: ~A~%" e)
               (uiop:quit 1)))
           (uiop:quit 0))
          ((member "--rhizome-version" args :test #'string=)
           (format t "~&rhizome ~A~%" (rhizome-version))
           (uiop:quit 0))
          ((member "-V" args :test #'string=)
           (format t "~&rhizome ~A~%" (rhizome-version))
           (uiop:quit 0))
          (t
           (format t "~&; Rhizome: River Wayland layout generator~%")
           (format t "~&; Rhizome: Connecting to river compositor...~%")
           (handler-case
               (run)
             (error (e)
               (format t "~&; Rhizome: fatal error: ~A~%" e)
               (uiop:quit 1)))
           (uiop:quit 0)))))

;;; Allow running as a script with: sbcl --script rhizome.lisp
#+sbcl
(when (eq (sb-ext:posix-getenv "RHIZOME_SCRIPT") "1")
  (main))
