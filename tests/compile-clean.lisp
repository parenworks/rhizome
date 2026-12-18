;;; Compile guard: no full WARNING is raised while any rhizome source
;;; file compiles cold. ASDF treats such a warning as a compile failure,
;;; so one such file makes a cold ASDF:LOAD-SYSTEM signal
;;; COMPILE-FILE-ERROR even though QL:QUICKLOAD still loads the system.
;;; Style warnings are allowed. Undefined-variable warnings that SBCL
;;; defers to the end of the compilation unit are not checked; they do
;;; not fail ASDF:LOAD-SYSTEM either.
;;;
;;; The components compile and load one at a time, the same way
;;; ASDF:LOAD-SYSTEM does, so that a file fails here exactly when it
;;; fails there.
(require :asdf)

(require :sb-posix)

(ql:quickload (asdf:system-depends-on (asdf:find-system :rhizome)) :silent t)

(defvar *cc-pass* 0)
(defvar *cc-fail* 0)

(defun cc-ok (name actual expected)
  (if (equal actual expected)
      (progn (incf *cc-pass*) (format t "~&PASS: ~A~%" name))
      (progn (incf *cc-fail*)
             (format t "~&FAIL: ~A (got ~S, wanted ~S)~%" name actual expected))))

(defun cc-compile-components (components fasl-dir)
  "Compile and load each of COMPONENTS, writing fasls under FASL-DIR.
Return a list of (FILE-NAME . WARNING-TEXTS), one entry per file whose
COMPILE-FILE returned FAILURE-P true, in compile order."
  (let ((failures '()))
    (with-compilation-unit ()
      (dolist (component components)
        (let* ((source (asdf:component-pathname component))
               (fasl (merge-pathnames
                      (make-pathname :name (pathname-name source) :type "fasl")
                      fasl-dir))
               (texts '()))
          (multiple-value-bind (output warnings-p failure-p)
              (handler-bind ((warning
                               (lambda (c)
                                 (unless (typep c 'style-warning)
                                   (push (substitute #\Space #\Newline (princ-to-string c))
                                         texts)))))
                (compile-file source :output-file fasl))
            (declare (ignore warnings-p))
            (when failure-p
              (push (cons (file-namestring source) (nreverse texts)) failures))
            (when output
              (load output))))))
    (nreverse failures)))

(let* ((system (asdf:find-system :rhizome))
       (components (asdf:required-components
                    system :other-systems nil
                           :component-type 'asdf:cl-source-file
                           :goal-operation 'asdf:load-op))
       (fasl-dir (uiop:ensure-directory-pathname
                  (format nil "~Arhizome-compile-clean-~D"
                          (uiop:native-namestring (uiop:temporary-directory))
                          (sb-posix:getpid))))
       (failures '()))
  (format t "~&;;; source directory: ~A~%" (asdf:system-source-directory system))
  (ensure-directories-exist fasl-dir)
  (unwind-protect
       (setf failures (cc-compile-components components fasl-dir))
    (uiop:delete-directory-tree fasl-dir :validate t :if-does-not-exist :ignore))

  (cc-ok "the system lists more than one source file"
         (> (length components) 1) t)

  (dolist (failure failures)
    (format t "~&;;; ~A:~{~%;;;   ~A~}~%" (car failure) (cdr failure)))

  (cc-ok "no source file compiles with a full WARNING"
         (mapcar #'car failures) nil))

(format t "~&=== ~A passed, ~A failed ===~%" *cc-pass* *cc-fail*)
(uiop:quit (if (zerop *cc-fail*) 0 1))
