;;;; Standalone public site. Never load or contact the user's window manager.
(require :asdf)
(let ((root (truename (or (uiop:getenv "FLUXION_ROOT") "../../Fluxion/"))))
  (push root asdf:*central-registry*)
  (assert (equal root (truename (asdf:system-source-directory "fluxion")))))
(if (find-package :quicklisp)
    (uiop:symbol-call :quicklisp :quickload "fluxion/hunchentoot" :silent t)
    (asdf:load-system "fluxion/hunchentoot"))

(defpackage #:rhizome.site
  (:use #:cl)
  (:local-nicknames (#:fx #:fluxion)))
(in-package #:rhizome.site)

(defparameter *layouts*
  '(("even" "Even" "Four frames, one window in each.")
    ("master-stack" "Master stack" "Editor on the left. Three windows share the frame on the right.")
    ("monocle" "Monocle" "One frame. Only the selected window is visible.")))
(defparameter *windows* '("Editor" "Viewer" "Terminal" "Notes"))

(defun window-body (name layout &aux (*print-pretty* nil))
  (spinneret:with-html-string
    (cond
      ((equal name "Editor")
       (:pre (:span "; config.lisp") #\Newline #\Newline
             "(" (:b "defun") " arrange ()" #\Newline
             "  (" (:b "rhizome:switch-layout") #\Newline
             "    (rhizome:current-output)" #\Newline
             "    " (:i (format nil ":~A" layout)) "))"))
      ((equal name "Viewer")
       (:img :src "/horizon.webp" :alt "Sun setting over layers of mountains" :width "1536" :height "1024"))
      ((equal name "Terminal")
       (:pre (:span "Common Lisp / SBCL") #\Newline #\Newline
             (:b "CL-USER> ") "(arrange)" #\Newline
             "; switched to " (:i (string-upcase layout)) #\Newline
             (:b "CL-USER> ") (:span :class "cursor")))
      ((equal name "Notes")
       (:div :class "notes" (:strong "Studio notes")
         (:p "01  /  Arrange the windows")
         (:p "02  /  Pick a background")
         (:p "03  /  Write a keybinding"))))))

(defun desktop-html ()
  (let* ((spec (first *layouts*))
         (layout (first spec))
         (focus (first *windows*)))
    (spinneret:with-html-string
      (:div :id "desktop"
        (:div :class "controls"
          (:div :class "layouts" :role "group" :aria-label "Layout"
            (loop for (id label description) in *layouts* do
              (:button :type "button" :data-layout id :data-description description
                :aria-pressed (if (equal id layout) "true" "false")
                (:span :class id :aria-hidden "true") label)))
          (:button :class "reset" :type "button" "Reset"))
        (:div :class "display"
          (:div :class "bar"
            (:img :src "/mark.svg" :alt "" :width "18" :height "18")
            (:span "01") (:span "02") (:span "03")
            (:strong (second spec))
            (:span "14:32"))
          (:div :class (format nil "tiles ~A" layout)
            (dolist (name *windows*)
              (let ((active (equal name focus)))
                (:div :class (format nil "tile ~A~A" name (if active " focused" ""))
                  (:div :class "title" name)
                  (:div :class "pane" (:raw (window-body name layout)))
                  (:button :type "button" :class "select-window" :data-focus name
                    :aria-label (format nil "Focus ~A" name)
                    :aria-pressed (if active "true" "false"))))))
          (:div :class "dock" :role "group" :aria-label "Focus a window"
            (dolist (name *windows*)
              (:button :type "button" :data-focus name
                :aria-pressed (if (equal name focus) "true" "false") name))))
        (:div :class "readout" :aria-live "polite" :aria-atomic "true"
          (:code "(" (:b "rhizome:switch-layout") " (rhizome:current-output) " (:i (format nil ":~A" layout)) ")")
          (:p (third spec) " Focus: " focus "."))))))

(defparameter *template* (uiop:read-file-string "index.html"))
(defparameter *marker* "<!-- desktop -->")
(defparameter *split* (or (search *marker* *template*) (error "Missing desktop marker")))

(defun home ()
  (let ((body (concatenate 'string (subseq *template* 0 *split*)
                           (desktop-html)
                           (subseq *template* (+ *split* (length *marker*))))))
    (list 200 '(:content-type "text/html; charset=utf-8" :cache-control "no-store"
                :x-frame-options "DENY" :referrer-policy "no-referrer"
                :content-security-policy "default-src 'self'; object-src 'none'; frame-ancestors 'none'; base-uri 'none'")
          (list (fx:render-page
                 :title "Rhizome | A programmable Wayland window manager in Common Lisp"
                 :head-html "<link rel='icon' href='/mark.svg'><link rel='stylesheet' href='/site.css'>
<meta name='theme-color' content='#090c0d'>
<meta name='description' content='Explore Rhizome, a tiling window manager for River. Try the interactive layout playground and see how Common Lisp controls a Wayland desktop.'>"
                 :script-path "/playground.js" :body-html body)))))

(defparameter *assets*
  '(("/site.css" "text/css" "site.css")
    ("/playground.js" "application/javascript" "playground.js")
    ("/mark.svg" "image/svg+xml" "mark.svg")
    ("/root.webp" "image/webp" "root.webp")
    ("/horizon.webp" "image/webp" "horizon.webp")
    ("/grotesk.woff2" "font/woff2" "fonts/space-grotesk.woff2")
    ("/mono.woff2" "font/woff2" "fonts/ibm-plex-mono.woff2")))

(defun routes (handler)
  ;; Serve the public page before Fluxion creates a session. No live actions.
  (declare (ignore handler))
  (lambda (env)
    (let* ((path (getf env :path-info))
           (method (getf env :request-method))
           (asset (assoc path *assets* :test #'equal)))
      (cond
        ((and (member method '(:get :head)) asset)
         (list 200 (list :content-type (second asset)) (truename (third asset))))
        ((and (member method '(:get :head)) (equal path "/")) (home))
        (t '(404 (:content-type "text/plain") ("Not found")))))))

(defvar *stopping* nil)
(defun main ()
  (let* ((*default-pathname-defaults* (uiop:getcwd))
         (app (fx:make-fluxion-app :server :hunchentoot
                                  :port (parse-integer (or (uiop:getenv "PORT") "5315"))
                                  :max-thread-count 128
                                  :max-accept-count 160 :listen-backlog 128
                                  :request-log nil)))
    (fx:add-middleware app #'routes)
    (dolist (signal (list sb-unix:sigint sb-unix:sigterm))
      (sb-sys:enable-interrupt signal (lambda (&rest args) (declare (ignore args)) (setf *stopping* t))))
    (unwind-protect
         (progn (fx:start app nil :address "127.0.0.1" :debug nil)
                (loop until *stopping* do (sleep .25)))
      (fx:stop app))))

(let ((output (uiop:getenv "RHIZOME_SITE_BUILD")))
  (if output
      (sb-ext:save-lisp-and-die output :executable t :save-runtime-options t
                                :toplevel (lambda () (sb-ext:disable-debugger) (main) (sb-ext:exit)))
      (main)))
