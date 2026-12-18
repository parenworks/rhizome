;;; Tests for config merging (MERGE-PLIST, CONFIGURE): two config
;;; plists merge key by key at any depth, whatever their values are,
;;; while bar module lists, :new-window preference lists, and window
;;; rules replace wholesale, whatever they contain. Pure config
;;; operations; every CONFIGURE runs with the bar disabled.
(ql:quickload :rhizome)

(in-package #:rhizome)

;; Never start the bar from a test run
(configure '(:bar (:enabled nil)))

(let ((pass 0) (fail 0))
  (flet ((ok (name actual expected)
           (if (equal actual expected)
               (progn (incf pass)
                      (format t "~&PASS: ~A~%" name))
               (progn (incf fail)
                      (format t "~&FAIL: ~A (got ~S, wanted ~S)~%"
                              name actual expected))))
         (keys (plist &rest names)
           (mapcar (lambda (name) (getf plist name :missing)) names)))

    ;; --- groups merge whatever their values are ---

    (let ((merged (merge-plist '(:pointer (:warp-on-switch nil
                                           :xcursor-size 32))
                               '(:pointer (:output-focus :niri)))))
      (ok "a keyword value in a group keeps its sibling keys"
          (keys (getf merged :pointer)
                :warp-on-switch :xcursor-size :output-focus)
          '(nil 32 :niri)))

    (let ((merged (merge-plist '(:frames (:prune-empty :auto
                                          :split-mode :even))
                               '(:frames (:prune-empty :never)))))
      (ok "a group holding only keyword values merges key by key"
          (keys (getf merged :frames) :prune-empty :split-mode)
          '(:never :even)))

    (let ((merged (merge-plist
                   '(:tiling (:auto-split t
                              :placement (:policy :stumpwm
                                          :new-window (:focused))))
                   '(:tiling (:placement (:new-window (:empty :focused)))))))
      (ok "a nested group keeps its keys when :new-window replaces"
          (list (getf (getf merged :tiling) :auto-split)
                (keys (getf (getf merged :tiling) :placement)
                      :policy :new-window))
          '(t (:stumpwm (:empty :focused)))))

    (let ((merged (merge-plist
                   '(:tiling (:placement (:policy :stumpwm :new-frame :empty)))
                   '(:tiling (:placement (:new-frame :last-window))))))
      (ok "a nested group of keyword values merges key by key"
          (keys (getf (getf merged :tiling) :placement) :policy :new-frame)
          '(:stumpwm :last-window)))

    (let ((merged (merge-plist
                   '(:theme (:name "t"
                             :elements (:bar-hover :muted
                                        :launcher-match :accent)))
                   '(:theme (:elements (:launcher-match :focus))))))
      (ok "theme elements set to roles merge key by key"
          (keys (getf (getf merged :theme) :elements)
                :bar-hover :launcher-match)
          '(:muted :focus)))

    ;; --- lists that are values replace wholesale ---

    (let ((merged (merge-plist (default-config)
                               '(:bar (:modules (:right (:layout :windows)))))))
      (ok "a bar module list replaces wholesale"
          (keys (getf (getf merged :bar) :modules) :left :right)
          '((:workspaces :layout :windows) (:layout :windows))))

    (let ((merged (merge-plist
                   '(:tiling (:placement (:new-window (:empty :focused))))
                   '(:tiling (:placement (:new-window (:last :unfocused)))))))
      (ok "a placement preference list replaces wholesale"
          (getf (getf (getf merged :tiling) :placement) :new-window)
          '(:last :unfocused)))

    (let ((merged (merge-plist
                   '(:tiling (:placement (:policy :stumpwm
                                          :new-window (:empty :focused))))
                   '(:tiling (:placement (:new-window (:last my-pick)))))))
      (ok "a preference list holding a function symbol replaces"
          (keys (getf (getf merged :tiling) :placement) :policy :new-window)
          '(:stumpwm (:last my-pick))))

    (let ((merged (merge-plist
                   '(:tiling (:placement (:new-window (:last my-pick))))
                   '(:tiling (:placement (:new-window (:empty :focused)))))))
      (ok "a preference list replaces one holding a function symbol"
          (getf (getf (getf merged :tiling) :placement) :new-window)
          '(:empty :focused)))

    (let ((merged (merge-plist
                   '(:bar (:modules (:right (:tray (:icons ((:icon "a")))))))
                   '(:bar (:modules (:right (:layout :windows)))))))
      (ok "a module list replaces one holding an icons module"
          (getf (getf (getf merged :bar) :modules) :right)
          '(:layout :windows)))

    (let ((merged (merge-plist
                   '(:bar (:modules (:left (:workspaces (:icons ((:icon "a")))
                                            :layout :windows))))
                   '(:bar (:modules (:left (:clock (:icons ((:icon "b"))))))))))
      (ok "a mixed module list replaces a mixed module list"
          (getf (getf (getf merged :bar) :modules) :left)
          '(:clock (:icons ((:icon "b"))))))

    (let ((merged (merge-plist '(:window-rules ((:match "a" :float t)))
                               '(:window-rules ((:match "b" :workspace 2))))))
      (ok "window rules replace wholesale"
          (getf merged :window-rules)
          '((:match "b" :workspace 2))))

    (let* ((base (list :gaps (list :inner 6)))
           (merged (merge-plist base '(:gaps (:inner 0)))))
      (ok "a scalar replaces and the base is left unchanged"
          (list (getf (getf merged :gaps) :inner)
                (getf (getf base :gaps) :inner))
          '(0 6)))

    ;; --- configure ---

    (let ((*config* (merge-plist (default-config) '(:bar (:enabled nil)))))
      (configure '(:pointer (:output-focus :niri)))
      (ok "configure of :pointer keeps :warp-on-switch"
          (keys (getf *config* :pointer) :warp-on-switch :output-focus)
          '(t :niri)))

    (let ((*config* (merge-plist (default-config) '(:bar (:enabled nil)))))
      (configure '(:bar (:modules (:right (:tray (:icons ((:icon "flameshot"
                                                           :on-click "flameshot gui"))))))))
      (ok "configure of tray and icons modules replaces :right"
          (config-get '(:bar :modules :right))
          '(:tray (:icons ((:icon "flameshot" :on-click "flameshot gui"))))))

    (let ((*config* (merge-plist (default-config) '(:bar (:enabled nil)))))
      (configure '(:bar (:modules (:right (:volume (:icons ((:icon "x"))))))))
      (ok "configure of volume and icons modules replaces :right"
          (config-get '(:bar :modules :right))
          '(:volume (:icons ((:icon "x")))))))

  (format t "~&=== ~A passed, ~A failed ===~%" pass fail)
  (unless (zerop fail) (uiop:quit 1)))

(uiop:quit 0)
