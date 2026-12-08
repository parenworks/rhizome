;;; bt-module.lisp — tests for the rhizome-bt bluetooth module.

;;; Suite: pure-function tests — parse (bluetoothctl's Device lines),
;;; the placeholder-name filter, the empty-part survival in the
;;; segment filter. The radio calls (scan/connect) are exercised
;;; live, not here.

(ql:quickload :rhizome)
;; load the module the same way a config file does
(let ((*package* (find-package :cl-user))
      (*module-directory*
        (make-pathname
          :directory (append (pathname-directory
                               (asdf:system-source-directory :rhizome))
                              '("modules")))))
  (rhizome:load-module "rhizome-bt"))

(rhizome:configure '(:bar (:enabled nil)))

(let ((pass 0) (fail 0))
  (flet ((ok (name actual expected)
             (if (equal actual expected)
                 (progn (incf pass)
                        (format t "~&;;; bt-module: PASS: ~A~%" name))
                 (progn (incf fail)
                        (format t "~&;;; bt-module: FAIL: ~A~%  wanted ~S~%  got    ~S~%"
                                name expected actual)))))
    ;; parse: named devices
    (ok "parse one named device"
        (rhizome::bt-parse-devices "Device E4:BA:A1:04:A6:1B HHKB-Hybrid_1
")
        '((:mac "E4:BA:A1:04:A6:1B" :name "HHKB-Hybrid_1")))
    ;; parse: multi-word names stay whole
    (ok "parse multi-word name"
        (rhizome::bt-parse-devices "Device 11:22:33:44:55:66 MX Ergo S")
        '((:mac "11:22:33:44:55:66" :name "MX Ergo S")))
    ;; parse: empty and junk lines
    (ok "parse empty"
        (rhizome::bt-parse-devices "") nil)
    (ok "parse junk lines"
        (rhizome::bt-parse-devices
          "bluetoothctl: warning
[bluetoothctl] prompt junk") nil)
    ;; parse: many devices
    (ok "parse many devices"
        (length (rhizome::bt-parse-devices
                  "Device AA:AA:AA:AA:AA:AA One
Device BB:BB:BB:BB:BB:BB Two
Device CC:CC:CC:CC:CC:CC Three Name"))
        3)
    ;; placeholder detection: bluetoothctl's auto-generated names
    (ok "placeholder detected"
        (rhizome::bt-placeholder-name-p "5B-41-0E-23-5E-1C" "5B:41:0E:23:5E:1C")
        t)
    (ok "real name not placeholder"
        (rhizome::bt-placeholder-name-p "HHKB-Hybrid_1" "E4:BA:A1:04:A6:1B")
        nil)
    ;; named-device-p: the menu's noise filter
    (ok "named device accepted"
        (rhizome::bt-named-device-p
          '(:mac "E4:BA:A1:04:A6:1B" :name "HHKB-Hybrid_1"))
        t)
    (ok "placeholder device rejected"
        (rhizome::bt-named-device-p
          '(:mac "5B:41:0E:23:5E:1C" :name "5B-41-0E-23-5E-1C"))
        nil)
    (ok "empty name rejected"
        (rhizome::bt-named-device-p '(:mac "AA:BB" :name ""))
        nil))
  (format t "~&;;; bt-module: ~D passed, ~D failed~%" pass fail)
  (uiop:quit (if (zerop fail) 0 1)))
