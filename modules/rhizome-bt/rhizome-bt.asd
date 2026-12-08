(asdf:defsystem #:rhizome-bt
  :description "The rhizome bluetooth module: scan, connect, disconnect,
pair, power — the bluetooth configurator (bluetoothctl + BlueZ)"
  :author "parenworks"
  :license "AGPL-3.0"
  :depends-on (#:rhizome)
  :components ((:file "bt")))
