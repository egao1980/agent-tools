(in-package #:agent-tools/tests)

;;; #26 with the real Seatbelt: the command can open its own terminal and no other.

(deftest seatbelt-own-terminal-only
  (with-real-shell (tools root :pty (stack-compute-seatbelt:make-seatbelt-backend) "seatbelt")
    (pty:with-pty (other '("sleep" "30"))
      (let ((foreign (pty:pty-terminal-name other)))
        (ok (sc:terminal-device-name-p foreign))
        (ok (has "own-open" (bash tools "t=$(tty <&2); exec 3<>\"$t\" && echo own-open >&3"))
            "its own terminal, by name")
        (ok (has "tty-open" (bash tools "exec 3<>/dev/tty && echo tty-open >&3")))
        (ok (has "size-50 512" (bash tools "echo size-$(stty size </dev/tty)"))
            "terminal requests work")
        (let ((r (bash tools (format nil "if (exec 3<>~a) 2>/dev/null; then echo other-open; else echo other-closed; fi"
                                     foreign))))
          (ok (has "other-closed" r) "another terminal stays closed")
          (ok (not (has "other-open" r)))))))
  (with-real-shell (tools root :process (stack-compute-seatbelt:make-seatbelt-backend) "seatbelt")
    (ok (has "closed" (bash tools "if (exec 3<>/dev/tty) 2>/dev/null; then echo open; else echo closed; fi"))
        "without a pty no terminal is open")))
