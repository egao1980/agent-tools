(in-package #:agent-tools/tests)

;;; #26: the pty executor gives the sandbox the name of the one terminal it made for the
;;; command. Unix.

(defclass terminal-backend (recording-backend)
  ((terminals :initform '() :accessor backend-terminals
              :documentation "The CONFINEMENT-TERMINAL of each launch, newest first.")))

(defmethod sc:backend-confine-argv :before ((b terminal-backend) confinement argv directory tmp)
  (declare (ignore argv directory tmp))
  (push (sc:confinement-terminal confinement) (backend-terminals b)))

(defun make-terminal-backend (&key (features sc:+confinement-features+) program)
  (make-instance 'terminal-backend :features features :program program))

(deftest-executors confined-terminal-is-the-jobs-own
  (let ((b (make-terminal-backend)))
    (with-confined-shell (tools root executor b) '()
      (let ((r (bash tools "tty <&1")))
        (ok (= 1 (length (backend-terminals b))))
        (let ((terminal (first (backend-terminals b))))
          (if (eq executor :pty)
              (progn
                (ok (sc:terminal-device-name-p terminal))
                (ok (has terminal r) "the child's terminal is the one the sandbox allows"))
              (ok (null terminal) "no terminal was made, none is allowed")))))))

(deftest confined-terminal-needs-the-feature
  ;; a backend that cannot allow one terminal runs as before, without :TERMINAL
  (let ((b (make-terminal-backend :features (remove :terminal sc:+confinement-features+))))
    (with-confined-shell (tools root :pty b) '()
      (ok (has "hi" (bash tools "echo hi")))
      (ok (equal '(nil) (backend-terminals b))))))

(defclass watching-pty-backend (pty:pty-backend)
  ((native :initarg :native :reader watched-backend)
   (on-open :initarg :on-open :reader on-open))
  (:documentation "NATIVE, telling ON-OPEN of every pty it opens."))

(defmethod pty:backend-open-pty ((b watching-pty-backend) &key cols rows)
  (let ((pty (pty:backend-open-pty (watched-backend b) :cols cols :rows rows)))
    (funcall (on-open b) pty)
    pty))

(deftest confined-refusal-closes-the-pty
  (let ((opened '())
        (native pty:*pty-backend*))
    (let ((pty:*pty-backend* (make-instance 'watching-pty-backend
                                            :native native
                                            :on-open (lambda (pty) (push pty opened)))))
      (let ((b (make-terminal-backend :features (remove :network-none sc:+confinement-features+))))
        (with-confined-shell (tools root :pty b) '()
          (ok (refused (lambda () (bash tools "echo hi"))))
          (ok (null (shell-tools-jobs tools)))))
      (ok (every #'pty:pty-closed-p opened) "no pty is left open after a refusal"))))
