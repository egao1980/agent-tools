(in-package #:agent-tools/tests)

;;; Rule public-api-only: src/ and tests/ use other systems through their
;;; exports only. Any PKG::NAME outside strings and comments fails (#24).

(defun %double-colon-lines (file)
  "Line numbers of `::' in FILE's code, skipping strings, comments,
|escaped| names and character literals."
  (let ((text (uiop:read-file-string file))
        (line 1)
        (hits '()))
    (loop with i = 0
          with n = (length text)
          while (< i n)
          do (let ((c (char text i)))
               (cond ((char= c #\Newline) (incf line) (incf i))
                     ((char= c #\;)
                      (setf i (or (position #\Newline text :start i) n)))
                     ((and (char= c #\#) (< (1+ i) n) (char= (char text (1+ i)) #\|))
                      (loop with depth = 0
                            do (cond ((>= i n) (return))
                                     ((and (char= (char text i) #\#) (< (1+ i) n)
                                           (char= (char text (1+ i)) #\|))
                                      (incf depth) (incf i 2))
                                     ((and (char= (char text i) #\|) (< (1+ i) n)
                                           (char= (char text (1+ i)) #\#))
                                      (decf depth) (incf i 2)
                                      (when (zerop depth) (return)))
                                     (t (when (char= (char text i) #\Newline) (incf line))
                                        (incf i)))))
                     ((and (char= c #\#) (< (1+ i) n) (char= (char text (1+ i)) #\\))
                      (incf i 3))
                     ((member c '(#\" #\|))
                      (incf i)
                      (loop while (and (< i n) (char/= (char text i) c))
                            do (case (char text i)
                                 (#\\ (incf i))
                                 (#\Newline (incf line)))
                               (incf i))
                      (incf i))
                     ((and (char= c #\:) (< (1+ i) n) (char= (char text (1+ i)) #\:))
                      (push line hits)
                      (incf i 2))
                     (t (incf i)))))
    (nreverse hits)))

(deftest no-other-system-internals
  (let* ((root (asdf:system-source-directory "agent-tools"))
         (files (append (directory (merge-pathnames "src/*.lisp" root))
                        (directory (merge-pathnames "tests/*.lisp" root)))))
    (ok (> (length files) 10) "the sources are found")
    (dolist (file files)
      (let ((lines (%double-colon-lines file)))
        (ok (null lines)
            (format nil "~A: PKG::NAME on line~P ~{~D~^, ~}"
                    (file-namestring file) (length lines) lines))))))
