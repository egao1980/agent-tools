(in-package #:agent-tools/tests)

;;; #23: the path checks run, then the tool opens the path by name. A file or
;;; directory swapped for a symlink to outside the root in that gap must not
;;; take the read, write or listing out of the root. *FILE-TOOL-ACCESS-HOOK*
;;; makes the swap land in the gap every time (no timing race). Local POSIX
;;; filesystem only (:if-feature in the .asd).

(defun swap-for-link (root rel target)
  "Move ROOT/REL aside and put a symlink to TARGET (a PATH) in its place."
  (let ((path (p:join root rel)))
    (p:rename-path path (p:join root (format nil "~a.orig" rel)))
    (p:create-symlink path target)))

(defun call-with-swap (when-rel root rel target fn)
  "Call FN with the access hook set to swap ROOT/REL for a link to TARGET
the first time the hook sees WHEN-REL."
  (let ((done nil))
    (let ((*file-tool-access-hook*
            (lambda (tools r)
              (declare (ignore tools))
              (when (and (not done) (string= r when-rel))
                (setf done t)
                (swap-for-link root rel target)))))
      (multiple-value-prog1 (funcall fn)
        (ok done "the swap happened in the gap")))))

(defmacro with-swap ((when-rel root rel target) &body body)
  `(call-with-swap ,when-rel ,root ,rel ,target (lambda () ,@body)))

(defmacro with-race-trees ((root outside) &body body)
  "ROOT holds a.txt and sub/a.txt; OUTSIDE (outside ROOT) holds a.txt and
secret.txt with secret text."
  `(with-root (,outside :local)
     (make-tree ,outside '(("a.txt" "outside-secret") ("secret.txt" "outside-secret")))
     (with-root (,root :local)
       (make-tree ,root '(("a.txt" "inside") ("sub/a.txt" "inside") ("sub/b.txt" "inside")))
       ,@body)))

(defun refused-p (c)
  (typep c 'path-outside-root))

(defun result-or-failure (thunk)
  "(values result condition) of THUNK."
  (handler-case (values (funcall thunk) nil)
    (error (c) (values nil c))))

(deftest swap-read-final-component
  (with-race-trees (root outside)
    (let ((tools (make-file-tools :root root)))
      (multiple-value-bind (r c)
          (with-swap ("a.txt" root "a.txt" (p:join outside "secret.txt"))
            (result-or-failure (lambda () (tool tools "read" "file_path" "a.txt"))))
        (ok (not (has "outside-secret" r)) "no outside byte reaches the result")
        (ok (refused-p c) "refused as outside the root")))))

(deftest swap-read-parent-directory
  (with-race-trees (root outside)
    (let ((tools (make-file-tools :root root)))
      (multiple-value-bind (r c)
          (with-swap ("sub/a.txt" root "sub" (p:ensure-directory outside))
            (result-or-failure (lambda () (tool tools "read" "file_path" "sub/a.txt"))))
        (ok (not (has "outside-secret" r)))
        (ok (refused-p c))))))

(deftest swap-write-final-component
  (with-race-trees (root outside)
    (let ((tools (make-file-tools :root root)))
      (multiple-value-bind (r c)
          (with-swap ("a.txt" root "a.txt" (p:join outside "a.txt"))
            (result-or-failure
             (lambda () (tool tools "write" "file_path" "a.txt" "content" "pwned"))))
        (declare (ignore r))
        (ok (equal "outside-secret" (text-at outside "a.txt")) "the outside file is unchanged")
        (ok (refused-p c))))))

(deftest swap-write-parent-directory
  (with-race-trees (root outside)
    (let ((tools (make-file-tools :root root)))
      (multiple-value-bind (r c)
          (with-swap ("sub/new.txt" root "sub" (p:ensure-directory outside))
            (result-or-failure
             (lambda () (tool tools "write" "file_path" "sub/new.txt" "content" "pwned"))))
        (declare (ignore r))
        (ok (not (exists-at outside "new.txt")) "nothing created outside")
        (ok (refused-p c))))))

(deftest swap-edit-final-component
  (with-race-trees (root outside)
    (let ((tools (make-file-tools :root root)))
      (multiple-value-bind (r c)
          (with-swap ("a.txt" root "a.txt" (p:join outside "a.txt"))
            (result-or-failure
             (lambda () (tool tools "edit" "file_path" "a.txt"
                              "old_string" "outside" "new_string" "pwned"))))
        (declare (ignore r))
        (ok (equal "outside-secret" (text-at outside "a.txt")))
        (ok (refused-p c))))))

(deftest swap-edit-parent-directory
  (with-race-trees (root outside)
    (let ((tools (make-file-tools :root root)))
      (multiple-value-bind (r c)
          (with-swap ("sub/a.txt" root "sub" (p:ensure-directory outside))
            (result-or-failure
             (lambda () (tool tools "multi_edit" "file_path" "sub/a.txt"
                              "edits" (edits '("outside" "pwned"))))))
        (declare (ignore r))
        (ok (equal "outside-secret" (text-at outside "a.txt")))
        (ok (refused-p c))))))

(deftest swap-ls-directory
  (with-race-trees (root outside)
    (let ((tools (make-file-tools :root root)))
      (multiple-value-bind (r c)
          (with-swap ("sub" root "sub" (p:ensure-directory outside))
            (result-or-failure (lambda () (tool tools "ls" "path" "sub"))))
        (ok (not (has "secret.txt" r)) "no outside name is listed")
        (ok (refused-p c))))))

(deftest swap-glob-directory
  (with-race-trees (root outside)
    (let ((tools (make-file-tools :root root)))
      (multiple-value-bind (r c)
          (with-swap ("sub" root "sub" (p:ensure-directory outside))
            (result-or-failure (lambda () (tool tools "glob" "pattern" "**/*.txt"
                                                "path" "sub"))))
        (ok (not (has "secret.txt" r)))
        (ok (refused-p c))))))

(deftest swap-file-during-root-wide-grep
  (with-race-trees (root outside)
    (let* ((tools (make-file-tools :root root))
           (r (with-swap ("sub/b.txt" root "sub/b.txt" (p:join outside "secret.txt"))
                (result-or-failure (lambda () (tool tools "grep" "pattern" "secret"))))))
      (ok (not (has "outside-secret" r)) "a file swapped after the walk listed it is not read"))))

(deftest swap-directory-during-root-wide-grep
  (with-race-trees (root outside)
    (let* ((tools (make-file-tools :root root))
           (r (with-swap ("sub" root "sub" (p:ensure-directory outside))
                (result-or-failure (lambda () (tool tools "grep" "pattern" "secret"))))))
      (ok (not (has "outside-secret" r)) "nothing below a directory swapped before the walk enters it"))))

;;; Neighbours of #23.

(defun native (root rel)
  (uiop:native-namestring (merge-pathnames rel (uiop:ensure-directory-pathname (p:as-posix root)))))

(deftest swap-in-a-fifo
  (with-race-trees (root outside)
    (let ((tools (make-file-tools :root root))
          (done nil))
      (let ((*file-tool-access-hook*
              (lambda (tools r)
                (declare (ignore tools))
                (when (and (not done) (string= r "a.txt"))
                  (setf done t)
                  (p:rename-path (p:join root "a.txt") (p:join root "a.txt.orig"))
                  (uiop:run-program (list "mkfifo" (native root "a.txt")))))))
        (let ((c (failure (tool tools "read" "file_path" "a.txt"))))
          (ok done)
          (ok (typep c 'a:tool-input-error) "refused, the read does not block on the FIFO")
          (ok (has "regular file" (message c))))))))

(deftest dotdot-after-a-link-is-lexical
  (with-race-trees (root outside)
    (p:create-symlink (p:join root "out") (p:ensure-directory outside))
    (let ((tools (make-file-tools :root root)))
      (ok (has "inside" (tool tools "read" "file_path" "out/../a.txt"))
          "out/../a.txt is a.txt of the root, never ../a.txt of the link's target"))))

(deftest root-that-is-a-link
  (with-race-trees (root outside)
    (let ((alias (p:join (p:parent outside) (format nil "alias-~36R" (random (expt 36 6))))))
      (p:create-symlink alias root)
      (unwind-protect
           (let ((tools (make-file-tools :root (p:ensure-directory alias))))
             (p:create-symlink (p:join root "out") (p:ensure-directory outside))
             (ok (has "inside" (tool tools "read" "file_path" "sub/a.txt")))
             (ok (refused-p (failure (tool tools "read" "file_path" "out/secret.txt")))))
        (p:unlink alias)))))

(deftest case-folded-link-name
  (with-race-trees (root outside)
    (p:create-symlink (p:join root "out") (p:ensure-directory outside))
    (if (not (probe-file (native root "OUT")))
        (skip "case-sensitive filesystem")
        (let ((tools (make-file-tools :root root)))
          (ok (refused-p (failure (tool tools "read" "file_path" "OUT/secret.txt")))
              "another spelling of a link out is refused too")
          (ok (refused-p (failure (tool tools "write" "file_path" "OUT/new.txt" "content" "x"))))
          (ok (not (exists-at outside "new.txt")))))))

(deftest hard-link-to-outside-file
  (with-race-trees (root outside)
    (uiop:run-program (list "ln" (native outside "secret.txt") (native root "hard.txt")))
    (let ((tools (make-file-tools :root root)))
      (ok (has "outside-secret" (tool tools "read" "file_path" "hard.txt"))
          "known gap: a hard link is the same file; read sees its content")
      (tool tools "write" "file_path" "hard.txt" "content" "replaced")
      (ok (equal "outside-secret" (text-at outside "secret.txt"))
          "a write replaces the name; the outside file keeps its content")
      (ok (equal "replaced" (text-at root "hard.txt"))))))
