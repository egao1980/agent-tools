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
