(in-package #:agent-tools/tests)

;;; Local filesystem only (no symlinks on the Windows local filesystem; this
;;; file is :if-feature (:not (:or :windows :win32))). A symlink inside the
;;; root that points outside it is an escape; one that stays inside is fine.

(deftest symlink-escape-is-refused
  (with-root (outside :local)
    (make-tree outside '(("secret.txt" "s3cret")))
    (with-root (root :local)
      (make-tree root '(("real/a.txt" "inside")))
      (p:create-symlink (p:join root "out") (p:ensure-directory outside))
      (p:create-symlink (p:join root "lnk") (p:ensure-directory (p:join root "real")))
      (let ((tools (make-file-tools :root root)))
        (ok (typep (failure (tool tools "read" "file_path" "out/secret.txt"))
                   'path-outside-root))
        (ok (typep (failure (tool tools "write" "file_path" "out/new.txt" "content" "x"))
                   'path-outside-root))
        (ok (not (exists-at outside "new.txt")) "nothing written through the link")
        (ok (typep (failure (tool tools "edit" "file_path" "out/secret.txt"
                                  "old_string" "s3cret" "new_string" "x"))
                   'path-outside-root))
        (ok (equal "s3cret" (text-at outside "secret.txt")))
        (ok (typep (failure (tool tools "ls" "path" "out")) 'path-outside-root))
        (ok (typep (failure (tool tools "grep" "pattern" "s3cret" "path" "out"))
                   'path-outside-root))
        (ok (not (has "secret.txt" (tool tools "grep" "pattern" "s3cret")))
            "a root-wide grep does not follow the link out")
        (ok (equal '("real/a.txt") (lines (tool tools "glob" "pattern" "**/*")))
            "nor does a root-wide glob, and directory links are not descended")
        (ok (equal '("lnk/" "real/") (lines (tool tools "ls")))
            "ls leaves out a link that resolves outside the root; lnk/ is listed")
        (testing "a link that stays inside the root works"
          (ok (has "inside" (tool tools "read" "file_path" "lnk/a.txt"))))))))

;;; #15: the permission resource names the file the call reaches, so a deny
;;; on the link's target holds through an in-root link.
(deftest symlink-inside-root-keeps-deny-rules
  (with-root (root :local)
    (make-tree root '(("secrets/key" "topsecret") ("a.txt" "a")))
    (p:create-symlink (p:join root "link") (p:ensure-directory (p:join root "secrets")))
    (p:create-symlink (p:join root "alias.txt") (p:join root "secrets/key"))
    (let ((tools (make-file-tools :root root))
          (rules (a:coerce-permission-rules
                  '(("read" "*" :allow) ("write" "*" :allow)
                    ("read" "path:secrets/*" :deny) ("write" "path:secrets/*" :deny)))))
      (ok (equal '("path:link/key" "path:secrets/key")
                 (resources tools "read" "file_path" "link/key"))
          "the argument form, then the resolved form")
      (ok (eq :deny (a:permission-rules-effect
                     rules "read" (resources tools "read" "file_path" "link/key"))))
      (ok (equal '("path:alias.txt" "path:secrets/key")
                 (resources tools "read" "file_path" "alias.txt"))
          "a file link")
      (ok (equal '("path:link/new.txt" "path:secrets/new.txt")
                 (resources tools "write" "file_path" "link/new.txt" "content" "x"))
          "a file that does not exist yet, below a link")
      (ok (eq :deny (a:permission-rules-effect
                     rules "write" (resources tools "write" "file_path" "link/new.txt"
                                              "content" "x"))))
      (ok (equal '("path:a.txt") (resources tools "read" "file_path" "a.txt"))
          "no link: one resource"))))

;;; Review 2026-12-17: read on a FIFO blocked its worker for good.
(deftest read-refuses-special-files
  (with-root (root :local)
    (make-tree root '(("a.txt" "a")))
    (uiop:run-program (list "mkfifo" (uiop:native-namestring
                                      (merge-pathnames "pipe" (uiop:ensure-directory-pathname
                                                               (p:as-posix root))))))
    (let ((tools (make-file-tools :root root)))
      (let ((c (failure (tool tools "read" "file_path" "pipe"))))
        (ok (typep c 'a:tool-input-error))
        (ok (has "not a regular file" (message c))))
      (ok (typep (failure (tool tools "edit" "file_path" "pipe" "old_string" "a" "new_string" "b"))
                 'a:tool-input-error)))))
