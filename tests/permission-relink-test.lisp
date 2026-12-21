(in-package #:agent-tools/tests)

;;; #29: the permission check sees "path:ln" and "path:a.txt" for ln -> a.txt;
;;; an in-root link retargeted to b.txt after the check must not make read,
;;; write, edit or multi_edit act on b.txt, a file the rules did not see. In a
;;; run (the invocation carries the resources of the permission decision) the
;;; call is refused with PATH-CHANGED-ERROR, before any byte reaches the model
;;; and before anything is written. Without a run (NIL resources) the tools
;;; behave as in 0.6.0. *FILE-TOOL-ACCESS-HOOK* retargets the link in the gap
;;; between the check and the operation. The memory backend runs everywhere;
;;; the local one skips on Windows, as the other symlink tests do.

(defun relink-symbol (name)
  "The symbol NAME of AGENT-TOOLS when it is external, else NIL."
  (multiple-value-bind (s status) (find-symbol name "AGENT-TOOLS")
    (and (eq status :external) s)))

(defun retarget-link (root link target-rel)
  "Point the in-root link ROOT/LINK at ROOT/TARGET-REL instead."
  (let ((path (p:join root link)))
    (p:unlink path)
    (p:create-symlink path (p:join root target-rel))))

(defun call-with-relink (root fn)
  "Call FN with the access hook retargeting ROOT/ln to b.txt the first time
the hook sees \"ln\" (after the permission check, before the operation). The
hook is set globally, not bound: in a run the tool body runs on a worker thread."
  (let ((done nil)
        (old *file-tool-access-hook*))
    (setf *file-tool-access-hook*
          (lambda (tools r)
            (declare (ignore tools))
            (when (and (not done) (string= r "ln"))
              (setf done t)
              (retarget-link root "ln" "b.txt"))))
    (unwind-protect
         (multiple-value-prog1 (funcall fn)
           (ok done "the link was retargeted in the gap"))
      (setf *file-tool-access-hook* old))))

(defmacro with-relink ((root) &body body)
  `(call-with-relink ,root (lambda () ,@body)))

(defun call-with-link-tree (kind fn)
  (if (and (eq kind :local) (uiop:os-windows-p))
      (skip "symlinks: local POSIX filesystem only")
      (with-root (root kind)
        (make-tree root '(("a.txt" "alpha-content") ("b.txt" "bravo-content")))
        (p:create-symlink (p:join root "ln") (p:join root "a.txt"))
        (funcall fn root (make-file-tools :root root)))))

(defmacro with-link-tree ((root tools kind) &body body)
  "ROOT on backend KIND holding a.txt, b.txt and ln -> a.txt; TOOLS over it."
  `(call-with-link-tree ,kind (lambda (,root ,tools)
                                (declare (ignorable ,root ,tools))
                                ,@body)))

(defun run-one-call (tools name json)
  "Run an agent whose model makes the one tool call NAME (JSON arguments),
all calls allowed by a rule. → the single tool result part."
  (let* ((run (a:run-ai-agent
               (file-agent tools (list (cons name json) "done") (list nil)
                           :permissions (list (a:make-permission-rule name "*" :allow)))
               "go"))
         (results (tool-results run)))
    (ok (eq :stop (a:agent-run-finish-reason run)))
    (ok (= 1 (length results)))
    (first results)))

(defun changed-refusal-p (part)
  "PART is the error result of a path-changed refusal: it names the reached
b.txt and tells the model to retry."
  (let ((text (result-content part)))
    (and (result-error-p part)
         (has "b.txt" text)
         (search "retry" text :test #'char-equal)
         t)))

;;; --- the condition ------------------------------------------------------------

(deftest path-changed-error-is-exported
  (let ((class (relink-symbol "PATH-CHANGED-ERROR"))
        (checked (relink-symbol "PATH-CHANGED-ERROR-CHECKED"))
        (reached (relink-symbol "PATH-CHANGED-ERROR-REACHED")))
    (ok class "agent-tools exports path-changed-error")
    (ok (and class (subtypep class 'a:tool-input-error))
        "a tool input error: the model sees it as a tool error result")
    (ok (and checked (fboundp checked)) "reader of the checked path")
    (ok (and reached (fboundp reached)) "reader of the reached path")
    (when (and class checked reached (fboundp checked) (fboundp reached))
      (let ((c (make-condition class :checked "a.txt" :reached "b.txt")))
        (ok (equal "a.txt" (funcall checked c)))
        (ok (equal "b.txt" (funcall reached c)))
        (ok (has "a.txt" (message c)) "the message names the checked path")
        (ok (has "b.txt" (message c)) "and the reached one")
        (ok (search "retry" (message c) :test #'char-equal)
            "and tells the model to retry")))))

;;; --- in a run: refused --------------------------------------------------------

(deftest-backends relink-read-in-run-is-refused
  (with-agent-loop
    (with-link-tree (root tools kind)
      (let ((part (with-relink (root)
                    (run-one-call tools "read" (json-args "file_path" "ln")))))
        (ok (changed-refusal-p part) "path-changed-error result")
        (ok (not (has "bravo-content" (result-content part)))
            "no byte of b.txt reaches the model")))))

(deftest-backends relink-write-in-run-is-refused
  (with-agent-loop
    (with-link-tree (root tools kind)
      (let ((part (with-relink (root)
                    (run-one-call tools "write" (json-args "file_path" "ln"
                                                           "content" "pwned")))))
        (ok (changed-refusal-p part) "path-changed-error result")
        (ok (equal "bravo-content" (text-at root "b.txt")) "b.txt unchanged")
        (ok (equal "alpha-content" (text-at root "a.txt")) "a.txt unchanged")))))

(deftest-backends relink-edit-in-run-is-refused
  (with-agent-loop
    (with-link-tree (root tools kind)
      (let ((part (with-relink (root)
                    (run-one-call tools "edit" (json-args "file_path" "ln"
                                                          "old_string" "content"
                                                          "new_string" "pwned")))))
        (ok (changed-refusal-p part) "path-changed-error result")
        (ok (equal "bravo-content" (text-at root "b.txt")) "b.txt unchanged")
        (ok (equal "alpha-content" (text-at root "a.txt")) "a.txt unchanged")))))

(deftest-backends relink-multi-edit-in-run-is-refused
  (with-agent-loop
    (with-link-tree (root tools kind)
      (let ((part (with-relink (root)
                    (run-one-call tools "multi_edit"
                                  (json-args "file_path" "ln"
                                             "edits" (edits '("content" "pwned")))))))
        (ok (changed-refusal-p part) "path-changed-error result")
        (ok (equal "bravo-content" (text-at root "b.txt")) "b.txt unchanged")
        (ok (equal "alpha-content" (text-at root "a.txt")) "a.txt unchanged")))))

;;; --- in a run: a link not retargeted works as before ----------------------------

(deftest-backends unchanged-link-in-run-works
  (with-agent-loop
    (with-link-tree (root tools kind)
      (let ((read (run-one-call tools "read" (json-args "file_path" "ln"))))
        (ok (not (result-error-p read)))
        (ok (has "alpha-content" (result-content read)) "reads a.txt through the link"))
      (let ((edit (run-one-call tools "edit" (json-args "file_path" "ln"
                                                        "old_string" "content"
                                                        "new_string" "edited"))))
        (ok (not (result-error-p edit)))
        (ok (equal "alpha-edited" (text-at root "a.txt")) "edits a.txt through the link")
        (ok (equal "bravo-content" (text-at root "b.txt")))))))

;;; --- without a run: no permission resources, 0.6.0 behaviour ---------------------

(deftest-backends relink-without-a-run-behaves-as-before
  (with-link-tree (root tools kind)
    (let ((r (with-relink (root) (tool tools "read" "file_path" "ln"))))
      (ok (has "bravo-content" r)
          "call-file-tool: no check ran, the retargeted link is followed"))))

(deftest-backends relink-direct-invoke-tool-behaves-as-before
  (with-agent-loop
    (with-link-tree (root tools kind)
      (let* ((inv (a:make-agent-invocation :id "c1" :name "read"))
             (r (with-relink (root)
                  (a:invoke-tool tools "read" (json-args "file_path" "ln")
                                 :context (list :invocation inv)))))
        (ok (null (a:agent-invocation-permission-resources inv)))
        (ok (has "bravo-content" (if (stringp r) r (princ-to-string r)))
            "invoke-tool with NIL resources: no comparison")))))
