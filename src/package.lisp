(defpackage #:agent-tools
  (:use #:cl)
  (:nicknames #:stack-agent-tools)
  (:local-nicknames (#:agent #:ai-agent-protocol)
                    (#:llm #:llm-protocol)
                    (#:fs #:cl-stack-pathlib)
                    (#:dt #:datetime-protocol)
                    (#:diff #:diff-protocol)
                    (#:json #:json-protocol)
                    (#:pty #:pty-protocol)
                    (#:proc #:process-protocol)
                    (#:sup #:supervisor-protocol)
                    (#:ss #:supervisor-protocol/search)
                    (#:sc #:compute-protocol))
  (:export
   #:*file-tool-access-hook*
   ;; tool source
   #:file-tools
   #:file-tools-p
   #:make-file-tools
   #:file-tools-root
   #:file-tools-filesystem
   #:file-tools-ignore
   #:file-tools-names
   #:file-tools-max-read-lines
   #:file-tools-max-output
   #:file-tools-max-results
   #:file-tools-max-file-size
   #:+file-tool-names+
   #:call-file-tool
   #:resolve-tool-path
   ;; conditions (all subtypes of ai-agent-protocol:tool-input-error)
   #:path-outside-root
   #:path-outside-root-path
   #:edit-match-error
   #:edit-match-error-path
   #:edit-match-error-count
   #:edit-match-error-index
   #:stale-file-error
   #:stale-file-error-path
   #:stale-file-error-expected
   #:stale-file-error-actual
   #:path-changed-error
   #:path-changed-error-checked
   #:path-changed-error-reached
   ;; shell tools (H2c)
   #:shell-tools
   #:shell-tools-p
   #:make-shell-tools
   #:shell-tools-root
   #:shell-tools-executor
   #:shell-tools-shell
   #:shell-tools-dialect
   #:shell-tools-env
   #:shell-tools-needs-approval
   #:shell-tools-default-timeout
   #:shell-tools-max-timeout
   #:shell-tools-max-output
   #:shell-tools-max-jobs
   #:shell-tools-max-job-buffer
   #:shell-tools-inherit-environment
   #:shell-tools-names
   #:+shell-tool-names+
   #:+shell-environment+
   #:+shell-inherited-variables+
   #:default-shell
   #:shell-dialect
   #:call-shell-tool
   #:close-shell-tools
   #:shell-tools-closed-p
   #:shell-tools-supervisor
   #:shell-tools-scope
   ;; confinement (R4d-4a)
   #:shell-tools-confinement
   #:shell-tools-compute-backend
   #:shell-tools-confined-p
   #:shell-job-launch
   #:shell-job-confined-p
   #:shell-confinement-refused
   #:shell-confinement-refused-command
   #:shell-confinement-refused-cause
   #:confinement-description
   #:confinement-denial-note
   ;; background jobs
   #:shell-job
   #:shell-job-id
   #:shell-job-command
   #:shell-job-status
   #:shell-job-exit-code
   #:shell-job-signal
   #:shell-job-unit
   #:shell-tools-jobs
   #:find-shell-job
   ;; scanner and output (pure)
   #:shell-command-resources
   #:clean-shell-output
   #:truncate-shell-output
   ;; conditions and restarts
   #:shell-timeout
   #:shell-timeout-command
   #:shell-timeout-timeout
   #:shell-timeout-output
   #:run-in-background
   #:job-not-found
   #:job-not-found-id
   #:job-not-running
   #:job-not-running-id
   #:job-not-running-status
   ;; unit tools (H8c)
   #:unit-tools
   #:unit-tools-p
   #:make-unit-tools
   #:unit-tools-supervisor
   #:unit-tools-index
   #:unit-tools-scope
   #:unit-tools-previous
   #:unit-tools-needs-approval
   #:unit-tools-max-output
   #:unit-tools-max-results
   #:unit-tools-default-k
   #:unit-tools-max-k
   #:unit-tools-context
   #:unit-tools-max-context
   #:unit-tools-max-read-lines
   #:unit-tools-max-wait
   #:unit-tools-names
   #:unit-tools-closed-p
   #:+unit-tool-names+
   #:+unit-search-kinds+
   #:+unit-control-actions+
   #:+max-excerpt-line+
   #:call-unit-tool
   #:close-unit-tools
   #:parse-time-argument
   #:unit-not-found
   #:unit-not-found-unit
   #:shell-tools-max-finished-jobs))

(in-package #:agent-tools)
