# agent-tools

The coding agent's tools as [`ai-agent-protocol`](https://github.com/egao1980/ai-agent-protocol) tool sources.

- `file-tools`: `read`, `write`, `edit`, `multi_edit`, `glob`, `grep` and `ls`, as one [`ai-agent-protocol`](https://github.com/egao1980/ai-agent-protocol) tool source over any [`cl-stack-pathlib`](https://github.com/egao1980/cl-stack-pathlib) filesystem (local, memory, zip).

- `shell-tools` (**H2c, contract, 0.2.0**): `bash` with timeouts and output caps, background jobs (`job_output`, `job_input`, `job_kill`, `job_list`), and a shell command scanner that feeds permission resources. Commands run on `pty-protocol` on Unix and `process-protocol` on Windows.

- `unit-tools` (**H8c, contract, 0.3.0**): `unit_list`, `unit_search`, `unit_read`, `unit_tail` and `unit_control` over a [`supervisor-protocol`](https://github.com/egao1980/supervisor-protocol) supervisor: ranked log excerpts with `unit:segment:line` refs, reads and follows across rotations, permission-gated stop / restart / input. With a supervisor, `shell-tools` runs every command as a unit and the job tools read the unit logs.

Briefs: [`agent-tools.md`](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/agent-tools.md) (H2b), [`agent-tools-shell.md`](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/agent-tools-shell.md) (H2c), [`agent-tools-units.md`](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/agent-tools-units.md) (H8c). Plan: Track H, milestones H2 and H8.

Version **0.3.1**: H8c `unit-tools` (0.3.0); 0.3.1 centres a `unit_read` ref window whose `limit` is too small for 10 lines before the ref, and names the unit in a truncated `job_output` under a supervisor. 0.1.1 is milestone H2b: `read`, `write`, `edit`, `multi_edit`, `glob`, `grep` and `ls` as an ai-agent-protocol tool source over any cl-stack-pathlib filesystem, confined to a root, with compare-and-swap writes (`expected_hash`), unified-diff edit previews, gitignore-aware listings and `path:` permission resources. 0.2.0 adds the H2c shell tools; until that slice is implemented, every `shell-tools` function signals "not implemented".

```lisp
(asdf:load-system "agent-tools")

(let ((tools (agent-tools:make-file-tools :root #p"/path/to/project/")))
  ;; As a tool source on an agent:
  (ai-agent-protocol:make-ai-agent :tools (list tools) :backend backend)
  ;; Or called directly:
  (agent-tools:call-file-tool tools "read" "{\"file_path\": \"src/a.lisp\", \"limit\": 50}"))
```

| Tool | Arguments (required in bold) |
|------|------------------------------|
| `read` | **`file_path`**, `offset` (1-based line), `limit` (lines) |
| `write` | **`file_path`**, **`content`**, `expected_hash` |
| `edit` | **`file_path`**, **`old_string`**, **`new_string`**, `replace_all`, `expected_hash` |
| `multi_edit` | **`file_path`**, **`edits`** (`[{old_string, new_string, replace_all}]`), `expected_hash` |
| `glob` | **`pattern`**, `path` |
| `grep` | **`pattern`**, `path`, `include`, `regex`, `case_insensitive`, `max_results` |
| `ls` | `path` |

Version **0.8.1** needs pty-protocol 0.2.0 and compute-protocol 0.7.0. A confined command on a pty can open its own terminal (`/dev/tty` and its device) under Seatbelt, and no other one (#26).

Version **0.7.0** needs cl-stack-pathlib 0.18.0 and ai-agent-protocol 0.24.0. In an agent run, `read`, `write`, `edit` and `multi_edit` compare the file their beneath call actually reaches with the `path:` resources the run's permission decision saw (#29). An in-root link retargeted after the check makes the call fail with `path-changed-error` (a `tool-input-error`; readers `path-changed-error-checked` and `path-changed-error-reached`): nothing is returned to the model and nothing is written, and the result tells the model to retry so the check sees the current target. With no check (`call-file-tool`, or `invoke-tool` with NIL resources) or a `*` resource, nothing is compared. The permission check and AGENTS.md discovery no longer call `*file-tool-access-hook*`; only the tool's own path resolution does.

Version **0.6.0** needs cl-stack-pathlib 0.16.0. Every read, write and listing goes through its operations beneath the root (#23): a file or directory swapped for a symlink after the path check no longer takes the call out of the root. On SBCL on macOS and Linux this is race-free (an `openat` / `O_NOFOLLOW` walk). Elsewhere (other Lisps, Windows) the local backend refuses every symlink in a path, also one that stays inside the root. Other changes for callers:
- an absolute link target must spell the root as the kernel reports it (`/private/var/...` on macOS); a link that reached the root through another spelling was followed and is now refused as outside;
- grep skips a file that turns into something else (a link out, a FIFO) while it walks; with a file `path` it reports it;
- `*file-tool-access-hook*` (exported test seam) runs between the path checks and the filesystem call.

Known gap: a hard link to a file outside the root reads that file (a write replaces the name and leaves the outside file alone).

Version **0.5.1** needs cl-stack-pathlib 0.15.1 and uses only its exports (`local-filesystem`, `utf8-encode`); a test fails on any `pkg::name` in `src/` or `tests/` (#24).

Version **0.5.0** closes four ways past permission rules (#15–#18):

- File tools: the `path:` resource also names the file the call reaches, after in-root symlinks and in its on-disk letter case. `read link/key` gives `("path:link/key" "path:secrets/key")`; `.ENV` on macOS gives `("path:.ENV" "path:.env")`. A deny on either form holds. A reached file that cannot be told adds `"*"`.
- Shell scanner: brace expansion (`{a,b}`, `{1..3}`), `pushd` / `popd`, options on `cd`, assignments to `PATH`, `CDPATH`, `BASH_ENV` and similar, and builtins such as `hash` and `trap` give `"*"`; `pushd DIR &&` is followed like `cd`. A path-qualified program also gives `program:<base>` and is looked up by base name (`/bin/rm x` → `program:/bin/rm`, `program:rm`, `write:x`); one outside the system directories (`./x`, `/tmp/x`) gives `"*"`.
- Environment: an unconfined command inherits only `+shell-inherited-variables+` (PATH, HOME, LANG, LC_*, TERM, TMPDIR, USER, LOGNAME, SHELL, TZ and the Windows basics), never API keys. `make-shell-tools :inherit-environment '("NAME" "PREFIX_*")` adds names; `t` passes everything (the 0.4 default) except `BASH_ENV`, `ENV` and `CDPATH`.
- `read` and `edit` refuse a FIFO, socket or device instead of blocking.

Paths resolve under the root; anything outside it is a `path-outside-root` tool input error. A leading `\` (UNC) or drive letter (`C:`) makes a path absolute, and a segment below the root holding `:` or NUL is refused on every OS. Reads return a `hash: sha256:…` line; pass it back as `expected_hash` for a compare-and-swap write. Edits always write with compare-and-swap against the content they read, and return a unified diff. Calls that write one file (`write`, `edit`, `multi_edit`) run one at a time, even when an agent runs the calls of one step at once: each reads what the previous one wrote (0.4.1, [cl-stack-code#30](https://github.com/egao1980/cl-stack-code/issues/30)). The lock is per path and shared by every `file-tools` source in the image. Permission resources are `path:<relative>` strings.

## License

MIT — see [LICENSE](LICENSE).
