---
name: emacs
description: Access and control a running GNU Emacs instance via `emacsclient`. Use when an agent needs to inspect Emacs state, evaluate Elisp, visit files or locations, or trigger editor-side actions inside the user's live Emacs session instead of only editing files on disk. On Windows, run `emacsclient` from PowerShell so the PowerShell function can resolve Emacs correctly. On Linux, run `emacsclient` from the default shell via `PATH`.
---

# Emacs

Use this skill when work must happen inside the live Emacs session instead of only on-disk files.

## Rules

- On Windows, run `emacsclient` from PowerShell.
- On Linux, run `emacsclient` from the default shell.
- Start with read-only inspection before running state-changing Elisp.
- Prefer `emacsclient --eval` for scripted actions; reserve opening files/frames for cases where visual state matters.
- Before calling local helper functions that are not commands, either `(require (quote owning-library))` or verify `(fboundp (quote helper))` and fail clearly.
- Keep inline `--eval` forms short and literal. For portability between POSIX shells and PowerShell, wrap the Elisp form in single quotes and avoid Elisp quote shorthand inside it: use `(quote symbol)` instead of `'symbol`, and `(function fn)` instead of `#'fn`.
- Do not encode text as `(string 97 94 102 ...)` just to avoid shell quoting. Put complex Elisp or user-provided text in a temporary file and have Emacs read it.
- The sandbox and Emacs do NOT share `/tmp`. Write temp Elisp files into the project workspace (e.g. `<repo>/.agent-shell/tmp/`) and `load-file` those.

## Common Commands

- Verify the server: `emacsclient --eval '(emacs-version)'`
- Inspect the current buffer: `emacsclient --eval '(buffer-name (window-buffer (selected-window)))'`
- List buffers: `emacsclient --eval '(mapcar (function buffer-name) (buffer-list))'`
- Open a file in an existing frame: `emacsclient path/to/file`
- Jump to a location in an existing frame: `emacsclient +LINE:COLUMN path/to/file`

## Quoting and Payloads

Use inline `--eval` only for forms that contain no dynamic user text and no shell-sensitive quoting.

When running from PowerShell, prefer this pattern for complex Elisp:

```powershell
$elisp = @'
(progn
  (message "Hello from Emacs"))
'@
$tmp = Join-Path $env:TEMP "codex-emacs-$PID.el"
Set-Content -LiteralPath $tmp -Encoding UTF8 -Value $elisp
$env:CODEX_EMACS_ELISP = $tmp
emacsclient --eval '(load-file (substitute-in-file-name "$CODEX_EMACS_ELISP"))'
```

For prompts, paths, JSON, or any other user-provided payload, write the payload to a second temp file and read it from Elisp:

```elisp
(let ((prompt-file (substitute-in-file-name "$CODEX_EMACS_PROMPT_FILE")))
  (with-temp-buffer
    (insert-file-contents prompt-file)
    (buffer-string)))
```

This keeps shell quoting out of the payload and leaves readable Elisp in logs.

## Agent Shell

Use this flow when the user wants Codex to inspect or drive `agent-shell` sessions from the live Emacs instance.

- `agent-shell` resolves buffers by current project, so set `default-directory` or `with-current-buffer` deliberately before calling project-sensitive functions.
- Discover installed entry points first: evaluate `locate-library`, `fboundp`, `documentation`, or small buffer lists before sending prompts.
- Prefer public commands such as `agent-shell`, `agent-shell-start`, `agent-shell-new-worktree-shell`, `agent-shell-buffers`, `agent-shell-project-buffers`, and `agent-shell-insert`.
- When targeting a specific shell, switch to its buffer with `with-current-buffer`; do not rely on the currently selected window.

### Agent Shell Inspection

- Find the library: `emacsclient --eval '(locate-library "agent-shell")'`
- Check availability: `emacsclient --eval '(list (fboundp (quote agent-shell)) (fboundp (quote agent-shell-insert)) (fboundp (quote agent-shell-new-worktree-shell)))'`
- List shell buffers and directories: `emacsclient --eval '(mapcar (lambda (buf) (with-current-buffer buf (list (buffer-name buf) default-directory))) (agent-shell-buffers))'`
- Read a docstring: `emacsclient --eval '(documentation (quote agent-shell-insert))'`

### Agent Shell Fan-Out (non-interactive)

Use this when the user wants multiple parallel agent shells, especially one per git worktree (e.g. "fanout reviews for PR X and PR Y"). The verified pattern, which avoids all interactive prompting:

1. **Launch each worktree shell** with two let-bindings:
   - Stub `read-directory-name` via `cl-letf` to return the desired worktree path (this is the only prompt inside `agent-shell-new-worktree-shell`).
   - Bind `agent-shell-session-strategy` to `'new`; the default `prompt` opens a "New shell / resume session" completing-read otherwise.
   - Set `default-directory` to the main repo root, then call `agent-shell-new-worktree-shell`.
2. **Wait a few seconds** for the shells to come up.
3. **Find each buffer** by matching `default-directory` against `(agent-shell-buffers)`; buffers are named e.g. `"pr-28116-review agent"`.
4. **Inject and submit** with `(with-current-buffer buf (agent-shell-insert :text PROMPT :submit t))`.
   Make sure the PROMPT emphasizes not to do modifications or run code without presenting a read-only investigation first and asking how to proceed.
   Nothing is worse than shelling out agents that go and run or modify things or post comments in parallel.

Launch skeleton (one per worktree; put prompts in files or keep them quote-safe):

```elisp
(require 'cl-lib)
(let ((path "/path/to/repo/.agent-shell/worktrees/pr-12345-review/"))
  (cl-letf (((symbol-function 'read-directory-name) (lambda (&rest _) path)))
    (let ((agent-shell-session-strategy 'new)
          (default-directory "/path/to/repo/"))
    (agent-shell-new-worktree-shell))))
```

### Agent Shell Cleanup

Worktrees end up under `.agent-shell/worktrees` and may become stale.
Quite often, the folder names include GitHub issue or PR ids.
When the user asks to clean out old worktrees, check the folders, check for git repositories inside and try to relate them to issues and PRs.
If you can, check if those issues and/or PRs are closed/merged, and report back to the user about what you found out.

### Agent Shell Examples

- Start a shell in a specific worktree (no prompting):
  `emacsclient --eval '(let ((agent-shell-session-strategy (quote new)) (default-directory "/path/to/worktree/")) (agent-shell (list 4)))'`
- Start a shell programmatically with the preferred config:
  `emacsclient --eval '(let ((default-directory "/path/to/worktree/")) (agent-shell-start :config (agent-shell--resolve-preferred-config)))'`
- Send a prompt to the shell rooted at a directory:
  `emacsclient --eval '(let* ((root (file-name-as-directory "/path/to/worktree/")) (buf (seq-find (lambda (buf) (with-current-buffer buf (string= (file-name-as-directory default-directory) root))) (agent-shell-buffers)))) (unless buf (error "No agent-shell buffer for %s" root)) (with-current-buffer buf (agent-shell-insert :text "Implement task A, then summarize the diff." :submit t)))'`

## Notes

- Keep Elisp forms short and explicit.
- If `emacsclient` cannot find the server, just inform the user that the Emacs server is not running and stop.
- Prefer commands that return simple strings, numbers, or small lists.
- For scripted edits or shell orchestration, prefer a single `-r --eval` form that validates preconditions and raises a clear error when a target buffer is missing.
- Always byte-compile first with `emacs -q`, to avoid sending broken elisp to the live session.
