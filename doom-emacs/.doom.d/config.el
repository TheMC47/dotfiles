;; ;;; $DOOMDIR/config.el -*- lexical-binding: t; -*-
(setq user-full-name "Yecine Megdiche"
      user-mail-address "yecine.megdiche@gmail.com")
(setq truncate-lines nil)
(setq doom-font (font-spec :family "Fira Code" :size 12.0))
(setq doom-font-increment 1.0)

(setq doom-theme 'doom-palenight)
(setq display-line-numbers-type `relative)
(setq-default indent-tabs-mode nil)
(setq fancy-splash-image (concat doom-user-dir "club-mate.svg"))

(defun my/dired-go-home ()
  (interactive)
  (dired "~"))

(map!
 :after dired
 :map dired-mode-map
 :n "~" #'my/dired-go-home)
(map!
 :after yasnippet
 :map yas-minor-mode-map
 :i "C-," #'yas-expand)

(defun open-magit-or-dired (DIRECTORY)
  (interactive)
  (let ((toplevel (doom-git-toplevel DIRECTORY)))
    (setq DIRECTORY (file-name-as-directory
                     (expand-file-name DIRECTORY)))
    (if (and toplevel (file-equal-p DIRECTORY toplevel))
        (magit-status-setup-buffer DIRECTORY)
      (dired DIRECTORY))))

(setq +workspaces-switch-project-function #'open-magit-or-dired)

(setq lsp-haskell-formatting-provider "fourmolu")
;; haskell-indent-offset was removed from newer haskell-mode but Doom still references it
(defvar haskell-indent-offset 2)

(after! lsp-ui-mode
  (set-lookup-handlers! 'lsp-mode
    :definition #'+lsp-lookup-definition-handler
    :references #'+lsp-lookup-references-handler))

(setq pdf-view-resize-factor 1.1)

(after! persp-mode
  (setq persp-emacsclient-init-frame-behaviour-override "main"))

(defun +copilot-maybe-enable ()
  "Enable `copilot-mode' only if the language server is installed.
A missing server signals an error, which kills the daemon during init."
  (when (ignore-errors (copilot-server-executable))
    (copilot-mode 1)))

(use-package! copilot
  :hook (prog-mode . +copilot-maybe-enable)
  :bind (:map copilot-completion-map
              ("C-M-<return>" . 'copilot-accept-completion)
              ("C-ö" . 'copilot-accept-completion)))

(setq auth-sources '("~/.authinfo"))


(custom-set-faces!
  '(corfu-current :background "#51576d"))

(setq! corfu-preselect 'valid)

(setq! sql-postgres-login-params nil)

(use-package! agent-shell
  :bind ("C-c C-a" . agent-shell)
  :config
  ;; direnv-mode resets exec-path per-buffer (even without an .envrc), so use
  ;; an absolute path. Installed with `npm i -g' under prefix ~/.local.
  (setq agent-shell-anthropic-claude-acp-command
        (list (expand-file-name "~/.local/bin/claude-agent-acp")))
  (setq agent-shell-anthropic-default-model-id "opus")
  (setq agent-shell-anthropic-default-session-mode-id "auto")
  (setq agent-shell-session-restore-verbosity 'full)
  ;; Without CLAUDE_AGENT_LOGS, claude-agent-acp aliases console.log to
  ;; console.error, so routine diagnostics land on stderr -- which acp.el
  ;; treats as a fatal error, aborting agent-review over nothing.
  (setq agent-shell-anthropic-claude-environment
        (agent-shell-make-environment-variables
         "CLAUDE_AGENT_LOGS" (expand-file-name "claude-agent-acp" doom-cache-dir)))
  ;; agent-shell-anthropic-make-claude-code-config has no thought-level
  ;; defcustom of its own (unlike agent-shell-droid), so default it via
  ;; :default-config-options, which agent-shell-make-agent-config supports.
  (advice-add 'agent-shell-anthropic-make-claude-code-config :filter-return
              (lambda (config)
                (map-put! config :default-config-options
                          (lambda () '(("thought_level" . "high"))))
                config))
  ;; Line numbers don't belong in the viewport's read-only transcript view.
  (add-hook 'agent-shell-viewport-view-mode-hook
            (lambda () (display-line-numbers-mode -1)))
  (define-key agent-shell-viewport-view-mode-map (kbd "C-c C-r") #'agent-shell-viewport-reply)
  ;; C-c C-p peeks by swapping this buffer's mode, so it can't show both
  ;; views at once. The full chat lives in its own paired buffer -- split
  ;; to that instead for a real side-by-side view while composing.
  (defun my/agent-shell-viewport-split-to-chat ()
    "Toggle this viewport's underlying agent-shell chat buffer in another window."
    (interactive)
    (if-let* ((shell-buffer (agent-shell-viewport--shell-buffer)))
        (if-let* ((win (get-buffer-window shell-buffer)))
            (delete-window win)
          (display-buffer shell-buffer '((display-buffer-pop-up-window))))
      (user-error "No associated agent-shell buffer found")))
  (define-key agent-shell-viewport-edit-mode-map (kbd "C-c C-w") #'my/agent-shell-viewport-split-to-chat)
  ;; Every send path funnels through compose-send, so close the peek
  ;; window here rather than duplicating this in each one.
  (advice-add 'agent-shell-viewport-compose-send :before
              (lambda (&rest _)
                (when-let* ((shell-buffer (agent-shell-viewport--shell-buffer))
                            (win (get-buffer-window shell-buffer)))
                  (ignore-errors (delete-window win))))))

;; emojify treats agent-shell's ▶/▼/✓/✗ glyphs as emoji and clobbers their
;; `keymap' property, breaking RET on fold indicators.
(after! emojify
  (dolist (mode '(agent-shell-mode
                  agent-shell-viewport-view-mode
                  agent-shell-viewport-edit-mode))
    (add-to-list 'emojify-inhibit-major-modes mode)))

(use-package! agent-shell-knockknock
  :after (agent-shell knockknock)
  :hook (agent-shell-mode . agent-shell-knockknock-mode))

(use-package! agent-shell-hq
  :commands (agent-shell-hq-toggle agent-shell-hq-peek agent-shell-hq-label)
  :custom
  (agent-shell-hq-toggle-sidebar-width 50)
  (agent-shell-hq-peek-position 'right)
  (agent-shell-hq-peek-width 52)
  (agent-shell-hq-peek-height 60)
  (agent-shell-hq-peek-parameters '((background-color . "black")))
  (agent-shell-hq-label-command '("claude" "-p" "--model" "haiku"))
  (agent-shell-hq-label-context-chars 2000)
  (agent-shell-hq-label-prompt
   "Reply with ONLY a terse 8-10 word title for this conversation, lowercase, no punctuation:\n\n%s")
  :bind
  ("C-c a h" . agent-shell-hq-toggle)
  ("C-c a p" . agent-shell-hq-peek))

;; agent-shell-hq-toggle/-peek have no dedicated major mode, so evil can't
;; target them and their single-letter keymaps lose to evil-normal-state-map.
(after! (agent-shell-hq-toggle agent-shell-hq-peek evil)
  (evil-make-overriding-map agent-shell-hq-toggle-map 'normal)
  (evil-make-overriding-map agent-shell-hq-peek-map 'normal))

;; Advent of Code helpers (open input/example/problem for the current day).
(load! "lisp/aoc")

;; Doom's cc module binds C-h/j/k/l to ccls navigation; I use clangd.
(map! :after cc-mode
      :map (c-mode-map c++-mode-map)
      :n "C-h" nil
      :n "C-j" nil
      :n "C-k" nil
      :n "C-l" nil)

;; Pin clangd to v23. clangd embeds its own clang frontend, which must match the
;; toolchain the project was configured with -- ClickHouse builds with clang-23
;; and -std=c++23, and an older clangd crashes building the AST while indexing
;; the c++23 libc++ headers. Plain `clangd' is v19 here / v21 on the box, and
;; without this lsp-mode would otherwise fall back to its own auto-downloaded
;; clangd. /usr/bin/clangd-23 exists on both machines.
(setq lsp-clients-clangd-executable "/usr/bin/clangd-23")

;; Let a project's own .dir-locals.el switch projectile to the faster 'alien
;; indexer (and skip submodules) without prompting. Kept global default as
;; 'hybrid; this only trusts these two vars when a project opts in, worthwhile
;; in very large git repos where .gitignore already does the filtering that
;; 'hybrid would otherwise do in Elisp.
;; Set unconditionally (not in `after! projectile'): these just set a global
;; symbol property and must be in place before `hack-local-variables' runs on
;; the first file visited in a project, which can happen before projectile loads.
(put 'projectile-indexing-method 'safe-local-variable #'symbolp)
(put 'projectile-git-submodule-command 'safe-local-variable #'stringp)

;; --- Format only the lines changed vs git HEAD (clang-format) ---------------
;; A custom apheleia formatter, opted into per-project via .dir-locals.el
;; (`apheleia-formatter' -> `clang-format-changed'); the global default is
;; untouched. On save it reformats ONLY the lines that differ from HEAD, so a
;; huge shared C++ file never gets a whole-file reflow. `SPC c F' is the escape
;; hatch to format the entire buffer on purpose.
;; NB: computes ranges with local `diff'/`call-process' -- fine for local
;; buffers; TRAMP would need process-file adaptation (not wired yet).
;; Like `git clang-format', the restriction is via clang-format's `--lines'.
;; When HEAD is already style-clean (the normal case) nothing else moves;
;; editing the FIRST line of a block in a file that is not clean can still
;; reflow that block -- the same tradeoff git clang-format makes.

(defvar my/clang-format-command "clang-format-23"
  "clang-format binary used by the changed-lines formatter and escape hatch.")

(defun my/clang-format--head-contents (file)
  "Return FILE's contents at git HEAD as a string, or nil if untracked/new."
  (when file
    (let ((default-directory (file-name-directory file)))
      (with-temp-buffer
        (when (eq 0 (process-file "git" nil t nil "show"
                                  (concat "HEAD:./" (file-name-nondirectory file))))
          (buffer-string))))))

(defun my/clang-format--changed-lines (old new)
  "List of (START . END) line ranges changed on the NEW side, via `diff -U0'."
  (let ((old-file (make-temp-file "cf-old-"))
        (new-file (make-temp-file "cf-new-")))
    (unwind-protect
        (progn
          (let ((coding-system-for-write 'utf-8-unix))
            (with-temp-file old-file (insert old))
            (with-temp-file new-file (insert new)))
          (with-temp-buffer
            (call-process "diff" nil t nil "-U0" old-file new-file)
            (goto-char (point-min))
            (let (ranges)
              (while (re-search-forward
                      "^@@ -[0-9]+\\(?:,[0-9]+\\)? \\+\\([0-9]+\\)\\(?:,\\([0-9]+\\)\\)? @@"
                      nil t)
                (let ((start (string-to-number (match-string 1)))
                      (count (if (match-string 2)
                                 (string-to-number (match-string 2))
                               1)))
                  (when (> count 0)
                    (push (cons start (+ start count -1)) ranges))))
              (nreverse ranges))))
      (ignore-errors (delete-file old-file))
      (ignore-errors (delete-file new-file)))))

(defun my/clang-format--run (scratch file line-args callback)
  "Run clang-format on SCRATCH's contents, restricted to LINE-ARGS, assuming
FILE. Replace SCRATCH with the result and call CALLBACK (nil on success, a
\(error . MSG) cons on failure). stderr is kept out of the output, and SCRATCH
is only replaced on a clean (exit 0) run."
  (condition-case err
      (let ((input (with-current-buffer scratch (buffer-string)))
            (errfile (make-temp-file "cf-err-"))
            status output)
        (unwind-protect
            (progn
              (with-temp-buffer
                (setq status (apply #'call-process-region input nil
                                    my/clang-format-command nil (list t errfile) nil
                                    (concat "--assume-filename=" (or file "x.cpp"))
                                    line-args))
                (setq output (buffer-string)))
              (if (eq status 0)
                  (progn
                    (with-current-buffer scratch (erase-buffer) (insert output))
                    (funcall callback))
                (funcall callback
                         (cons 'error
                               (format "%s exited %s: %s" my/clang-format-command status
                                       (with-temp-buffer
                                         (ignore-errors (insert-file-contents errfile))
                                         (string-trim (buffer-string))))))))
          (ignore-errors (delete-file errfile))))
    (error (funcall callback (cons 'error (error-message-string err))))))

(cl-defun my/apheleia-clang-format-changed (&key buffer scratch callback &allow-other-keys)
  "Apheleia formatter: clang-format only the lines changed vs HEAD.
Tracked + changed -> format just those lines; tracked + unchanged -> no-op;
untracked/new -> format the whole buffer."
  (let* ((file (buffer-local-value 'buffer-file-name buffer))
         (new (with-current-buffer scratch (buffer-string)))
         (head (my/clang-format--head-contents file))
         (ranges (and head (my/clang-format--changed-lines head new)))
         (line-args (apply #'append
                           (mapcar (lambda (r)
                                     (list "--lines" (format "%d:%d" (car r) (cdr r))))
                                   ranges))))
    (if (and head (null ranges))
        (funcall callback)
      (my/clang-format--run scratch file line-args callback))))

(defun my/clang-format-whole-buffer ()
  "Escape hatch: reformat the ENTIRE buffer with clang-format."
  (interactive)
  (unless (derived-mode-p 'c-mode 'c++-mode 'c-ts-mode 'c++-ts-mode)
    (user-error "Not a C/C++ buffer"))
  (let ((line (line-number-at-pos))
        (col (current-column))
        (file (or buffer-file-name "x.cpp"))
        (input (buffer-string))
        (errfile (make-temp-file "cf-err-")))
    (unwind-protect
        (let (status output)
          (with-temp-buffer
            (setq status (call-process-region input nil my/clang-format-command
                                              nil (list t errfile) nil
                                              (concat "--assume-filename=" file)))
            (setq output (buffer-string)))
          (if (eq status 0)
              (progn (erase-buffer) (insert output)
                     (goto-char (point-min)) (forward-line (1- line)) (move-to-column col))
            (user-error "%s failed (exit %s)" my/clang-format-command status)))
      (ignore-errors (delete-file errfile)))))

(after! apheleia
  (setf (alist-get 'clang-format-changed apheleia-formatters)
        #'my/apheleia-clang-format-changed))

(map! :leader :desc "clang-format whole buffer" "c F" #'my/clang-format-whole-buffer)
