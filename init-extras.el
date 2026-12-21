;;; -*- lexical-binding: t -*-
(require 'use-package)

(use-package request ;; has not had a release in ages, but bugfixes on master
  :ensure t
  :defer t
  :pin melpa)

(use-package wsl-interop
  :vc (:url "https://github.com/timfel/wsl-interop.el" :branch "main" :rev :newest)
  :commands (wsl-p
             wsl-powershell-command wsl-powershell-command-to-string
             wsl-cmd-command wsl-cmd-command-to-string
             wsl-powershell-async-command wsl-powershell-start-process
             wsl-cmd-async-command wsl-cmd-start-process))

(use-package yaml-mode
  :ensure t
  :mode ("\\.yml$" "\\.yaml$" "Gemfile.lock$"))

(use-package markdown-mode
  :ensure t
  :unless (>= emacs-major-version 31)
  :mode ("\\.md$")
  :config
  (setq markdown-command "cmark-gfm --extension table"))

(use-package markdown-ts-mode
  :if (>= emacs-major-version 31)
  :ensure nil
  :mode ("\\.md$")
  :defer t)

(use-package lua-mode
  :ensure t
  :defines (eglot-server-programs)
  :config (let ((lsp-clients-emmy-lua-jar-path (locate-user-emacs-file "lsp-servers/emmylua.jar")))
            (when (not (file-exists-p lsp-clients-emmy-lua-jar-path))
              (mkdir (file-name-directory lsp-clients-emmy-lua-jar-path) t)
              (url-copy-file
               "https://github.com/EmmyLua/EmmyLua-LanguageServer/releases/download/0.5.16/EmmyLua-LS-all.jar"
               lsp-clients-emmy-lua-jar-path))
            (with-eval-after-load 'eglot
              (add-to-list 'eglot-server-programs `(lua-mode . ,`("java" "-cp" ,lsp-clients-emmy-lua-jar-path "com.tang.vscode.MainKt")))))
  :mode ("\\.lua$"))

(use-package json-mode
  :ensure t
  :mode ("\\.json$"))

(use-package ruby-mode
  :mode ("\\.rb$" "\\.rjs$" "\\.rake$" "Rakefile$" "Gemfile$" "Vagrantfile$")
  :config
  (with-eval-after-load 'eglot
    (add-to-list 'eglot-server-programs '((ruby-mode ruby-ts-mode) "ruby-lsp")))
  ;; (defun ruby-accurate-end-of-block (&optional end)
  ;;   "(tfel): Fixes an issue I had with ruby-mode."
  ;;   (let (state
  ;;         (end (or end (point-max))))
  ;;     (while (and (setq state (apply 'ruby-parse-partial end state))
  ;;                 (nth 2 state) (>= (nth 2 state) 0) (< (point) end)))))
  )

(use-package robe
  :ensure t
  :hook ((ruby-base-mode . robe-mode)))

(use-package rspec-mode
  :ensure t
  :hook ((ruby-base-mode . rspec-mode)))

(use-package inf-ruby
  :ensure t
  ;; ((ruby-mode . ((inf-ruby-wrapper-command . "docker exec -i container_name %s"))))
  :commands (inf-ruby inf-ruby-console-auto))

(use-package docker
  :ensure t
  :bind ("C-c d" . docker))

(use-package dockerfile-mode
  :ensure t
  :commands (dockerfile-mode))

(use-package docker-compose-mode
  :ensure t
  :disabled
  :commands (docker-compose-mode))

(use-package web-mode
  :ensure t
  :mode
  (("\\.phtml\\'" . web-mode)
   ("\\.php\\'" . web-mode)
   ("\\.tpl\\'" . web-mode)
   ("\\.[agj]sp\\'" . web-mode)
   ("\\.as[cp]x\\'" . web-mode)
   ("\\.erb\\'" . web-mode)
   ("\\.mustache\\'" . web-mode)
   ("\\.djhtml\\'" . web-mode)))

(use-package org-tree-slide
  :after org
  :ensure t
  :functions (org-fold-show-all
              org-tree-slide-mode
              org-tree-slide-move-next-tree
              org-tree-slide-move-previous-tree
              org-tree-slide-content)
  :defines (org-tree-slide-mode-map)
  :commands org-tree-slide-mode
  :config
  (setq org-tree-slide-header t)
  (setq org-tree-slide-slide-in-effect (display-graphic-p))
  (setq org-tree-slide-heading-emphasis nil)
  (setq org-tree-slide-cursor-init nil)
  (setq org-tree-slide-modeline-display 'outside)
  (setq org-tree-slide-skip-done nil)
  (setq org-tree-slide-skip-comments t)
  :bind (:map org-tree-slide-mode-map
         ("<f5>" . (lambda ()
                     (interactive)
                     (org-tree-slide-mode 0)
                     (org-fold-show-all)))
         ("C-<f5>" . org-tree-slide-content)
         ("C-<right>" . org-tree-slide-move-next-tree)
         ("C-<left>" . org-tree-slide-move-previous-tree)))

(use-package ox-gfm
  :ensure t
  :after org)

(use-package org-download
  :ensure t
  :after org
  :pin melpa
  :commands org-download-screenshot
  :custom
  (org-download-image-org-width 200)
  (org-download-image-dir "./Screenshots/")
  :config
  (if (eq system-type 'windows-nt)
      (setopt org-download-screenshot-method
              (format "%s %s"
                      (executable-find "python3")
                      (expand-file-name "~/dotfiles/bin/wslscr.py %s")))
    (when (executable-find "spectacle")
      (setopt org-download-screenshot-method
              "spectacle -br -o %s"))))

(use-package ox-pandoc
  :ensure t
  :after org
  :commands (org-pandoc-export-to-pptx
             org-pandoc-export-to-pptx-and-open)
  :custom
  ;; Not, pandoc picks an appropriate template slide from the slide master in the reference file
  ;; pandoc looks for the standard English name of the template slide
  ;;   Title Slide
  ;;   Title and Content
  ;;   Section Header
  ;;   Two Content
  ;;   Content with Caption
  ;;   Blank
  ;;   Comparison
  (org-pandoc-options-for-pptx
   `((reference-doc . ,(expand-file-name "Graal Template.pptx" timfel/gist-location))
     (slide-level . 2))))

(use-package company
  :disabled
  :ensure t
  :bind (("M-?" . company-complete))
  :config (global-company-mode t)
  :custom
  (company-dabbrev-code-everywhere t)
  ;; compat-31 defines all as a function; company-dabbrev checks functions
  ;; before the literal all sentinel.
  (company-dabbrev-other-buffers (lambda (_) (quote all)))
  (company-dabbrev-ignore-case 'keep-prefix)
  (company-dabbrev-downcase 0)
  (company-idle-delay (if (eq system-type 'windows-nt) 10 0.2)))

(use-package corfu
  :ensure t
  :bind (("M-/" . completion-at-point))
  :demand t
  :custom
  (corfu-cycle t)
  (corfu-quit-no-match nil)
  (corfu-popupinfo-delay '(1.25 . 0.5))
  :config
  (global-corfu-mode)
  (corfu-popupinfo-mode 1))

(use-package cape
  :ensure t
  :init
  (add-hook 'completion-at-point-functions #'cape-dabbrev)
  (add-hook 'completion-at-point-functions #'cape-keyword)
  (add-hook 'completion-at-point-functions #'cape-file))

(use-package orderless
  :ensure t
  :custom
  (completion-styles '(orderless basic))
  (completion-pcm-leading-wildcard t)
  :config
  (let ((entry (assoc 'file completion-category-overrides)))
    (if entry
        (setcdr entry '((styles partial-completion)))
      (push '(file . ((styles partial-completion))) completion-category-overrides))))

(use-package magit
  :unless (memq system-type '(windows-nt android))
  :bind (("C-x C-z" . magit-status)
         :map magit-mode-map
         ("C-x a s" . timfel-agent-start))
  :ensure t
  :hook ((git-commit-mode . (lambda () (set-fill-column 72))))
  :preface
  (setq magit-diff-specify-hunk-foreground nil)
  :custom
  (magit-diff-use-indicator-faces t)
  (magit-auto-revert-tracked-only t)
  (magit-process-apply-ansi-colors t)
  (magit-diff-fontify-hunk nil)
  (magit-diff-use-indicator-faces t)
  :config
  (defvar-keymap timfel/magit-ctl-x-a-map
    :doc "Prefix map for `C-x a' in Magit diff sections."
    "s" #'timfel-agent-start
    "a" #'magit-add-change-log-entry
    "4 a" #'magit-add-change-log-entry-other-window)
  (keymap-set magit-diff-section-map "C-x a" timfel/magit-ctl-x-a-map)
  (magit-auto-revert-mode))

(use-package mmm-mode
  :ensure t
  :demand t
  :hook ((java-ts-mode . mmm-mode)
         (typescript-ts-mode . mmm-mode)
         (js-mode . mmm-mode)
         (sh-base-mode . mmm-mode))
  :commands (mmm-parse-buffer)
  :config
  (require 'mmm-auto)
  (setq mmm-global-mode 'maybe)

  (custom-set-faces
   '(mmm-default-submode-face
     ((((background light)) (:background "gray95"))
      (((background dark)) (:background "gray15")))))

  (defun polyglot-mode-match (front)
    (if (string-match "\"\\([[:word:]]+\\)\",[[:space:]]*\n?[[:space:]]*\"\"\"" front)
        (let ((sym (intern-soft (concat (downcase (match-string-no-properties 1 front)) "-mode"))))
          (if (fboundp sym) sym 'text-mode))
      (if (string-match "//[[:space:]]*language=\\([[:word:]]+\\)[[:space:]]*\n.+\"\"\"" front)
          (let ((sym (intern-soft (concat (downcase (match-string-no-properties 1 front)) "-mode"))))
            (if (fboundp sym) sym 'text-mode))
        'text-mode)))
  (mmm-add-classes
   '((java-text-block
      :match-submode polyglot-mode-match
      :front ".+\n.+\"\"\"$"
      :back ".*\"\"\".*"
      :face mmm-code-submode-face)))
  (mmm-add-classes
   '((md-javascript-block
      :submode javascript-mode
      :front "<script>"
      :back "</script>"
      :face mmm-code-submode-face)))
  (defconst shell-heredoc-front-regexp
    "[[:space:]]+<<\\(?:EOF\\|'EOF'\\)\\(?:[[:space:]]*>\\{1,2\\}[[:space:]]+\\([^[:space:]\n]+\\)\\)?")
  (defconst shell-heredoc-shebang-regexp
    "[\r\n]+[ \t]*#![ \t]*\\(?:[^ \t\r\n]*/env[ \t]+\\)?\\([^ \t\r\n]+\\)"
    "Match a shebang on the first line, also handling `#!/usr/bin/env INTERP'.")

  (defun shell-heredoc-interpreter-mode (interp)
    "Match `INTERP-ts-mode', then `INTERP-mode', fall back to `text-mode'."
    (let* ((base (file-name-nondirectory interp))
           (ts-mode (intern (format "%s-ts-mode" base)))
           (plain-mode (intern (format "%s-mode" base))))
      (cond
       ((fboundp ts-mode) ts-mode)
       ((fboundp plain-mode) plain-mode)
       (t 'text-mode))))

  (defun shell-heredoc-match (front)
    "Pick a submode for a heredoc from FRONT (the delimiter text only).
Note that mmm only passes the text matched by the front regexp, so
the heredoc body (and its shebang) is NOT part of FRONT.  mmm's
front-search match data is still live here, so grab the buffer
position of the front match end before our own `string-match' calls
clobber it, and sniff the first lines of the heredoc body."
    (let ((front-end (match-end 0)))       ; buffer position, from mmm's search
      (if (not (string-match shell-heredoc-front-regexp front))
          'text-mode
        (let ((file (match-string-no-properties 1 front)))
          (if file
              (let ((mode (assoc-default file auto-mode-alist 'string-match)))
                (if (and mode (fboundp mode)) mode 'text-mode))
            (let ((head (when (integer-or-marker-p front-end)
                          (buffer-substring-no-properties
                           front-end
                           (min (point-max) (+ front-end 512))))))
              (if (and head (string-match shell-heredoc-shebang-regexp head))
                  (shell-heredoc-interpreter-mode
                   (match-string-no-properties 1 head))
                'text-mode)))))))
  (mmm-add-classes
   `((sh-heredoc-block
      :match-submode shell-heredoc-match
      :front ,shell-heredoc-front-regexp
      :front-offset (end-of-line 1)
      :back "^EOF[[:space:]]*$"
      :face mmm-code-submode-face)))
  (mmm-add-mode-ext-class 'sh-mode "\\.sh$" 'sh-heredoc-block)
  (mmm-add-mode-ext-class 'bash-ts-mode "\\.sh$" 'sh-heredoc-block)
  (defun github-code-match (front)
    (if (string-match "```\\([[:word:]]+\\)" front)
        (let ((sym (intern-soft (concat (downcase (match-string-no-properties 1 front)) "-mode"))))
          (if (fboundp sym) sym 'fundamental-mode))
      'fundamental-mode))
  (mmm-add-classes
   '((md-github-code-block
      :match-submode github-code-match
      :front "```[a-z]+"
      :back "```"
      :face mmm-code-submode-face)))
  (mmm-add-mode-ext-class 'java-mode "\\.java$" 'java-text-block)
  (mmm-add-mode-ext-class 'java-ts-mode "\\.java$" 'java-text-block)
  (mmm-add-mode-ext-class 'markdown-mode "\\.md$" 'md-javascript-block)
  (mmm-add-mode-ext-class 'markdown-ts-mode "\\.md$" 'md-javascript-block)
  (mmm-add-mode-ext-class 'markdown-mode "\\.md$" 'md-github-code-block))

(use-package tramp-rpc
  :after tramp
  :vc (:url "https://github.com/ArthurHeymans/emacs-tramp-rpc"
       :rev :newest
       :lisp-dir "lisp"))

(use-package dumb-jump
  :ensure t
  :defer 1
  :config
  (add-hook 'xref-backend-functions #'dumb-jump-xref-activate))

(use-package jsonnet-mode
  :ensure t
  :mode ("\\.jsonnet$"))

(use-package cmake-mode
  :if (< emacs-major-version 31)
  :ensure t
  :mode ("CMakeLists\\.txt$" "\\.cmake$")
  :commands cmake-mode)

(use-package deadgrep
  :ensure t
  :commands (rg deadgrep)
  :config (defun rg (what where)
            (interactive (list
                          (read-string
                           "Search what? "
                           (if (use-region-p)
                               (buffer-substring-no-properties (region-beginning) (region-end))
                             (if (symbol-at-point) (prin1-to-string (symbol-at-point)))))
                          (read-directory-name "Search where? ")))
            (deadgrep what where)))


(use-package typescript-mode
  :mode "\\.ts\\'"
  :ensure t
  :config
  (with-eval-after-load 'eglot
    (add-to-list 'eglot-server-programs
                 '((typescript-ts-base-mode) "typescript-language-server" "--stdio"))))

(use-package exec-path-from-shell
  :ensure t
  :defer 1
  :custom
  (exec-path-from-shell-shell-name
   (if (eq system-type 'windows-nt) "powershell.exe" nil))
  (exec-path-from-shell-variables
   '("PATH"
     "MANPATH"
     "JAVA_HOME"
     "JDT"
     "SDKMAN_DIR"
     "PIP_CACHE_DIR"
     "MAVEN_OPTS"
     "GRADLE_USER_HOME"
     "UV_INSTALL_DIR"
     "UV_CACHE_DIR"
     "UV_PYTHON_CACHE_DIR"
     "UV_PYTHON_INSTALL_DIR"
     "UV_TOOL_DIR"
     "UV_PYTHON_BIN_DIR"
     "UV_TOOL_BIN_DIR"
     "PYENV"
     "PYENV_HOME"
     "PYENV_ROOT"
     "PYENV_VERSION"
     "PYTHONIOENCODING"
     "MX_CACHE_DIR"
     "MX_ASYNC_DISTRIBUTIONS"
     "MX_PYTHON_VERSION"
     "MX_BUILD_SHALLOW_DEPENDENCY_CHECKS"
     "MX_OUTPUT_ROOT_INCLUDES_CONFIG"
     "MX_BUILD_EXPLODED"
     "MX_COMPDB"
     "LINKY_LAYOUT"))
  :config
  (if (eq system-type 'windows-nt)
      (require 'exec-path-from-powershell))
  (exec-path-from-shell-initialize))

(use-package exec-path-from-powershell
  :vc (:url "https://github.com/timfel/exec-path-from-powershell"
            :rev :newest
            :branch "main"
            :ignored-files ("scripts/*" "test/*"))
  :if (eq system-type 'windows-nt)
  :after exec-path-from-shell
  :demand t)

(use-package rustic
  :ensure t
  :mode ("\\.rs$" . rustic-mode))

(use-package multiple-cursors
  :ensure t
  :defer t
  :bind (("C-S-d" . mc/mark-more-like-this-extended)))

(use-package ghostel
  :ensure t
  :defines (ghostel-mode-map ghostel-semi-char-mode-map ghostel-char-mode-map project-prefix-map)
  :commands (ghostel)
  :bind (("<f12>" . (lambda (&optional arg)
                      (interactive "P")
                      (pop-to-buffer
                       (or
                        (and (null arg)
                             (seq-find (lambda (b) (with-current-buffer b (derived-mode-p 'ghostel-mode))) (buffer-list)))
                        (ghostel arg)))))
         :map ghostel-mode-map
         ("C-c C-<left>" . #'ghostel-previous)
         ("C-c C-<right>" . #'ghostel-next)
         ("<f12>" . #'quit-window)
         :map project-prefix-map
         ("s" . #'ghostel-project)
         :map ghostel-semi-char-mode-map
         ("<f12>" . #'delete-window)
         :map ghostel-char-mode-map
         ("<f12>" . #'delete-window))
  :config
  (setopt display-buffer-alist
          (cons '("\\*.*ghostel\\*.*"
                  display-buffer-in-side-window
                  (reusable-frames . visible)
                  (window-height . 0.4)
                  (slot . 1) ;; prefer a slot on the right
                  (side . bottom))
                display-buffer-alist))
  (when (and (eq system-type 'windows-nt)
             (eq (type-of ghostel-shell) 'string)
             (string-suffix-p "cmdproxy.exe" ghostel-shell))
    (setq ghostel-shell (list ghostel-shell "/C" "powershell")))
  :custom
  (ghostel-term "xterm-256color")
  (ghostel-readonly-fast-exit nil)
  (ghostel-max-scrollback (* 50 1024 1024)))

(use-package dape
  :ensure t
  :commands dape
  :custom-face
  (dape-source-line-face ((t (:inherit highlight))))
  :hook
  ((ruby-base-mode . abbrev-mode)
   (dape-info-parent-mode . (lambda ()
                              (face-remap-add-relative 'header-line-active :height 0.8)
                              (face-remap-add-relative 'header-line-highlight :height 0.8)
                              (face-remap-add-relative 'header-line-inactive :height 0.8)
                              (face-remap-add-relative 'default :height 0.8))))
  :config
  (with-eval-after-load 'ruby-mode
    (define-abbrev ruby-base-mode-abbrev-table
      "ddd"
      "require 'debug'; binding.break;"))
  ;; Snippets from https://github.com/svaante/dape/wiki
  ;; put require "debug"; binding.break for the starting point in a test block,
  ;; then run M-x dape and select rdbg-rails-test
  (cl-flet* ((merge-plists (&rest plists)
               (let ((rtn (copy-sequence (pop plists)))
                     p v ls)
                 (while plists
                   (setq ls (pop plists))
                   (while ls
                     (setq p (pop ls) v (pop ls))
                     (setq rtn (plist-put rtn p v))))
                 rtn))
             (dape-override-config (configs provider override)
               (let* ((provider-config (assoc provider configs))
                      (config-plist (cdr provider-config)))
                 (if provider-config
                     (merge-plists config-plist override)
                   (error "Provider %s not found in configs" provider)))))
    (let* ((config (dape-override-config
                    dape-configs
                    'rdbg
                    '(-c (format "RAILS_ENV=test bundle exec bin/rails test %s:%d"
                                 (dape-buffer-default)
                                 (line-number-at-pos))))))
      (cl-pushnew `(rdbg-rails-test . ,config) dape-configs))))

(use-package yasnippet
  :ensure t
  :after (lsp-mode)
  :hook ((lsp-mode . yas-minor-mode)))

(use-package difftastic
  :ensure t
  :pin melpa
  :commands (difftastic-dired-diff difftastic-magit-diff)
  :custom
  (difftastic-executable (executable-find "difft"))
  :config (difftastic-bindings-mode))

(use-package magit-difftastic
  :ensure t
  :after magit
  :unless (eq system-type 'android)
  :vc (:url "https://github.com/rschmukler/magit-difftastic" :branch "main" :rev :newest)
  :config
  (magit-difftastic-mode +1)
  ;; Upstream only expects difftastic to skip merge commits when their combined
  ;; diff is empty, but a merge that resolved a conflict (e.g. pi-acp bc09c2c)
  ;; does have one.  Git ignores GIT_EXTERNAL_DIFF for combined diffs, so
  ;; difftastic would insert the raw `diff --cc' patch as if it were its own
  ;; side-by-side output.  Fall back to stock Magit for merge commits.
  ;; Remove once https://github.com/rschmukler/magit-difftastic handles merges.
  (defun timfel/magit-difftastic-skip-merge-commits (orig)
    "Around-advice for `magit-difftastic--revision-context': nil for merge commits."
    (unless (and (bound-and-true-p magit-buffer-revision)
                 (= 0 (magit-git-exit-code
                       "rev-parse" "--verify" "-q"
                       (concat magit-buffer-revision "^{commit}^2"))))
      (funcall orig)))
  (advice-add 'magit-difftastic--revision-context :around
              #'timfel/magit-difftastic-skip-merge-commits))

(use-package jira
  :ensure t
  :functions (jira-actions-copy-issues-id-to-clipboard
              jira-api--get-current-url
              jira-detail-show-issue
              jira-utils-marked-item
              org-link-set-parameters
              org-link-store-props
              timfel/org-store-jira-link)
  :defines (jira-detail--current-key)
  :commands (jira-api-get-basic-data jira-api-get-users jira-issues)
  :bind (:map jira-detail-mode-map
              ("c" . (lambda (&optional prefix)
                       (interactive "P")
                       (when-let* ((key jira-detail--current-key))
                         (jira-actions-copy-issues-id-to-clipboard
                          (if prefix
                              key
                            (concat (jira-api--get-current-url) "/browse/" key))))))
         :map jira-detail-mode-map
              ("C-x a i" . agent-shell-jira-issues-investigate-marked-with-agent)
         :map jira-issues-mode-map
              ("c" . (lambda (&optional prefix)
                       (interactive "P")
                       (when-let* ((key (jira-utils-marked-item)))
                         (jira-actions-copy-issues-id-to-clipboard
                          (if prefix
                              key
                            (concat (jira-api--get-current-url) "/browse/" key))))))
              ("C-x a i" . agent-shell-jira-issues-investigate-marked-with-agent))
  :config
  (add-to-list 'transient-values
               '(jira-issues-menu "--myself" "--resolution=Unresolved"))
  (with-eval-after-load 'jira-issues
    (transient-append-suffix 'jira-issues-actions-menu "W"
      '("a" "Investigate marked issues with agent"
        agent-shell-jira-issues-investigate-marked-with-agent)))

  (with-eval-after-load 'org
    (defun timfel/org-store-jira-link (&optional _interactive?)
      (when-let* ((_ (or (derived-mode-p 'jira-detail-mode)
                        (derived-mode-p 'jira-issues-mode)))
                 (key (concat "jira:" (jira-utils-marked-item))))
        (org-link-store-props :type "jira" :link key :description key)
        key))
    (org-link-set-parameters
     "jira"
     :follow #'jira-detail-show-issue
     :store #'timfel/org-store-jira-link))

  :custom
  (jira-issues-max-results 70)
  (jira-token-is-personal-access-token t)
  (jira-users-max-results 50)
  (jira-api-version 2)
  (jira-debug nil))

(use-package codespaces
  :ensure t
  :commands (codespaces-setup))

(use-package remoto
  :ensure t
  :commands (remoto-browse))

(use-package mise
  :ensure t
  :hook
  (after-init . (lambda () (run-with-idle-timer
                 2 nil
                 (lambda ()
                   (when (executable-find "mise")
                     (global-mise-mode))))))
  :custom
  (mise-update-on-eshell-directory-change t))

(use-package verb
  :ensure t
  :commands (verb-mode))

(use-package magit-gh
  :ensure t
  :after magit)

(use-package amiga-cmake
  :vc (:url "https://github.com/timfel/copperline.el" :branch "main" :rev :newest)
  :commands (amiga-cmake-toolchain-download amiga-cmake-add-dirlocals))

(use-package copperline
  :vc (:url "https://github.com/timfel/copperline.el" :branch "main" :rev :newest)
  :commands (copperline-download copperline copperline-debug
             copperline-profile))

(use-package asr
  :vc (:url "https://github.com/timfel/asr.el" :branch "master")
  :bind (("C-M-s-SPC" . asr-run))
  :commands (asr-run)
  :config
  ;; Auto-submit dictated prompts in agent-shell buffers.  Every settled
  ;; sentence restarts the debounce (Emacs 31's `timeout-debounced-func',
  ;; delayed by `asr-stop-on-silence'), so keeping talking keeps postponing;
  ;; when it fires it only submits if point has not moved since the last
  ;; sentence, leaving a grace period to move the cursor and edit.
  (defvar timfel-asr--auto-submit-place nil
    "Cons cell of buffer and point where the last dictated sentence landed.")
  (defun timfel-asr--auto-submit ()
    "Submit in the agent shell if point has not moved since the last sentence."
    (when-let* ((place timfel-asr--auto-submit-place))
      (setq timfel-asr--auto-submit-place nil)
      (pcase-let ((`(,buffer . ,pos) place))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer
            (when (and (derived-mode-p 'agent-shell-mode)
                       (= pos (point)))
              (agent-shell-submit)))))))
  (add-hook 'asr-after-insert-hook
            (lambda ()
              (setq timfel-asr--auto-submit-place
                    (cons (current-buffer) (point)))))
  (add-hook 'asr-after-insert-hook
            (timeout-debounced-func #'timfel-asr--auto-submit 'asr-stop-on-silence)))

; Source - https://stackoverflow.com/a/55784057
; Posted by MattHusz
; License - CC BY-SA 4.0
(use-package clang-format
  :ensure t
  :init
  (defun get-clang-format-option (config-str field is-num)
    "Retrieve a config option from a clang-format config.

CONFIG-STR is a string containing the entire clang-format config.
FIELD is specific option, e.g. `IndentWidth'.  IS-NUM is a
boolean that should be set to 1 if the option is numeric,
otherwise assumed alphabetic."
    (if is-num
        (let ((primary-match (s-match (concat "^" field ":[ \t]*[0-9]+") config-str)))
          (if primary-match
              (string-to-number (car (s-match "[0-9]+" (car primary-match))))
            0))
      (let ((primary-match (s-match (concat "^" field ":[ \t]*[A-Za-z]+") config-str)))
        (if primary-match
            (car (s-match "[A-Za-z]+$" (car primary-match)))
          ""))))
  :hook (c-mode-common . (lambda ()
                           (let* ((clang-format-config
                                   (shell-command-to-string "clang-format -dump-config"))
                                  (c-offset (get-clang-format-option clang-format-config "IndentWidth" t))
                                  (tabs-str (get-clang-format-option clang-format-config "UseTab" nil))
                                  (base-style
                                   (get-clang-format-option clang-format-config "BasedOnStyle" nil)))
                             (progn
                               (if (> c-offset 0)
                                   (setq-local c-basic-offset c-offset)
                                 (if (not (equal "" base-style))
                                     (cond ((or (equal "LLVM" base-style)
                                                (equal "Google" base-style)
                                                (equal "Chromium" base-style)
                                                (equal "Mozilla" base-style))
                                            (setq-local c-basic-offset 2))
                                           ((equal "WebKit" base-style)
                                            (setq-local c-basic-offset 4)))))
                               (if (not (equal "" tabs-str))
                                   (if (not (string-equal "Never" tabs-str))
                                       (setq-local indent-tabs-mode t)
                                     (setq-local indent-tabs-mode nil))
                                 (if (not (equal "" base-style))
                                     (cond ((or (equal "LLVM" base-style)
                                                (equal "Google" base-style)
                                                (equal "Chromium" base-style)
                                                (equal "Mozilla" base-style)
                                                (equal "WebKit" base-style))
                                            (setq-local indent-tabs-mode nil))))))))))
