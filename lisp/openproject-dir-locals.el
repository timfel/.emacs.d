;;; openproject-dir-locals.el -*- lexical-binding: t; -*-

(require 'files)

(defvar inf-ruby-console-environment)

(defcustom openproject-dev-setup
  t
  "Selects docker-based (t) or bare-metal setup (nil)"
  :type '(radio (const :tag "devcontainer" t)
                (const :tag "bare metal setup" nil)))

(defun openproject-rails-console ()
  (interactive)
  (let ((inf-ruby-console-environment "development"))
    (inf-ruby-console-auto)))

(defun openproject-rspec-current ()
  (interactive)
  (let* ((file (buffer-file-name))
         (root (locate-dominating-file file ".env")))
    (unless root
      (user-error "Could not find the OpenProject project root"))
    (compile
     (concat
      (if openproject-dev-setup "devcontainer exec " "")
      (format
       "bundle exec rspec %s"
       (shell-quote-argument
        (file-relative-name file root)))))))

(dir-locals-set-class-variables
 'openproject-docker
 `((nil
    (compile-command . ,(if openproject-dev-setup "devcontainer exec bundle exec rspec " "bundle exec rspec"))
    (ruby-indent-level . 2)
    (ruby-shell-interpreter . ,(if openproject-dev-setup "devcontainer" "bundle"))
    (ruby-shell-interpreter-args
     . ,(if openproject-dev-setup "exec bundle exec ruby" "exec ruby"))
    (inf-ruby-wrapper-command
     . ,(if openproject-dev-setup "devcontainer exec %s" nil))
    (rspec-use-bundler . nil)
    (rspec-command . ,(if openproject-dev-setup "devcontainer exec bundle exec rspec" "bundle exec rspec"))
    (rspec-spec-command . ,(if openproject-dev-setup "devcontainer exec bundle exec rspec %s" "bundle exec rspec %s"))
    (rspec-use-rake-when-possible . nil))

   (ruby-base-mode
    (eval
     . (progn
         (local-set-key (kbd "C-c C-r") #'openproject-rails-console)
         (local-set-key (kbd "C-c C-t") #'openproject-rspec-current))))))

(setopt safe-local-variable-values
        ;; concat to existing safe-local-variable-values
        (seq-uniq (append safe-local-variable-values
                          '((rspec-use-rake-when-possible)
                            (rspec-use-bundler)
                            (ruby-shell-interpreter-args . "exec bundle exec ruby")
                            (ruby-shell-interpreter-args . "exec ruby")
                            (ruby-shell-interpreter . "devcontainer")
                            (ruby-shell-interpreter . "bundle")
                            (ruby-indent-level . 2)
                            (inf-ruby-wrapper-command . "devcontainer exec %s")
                            (inf-ruby-wrapper-command . nil)
                            (rspec-command . "devcontainer exec bundle exec rspec")
                            (rspec-command . "bundle exec rspec")
                            (rspec-spec-command . "devcontainer exec bundle exec rspec %s")
                            (rspec-spec-command . "bundle exec rspec %s")))))

;; Change this to your actual checkout.
(dir-locals-set-directory-class
 (expand-file-name "~/dev/openproject/")
 'openproject-docker)

(dir-locals-set-directory-class
 (expand-file-name "~/opf/")
 'openproject-docker)

(provide 'openproject-dir-locals)
