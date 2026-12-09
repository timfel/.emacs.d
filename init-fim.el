;;; -*- lexical-binding: t -*-

(use-package wingman
  :vc (:url "https://github.com/mjrusso/wingman" :branch "main" :rev :newest)
  :commands (wingman-mode global-wingman-mode)
  :custom
  (wingman-llama-endpoint "http://127.0.0.1:8012/infill")
  (wingman-ring-n-chunks 4)
  :config
  (timeout-debounce #'wingman--on-self-insert 0.4) ;; mjrusso/wingman#13
  (advice-add #'wingman--render :before-while
              (lambda (_raw _indent buf &optional pos-marker)
                ;; skip prediction if i typed (mjrusso/wingman#17)
                (and (eq (current-buffer) buf)
                     (markerp pos-marker)
                     (eq (marker-buffer pos-marker) buf)
                     (= (point) (marker-position pos-marker)))))
  (advice-add #'wingman--fim :before
              (lambda (&rest _r)
                ;; start llama.cpp on demand, and again after the idle shutdown below
                (unless (and-let* ((old (get-process "fim-llama-server")))
                          (process-live-p old))
                  (let* ((bin (or (executable-find "llama-server")
                                  (user-error "No llama-server on exec-path; run `mise use -g llama.cpp@latest'")))
                         (log "*fim server*")
                         (process-connection-type nil))
                    (let ((proc (start-process "fim-llama-server" (get-buffer-create log) bin
                                               "--fim-qwen-1.5b-default"
                                               "--port" "8012"
                                               ;; the preset alone would use the model's full 32k
                                               "--ctx-size" "4096")))
                      (set-process-sentinel
                       proc
                       (lambda (proc event)
                         (message "FIM server %s (%s), see %s"
                                  (process-status proc) (string-trim event) log)))
                      (run-with-idle-timer 1800 nil #'delete-process proc) ;; shutdown after 30mins
                      (message "FIM server starting on port 8012, log %s" log)))))))

(provide 'init-fim)
