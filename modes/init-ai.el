;;----------------------------------------------------------------------------
;; gptel
;;----------------------------------------------------------------------------
(use-package gptel
  :init
  ;; (jester/with-leader "i" 'gptel)

  (jester/with-minor-leader 'gptel-mode
    ;; "e" (lambda! (call-interactively 'evil-append-line) (gptel-send) (evil-normal-state))
    "e" (lambda! (save-excursion (let ((evil-move-beyond-eol t))
                                   (evil-end-of-line) (gptel-send)))))
  :config
  (setq gptel-kimi-backend (gptel-make-openai "Moonshot"
                             :key 'gptel-api-key ; default value of this var is `gptel-api-key-from-auth-source'
                             :host "api.moonshot.cn"
                             :stream t
                             :models '("moonshot-v1-8k"
                                       "moonshot-v1-32k"
                                       "moonshot-v1-128k")))
  (setq gptel-deepseek-backend (gptel-make-openai "DeepSeek"
                                 :key 'gptel-api-key ; default value of this var is `gptel-api-key-from-auth-source'
                                 :host "api.deepseek.com"
                                 :stream t
                                 :endpoint "/chat/completions"
                                 :models '("deepseek-chat"
                                           "deepseek-reasoner")))

  (setq gptel-default-mode 'markdown-mode
        gptel-backend gptel-deepseek-backend
        gptel-model "deepseek-chat"))

;;----------------------------------------------------------------------------
;; agent-shell
;;----------------------------------------------------------------------------
(use-package shell-maker
  :straight (:host github :repo "xenodium/shell-maker" :files ("*.el")))

(use-package acp
  :straight (:host github :repo "xenodium/acp.el" :files ("*.el")))

(use-package agent-shell
  :straight (:host github :repo "xenodium/agent-shell" :files ("*.el"))
  ;; :after acp
  :init
  (setopt agent-shell-write-inhibit-minor-modes '(aggressive-indent-mode))

  (evil-set-initial-state 'agent-shell-mode 'motion)
  (general-define-key
   :states '(insert emacs)
   :keymaps 'agent-shell-mode-map
   "<escape>" 'evil-motion-state)

  ;; (defun jester/switch-to-or-create-agent-shell-buffer ()
  ;;   "Switch to buffer in agent-shell mode, or run `agent-shell'."
  ;;   (interactive)
  ;;   (let* ((project-name (projectile-project-name))
  ;;          (buffer (seq-find (lambda (buf) (with-current-buffer buf
  ;;                                       (and (eq major-mode 'agent-shell-mode)
  ;;                                            (string-match-p (regexp-quote project-name)
  ;;                                                            (buffer-name buf)))))
  ;;                            (buffer-list))))
  ;;     (if buffer (switch-to-buffer buffer)
  ;;       (agent-shell))))
  ;; (jester/with-leader "a" 'jester/switch-to-or-create-agent-shell-buffer)
  (jester/with-leader "a" 'agent-shell)

  (general-define-key
   :keymaps 'agent-shell-mode-map
   :states '(normal motion)
   "<tab>" 'agent-shell-ui-toggle-fragment
   "<return>" 'switch-to-buffer
   "C-k" 'agent-shell-previous-item
   "C-j" 'agent-shell-next-item
   "C-c C-c" (lambda! (agent-shell-interrupt t))
   "i" 'evil-insert
   "a" 'evil-append
   "A" (lambda! (goto-char (or (cdr comint-last-prompt) (point-max)))
                (call-interactively 'evil-append)))

  (general-define-key
   :keymaps 'agent-shell-mode-map
   :states '(emacs insert)
   "C-c" (lambda! (agent-shell-interrupt t)))

  (general-define-key
   :keymaps 'agent-shell-mode-map
   "C-c C-c" (lambda! (agent-shell-interrupt t)))

  :config
  (setq agent-shell-preferred-agent-config (agent-shell-opencode-make-agent-config)
        ;; agent-shell-opencode-default-model-id "github-copilot/gpt-6-luna/xhigh"
        agent-shell-opencode-default-model-id "openai/gpt-6-luna/xhigh"
        agent-shell-opencode-environment (agent-shell-make-environment-variables "OPENCODE_DISABLE_LSP_DOWNLOAD" "true")
        ;; steer but not queue when message mid-task. not working with opencode, maybe acp issue?
        agent-shell-busy-submit-default-function #'agent-shell-busy-submit-steer
        agent-shell-activity-group-expand-by-default t
        agent-shell-tool-use-expand-by-default nil
        agent-shell-session-restore-verbosity 'full
        agent-shell-session-fork-restore-history t)
  (jester/with-major-leader 'agent-shell-mode-map
    "l" 'agent-shell-set-session-model
    "t" 'agent-shell-set-session-thought-level)

  (advice-add 'agent-shell :after (lambda (&optional arg) (jester/maybe-golden-ratio-adjust))))


(provide 'init-ai)
