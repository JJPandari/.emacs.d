(use-package gptel
  :init
  (jester/with-leader "i" 'gptel)

  (jester/with-minor-leader 'gptel-mode
    ;; "e" (lambda! (call-interactively 'evil-append-line) (gptel-send) (evil-normal-state))
    "e" (lambda! (save-excursion (let ((evil-move-beyond-eol t))
                                   (evil-end-of-line) (gptel-send))))
    "i" 'jester/ai-insert-new-conversation-instruction)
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

  ;; (setq gptel-claude-backend (gptel-make-anthropic "Claude"
  ;;                              :key 'gptel-api-key ; default value of this var is `gptel-api-key-from-auth-source'
  ;;                              :host "api.deepseek.com"
  ;;                              :stream t
  ;;                              :endpoint "/chat/completions"
  ;;                              :models '("deepseek-chat"
  ;;                                        "deepseek-reasoner")))

  (setq gptel-default-mode 'markdown-mode
        gptel-backend gptel-deepseek-backend
        gptel-model "deepseek-chat"))

(defun jester/ai-insert-new-conversation-instruction ()
  "Insert some text to tell ai to start a new conversation, with hints on how he/she/it should express itself."
  (interactive)
  (call-interactively 'evil-append-line)
  (insert "我们开始一个新的对话吧。请记住使用中文来和我对话。但是，对于专业术语，直接使用英文，并且不要加上中文翻译。"))


;; (use-package aider
;;   :straight (:host github :repo "tninja/aider.el" :files ("aider.el"))
;;   :config
;;   (setq aider-args '("--model" "deepseek-reasoner"))
;;   ;; (setenv "ANTHROPIC_API_KEY" anthropic-api-key)

;;   ;; Use claude-3-5-sonnet cause it is best in aider benchmark
;;   ;; (setq aider-args '("--model" "anthropic/claude-3-5-sonnet-20241022"))
;;   ;; (setenv "ANTHROPIC_API_KEY" anthropic-api-key)
;;   ;; Or use chatgpt model since it is most well known
;;   ;; (setq aider-args '("--model" "o3-mini"))
;;   ;; (setenv "OPENAI_API_KEY" <your-openai-api-key>)
;;   ;; Or use gemini v2 model since it is very good and free
;;   ;; (setq aider-args '("--model" "gemini/gemini-exp-1206"))
;;   ;; (setenv "GEMINI_API_KEY" <your-gemini-api-key>)
;;   ;; Or use your personal config file
;;   ;; (setq aider-args `("--config" ,(expand-file-name "~/.aider.conf.yml")))

;;   ;; ;;
;;   ;; Optional: Set a key binding for the transient menu
;;   (jester/with-leader "a" 'aider-transient-menu))

;;----------------------------------------------------------------------------
;; opencode cli
;;----------------------------------------------------------------------------
(defun jester/switch-to-or-create-opencode-buffer ()
  "Switch to buffer named \"*ai (opencode)*\", or create that buffer and run vterm."
  (interactive)
  (let ((buffer-name "*ai (opencode)*")
        (default-directory (projectile-project-root)))
    (if (get-buffer buffer-name)
        (switch-to-buffer buffer-name)
      (vterm buffer-name))))

;; (jester/with-leader "a" 'jester/switch-to-or-create-opencode-buffer)

(defun vterm-send-pageup ()
  "Send pageup."
  (interactive)
  (vterm-send "<prior>"))
(defun vterm-send-pagedown ()
  "Send pageup."
  (interactive)
  (vterm-send "<next>"))
(defhydra jester/hydra-opencode-scroll ()
  "scroll"
  ("d" vterm-send-pagedown "down")
  ("u" vterm-send-pageup "up"))
;; (hydra-set-property 'jester/hydra-scroll :verbosity 0)

;; TODO make this local
;; (jester/with-leader
;;  "d" 'jester/hydra-opencode-scroll/vterm-send-pagedown
;;  "u" 'jester/hydra-opencode-scroll/vterm-send-pageup)

;;----------------------------------------------------------------------------
;; agent-shell
;;----------------------------------------------------------------------------
(use-package shell-maker
  :straight (:host github :repo "xenodium/shell-maker" :files ("*.el")))
(use-package acp
  :straight (:host github :repo "xenodium/acp.el" :files ("*.el"))
  )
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
   "<tab>" 'agent-shell-ui-toggle-fragment-at-point
   "<return>" 'switch-to-buffer
   "C-k" 'agent-shell-previous-item
   "C-j" 'agent-shell-next-item
   "i" 'evil-insert
   "a" 'evil-append
   "A" (lambda! (goto-char (point-max))
                (call-interactively 'evil-append)))

  (defun jester/get-agent-shell-path ()
    ""
    "~/junkyard/agent-shell-transcripts/")
  (setq agent-shell-transcript-file-path-function 'jester/get-agent-shell-path)
  :config
  (setq agent-shell-preferred-agent-config (agent-shell-opencode-make-agent-config)
        ;; agent-shell-preferred-agent-config (agent-shell-github-make-copilot-config)
        agent-shell-opencode-default-model-id "github-copilot/gpt-5.3-codex"
        ;; agent-shell-opencode-default-model-id "anthropic/claude-sonnet-4-6"
        agent-shell-tool-use-expand-by-default nil)
  (jester/with-major-leader 'agent-shell-mode-map
    "l" 'agent-shell-set-session-model))


(provide 'init-ai)
