(setq shell-file-name "/bin/bash"
      explicit-shell-file-name "/bin/zsh")

(custom-set-faces '(comint-highlight-prompt
                    ((t (:inherit font-lock-keyword-face :foreground "purple")))))

(general-define-key
 :states '(normal)
 :keymaps 'comint-mode-map
 "<escape>" 'evil-motion-state)

(general-define-key
 :states '(insert emacs)
 :keymaps 'comint-mode-map
 "C-d" 'backward-char
 "S-<backspace>" 'comint-delchar-or-maybe-eof
 "H-r" 'comint-history-isearch-backward
 "C-l" 'comint-clear-buffer)

(general-define-key
 :states '(insert emacs)
 :keymaps 'shell-mode-map
 "H-r" 'counsel-shell-history)

(defface jester-shell-face '((t :family "Fira Code" :height 150))
  "Face for shell buffers. Use a different font and smaller font size.")

;; https://stackoverflow.com/questions/20866169/change-the-font-of-current-buffer-in-emacs
(defun jester/set-shell-buffer-face ()
  "Set a different (smaller) face for a shell buffer."
  (buffer-face-set 'jester-shell-face))

(add-hook 'comint-mode-hook 'jester/set-shell-buffer-face)
(add-hook 'vterm-mode-hook 'jester/set-shell-buffer-face)
(add-hook 'ghostel-mode-hook 'jester/set-shell-buffer-face)

;;----------------------------------------------------------------------------
;; vterm
;;----------------------------------------------------------------------------
(use-package vterm
  :custom ((vterm-shell "/bin/zsh")
           (vterm-kill-buffer-on-exit t))
  :init
  (jester/with-leader "t v" (lambda! (vterm 'new-session)))
  ;; (jester/with-leader "t n" (lambda! (vterm 'new-session)))
  :hook (vterm-mode . evil-insert-state)
  :config
  ;; vterm-mode-map won't work because evil-insert-state-map takes precedence
  ;; copy them to insert-state>vterm-mode map
  (dolist (key '("<tab>"
                 "C-f" "C-d" "C-a" "C-e" "C-n" "C-p"
                 "S-<backspace>" "C-w" "C-k"
                 "C-r" "C-t" "C-/"
                 "M-c" "M-f" "M-d" "M-b"))
    (general-define-key
     :states '(insert emacs)
     :keymaps 'vterm-mode-map
     key (lookup-key vterm-mode-map (kbd key))))

  (general-define-key
   :keymaps 'vterm-mode-map
   "M-:" 'eval-expression)

  (general-define-key
   :states '(insert emacs)
   :keymaps 'vterm-mode-map
   "C-h" nil
   "C-c" 'vterm--self-insert
   "C-," (lambda! (vterm--backward-char))
   "C-." (lambda! (vterm--forward-char))
   "<C-i>" 'vterm-send-C-a
   "C-o" 'vterm-send-C-e
   "S-<backspace>" 'vterm-send-delete
   "H-w" (lambda! (vterm-send "C-w"))
   "H-v" 'vterm-yank
   "H-s" 'swiper
   "H-r" (lambda! (vterm-send "C-r"))
   "<escape>" 'evil-motion-state
   "S-<escape>" 'vterm-send-escape
   "M-." (lambda! (vterm-send "M-f"))
   "M-," (lambda! (vterm-send "M-d"))
   "M-<backspace>" (lambda! (vterm-send "M-b")))

  (general-define-key
   :states '(normal motion)
   :keymaps 'vterm-mode-map
   "<return>" 'switch-to-buffer
   "i" (lambda! (evil-ghostel--reset-cursor-point) (evil-insert-state))
   "a" (lambda! (evil-ghostel--reset-cursor-point) (evil-insert-state))
   "A" (lambda! (evil-ghostel--reset-cursor-point) (evil-insert-state))))

;;----------------------------------------------------------------------------
;; eat
;;----------------------------------------------------------------------------
(use-package eat
  :ensure nil
  :straight '(eat :type git
                  :host codeberg
                  :repo "akib/emacs-eat"
                  :files ("*.el" ("term" "term/*.el") "*.texi"
                          "*.ti" ("terminfo/e" "terminfo/e/*")
                          ("terminfo/65" "terminfo/65/*")
                          ("integration" "integration/*")
                          (:exclude ".dir-locals.el" "*-tests.el")))
  :init
  (jester/with-leader "t e" 'eat))

;;----------------------------------------------------------------------------
;; ghostel
;;----------------------------------------------------------------------------
(use-package ghostel
  :ensure nil
  :straight '(ghostel :type git
                      :host github
                      :repo "dakra/ghostel"
                      :files (:defaults
                              "etc"
                              "src"
                              "vendor"
                              "build.zig"
                              "build.zig.zon"
                              "symbols.map"))
  :init
  ;; (evil-set-initial-state 'ghostel-mode 'insert)
  (jester/with-leader "t n" (lambda! (let ((ghostel-buffer-name
                                            (format "*%s > _*"
                                                    (file-name-nondirectory (directory-file-name default-directory)))))
                                       (ghostel t))))
  :config
  (general-define-key
   :states '(insert emacs)
   :keymaps 'ghostel-semi-char-mode-map
   "C-c" 'ghostel-send-C-c
   "C-d" 'ghostel-send-C-d
   "C-t" 'ghostel--self-insert
   "M-c" (lambda! (ghostel-send-key "c" "meta"))
   "<escape>" 'evil-motion-state
   "S-<escape>" (lambda! (ghostel-send-key "escape"))
   "<tab>" (lambda! (ghostel-send-key "tab"))
   "C-p" 'ghostel--self-insert
   "C-n" 'ghostel--self-insert
   "C-," (lambda! (ghostel-send-key "left"))
   "C-." (lambda! (ghostel-send-key "right"))
   "<C-i>" (lambda! (ghostel-send-key "a" "ctrl"))
   "C-o" (lambda! (ghostel-send-key "e" "ctrl"))
   "H-w" (lambda! (ghostel-send-key "w" "ctrl"))
   "H-r" (lambda! (ghostel-send-key "r" "ctrl"))
   "M-." (lambda! (ghostel-send-key "f" "meta"))
   "M-," (lambda! (ghostel-send-key "d" "meta"))
   "M-<backspace>" (lambda! (ghostel-send-key "b" "meta"))))

(use-package evil-ghostel
  :ensure nil
  :straight '(evil-ghostel :type git
                           :host github
                           :repo "dakra/ghostel"
                           :files ("extensions/evil-ghostel/*"))
  :after (ghostel evil)
  :demand t
  ;; enabling `evil-ghostel-mode' makes the cursor position always synced to the shell in normal state
  ;; which is nice, but I'm used to moving in motion state in shell buffers
  ;; :hook (ghostel-mode . evil-ghostel-mode)
  :config
  (general-define-key
   :states '(normal motion)
   :keymaps 'ghostel-semi-char-mode-map
   "<return>" 'switch-to-buffer
   "i" (lambda! (evil-ghostel--reset-cursor-point) (evil-insert-state))
   "a" (lambda! (evil-ghostel--reset-cursor-point) (evil-insert-state))
   "A" (lambda! (evil-ghostel--reset-cursor-point) (evil-insert-state))))


(provide 'init-shell)
