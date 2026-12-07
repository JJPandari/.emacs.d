;; Prefer g-prefixed coreutils version of standard utilities when available
(let ((gls (executable-find "gls")))
  (when gls (setq insert-directory-program gls)))

(jester/with-major-leader 'wdired-mode-map
  "," 'wdired-finish-edit
  "a" 'wdired-abort-changes)

;;----------------------------------------------------------------------------
;; dired, dirvish
;;----------------------------------------------------------------------------
(use-package nerd-icons)

(use-package dired
  :ensure nil
  :config
  (setq dired-dwim-target t
        dired-listing-switches
        "-l --almost-all --human-readable --group-directories-first --no-group")
  ;; this command is useful when you want to close the window of `dirvish-side'
  ;; automatically when opening a file
  (put 'dired-find-alternate-file 'disabled nil))

(defun jester/find-file-quit-if-dirvish (orig-fn &rest args)
  "Quit Dirvish before calling `find-file' on a regular file."
  (if (and (dirvish-curr)
           (not (file-directory-p (car args))))
      (progn
        (dirvish-quit)
        (apply orig-fn args))
    (apply orig-fn args)))

(use-package dirvish
  :init
  (dirvish-override-dired-mode)
  :custom
  (dirvish-quick-access-entries ; It's a custom option, `setq' won't work
   '(("h" "~/" "Home")
     ("d" "~/Downloads/" "Downloads")
     ("w" "~/workspace" "workspace")
     ("m" "/mnt/" "Drives")
     ("s" "/ssh:my-remote-server" "SSH server")
     ("e" "/sudo:root@localhost:/etc" "Modify program settings")
     ("t" "~/.local/share/Trash/files/" "TrashCan")))
  :config
  ;; (setq dirvish-mode-line-format
  ;;       '(:left (sort symlink) :right (omit yank index)))
  (advice-add 'find-file :around #'jester/find-file-quit-if-dirvish)
  (setq dirvish-attributes           ; The order *MATTERS* for some attributes
        '(vc-state subtree-state nerd-icons collapse file-time file-size)
        dirvish-side-attributes
        '(vc-state nerd-icons collapse file-size))
  ;; open large directory (over 20000 files) asynchronously with `fd' command
  (setq dirvish-large-directory-threshold 20000
        dirvish-reuse-session nil)

  (jester/with-leader
   "f d" #'dirvish
   "f l" #'dired-jump
   "f v" #'dirvish-side
   "f F" #'jester/dirvish-side-and-follow)

  (general-define-key
   :states 'normal
   :keymaps 'dirvish-mode-map
   "i" #'dirvish-file-info-menu
   "s" #'dirvish-quicksort
   "?" #'dirvish-dispatch
   "q" #'dirvish-quit
   "'" #'dirvish-quick-access
   "M" #'dirvish-move
   "p" #'dirvish-yank
   "F" #'dirvish-layout-toggle
   "J" #'dirvish-history-go-forward
   "K" #'dirvish-history-go-backward
   "z" #'dirvish-history-jump
   "v" #'dirvish-vc-menu
   "S-<tab>" #'dirvish-subtree-up
   "<tab>" #'dirvish-subtree-toggle
   "h" #'dired-up-directory
   "l" #'dired-find-file
   "y y" #'dirvish-copy-file-path
   "y n" #'dirvish-copy-file-name
   "y l" #'dirvish-copy-file-true-path
   "y r" #'dirvish-copy-remote-path
   "S S" #'dirvish-symlink
   "S r" #'dirvish-relative-symlink
   "S h" #'dirvish-hardlink)

  (jester/with-major-leader 'dirvish-mode-map
    "n" #'dirvish-narrow
    "m" #'dirvish-mark-menu
    "s" #'dirvish-setup-menu
    "e" #'dirvish-emerge-menu
    "w" #'wdired-change-to-wdired-mode
    ;; "[e" #'dirvish-emerge-next-group
    ;; "]e" #'dirvish-emerge-previous-group
    "C-r" #'dirvish-rsync))

(defun jester/dirvish-side-and-follow (&optional arg)
  "Open `dirvish-side' and jump to the currently focused file.
With prefix ARG, prompt for a directory and replace the current sidebar."
  (interactive "P")
  (require 'dirvish-side)
  (save-selected-window
    (let ((win (dirvish-side-session-visible-p)))
      (when (and win arg)
        (with-selected-window win
          (dirvish-quit))
        (setq win nil))
      (unless win
        (call-interactively #'dirvish-side))
      (dirvish-side--auto-jump))
    (select-window (dirvish-side-session-visible-p))))

;;----------------------------------------------------------------------------
;; diredfl ("syntax" highlighting)
;;----------------------------------------------------------------------------
(use-package diredfl
  :hook
  ((dired-mode . diredfl-mode)
   ;; highlight parent and directory preview as well
   (dirvish-directory-view-mode . diredfl-mode))
  :config
  (set-face-attribute 'diredfl-dir-name nil :bold t))


(provide 'init-dired)
