;; (add-to-list 'package-archives '("etaf" . "https://etaf.top/packages/"))
;; (package-initialize)
;; (package-refresh-contents)
;; (package-install 'etaf-install)
;; (call-interactively #'etaf-install)

(use-package etaf
  :straight (etaf :type git :host github
                  :repo "emacs-taf/etaf"
                  :files ("*" (:exclude ".git" "test"))))

(dolist (pkg '("ecss" "ebox" "etaf" "etaf-media" "etaf-ui" "etaf-doc"))
  (add-to-list 'load-path (expand-file-name pkg "/path/to/etaf/packages")))

(use-package etaf-md
  ;; :after etaf
  :straight (etaf-md :type git :host github
                     :repo "emacs-taf/etaf-md"
                     :files ("*" (:exclude ".git" "test")))
  ;; don't bind any key
  :custom ((etaf-md-keys nil)
           (etaf-md-width-max 120))
  :init
  (evil-set-initial-state 'ebox-buffer-mode 'motion)
  (jester/with-major-leader 'markdown-mode-map
    "p" 'etaf-md-open))

;; manually:
;; (etaf-install-native)
;; (etaf-install-doctor)

(provide 'init-etaf)
