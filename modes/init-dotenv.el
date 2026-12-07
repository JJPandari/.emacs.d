(use-package dotenv-mode
  :mode ("\\.env\\'" "\\.env\\..*\\'")
  :config
  (modify-syntax-entry ?= "\." dotenv-mode-syntax-table))


(provide 'init-dotenv)
