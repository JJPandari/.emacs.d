;; parens are taken care by paredit etc., others shall be electric.
(after-init (electric-pair-mode 1)) ;; this is global


(setq treesit-language-source-alist '((javascript . ("https://github.com/tree-sitter/tree-sitter-javascript"))
                                      (typescript . ("https://github.com/tree-sitter/tree-sitter-typescript" "master" "typescript/src"))
                                      (tsx . ("https://github.com/tree-sitter/tree-sitter-typescript" "master" "tsx/src"))
                                      (python . ("https://github.com/tree-sitter/tree-sitter-python"))
                                      (rust . ("https://github.com/tree-sitter/tree-sitter-rust"))
                                      (java . ("https://github.com/tree-sitter/tree-sitter-java"))))

;; need to manually install if not already: M-x treesit-install-language-grammar


(use-package evil-textobj-tree-sitter
  :init
  (general-define-key
   :keymaps 'evil-inner-text-objects-map
   "f" (general-predicate-dispatch (evil-textobj-tree-sitter-get-textobj "function.inner")
         (memq major-mode jester-lispy-modes) 'lispyville-inner-function))

  (general-define-key
   :keymaps 'evil-outer-text-objects-map
   "f" (general-predicate-dispatch (evil-textobj-tree-sitter-get-textobj "function.outer")
         (memq major-mode jester-lispy-modes) 'lispyville-a-function))

  ;; You can also bind multiple items and we will match the first one we can find
  ;; (define-key evil-outer-text-objects-map "a" (evil-textobj-tree-sitter-get-textobj ("conditional.outer" "loop.outer")))
  )

;;----------------------------------------------------------------------------
;; test/check current treesit node
;;----------------------------------------------------------------------------
(defun jester/treesit-get-current-or-parent-node (level)
  "Get current/parent node, `LEVEL' 0 means node at point, 1,2,3... means parent, grand-parent..."
  (let ((node (treesit-node-at (point))))
    (while (> level 0)
      (setq node (treesit-node-parent node))
      (setq level (- level 1)))
    node))

(defun jester/treesit-test-show-current-or-parent-node ()
  "Print current/parent node and select the region, read the level, 0 means node at point, 1,2,3... means parent, grand-parent..."
  (interactive)
  (let* ((n (string-to-number (read-from-minibuffer "parent level (0 is current): " "0")))
         (node (jester/treesit-get-current-or-parent-node n)))
    (goto-char (treesit-node-start node))
    (push-mark (treesit-node-end node) t t)
    (message "%s" node)))

(defun jester/treesit-test-expand-node-and-show ()
  "Select current node and print it, if region active, expand the node to its parent, and print."
  (interactive)
  (let* ((node (if (region-active-p)
                   (treesit-node-on (region-beginning) (region-end))
                 nil))
         (parent (if node
                     (treesit-node-parent node)
                   (treesit-node-at (point)))))
    (goto-char (treesit-node-start parent))
    (push-mark (treesit-node-end parent) t t)
    (message "%s" parent)))

(general-define-key
 "C-S-l" 'jester/treesit-test-expand-node-and-show)

;;----------------------------------------------------------------------------
;; get current node/expression
;;----------------------------------------------------------------------------
(defun jester/get-largest-treesit-node-and-bounds-with-same-begin-as-leaf ()
  "Get largest node which have the same beginning as current leaf node. Returns a list of (node start end). Used for paredit-kill."
  (cl-loop with node = (treesit-node-at (point))
           with start = (treesit-node-start node)
           with end = (treesit-node-end node)
           with parent = node
           with parent-start = start
           with parent-end = end
           with initial-start = start
           ;; if parent passes, expand node to be parent, expand parent to 1 level larger
           while (eql parent-start initial-start)
           do
           (setq node parent
                 start parent-start
                 end parent-end)
           (setq parent (treesit-node-parent parent)
                 parent-start (treesit-node-start parent)
                 parent-end (treesit-node-end parent))
           finally (cl-return (list node start end))))

(defalias 'jester/get-treesit-expression-node-and-bounds 'jester/get-largest-treesit-node-and-bounds-with-same-begin-as-leaf)

;; difference with above function: initial-start vs initial-end; condition for while
(defun jester/get-largest-treesit-node-with-same-end-as-leaf ()
  "Get largest node which have the same end as current leaf node. Returns a list of (node start end). Used for paredit-kill-backward."
  (cl-loop with node = (treesit-node-at (point))
           with start = (treesit-node-start node)
           with end = (treesit-node-end node)
           with parent = node
           with parent-start = start
           with parent-end = end
           with initial-end = end
           ;; if parent passes, expand node to be parent, expand parent to 1 level larger
           while (eql parent-end initial-end)
           do
           (setq node parent
                 start parent-start
                 end parent-end)
           (setq parent (treesit-node-parent parent)
                 parent-start (treesit-node-start parent)
                 parent-end (treesit-node-end parent))
           finally (cl-return (list node start end))))

;;----------------------------------------------------------------------------
;; raise
;;----------------------------------------------------------------------------
;; TODO expand more when target to be replaced has brackets as boundaries
(defun akirak-treesit-raise-node ()
  "Replace the parent node with the current node.
This is primarily intended for editing JSX/TSX."
  (interactive)
  (let* ((node (treesit-node-at (point)))
         (start (treesit-node-start node))
         (parent node))
    (while (= start (treesit-node-start parent))
      (setq node parent)
      (setq parent (treesit-node-parent node)))
    (let ((string (buffer-substring (treesit-node-start node)
                                    (treesit-node-end node)))
          (pos (treesit-node-start parent)))
      (delete-region pos (treesit-node-end parent))
      (goto-char pos)
      (save-excursion (insert string)))))

;; TODO raise-some
(general-define-key
 :states '(emacs insert normal visual)
 "H-r" 'akirak-treesit-raise-node)

;;----------------------------------------------------------------------------
;; slurp
;;----------------------------------------------------------------------------
(defun jester/treesit-slurp ()
  "If current expression has brackets as parent, slurp the next expression outside the brackets."
  (interactive)
  (save-excursion
    (-let* (((expression-node _ _) (jester/get-treesit-expression-node-and-bounds))
            (parent (treesit-node-parent expression-node))
            (parent-start (treesit-node-start parent))
            (parent-end (treesit-node-end parent)))
      (goto-char parent-start)
      (if (looking-at (rx (sequence (or "(" "[" "{"))))
          (progn (goto-char parent-end)
                 (while (looking-at "[\s\n]")
                   (forward-char))
                 (-let* (((_ food-begin food-end) (jester/get-treesit-expression-node-and-bounds))
                         (food-content (buffer-substring-no-properties food-begin food-end)))
                   (delete-region food-begin food-end)
                   (goto-char (- parent-end 1))
                   (insert food-content)))
        (message "not slurping: current expression not inside brackets")))))

(general-define-key
 :states '(normal)
 ">" 'jester/treesit-slurp)

;;----------------------------------------------------------------------------
;; barf
;;----------------------------------------------------------------------------
(defun jester/treesit-barf ()
  "If current expression has brackets as parent, barf it out of the brackets."
  (interactive)
  (save-excursion
    (-let* (((expression-node expression-start expression-end) (jester/get-treesit-expression-node-and-bounds))
            (parent (treesit-node-parent expression-node))
            (parent-start (treesit-node-start parent))
            (parent-end (treesit-node-end parent))
            (expression-content (buffer-substring-no-properties expression-start expression-end)))
      (goto-char parent-start)
      (if (looking-at (rx (sequence (or "(" "[" "{"))))
          (progn (goto-char parent-end)
                 (insert expression-content)
                 (delete-region expression-start expression-end))
        (message "not barfing: current expression not inside brackets")))))

(general-define-key
 :states '(normal)
 "<" 'jester/treesit-barf)

;;----------------------------------------------------------------------------
;; paredit-kill
;;----------------------------------------------------------------------------
(evil-define-motion jester/semantic-end (count)
  "Move to end of expression, like paredit-kill."
  :type inclusive
  (interactive "p")
  (goto-char (nth 2 (jester/get-largest-treesit-node-and-bounds-with-same-begin-as-leaf)))
  (backward-char))

(evil-define-motion jester/semantic-begin (count)
  "Move to beginning of expression, like paredit-kill, but backwards."
  :type inclusive
  (interactive "p")
  (goto-char (nth 1 (jester/get-largest-treesit-node-with-same-end-as-leaf))))

(general-define-key
 :states '(normal visual motion)
 "H" 'jester/semantic-begin
 "L" 'jester/semantic-end)

(general-define-key
 :states '(operator)
 "h" 'jester/semantic-begin
 "l" 'jester/semantic-end)


(provide 'init-tree-sitter)
