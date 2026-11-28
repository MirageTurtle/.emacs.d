;;; init-markdown.el --- Markdown configuration -*- lexical-binding: t -*-
;;; Commentary:

;;; Code:

(use-package markdown-ts-mode
  :straight (:type built-in)
  :mode (("\\.md\\'"       . markdown-ts-mode)
         ("\\.markdown\\'" . markdown-ts-mode))
  :config
  (require 'markdown-ts-mode-x))

;; etaf-md for preview markdown files
;; etaf-md and its dependencies are not on MELPA. The dependencies share the
;; emacs-taf/etaf monorepo; link each one's lisp/ files flat into its build
;; directory so they are on `load-path' and byte-compile.
(dolist (pkg '(ecss ebox etaf etaf-ui))
  (straight-register-package
   `(,pkg :type git :host github :repo "emacs-taf/etaf" :local-repo "etaf"
          :files (,(format "packages/%s/*.el" pkg)
                  ,(format "packages/%s/lisp/*.el" pkg)))))

(use-package etaf-md
  :straight (etaf-md :type git :host github :repo "emacs-taf/etaf-md"
                     :files ("*.el" "lisp/*.el"))
  :commands (etaf-md-open etaf-md-preview)
  :init
  ;; Not :bind, which would wait for etaf-md itself to load.
  (with-eval-after-load 'markdown-ts-mode
    (keymap-set markdown-ts-mode-map "C-c m e" #'etaf-md-preview)))

(provide 'init-markdown)

;;; init-markdown.el ends here
