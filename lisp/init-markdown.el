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
    (keymap-set markdown-ts-mode-map "C-c m e" #'etaf-md-preview))
  :config
  ;; The preview's own keys take precedence over Meow's; drop etaf-md's j
  ;; (`etaf-md-goto-heading') so j reaches `meow-next' and scrolls down.
  (setq etaf-md-keys (assoc-delete-all "j" (copy-sequence etaf-md-keys)))
  (add-to-list 'etaf-md-keys '("J" etaf-md-goto-heading "Heading")))

;; etaf-ui copies Emacs face weights such as semi-bold into ebox, which only
;; accepts CSS weights; remove when upstream maps them itself.
(defun mt/etaf-css-font-weight (props)
  "Turn the Emacs face weight in PROPS into a CSS weight ebox accepts."
  (let ((weight (plist-get props :font-weight)))
    (if (memq weight '(nil bold))
        props
      (plist-put (copy-sequence props) :font-weight
                 (pcase weight
                   ((or 'semi-bold 'demibold) 600)
                   ((or 'extra-bold 'ultra-bold) 800)
                   ('light 300))))))
(with-eval-after-load 'etaf-ui-markdown-highlight
  (advice-add 'etaf-ui-markdown-highlight--face-props
              :filter-return #'mt/etaf-css-font-weight))

(provide 'init-markdown)

;;; init-markdown.el ends here
