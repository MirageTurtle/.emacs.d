;;; init-modes.el --- Which major mode each file opens in -*- lexical-binding: t; -*-
;;; Commentary:

;; All major mode selection lives here; language settings (keys, LSP,
;; formatters) stay in each init-<lang>.el.  init.el requires this file after
;; the language files, so it runs after straight has activated their packages,
;; whose autoloads prepend their own `auto-mode-alist' entries.

;;; Code:

(require 'treesit)

;; Prefer these tree-sitter modes.  It must be `setopt': the custom setter
;; copies the matching `treesit-major-mode-remap-alist' entries into
;; `major-mode-remap-alist', and `setq' skips it.  The setter does not check
;; for grammars, so list only modes whose grammar is installed, never t.
(setopt treesit-enabled-modes
        '(python-ts-mode js-ts-mode json-ts-mode bash-ts-mode c++-ts-mode
          dockerfile-ts-mode))

;; Remaps the built-in table lacks.  `shell-script-mode' is an alias of
;; `sh-mode', but remapping does not follow aliases, and Emacs maps crontab
;; files to `shell-script-mode'.
(add-to-list 'major-mode-remap-alist '(shell-script-mode . bash-ts-mode))
(add-to-list 'major-mode-remap-alist '(markdown-mode . markdown-ts-mode))
(add-to-list 'major-mode-remap-alist '(json-mode . json-ts-mode))

;; File patterns that Emacs's defaults or package autoloads don't map as
;; wanted.  Where a mode has a tree-sitter variant, name the base mode so the
;; settings above decide which one runs.
(defvar mt/auto-mode-alist
  '(("\\.js\\'" . javascript-mode) ; the remap key; `js-mode' is not remapped
    ("\\.cjs\\'" . javascript-mode)
    ("\\.mjs\\'" . javascript-mode)
    ("\\.jsx\\'" . js2-mode)
    ("\\.jsonc\\'" . jsonc-mode)
    ("\\.html\\'" . html-mode)
    ("\\.sass\\'" . sass-mode)
    ("\\.md\\'" . markdown-mode)
    ("\\.markdown\\'" . markdown-mode)
    ("\\.yaml\\'" . yaml-mode)
    ("\\.yml\\'" . yaml-mode)
    ("\\.cu\\'" . c++-mode)
    ("\\.hpp\\'" . c++-mode)
    ("\\.cuh\\'" . c-mode)
    ("\\.go\\'" . go-mode)
    ("\\.rs\\'" . rust-mode)
    ("Dockerfile\\'" . dockerfile-mode)
    ("\\.nix\\'" . nix-mode)
    ("\\.typ\\'" . typst-ts-mode)
    ("\\.beancount\\'" . beancount-mode))
  "File name patterns and the major modes to open them in.")

(dolist (entry mt/auto-mode-alist)
  (add-to-list 'auto-mode-alist entry))

(defun mt/set-default-mode-even-if-exist (ext mode)
  "Set the default mode for file with extension EXT to MODE even if it is in auto-mode-alist."
  (let ((mode-function (if (stringp mode)
			   (intern mode)
			 mode)))
    (if (assoc ext auto-mode-alist)
	(setcdr (assoc ext auto-mode-alist) mode-function)
      (add-to-list 'auto-mode-alist (cons ext mode-function)))))

(defun mt/set-default-mode (ext mode)
  "Set the default mode for file with extension EXT to MODE.
This lasts for the session.  `major-mode-remap-alist' still applies, so a
remapped MODE such as `python-mode' opens in its tree-sitter mode."
  (interactive "sExtension: \nSMode: ")
  (setq ext (concat "\\." ext "\\'"))
  (mt/set-default-mode-even-if-exist ext mode))

(provide 'init-modes)

;;; init-modes.el ends here
