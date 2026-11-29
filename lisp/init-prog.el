;;; init-prog.el -*- lexical-binding: t; -*-
;;; Commentary:

;;; Log:

;; 2025-02-16:
;;   * remove ts-fold, cause I try to use hs-minor-mode instead
;; 2025-04-04:
;;   * add `eldoc-box'
;;   * use `eldoc-box-hover-mode' instead of `eldoc-box-hover-at-point-mode'
;;     since I think the right part of the screen is blank at most time,
;;     and showing the doc at the right top could help me to move my neck :)

;; Programming related configurations

;;; Code:

(use-package prog-mode
  :hook
  ((prog-mode . show-paren-mode) ; highlight electric pair in program mode
   ;; (prog-mode . hs-minor-mode) ; fold code block in program mode
   (prog-mode . display-line-numbers-mode) ; show line numbers in program mode
   (prog-mode . which-function-mode) ; show current function in mode line
   ))

(setq-default indent-tabs-mode nil) ; use space instead of tab

(use-package jsonrpc
  :straight (:type built-in))

(use-package reformatter
  :straight t)

;; debug
(use-package dape
  ;; require jsonrpc >= 1.0.24, I use 1.0.25
  :straight t
  :commands (dape)
  :config
  (setq dape-buffer-window-arrangement 'right))


;; formatter package: apheleia
(use-package apheleia
  :straight t
  :config
  (apheleia-global-mode +1)
  (setq apheleia-remote-algorithm "remote")
  (setq apheleia-formatters-respect-indent-level t)
  (setq apheleia-mode-lighter " Aphe")
  (setq yaml-indent-offset 2)
  (setf (alist-get 'shfmt apheleia-formatters)
        '("shfmt"
          "-filename" filepath
          "-ci"
          "-ln" (cl-case (bound-and-true-p sh-shell)
                  (sh "posix")
                  (t "bash"))
          (when apheleia-formatters-respect-indent-level
            (format
             "--indent=%d"
             (cond
              (indent-tabs-mode 0)
              ((boundp 'sh-basic-offset)
               sh-basic-offset)
              (t 4))))
          "-")))

;; [indent-bars] config
(use-package indent-bars
  :straight t
  :defer t)

(provide 'init-prog)

;;; init-prog.el ends here
