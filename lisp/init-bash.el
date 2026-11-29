;;; init-bash.el --- Bash configuration -*- lexical-binding: t -*-
;;; Commentary:

;;; Log:
;; 2025-04-03:
;;   * remove `bash-format-on-save-mode' because of apheleia
;;   * use `bash-ts-mode' instead of `sh-mode'

;;; Code:

(require 'init-prog)

;; (setq sh-basic-offset 4) ; set sh basic indent to 4 spaces (default is 4)

;; `bash-ts-mode' is chosen in init-modes.el.

(provide 'init-bash)

;;; init-bash.el ends here
