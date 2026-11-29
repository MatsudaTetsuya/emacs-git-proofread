;;; checkdoc.el --- Run checkdoc and fail on any issue  -*- lexical-binding: t; -*-

;;; Commentary:

;; Usage: emacs -Q --batch -l scripts/checkdoc.el FILE...
;;
;; `checkdoc-file' only prints its findings and exits with status 0, so
;; the findings are counted through `checkdoc-create-error-function'.

;;; Code:

(require 'checkdoc)

(let* ((count 0)
       (create-error checkdoc-create-error-function)
       (checkdoc-create-error-function
        (lambda (&rest args)
          (setq count (1+ count))
          (apply create-error args))))
  (dolist (file command-line-args-left)
    (checkdoc-file file))
  (kill-emacs (if (zerop count) 0 1)))

;;; checkdoc.el ends here
