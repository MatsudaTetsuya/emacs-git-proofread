;;; git-proofread.el --- Proofread git changes in a side-by-side diff  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Matsuda Tetsuya

;; Author: Matsuda Tetsuya
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: vc, tools

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; git-proofread shows a file and its version at a git revision side by
;; side, so that changes can be reviewed and corrected in place.  The
;; base version is shown read-only on the left and the working file is
;; edited on the right.
;;
;; It depends only on Emacs and the git command.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defgroup git-proofread nil
  "Proofread git changes in a side-by-side diff."
  :group 'vc
  :prefix "git-proofread-")

(defcustom git-proofread-git-executable "git"
  "The git program used by git-proofread."
  :type 'string)

;;;; Running git

(defun git-proofread--call-git (args)
  "Run git with ARGS, inserting its standard output undecoded at point.
Return a cons (STATUS . STDERR) of git's exit status and error output."
  (let ((stderr-file (make-temp-file "git-proofread-stderr"))
        ;; call-process encodes the arguments with this coding system.
        ;; Paths should be encoded like file names; on MS-Windows that is
        ;; the ANSI code page, so characters outside it cannot be passed.
        (coding-system-for-write (or file-name-coding-system
                                     default-file-name-coding-system)))
    (unwind-protect
        (let ((status
               (condition-case nil
                   (let ((coding-system-for-read 'binary))
                     (apply #'call-process git-proofread-git-executable nil
                            (list t stderr-file) nil args))
                 (file-missing
                  (user-error
                   "Cannot run git; check `git-proofread-git-executable'")))))
          (cons status
                (with-temp-buffer
                  (let ((coding-system-for-read 'utf-8))
                    (insert-file-contents stderr-file))
                  (string-trim (buffer-string)))))
      (delete-file stderr-file))))

(defun git-proofread--git (&rest args)
  "Run git with ARGS and return its output without the final newline.
Signal `user-error' with git's error output if git fails."
  (with-temp-buffer
    (pcase-let ((`(,status . ,stderr) (git-proofread--call-git args)))
      (unless (eql status 0)
        (user-error "Git %s failed: %s" (car args) stderr))
      (string-remove-suffix
       "\n" (decode-coding-string (buffer-string) 'utf-8)))))

;;;; Locating the file in the repository

(defun git-proofread--repository-root (directory)
  "Return the root of the git working tree containing DIRECTORY.
DIRECTORY need not exist yet, as for a new file in a new directory."
  (let ((default-directory (locate-dominating-file directory #'file-directory-p)))
    (file-name-as-directory (git-proofread--git "rev-parse" "--show-toplevel"))))

(defun git-proofread--relative-path (file root)
  "Return the path of FILE relative to the repository ROOT.
Symbolic links are resolved: a buffer visiting a link shows the content
of its target, so the target is what has to be compared."
  (let ((path (file-relative-name (file-truename file) (file-truename root))))
    (when (or (string-prefix-p "../" path)
              ;; Returned for a file on another drive on MS-Windows.
              (file-name-absolute-p path))
      (user-error "%s is outside the repository %s" file root))
    path))

;;;; Reading the base version

(defun git-proofread--verify-revision (rev)
  "Signal `user-error' unless REV names a commit."
  (when (or (string-empty-p rev) (string-prefix-p "-" rev))
    (user-error "Invalid revision: %S" rev))
  (unless (eql 0 (car (with-temp-buffer
                        (git-proofread--call-git
                         (list "rev-parse" "--verify" "--quiet"
                               (concat rev "^{commit}"))))))
    (user-error "Unknown revision: %s" rev)))

(defun git-proofread--file-in-revision-p (rev path)
  "Return non-nil if PATH is a regular file in REV.
Signal `user-error' if PATH is something else there, such as a
directory, a symbolic link or a submodule.  Run git in the repository
root."
  (let ((entry (git-proofread--git "ls-tree" "-z" rev "--" path)))
    (cond
     ((string-empty-p entry) nil)
     ((string-match-p "\\`100[0-7]\\{3\\} blob " entry) t)
     (t (user-error "%s is not a regular file in %s" path rev)))))

(defun git-proofread--insert-revision-file (rev path coding)
  "Insert the content of PATH in REV at point, decoded with CODING.
The content goes through the same filters as a checkout, such as
end-of-line conversion.  Run git in the repository root."
  (let ((start (point)))
    (pcase-let ((`(,status . ,stderr)
                 (git-proofread--call-git
                  (list "cat-file" "--filters" (concat rev ":" path)))))
      (unless (eql status 0)
        (user-error "Git cat-file failed: %s" stderr)))
    (decode-coding-region start (point) coding)))

(defun git-proofread--local-file (buffer)
  "Return the local file BUFFER visits, or signal `user-error'."
  (let ((file (buffer-file-name buffer)))
    (cond
     ((null file)
      (user-error "Buffer %s is not visiting a file" (buffer-name buffer)))
     ((file-remote-p file)
      (user-error "Remote files are not supported: %s" file))
     (t file))))

(defun git-proofread--make-base-buffer (work-buffer rev)
  "Return a new read-only buffer holding WORK-BUFFER's file at REV.
If the file does not exist in REV, the buffer is empty."
  (let* ((file (git-proofread--local-file work-buffer))
         (root (git-proofread--repository-root
                (file-name-directory (file-truename file))))
         (path (git-proofread--relative-path file root))
         (default-directory root)
         (exists (progn (git-proofread--verify-revision rev)
                        (git-proofread--file-in-revision-p rev path)))
         (coding (coding-system-base
                  (or (buffer-local-value 'buffer-file-coding-system work-buffer)
                      'undecided)))
         (mode (buffer-local-value 'major-mode work-buffer))
         (buffer (generate-new-buffer (format "*git-proofread %s:%s*" rev path)))
         (done nil))
    (unwind-protect
        (with-current-buffer buffer
          (when exists
            (git-proofread--insert-revision-file rev path coding)
            (setq buffer-file-coding-system last-coding-system-used))
          (goto-char (point-min))
          ;; Mode hooks would start eglot, flymake and the like in a
          ;; buffer that has no file, so only the major mode's own setup
          ;; is run.  The hooks recorded for later are dropped so that
          ;; no later `run-mode-hooks' runs them.
          (delay-mode-hooks (funcall mode))
          (setq delayed-mode-hooks nil)
          (font-lock-mode 1)
          (set-buffer-modified-p nil)
          (setq buffer-read-only t)
          (setq done t))
      (unless done
        (kill-buffer buffer)))
    buffer))

;;;; Computing the differences

(cl-defstruct git-proofread-hunk
  "A region that differs between the base version and the working file.
Lines are numbered from 1.  Each side covers COUNT lines from START.
When COUNT is 0, START is the line before which the other side's lines
would be inserted; it is one past the last line at the end of a file."
  base-start base-count work-start work-count)

(defconst git-proofread--hunk-header-regexp
  "^@@ -\\([0-9]+\\)\\(?:,\\([0-9]+\\)\\)? \\+\\([0-9]+\\)\\(?:,\\([0-9]+\\)\\)? @@"
  "Regexp matching a hunk header of git diff, capturing its four numbers.")

(defun git-proofread--hunk-side (start count)
  "Return (START . COUNT) of one side of a hunk header as numbers.
START and COUNT are the strings in the header; a missing COUNT means 1.
For a COUNT of 0, git gives the line after which lines are inserted,
so the line before which they are inserted is returned instead."
  (let ((start (string-to-number start))
        (count (if count (string-to-number count) 1)))
    (cons (if (zerop count) (1+ start) start) count)))

(defun git-proofread--parse-hunks (diff)
  "Return the list of `git-proofread-hunk' in DIFF, a git diff -U0 output."
  (let ((hunks nil)
        (pos 0))
    (while (string-match git-proofread--hunk-header-regexp diff pos)
      (pcase-let ((`(,base-start . ,base-count)
                   (git-proofread--hunk-side (match-string 1 diff)
                                             (match-string 2 diff)))
                  (`(,work-start . ,work-count)
                   (git-proofread--hunk-side (match-string 3 diff)
                                             (match-string 4 diff))))
        (push (make-git-proofread-hunk
               :base-start base-start :base-count base-count
               :work-start work-start :work-count work-count)
              hunks))
      (setq pos (match-end 0)))
    (nreverse hunks)))

(defun git-proofread--write-buffer (buffer file)
  "Write the whole of BUFFER to FILE as UTF-8 with LF line ends.
Both sides are written alike so that differences in coding systems,
such as CRLF line ends, do not show up as changes."
  (with-current-buffer buffer
    (save-restriction
      (widen)
      (let ((coding-system-for-write 'utf-8-unix))
        (write-region nil nil file nil 'silent)))))

(defun git-proofread--diff-buffers (base-buffer work-buffer)
  "Return the list of `git-proofread-hunk' from BASE-BUFFER to WORK-BUFFER."
  (let ((base-file (make-temp-file "git-proofread-base"))
        (work-file (make-temp-file "git-proofread-work")))
    (unwind-protect
        (progn
          (git-proofread--write-buffer base-buffer base-file)
          (git-proofread--write-buffer work-buffer work-file)
          (with-temp-buffer
            (pcase-let ((`(,status . ,stderr)
                         ;; The work buffer's directory may not exist yet.
                         (let ((default-directory temporary-file-directory))
                           (git-proofread--call-git
                            (list "diff" "--no-index" "--no-color" "--no-ext-diff"
                                  "--no-textconv" "-U0" "--inter-hunk-context=0"
                                  "--histogram" "--" base-file work-file)))))
              ;; git exits with 1 both for differences and for errors
              ;; such as an unreadable file; only the former has output.
              (unless (or (eql status 0)
                          (and (eql status 1) (> (buffer-size) 0)))
                (user-error "Git diff failed: %s" stderr)))
            (goto-char (point-min))
            (when (re-search-forward "^Binary files " nil t)
              (user-error "Binary content cannot be compared"))
            (git-proofread--parse-hunks (buffer-string))))
      (delete-file base-file)
      (delete-file work-file))))

(defun git-proofread--show-base ()
  "Show the HEAD version of the current file in another window."
  (interactive)
  (pop-to-buffer (git-proofread--make-base-buffer (current-buffer) "HEAD")))

(provide 'git-proofread)
;;; git-proofread.el ends here
