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
(require 'diff-mode)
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

;;;; Highlighting the hunks

(defface git-proofread-removed '((t :inherit diff-removed))
  "Face for the lines of a hunk in the base version.")

(defface git-proofread-added '((t :inherit diff-added))
  "Face for the lines of a hunk in the working file.")

(defface git-proofread-filler
  '((((class color) (background light)) :background "grey90" :extend t)
    (((class color) (background dark)) :background "grey20" :extend t)
    (t :inverse-video t :extend t))
  "Face for the empty lines that keep the two sides aligned.")

(defconst git-proofread--hunk-priority -60
  "Overlay priority of hunks.
It is below `hl-line-overlay-priority' so that the current line stays
visible inside a hunk.")

(defun git-proofread--hunk-start (hunk side)
  "Return the start line of HUNK on SIDE, which is `base' or `work'."
  (if (eq side 'base)
      (git-proofread-hunk-base-start hunk)
    (git-proofread-hunk-work-start hunk)))

(defun git-proofread--hunk-count (hunk side)
  "Return the number of lines of HUNK on SIDE, which is `base' or `work'."
  (if (eq side 'base)
      (git-proofread-hunk-base-count hunk)
    (git-proofread-hunk-work-count hunk)))

(defun git-proofread--line-position (line)
  "Return the position of the start of LINE in the current buffer.
LINE counts from 1 in the whole buffer, ignoring narrowing."
  (save-restriction
    (widen)
    (save-excursion
      (goto-char (point-min))
      (forward-line (1- line))
      (point))))

(defun git-proofread--delete-overlays ()
  "Delete the overlays of git-proofread in the current buffer."
  (save-restriction
    (widen)
    (remove-overlays nil nil 'git-proofread t)))

(defun git-proofread--add-filler (line rows)
  "Show ROWS empty lines before LINE in the current buffer.
LINE may be one past the last line."
  (let* ((position (git-proofread--line-position line))
         (filler (propertize (make-string rows ?\n)
                             'face 'git-proofread-filler))
         (overlay nil))
    (if (save-restriction
          (widen)
          (save-excursion (goto-char position) (bolp)))
        (setq overlay (make-overlay position position))
      ;; Past the last line of a file without a final newline, POSITION
      ;; is still on that line.  The overlay follows text added there so
      ;; that it does not split the line, and the cursor is shown on the
      ;; space, as it is not shown on a newline in the string.
      (setq overlay (make-overlay position position nil t t))
      (setq filler (concat (propertize " " 'cursor t) "\n" filler)))
    (overlay-put overlay 'git-proofread t)
    (overlay-put overlay 'before-string filler)))

(defun git-proofread--highlight-side (hunks side face)
  "Highlight the lines of HUNKS on SIDE in the current buffer with FACE.
Where SIDE has fewer lines than the other side, add empty lines after
them."
  (git-proofread--delete-overlays)
  (dolist (hunk hunks)
    (let* ((start (git-proofread--hunk-start hunk side))
           (count (git-proofread--hunk-count hunk side))
           (missing (- (git-proofread--hunk-count
                        hunk (if (eq side 'base) 'work 'base))
                       count)))
      (unless (zerop count)
        (let ((overlay (make-overlay
                        (git-proofread--line-position start)
                        (git-proofread--line-position (+ start count)))))
          (overlay-put overlay 'git-proofread t)
          (overlay-put overlay 'face face)
          (overlay-put overlay 'priority git-proofread--hunk-priority)))
      (when (> missing 0)
        (git-proofread--add-filler (+ start count) missing)))))

;;;; Sessions

(cl-defstruct git-proofread-session
  "The state shared by the two buffers of a comparison.
WINDOW-CONFIG is the window configuration to restore when it ends.
BASE-WINDOW and WORK-WINDOW are the windows it was shown in.
TRUNCATE-LINES is (LOCAL . VALUE) of the working buffer's
`truncate-lines' before it, LOCAL meaning it had a local value."
  base-buffer work-buffer hunks window-config base-window work-window
  truncate-lines)

(defvar-local git-proofread--session nil
  "The `git-proofread-session' the current buffer belongs to.")

(defvar-keymap git-proofread-base-map
  :doc "Keymap added to the read-only base buffer of a session."
  "n" #'git-proofread-next-hunk
  "p" #'git-proofread-previous-hunk
  "g" #'git-proofread-refresh
  "q" #'git-proofread-quit)

(define-minor-mode git-proofread-mode
  "Minor mode of the two buffers compared by `git-proofread'.
Turning it off in either buffer ends the comparison."
  :lighter " Proofread"
  (cond
   ((and git-proofread-mode (not git-proofread--session))
    (setq git-proofread-mode nil)
    (user-error "Start a comparison with `git-proofread'"))
   ((and (not git-proofread-mode) git-proofread--session)
    (git-proofread--teardown git-proofread--session))))

(defun git-proofread--current-session ()
  "Return the session of the current buffer, or signal `user-error'."
  (or git-proofread--session
      (user-error "No git-proofread comparison in this buffer")))

(defun git-proofread--side (session)
  "Return the side of SESSION shown in the current buffer: `base' or `work'."
  (if (eq (current-buffer) (git-proofread-session-base-buffer session))
      'base
    'work))

(defun git-proofread--compute (session)
  "Compute the hunks of SESSION from the current buffer contents."
  (setf (git-proofread-session-hunks session)
        (git-proofread--diff-buffers
         (git-proofread-session-base-buffer session)
         (git-proofread-session-work-buffer session))))

(defun git-proofread--highlight (session)
  "Highlight the hunks of SESSION in both of its buffers."
  (let ((hunks (git-proofread-session-hunks session)))
    (with-current-buffer (git-proofread-session-base-buffer session)
      (git-proofread--highlight-side hunks 'base 'git-proofread-removed))
    (with-current-buffer (git-proofread-session-work-buffer session)
      (git-proofread--highlight-side hunks 'work 'git-proofread-added))))

(defun git-proofread--show (session)
  "Show the buffers of SESSION side by side in the selected frame."
  (delete-other-windows)
  (let* ((work-window (selected-window))
         (base-window (split-window work-window nil 'left)))
    (set-window-buffer work-window (git-proofread-session-work-buffer session))
    (set-window-buffer base-window (git-proofread-session-base-buffer session))
    (setf (git-proofread-session-base-window session) base-window
          (git-proofread-session-work-window session) work-window)))

(defun git-proofread--abandon ()
  "End the session of the current buffer, which is being killed or reset."
  (when git-proofread--session
    (git-proofread--teardown git-proofread--session (current-buffer))))

(defun git-proofread--start (work-buffer rev)
  "Compare WORK-BUFFER with its file at REV side by side."
  (let ((base-buffer (git-proofread--make-base-buffer work-buffer rev))
        (window-config (current-window-configuration))
        (done nil))
    (unwind-protect
        (let ((session (make-git-proofread-session
                        :base-buffer base-buffer :work-buffer work-buffer
                        :window-config window-config
                        :truncate-lines
                        (with-current-buffer work-buffer
                          (cons (local-variable-p 'truncate-lines)
                                truncate-lines)))))
          (git-proofread--compute session)
          (git-proofread--show session)
          (dolist (buffer (list base-buffer work-buffer))
            (with-current-buffer buffer
              (setq git-proofread--session session)
              (add-hook 'kill-buffer-hook #'git-proofread--abandon nil t)
              (add-hook 'change-major-mode-hook #'git-proofread--abandon nil t)
              ;; A wrapped line takes more rows on one side only.
              (setq truncate-lines t)
              (git-proofread-mode 1)))
          (with-current-buffer base-buffer
            (use-local-map (make-composed-keymap git-proofread-base-map
                                                 (current-local-map))))
          (git-proofread--highlight session)
          (setq done t))
      (unless done
        (set-window-configuration window-config)
        (kill-buffer base-buffer)))))

(defun git-proofread--teardown (session &optional busy)
  "End SESSION, removing its overlays and killing its base buffer.
BUSY is a buffer of SESSION that is being killed or is changing its
major mode."
  (let ((base-buffer (git-proofread-session-base-buffer session)))
    (dolist (buffer (list base-buffer (git-proofread-session-work-buffer session)))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (when (eq git-proofread--session session)
            ;; Cleared first so that turning off the mode does not come
            ;; back here.
            (setq git-proofread--session nil)
            (remove-hook 'kill-buffer-hook #'git-proofread--abandon t)
            (remove-hook 'change-major-mode-hook #'git-proofread--abandon t)
            (git-proofread--delete-overlays)
            (when (eq buffer (git-proofread-session-work-buffer session))
              (pcase-let ((`(,local . ,value)
                           (git-proofread-session-truncate-lines session)))
                (if local
                    (setq truncate-lines value)
                  (kill-local-variable 'truncate-lines))))
            (git-proofread-mode -1)))))
    (when (buffer-live-p base-buffer)
      (if (eq base-buffer busy)
          ;; Killing it from `change-major-mode-hook' would make the
          ;; new major mode run in whatever buffer becomes current.
          (run-at-time 0 nil #'kill-buffer base-buffer)
        (kill-buffer base-buffer)))))

(defun git-proofread--windows-unchanged-p (session)
  "Return non-nil if SESSION's frame still has only the windows it made."
  (let ((base-window (git-proofread-session-base-window session))
        (work-window (git-proofread-session-work-window session)))
    (and (window-live-p base-window)
         (window-live-p work-window)
         (eq (window-buffer base-window) (git-proofread-session-base-buffer session))
         (eq (window-buffer work-window) (git-proofread-session-work-buffer session))
         (eq (window-frame work-window)
             (window-configuration-frame
              (git-proofread-session-window-config session)))
         (= (length (window-list (window-frame work-window) 'nomini)) 2))))

;;;; Commands

(defun git-proofread ()
  "Compare the current file with its HEAD version side by side.
The HEAD version is shown read-only on the left and the file on the
right.  In a buffer already being compared, start the comparison over."
  (interactive)
  (let ((work-buffer (if git-proofread--session
                         (git-proofread-session-work-buffer git-proofread--session)
                       (current-buffer))))
    (when git-proofread--session
      (git-proofread-quit))
    (git-proofread--start work-buffer "HEAD")))

(defun git-proofread-quit ()
  "End the comparison of the current buffer.
The windows are restored as they were before it, unless they have been
changed since."
  (interactive)
  (let* ((session (git-proofread--current-session))
         (restore (git-proofread--windows-unchanged-p session)))
    (git-proofread--teardown session)
    (when restore
      (set-window-configuration
       (git-proofread-session-window-config session)))))

(defun git-proofread-refresh ()
  "Compute the hunks again from the current buffer contents."
  (interactive)
  (let ((session (git-proofread--current-session)))
    (git-proofread--compute session)
    (git-proofread--highlight session)))

(defun git-proofread--goto-hunk (session hunk)
  "Move point to the start of HUNK in both buffers of SESSION.
A buffer narrowed to exclude the hunk is widened."
  (dolist (side '(base work))
    (let ((buffer (if (eq side 'base)
                      (git-proofread-session-base-buffer session)
                    (git-proofread-session-work-buffer session))))
      (with-current-buffer buffer
        (let ((position (git-proofread--line-position
                         (git-proofread--hunk-start hunk side))))
          (unless (<= (point-min) position (point-max))
            (widen))
          (goto-char position))
        (dolist (window (get-buffer-window-list buffer nil t))
          (set-window-point window (point)))))))

(defun git-proofread-next-hunk ()
  "Move to the next hunk in both buffers."
  (interactive)
  (let* ((session (git-proofread--current-session))
         (side (git-proofread--side session))
         (line (line-number-at-pos nil t))
         (hunk (cl-find-if (lambda (hunk)
                             (> (git-proofread--hunk-start hunk side) line))
                           (git-proofread-session-hunks session))))
    (unless hunk
      (user-error "No next hunk"))
    (git-proofread--goto-hunk session hunk)))

(defun git-proofread-previous-hunk ()
  "Move to the start of the current or previous hunk in both buffers."
  (interactive)
  (let* ((session (git-proofread--current-session))
         (side (git-proofread--side session))
         (line (line-number-at-pos nil t))
         (hunk (cl-find-if (lambda (hunk)
                             (< (git-proofread--hunk-start hunk side) line))
                           (git-proofread-session-hunks session)
                           :from-end t)))
    (unless hunk
      (user-error "No previous hunk"))
    (git-proofread--goto-hunk session hunk)))

(provide 'git-proofread)
;;; git-proofread.el ends here
