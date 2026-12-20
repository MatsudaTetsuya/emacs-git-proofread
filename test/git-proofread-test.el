;;; git-proofread-test.el --- Tests for git-proofread  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Matsuda Tetsuya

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

;; Run with "make test".
;;
;; The tests run the commands on files in a real repository and check
;; what a user would see, so that they show whether git-proofread works
;; with the Emacs and the git they run on.  The functions behind the
;; commands are left untested on purpose.

;;; Code:

(require 'ert)
(require 'git-proofread)

;;;; Fixtures

(defun git-proofread-test--git (&rest args)
  "Run git with ARGS in `default-directory', failing the test on error."
  (with-temp-buffer
    (unless (eql 0 (apply #'call-process "git" nil t nil args))
      (error "git %S failed: %s" args (buffer-string)))))

(defmacro git-proofread-test--with-repo (&rest body)
  "Run BODY in a fresh git repository isolated from the user's config.
`default-directory' is the repository root while BODY runs."
  (declare (indent 0) (debug t))
  (let ((dir (make-symbol "dir"))
        (config (make-symbol "config")))
    `(let* ((,dir (file-name-as-directory
                   (file-truename (make-temp-file "git-proofread-test" t))))
            (,config (make-temp-file "git-proofread-test-config"))
            (process-environment
             (append (list "GIT_CONFIG_NOSYSTEM=1"
                           (concat "GIT_CONFIG_GLOBAL=" ,config)
                           (concat "GIT_CEILING_DIRECTORIES="
                                   (directory-file-name
                                    (file-name-directory
                                     (directory-file-name ,dir))))
                           "GIT_AUTHOR_NAME=test"
                           "GIT_AUTHOR_EMAIL=test@example.com"
                           "GIT_COMMITTER_NAME=test"
                           "GIT_COMMITTER_EMAIL=test@example.com")
                     process-environment))
            (default-directory ,dir))
       (unwind-protect
           (progn
             (git-proofread-test--git "init" "--quiet")
             ,@body)
         (delete-directory ,dir t)
         (delete-file ,config)))))

(defun git-proofread-test--write (path content &optional coding)
  "Write CONTENT to PATH, encoded with CODING (default `utf-8-unix')."
  (make-directory (or (file-name-directory (expand-file-name path)) ".") t)
  (let ((coding-system-for-write (or coding 'utf-8-unix)))
    (write-region content nil path nil 'silent)))

(defun git-proofread-test--commit (&rest paths)
  "Commit PATHS."
  (apply #'git-proofread-test--git "add" "--" paths)
  (git-proofread-test--git "commit" "--quiet" "-m" "commit"))

(defun git-proofread-test--base ()
  "Return the base buffer of the comparison, or nil if there is none."
  (cl-find-if (lambda (buffer)
                (string-prefix-p "*git-proofread " (buffer-name buffer)))
              (buffer-list)))

(defmacro git-proofread-test--visiting (path &rest body)
  "Run BODY in the buffer visiting PATH, alone in the selected frame.
The buffer and the base buffer of its comparison are killed afterwards."
  (declare (indent 1) (debug t))
  (let ((buffer (make-symbol "buffer")))
    `(let ((,buffer (find-file-noselect ,path)))
       (save-window-excursion
         (delete-other-windows)
         (switch-to-buffer ,buffer)
         (unwind-protect
             (progn ,@body)
           (while (git-proofread-test--base)
             (kill-buffer (git-proofread-test--base)))
           (when (buffer-live-p ,buffer)
             (with-current-buffer ,buffer
               (set-buffer-modified-p nil))
             (kill-buffer ,buffer)))))))

(defmacro git-proofread-test--with-session (base work &rest body)
  "Commit BASE as a.el, change it to WORK and compare them in BODY.
BODY runs in the working buffer."
  (declare (indent 2) (debug t))
  `(git-proofread-test--with-repo
     (git-proofread-test--write "a.el" ,base)
     (git-proofread-test--commit "a.el")
     (git-proofread-test--write "a.el" ,work)
     (git-proofread-test--visiting "a.el"
       (git-proofread)
       ,@body)))

(defun git-proofread-test--view (&optional buffer)
  "Return the text of BUFFER as its comparison shows it.
BUFFER defaults to the current buffer.  Each line follows \"-\" or
\"+\" if it is highlighted as removed or added, and a space if not.
Changed tokens are in brackets, and \"~\" is a row of filler."
  (with-current-buffer (or buffer (current-buffer))
    (save-excursion
      (save-restriction
        (widen)
        (let ((marks nil)
              (position (point-min))
              (view nil))
          (dolist (overlay (overlays-in (point-min) (point-max)))
            (when (overlay-get overlay 'git-proofread)
              (let ((filler (overlay-get overlay 'before-string)))
                (cond
                 (filler
                  (push (list (overlay-start overlay) 1
                              (mapconcat
                               (lambda (index)
                                 (if (eq (get-text-property index 'face filler)
                                         'git-proofread-filler)
                                     "~\n"
                                   (substring-no-properties
                                    filler index (1+ index))))
                               (number-sequence 0 (1- (length filler)))
                               ""))
                        marks))
                 ((memq (overlay-get overlay 'face)
                        '(git-proofread-refine-removed git-proofread-refine-added))
                  (push (list (overlay-start overlay) 3 "[") marks)
                  (push (list (overlay-end overlay) 0 "]") marks))))))
          (goto-char (point-min))
          (while (not (eobp))
            (let ((faces (mapcar (lambda (overlay) (overlay-get overlay 'face))
                                 (overlays-at (point)))))
              (push (list (point) 2
                          (cond ((memq 'git-proofread-removed faces) "-")
                                ((memq 'git-proofread-added faces) "+")
                                (t " ")))
                    marks))
            (forward-line 1))
          (pcase-dolist (`(,at ,_ ,mark)
                         (sort marks (lambda (a b)
                                       (or (< (car a) (car b))
                                           (and (= (car a) (car b))
                                                (< (cadr a) (cadr b)))))))
            (push (buffer-substring-no-properties position at) view)
            (push mark view)
            (setq position at))
          (push (buffer-substring-no-properties position (point-max)) view)
          (apply #'concat (nreverse view)))))))

(defun git-proofread-test--windows ()
  "Return the windows of the selected frame, from left to right."
  (window-list nil 'nomini (frame-first-window)))

(defun git-proofread-test--lines (position)
  "Return the line of POSITION in each window, from left to right.
POSITION is `window-start' or `window-point'."
  (mapcar (lambda (window)
            (with-current-buffer (window-buffer window)
              (line-number-at-pos (funcall position window) t)))
          (git-proofread-test--windows)))

(defun git-proofread-test--line-position (line)
  "Return the position of the start of LINE in the current buffer."
  (save-excursion
    (goto-char (point-min))
    (forward-line (1- line))
    (point)))

(defun git-proofread-test--run (command)
  "Call COMMAND as the command loop does."
  (call-interactively command)
  (run-hooks 'post-command-hook))

;;;; Reading the base version

(ert-deftest git-proofread-test-start ()
  (git-proofread-test--with-session ";; 最初\n" ";; 作業中\n"
    (let ((work (current-buffer))
          (base (git-proofread-test--base)))
      (should (equal (mapcar #'window-buffer (git-proofread-test--windows))
                     (list base work)))
      (should (eq (window-buffer) work))
      (should git-proofread-mode)
      (with-current-buffer base
        (should (equal (buffer-string) ";; 最初\n"))
        (should buffer-read-only)
        (should-not (buffer-modified-p))
        (should git-proofread-mode)))))

(defun git-proofread-test--base-of-path (path)
  "Return the text of the base version of PATH, committed as \"old\"."
  (git-proofread-test--with-repo
    (git-proofread-test--write path "old\n")
    (git-proofread-test--commit path)
    (git-proofread-test--write path "new\n")
    (git-proofread-test--visiting path
      (git-proofread)
      (with-current-buffer (git-proofread-test--base)
        (buffer-string)))))

(ert-deftest git-proofread-test-path-with-space ()
  (should (equal (git-proofread-test--base-of-path "sub dir/a b.el") "old\n")))

(ert-deftest git-proofread-test-non-ascii-path ()
  (skip-unless (not (unencodable-char-position
                     0 3 (or file-name-coding-system
                             default-file-name-coding-system)
                     nil "日本語")))
  (should (equal (git-proofread-test--base-of-path "日本語/ファイル.el") "old\n")))

(ert-deftest git-proofread-test-symbolic-links ()
  (skip-unless (not (memq system-type '(windows-nt ms-dos))))
  (git-proofread-test--with-repo
    (git-proofread-test--write "real.el" "old\n")
    (make-symbolic-link "real.el" "link.el")
    (git-proofread-test--commit "real.el" "link.el")
    (git-proofread-test--write "real.el" "new\n")
    (let ((directory (make-temp-name
                      (expand-file-name "git-proofread-link"
                                        temporary-file-directory)))
          (vc-follow-symlinks nil))
      (make-symbolic-link (directory-file-name default-directory) directory)
      (unwind-protect
          (git-proofread-test--visiting (expand-file-name "link.el" directory)
            (git-proofread)
            (should (equal (git-proofread-test--view (git-proofread-test--base))
                           "-[old]\n"))
            (should (equal (git-proofread-test--view) "+[new]\n")))
        (delete-file directory)))
    ;; What the revision has for a link is its target, not text.
    (delete-file "link.el")
    (git-proofread-test--write "link.el" "new\n")
    (git-proofread-test--should-not-start "link.el")))

(ert-deftest git-proofread-test-new-file ()
  (git-proofread-test--with-repo
    (git-proofread-test--write "a.el" "old\n")
    (git-proofread-test--commit "a.el")
    (git-proofread-test--write "new.el" "1\n2\n")
    (git-proofread-test--visiting "new.el"
      (git-proofread)
      (should (equal (git-proofread-test--view (git-proofread-test--base))
                     "~\n~\n"))
      (should (equal (git-proofread-test--view) "+1\n+2\n")))
    (git-proofread-test--visiting "new-directory/new.el"
      (git-proofread)
      (should (equal (git-proofread-test--view (git-proofread-test--base)) "")))))

(ert-deftest git-proofread-test-coding-systems ()
  (git-proofread-test--with-repo
    (git-proofread-test--git "config" "core.autocrlf" "true")
    (git-proofread-test--write "a.el" ";; 値を返す\r\n" 'japanese-shift-jis-unix)
    (git-proofread-test--commit "a.el")
    (let ((coding-system-for-read 'japanese-shift-jis-dos))
      (find-file-noselect "a.el"))
    (git-proofread-test--visiting "a.el"
      (git-proofread)
      (with-current-buffer (git-proofread-test--base)
        (should (equal (buffer-string) ";; 値を返す\n"))
        (should (eq buffer-file-coding-system 'japanese-shift-jis-dos)))))
  (git-proofread-test--with-session "1\n2\n" "1\r\n2\r\n"
    (should (eq (coding-system-eol-type buffer-file-coding-system) 1))
    (should (equal (git-proofread-test--view) " 1\n 2\n"))))

(ert-deftest git-proofread-test-base-major-mode ()
  (git-proofread-test--with-repo
    (git-proofread-test--write "a.el" "(defun foo () nil)\n")
    (git-proofread-test--commit "a.el")
    (find-file-noselect "a.el")
    (let* ((hook-ran nil)
           (hook (lambda () (setq hook-ran t))))
      (add-hook 'emacs-lisp-mode-hook hook)
      (unwind-protect
          (git-proofread-test--visiting "a.el"
            (git-proofread)
            (with-current-buffer (git-proofread-test--base)
              (should (eq major-mode 'emacs-lisp-mode))
              (should-not hook-ran)
              (should-not delayed-mode-hooks)
              (font-lock-ensure)
              (should (eq (get-text-property 2 'face) 'font-lock-keyword-face))))
        (remove-hook 'emacs-lisp-mode-hook hook)))))

(defun git-proofread-test--should-not-start (path)
  "Check that comparing PATH fails and leaves nothing behind."
  (git-proofread-test--visiting path
    (let* ((turned-on nil)
           (git-proofread-mode-hook (list (lambda () (setq turned-on t)))))
      (should-error (git-proofread) :type 'user-error)
      (should-not turned-on))
    (should-not (git-proofread-test--base))
    (should-not git-proofread-mode)
    (should (equal (git-proofread-test--windows) (list (selected-window))))))

(ert-deftest git-proofread-test-failures ()
  (with-temp-buffer
    (should-error (git-proofread) :type 'user-error)
    (setq buffer-file-name "/ssh:example.com:/tmp/a.el")
    (should (string-prefix-p
             "Remote files"
             (cadr (should-error (git-proofread) :type 'user-error)))))
  (git-proofread-test--with-repo
    (git-proofread-test--write "a.el" "a\n")
    (git-proofread-test--write "a.bin" "a\0b\n")
    ;; Nothing is committed yet.
    (git-proofread-test--should-not-start "a.el")
    (git-proofread-test--commit "a.el" "a.bin")
    (git-proofread-test--write "a.bin" "a\0c\n")
    (git-proofread-test--should-not-start "a.bin")
    (let ((git-proofread-git-executable "git-proofread-no-such-git"))
      (git-proofread-test--should-not-start "a.el"))
    (git-proofread-test--visiting "a.el"
      (split-window)
      (let ((window-min-width 1000))
        (should-error (git-proofread)))
      (should-not (git-proofread-test--base))
      (should (= (length (git-proofread-test--windows)) 2)))
    (delete-directory ".git" t)
    (git-proofread-test--should-not-start "a.el")))

;;;; Showing the hunks

(ert-deftest git-proofread-test-hunks ()
  (git-proofread-test--with-session "1\n2\n3\n4\n5\n6\n" "1\nX\n3\n4\nY\n5\n"
    (should (equal (git-proofread-test--view (git-proofread-test--base)) "\
 1
-[2]
 3
 4
~
 5
-6
"))
    (should (equal (git-proofread-test--view) "\
 1
+[X]
 3
 4
+Y
 5
~
"))))

(ert-deftest git-proofread-test-hunk-at-end-without-newline ()
  (git-proofread-test--with-session "a\nb\nc\n" "a\nb"
    (should (equal (git-proofread-test--view (git-proofread-test--base))
                   " a\n-b[\n-c\n]"))
    (should (equal (git-proofread-test--view) " a\n+b \n~\n"))
    (goto-char (point-max))
    (insert "!")
    (should (equal (git-proofread-test--view) " a\n+b! \n~\n"))))

(ert-deftest git-proofread-test-refine ()
  (git-proofread-test--with-session
      "(setq a 1)\n;; 値を返す\nkeep\nold\nkeep\n"
      "(setq b 1)\n;; 値を返却する\nkeep\nkeep\nnew\n"
    (should (equal (git-proofread-test--view (git-proofread-test--base)) "\
-(setq [a] 1)
-;; 値を返す
 keep
-old
 keep
~
"))
    (should (equal (git-proofread-test--view) "\
+(setq [b] 1)
+;; 値を返[却]す[る]
 keep
~
 keep
+new
")))
  ;; It is the added line that is shown as changed, not the end of the
  ;; line before it.
  (git-proofread-test--with-session "(setq a 1)\nb\n" "(setq x 1)\nc\nb\n"
    (should (equal (git-proofread-test--view) "+(setq [x] 1)\n+[c\n] b\n")))
  (let ((git-proofread-refine-max-tokens 0))
    (git-proofread-test--with-session "(setq a 1)\n" "(setq b 1)\n"
      (should (equal (git-proofread-test--view) "+(setq b 1)\n")))))

(ert-deftest git-proofread-test-user-git-config ()
  (git-proofread-test--with-session "a\nb\nc\nd\n" "A\nb\nc\nD\n"
    (pcase-dolist (`(,name ,value) '(("diff.context" "5")
                                     ("diff.interHunkContext" "5")
                                     ("diff.algorithm" "minimal")
                                     ("diff.external" "false")
                                     ("diff.noprefix" "true")
                                     ("color.diff" "always")
                                     ("color.ui" "always")))
      (git-proofread-test--git "config" "--global" name value))
    (git-proofread-refresh)
    (should (equal (git-proofread-test--view) "+[A]\n b\n c\n+[D]\n"))))

(ert-deftest git-proofread-test-narrowing ()
  (git-proofread-test--with-session "1\n2\n3\n" "1\n2\nX\n"
    (goto-char (point-min))
    (insert "0\n")
    (narrow-to-region (point-min) (point))
    (git-proofread-refresh)
    (should (buffer-narrowed-p))
    (should (equal (git-proofread-test--view) "+0\n 1\n 2\n+[X]\n"))
    (git-proofread-test--run #'git-proofread-next-hunk)
    (should-not (buffer-narrowed-p))
    (should (= (line-number-at-pos) 4))
    (narrow-to-region (point-min) (git-proofread-test--line-position 2))
    (with-selected-window (car (git-proofread-test--windows))
      (git-proofread-revert-hunk))
    (should (buffer-narrowed-p))
    (should (equal (git-proofread-test--view) "+0\n 1\n 2\n 3\n"))))

(ert-deftest git-proofread-test-settings ()
  (git-proofread-test--with-session "1\n" "2\n"
    (setq-default scroll-margin 3)
    (unwind-protect
        (progn
          (git-proofread)
          (should truncate-lines)
          (should (= scroll-margin 0))
          (with-current-buffer (git-proofread-test--base)
            (should truncate-lines)
            (should (= scroll-margin 0)))
          (git-proofread-quit)
          (should-not truncate-lines)
          (should-not (local-variable-p 'truncate-lines))
          (should (= scroll-margin 3))
          (should-not (local-variable-p 'scroll-margin))
          (setq truncate-lines 'keep)
          (setq-local scroll-margin 2)
          (git-proofread)
          (should (eq truncate-lines t))
          (git-proofread-quit)
          (should (eq truncate-lines 'keep))
          (should (= scroll-margin 2)))
      (setq-default scroll-margin 0))))

;;;; Keeping the windows in step

(ert-deftest git-proofread-test-sync ()
  (let ((lines (mapcar #'number-to-string (number-sequence 1 40))))
    (git-proofread-test--with-session
        (concat (string-join lines "\n") "\n")
        (concat (string-join (append (take 2 lines) '("a" "b" "c") (nthcdr 2 lines))
                             "\n")
                "\n")
      (pcase-let ((`(,base-window ,work-window) (git-proofread-test--windows)))
        (set-window-start work-window (git-proofread-test--line-position 10))
        (run-hooks 'post-command-hook)
        (should (equal (git-proofread-test--lines #'window-start) '(7 10)))
        (goto-char (1+ (git-proofread-test--line-position 12)))
        (run-hooks 'post-command-hook)
        (should (equal (git-proofread-test--lines #'window-point) '(9 12)))
        (should (= (with-selected-window base-window (current-column)) 1))
        (with-current-buffer (window-buffer base-window)
          (set-window-start base-window (git-proofread-test--line-position 20)))
        (run-hooks 'post-command-hook)
        (should (equal (git-proofread-test--lines #'window-start) '(20 23)))
        ;; The filler above line 3 of the base version is at the top.
        (with-current-buffer (window-buffer base-window)
          (set-window-start base-window (git-proofread-test--line-position 3)))
        (run-hooks 'post-command-hook)
        (should (equal (git-proofread-test--lines #'window-start) '(3 3)))))))

(ert-deftest git-proofread-test-sync-end-without-newline ()
  (git-proofread-test--with-session "1\n2\n3\n4\n5" "1\n2\n3\n4\n5\n6\n7\n8\n"
    (pcase-let ((`(,base-window ,work-window) (git-proofread-test--windows)))
      (set-window-start work-window (git-proofread-test--line-position 6))
      (run-hooks 'post-command-hook)
      (with-current-buffer (window-buffer base-window)
        (should (= (window-start base-window)
                   (git-proofread-test--line-position 5)))))))

(ert-deftest git-proofread-test-sync-tall-filler ()
  (git-proofread-test--with-session "1\n2\n" (concat "1\n" (make-string 100 ?\n) "2\n")
    (set-window-start (selected-window) (git-proofread-test--line-position 10))
    (run-hooks 'post-command-hook)
    ;; A terminal cannot scroll part of the filler above line 2 off, and
    ;; a window showing nothing else would be scrolled by redisplay.
    (should (equal (git-proofread-test--lines #'window-start) '(1 10)))))

;;;; Commands

(ert-deftest git-proofread-test-keys ()
  (git-proofread-test--with-session "a\n" "b\n"
    (with-current-buffer (git-proofread-test--base)
      (should (eq (key-binding "n") #'git-proofread-next-hunk)))
    (should (eq (key-binding "n") #'self-insert-command))
    (unwind-protect
        (progn
          (keymap-set git-proofread-mode-map "C-c p" git-proofread-command-map)
          (should (eq (key-binding (kbd "C-c p r")) #'git-proofread-revert-hunk)))
      (keymap-unset git-proofread-mode-map "C-c p" t))
    (should (eq (get 'git-proofread-next-hunk 'repeat-map)
                'git-proofread-command-map))
    (should-not (get 'git-proofread-quit 'repeat-map))))

(ert-deftest git-proofread-test-navigation ()
  (git-proofread-test--with-session "1\n2\n3\n4\n5\n6\n" "1\nX\n3\n4\nY\n5\n"
    (goto-char (point-min))
    (git-proofread-test--run #'git-proofread-next-hunk)
    (should (equal (git-proofread-test--lines #'window-point) '(2 2)))
    (git-proofread-test--run #'git-proofread-next-hunk)
    (should (equal (git-proofread-test--lines #'window-point) '(5 5)))
    (git-proofread-test--run #'git-proofread-next-hunk)
    (should (equal (git-proofread-test--lines #'window-point) '(6 7)))
    (should-error (git-proofread-next-hunk) :type 'user-error)
    (with-selected-window (car (git-proofread-test--windows))
      (git-proofread-test--run #'git-proofread-previous-hunk)
      (should (equal (git-proofread-test--lines #'window-point) '(5 5)))
      (git-proofread-test--run #'git-proofread-previous-hunk)
      (should (equal (git-proofread-test--lines #'window-point) '(2 2)))
      (should-error (git-proofread-previous-hunk) :type 'user-error))))

(ert-deftest git-proofread-test-revert-hunk ()
  (git-proofread-test--with-session "1\n2\n3\n4\n5\n6\n" "1\nX\n3\n4\nY\n5\n"
    (cl-flet ((revert (line)
                (goto-char (git-proofread-test--line-position line))
                (git-proofread-revert-hunk)))
      (revert 2)
      (should (equal (git-proofread-test--view) " 1\n 2\n 3\n 4\n+Y\n 5\n~\n"))
      (should (= (line-number-at-pos) 2))
      (undo-boundary)
      (setq last-command nil)
      (undo)
      (should (equal (buffer-string) "1\nX\n3\n4\nY\n5\n"))
      ;; On the filler of a removed line.
      (revert 7)
      (should (equal (buffer-string) "1\nX\n3\n4\nY\n5\n6\n"))
      ;; After an edit that the comparison has not caught up with.
      (goto-char (point-min))
      (insert "0\n")
      (revert 3)
      (should (equal (buffer-string) "0\n1\n2\n3\n4\nY\n5\n6\n"))
      (with-selected-window (car (git-proofread-test--windows))
        (revert 5))
      (should (equal (buffer-string) "0\n1\n2\n3\n4\n5\n6\n"))
      (should-error (revert 2) :type 'user-error)))
  (git-proofread-test--with-session "1\n2\n3\n4\n" "1\nA\nB\nC\n2\n3\n4\n"
    (with-selected-window (car (git-proofread-test--windows))
      (goto-char (git-proofread-test--line-position 2))
      (run-hooks 'post-command-hook)
      (should (equal (git-proofread-test--lines #'window-point) '(2 5)))
      (git-proofread-revert-hunk)
      (should (equal (git-proofread-test--lines #'window-point) '(2 2)))))
  (pcase-dolist (`(,base ,work) '(("a\nb" "a\nB\n")
                                  ("a\nb\n" "a\nB")
                                  ("a\nb\n" "a\n")
                                  ("a\n" "a\nb")))
    (git-proofread-test--with-session base work
      (goto-char (git-proofread-test--line-position 2))
      (git-proofread-revert-hunk)
      (should (equal (buffer-string) base)))))

(ert-deftest git-proofread-test-update-when-idle ()
  (git-proofread-test--with-session "1\n2\n3\n" "1\nX\n3\n"
    (let ((timers (copy-sequence timer-idle-list)))
      (goto-char (point-min))
      (insert "0\n")
      (insert "0\n")
      (let ((added (cl-set-difference timer-idle-list timers)))
        (should (= (length added) 1))
        (should (equal (git-proofread-test--view) " 0\n 0\n 1\n+[X]\n 3\n"))
        (goto-char (git-proofread-test--line-position 4))
        (string-match "b" "abc")
        (timer-event-handler (car added))
        (should (equal (match-data) '(1 2))))
      (should (equal (git-proofread-test--lines #'window-point) '(2 4)))
      (should (equal (git-proofread-test--view) "+0\n+0\n 1\n+[X]\n 3\n"))
      (should (equal (git-proofread-test--view (git-proofread-test--base))
                     "~\n~\n 1\n-[2]\n 3\n"))
      (let ((git-proofread-update-delay nil))
        (insert "0\n")
        (should-not (cl-set-difference timer-idle-list timers)))
      (insert "0\n")
      (let ((added (cl-set-difference timer-idle-list timers)))
        (should (= (length added) 1))
        (git-proofread-quit)
        (should-not (memq (car added) timer-idle-list))))))

;;;; Ending a comparison

(ert-deftest git-proofread-test-quit ()
  (git-proofread-test--with-session "1\n2\n3\n" "1\nX\n3\n"
    (let ((work (current-buffer)))
      (with-current-buffer (git-proofread-test--base)
        (git-proofread-quit))
      (should-not (git-proofread-test--base))
      (should (equal (mapcar #'window-buffer (git-proofread-test--windows))
                     (list work)))
      (should-not git-proofread-mode)
      (should (equal (git-proofread-test--view) " 1\n X\n 3\n"))
      (should-error (git-proofread-quit) :type 'user-error)))
  (git-proofread-test--with-session "1\n2\n3\n" "1\nX\n3\n"
    (forward-line 2)
    (git-proofread-quit)
    (should (= (line-number-at-pos (window-point)) 3)))
  (git-proofread-test--with-session "1\n" "2\n"
    (split-window)
    (git-proofread-quit)
    (should-not (git-proofread-test--base))
    (should (= (length (git-proofread-test--windows)) 3))))

(ert-deftest git-proofread-test-restart ()
  (git-proofread-test--with-session "1\n" "2\n"
    (let ((work (current-buffer))
          (old-base (git-proofread-test--base)))
      (with-current-buffer old-base
        (git-proofread))
      (should-not (buffer-live-p old-base))
      (should (equal (mapcar #'window-buffer (git-proofread-test--windows))
                     (list (git-proofread-test--base) work)))
      (git-proofread-quit)
      (should (equal (git-proofread-test--windows) (list (selected-window)))))))

(ert-deftest git-proofread-test-ended-by-buffers ()
  (git-proofread-test--with-session "1\n" "2\n"
    (kill-buffer (current-buffer))
    (should-not (git-proofread-test--base)))
  (git-proofread-test--with-session "1\n" "2\n"
    (kill-buffer (git-proofread-test--base))
    (should-not git-proofread-mode)
    (should (equal (git-proofread-test--view) " 2\n")))
  (git-proofread-test--with-session "1\n" "2\n"
    (with-current-buffer (git-proofread-test--base)
      (git-proofread-mode -1))
    (should-not (git-proofread-test--base))
    (should-not git-proofread-mode))
  (git-proofread-test--with-session "1\n" "2\n"
    (fundamental-mode)
    (should-not (git-proofread-test--base)))
  (git-proofread-test--with-session "1\n" "2\n"
    (let ((base (git-proofread-test--base)))
      (with-current-buffer base
        (fundamental-mode)
        ;; Killed at once, the new mode would be set up in another buffer.
        (should (eq (current-buffer) base))))
    (should-not git-proofread-mode)
    (accept-process-output nil 0)
    (should-not (git-proofread-test--base)))
  (with-temp-buffer
    (should-error (git-proofread-mode 1) :type 'user-error)
    (should-not git-proofread-mode)))

(provide 'git-proofread-test)
;;; git-proofread-test.el ends here
