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
        (empty-config (make-symbol "empty-config")))
    `(let* ((,dir (file-name-as-directory
                   (file-truename (make-temp-file "git-proofread-test" t))))
            (,empty-config (make-temp-file "git-proofread-test-config"))
            (process-environment
             (append (list "GIT_CONFIG_NOSYSTEM=1"
                           (concat "GIT_CONFIG_GLOBAL=" ,empty-config)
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
         (dolist (buffer (buffer-list))
           (when (string-prefix-p ,dir (or (buffer-file-name buffer) ""))
             (with-current-buffer buffer (set-buffer-modified-p nil))
             (kill-buffer buffer)))
         (delete-directory ,dir t)
         (delete-file ,empty-config)))))

(defun git-proofread-test--write (path content &optional coding)
  "Write CONTENT to PATH, encoded with CODING (default `utf-8-unix')."
  (make-directory (or (file-name-directory (expand-file-name path)) ".") t)
  (let ((coding-system-for-write (or coding 'utf-8-unix)))
    (write-region content nil path nil 'silent)))

(defun git-proofread-test--commit (&rest paths)
  "Commit PATHS."
  (apply #'git-proofread-test--git "add" "--" paths)
  (git-proofread-test--git "commit" "--quiet" "-m" "commit"))

(defmacro git-proofread-test--with-base (path rev &rest body)
  "Run BODY in the base buffer of PATH at REV, killing it afterwards."
  (declare (indent 2) (debug t))
  (let ((buffer (make-symbol "buffer")))
    `(let ((,buffer (git-proofread--make-base-buffer
                     (find-file-noselect ,path) ,rev)))
       (unwind-protect
           (with-current-buffer ,buffer ,@body)
         (kill-buffer ,buffer)))))

(defun git-proofread-test--encodable-file-name-p (name)
  "Return non-nil if NAME can be passed to git as an argument."
  (not (unencodable-char-position
        0 (length name)
        (or file-name-coding-system default-file-name-coding-system)
        nil name)))

;;;; Locating the file

(ert-deftest git-proofread-test-not-visiting-file ()
  (with-temp-buffer
    (should-error (git-proofread--make-base-buffer (current-buffer) "HEAD")
                  :type 'user-error)))

(ert-deftest git-proofread-test-remote-file ()
  (with-temp-buffer
    (setq buffer-file-name "/ssh:example.com:/tmp/a.el")
    (should-error (git-proofread--make-base-buffer (current-buffer) "HEAD")
                  :type 'user-error)))

(ert-deftest git-proofread-test-outside-repository ()
  (let* ((dir (make-temp-file "git-proofread-test" t))
         (process-environment
          (cons (concat "GIT_CEILING_DIRECTORIES="
                        (directory-file-name
                         (file-name-directory (directory-file-name dir))))
                process-environment))
         (buffer (find-file-noselect (expand-file-name "a.el" dir))))
    (unwind-protect
        (should-error (git-proofread--make-base-buffer buffer "HEAD")
                      :type 'user-error)
      (kill-buffer buffer)
      (delete-directory dir t))))

(ert-deftest git-proofread-test-git-not-found ()
  (git-proofread-test--with-repo
    (let ((git-proofread-git-executable "git-proofread-no-such-git"))
      (should-error (git-proofread--make-base-buffer
                     (find-file-noselect "a.el") "HEAD")
                    :type 'user-error))))

(ert-deftest git-proofread-test-git-error-message-decoded ()
  (skip-unless (git-proofread-test--encodable-file-name-p "日本語"))
  (git-proofread-test--with-repo
    (git-proofread-test--write "a.el" "old\n")
    (git-proofread-test--commit "a.el")
    (let ((err (should-error (git-proofread--git "cat-file" "-p" "HEAD:日本語.el")
                             :type 'user-error)))
      (should (string-search "日本語.el" (cadr err))))))

(ert-deftest git-proofread-test-relative-path-through-symlink ()
  (skip-unless (not (memq system-type '(windows-nt ms-dos))))
  (git-proofread-test--with-repo
    (let ((link (make-temp-name
                 (expand-file-name "git-proofread-link"
                                   temporary-file-directory))))
      (make-symbolic-link (directory-file-name default-directory) link)
      (unwind-protect
          (should (equal (git-proofread--relative-path
                          (expand-file-name "a.el" link) default-directory)
                         "a.el"))
        (delete-file link)))))

(ert-deftest git-proofread-test-relative-path-outside ()
  (git-proofread-test--with-repo
    (should-error (git-proofread--relative-path
                   (expand-file-name "../a.el") default-directory)
                  :type 'user-error)))

;;;; Reading the base version

(ert-deftest git-proofread-test-base-content ()
  (git-proofread-test--with-repo
    (git-proofread-test--write "a.el" ";; 最初\n")
    (git-proofread-test--commit "a.el")
    (git-proofread-test--write "a.el" ";; 二番目\n")
    (git-proofread-test--commit "a.el")
    (git-proofread-test--write "a.el" ";; 作業中\n")
    (git-proofread-test--with-base "a.el" "HEAD"
      (should (equal (buffer-string) ";; 二番目\n"))
      (should buffer-read-only)
      (should-not (buffer-modified-p))
      (should (= (point) (point-min))))
    (git-proofread-test--with-base "a.el" "HEAD~1"
      (should (equal (buffer-string) ";; 最初\n")))))

(ert-deftest git-proofread-test-base-subdirectory-and-space ()
  (git-proofread-test--with-repo
    (git-proofread-test--write "sub dir/a b.el" "old\n")
    (git-proofread-test--commit "sub dir/a b.el")
    (git-proofread-test--with-base "sub dir/a b.el" "HEAD"
      (should (equal (buffer-string) "old\n")))))

(ert-deftest git-proofread-test-base-non-ascii-path ()
  (skip-unless (git-proofread-test--encodable-file-name-p "日本語"))
  (git-proofread-test--with-repo
    (git-proofread-test--write "日本語/ファイル.el" "old\n")
    (git-proofread-test--commit "日本語/ファイル.el")
    (git-proofread-test--with-base "日本語/ファイル.el" "HEAD"
      (should (equal (buffer-string) "old\n")))))

(ert-deftest git-proofread-test-base-untracked-file ()
  (git-proofread-test--with-repo
    (git-proofread-test--write "a.el" "old\n")
    (git-proofread-test--commit "a.el")
    (git-proofread-test--write "new.el" "new\n")
    (git-proofread-test--with-base "new.el" "HEAD"
      (should (equal (buffer-string) "")))))

(ert-deftest git-proofread-test-base-file-in-new-directory ()
  (git-proofread-test--with-repo
    (git-proofread-test--write "a.el" "old\n")
    (git-proofread-test--commit "a.el")
    (git-proofread-test--with-base "new-dir/a.el" "HEAD"
      (should (equal (buffer-string) "")))))

(ert-deftest git-proofread-test-base-unknown-revision ()
  (git-proofread-test--with-repo
    (git-proofread-test--write "a.el" "old\n")
    (git-proofread-test--commit "a.el")
    (should-error (git-proofread--make-base-buffer
                   (find-file-noselect "a.el") "no-such-branch")
                  :type 'user-error)
    (should-error (git-proofread--make-base-buffer
                   (find-file-noselect "a.el") "--output=x")
                  :type 'user-error)))

(ert-deftest git-proofread-test-base-not-a-file ()
  (git-proofread-test--with-repo
    (git-proofread-test--write "d/x.el" "old\n")
    (git-proofread-test--commit "d/x.el")
    (delete-directory "d" t)
    (git-proofread-test--write "d" "now a file\n")
    (should-error (git-proofread--make-base-buffer
                   (find-file-noselect "d") "HEAD")
                  :type 'user-error)))

(ert-deftest git-proofread-test-base-through-symlink ()
  (skip-unless (not (memq system-type '(windows-nt ms-dos))))
  (git-proofread-test--with-repo
    (git-proofread-test--write "real.el" "old\n")
    (make-symbolic-link "real.el" "link.el")
    (git-proofread-test--commit "real.el" "link.el")
    (git-proofread-test--write "real.el" "new\n")
    (let ((vc-follow-symlinks nil))
      (git-proofread-test--with-base "link.el" "HEAD"
        (should (equal (buffer-string) "old\n"))))))

(ert-deftest git-proofread-test-base-symlink-in-revision ()
  (skip-unless (not (memq system-type '(windows-nt ms-dos))))
  (git-proofread-test--with-repo
    (git-proofread-test--write "real.el" "old\n")
    (make-symbolic-link "real.el" "link.el")
    (git-proofread-test--commit "real.el" "link.el")
    (delete-file "link.el")
    (git-proofread-test--write "link.el" "now a file\n")
    (should-error (git-proofread--make-base-buffer
                   (find-file-noselect "link.el") "HEAD")
                  :type 'user-error)))

(ert-deftest git-proofread-test-base-crlf ()
  (git-proofread-test--with-repo
    (git-proofread-test--git "config" "core.autocrlf" "true")
    (git-proofread-test--write "a.el" "one\r\ntwo\r\n")
    (git-proofread-test--commit "a.el")
    (git-proofread-test--with-base "a.el" "HEAD"
      (should (equal (buffer-string) "one\ntwo\n"))
      (should (eq (coding-system-eol-type buffer-file-coding-system) 1)))))

(ert-deftest git-proofread-test-base-japanese-shift-jis ()
  (git-proofread-test--with-repo
    (git-proofread-test--write "a.el" ";; 値を返す\n" 'japanese-shift-jis-unix)
    (git-proofread-test--commit "a.el")
    (let ((coding-system-for-read 'japanese-shift-jis-unix))
      (find-file-noselect "a.el"))
    (git-proofread-test--with-base "a.el" "HEAD"
      (should (equal (buffer-string) ";; 値を返す\n"))
      (should (eq (coding-system-base buffer-file-coding-system)
                  'japanese-shift-jis)))))

(ert-deftest git-proofread-test-base-major-mode-without-hooks ()
  (git-proofread-test--with-repo
    (git-proofread-test--write "a.el" "(defun foo () nil)\n")
    (git-proofread-test--commit "a.el")
    (find-file-noselect "a.el")
    (let* ((hook-ran nil)
           (hook (lambda () (setq hook-ran t))))
      (add-hook 'emacs-lisp-mode-hook hook)
      (unwind-protect
          (git-proofread-test--with-base "a.el" "HEAD"
            (should (eq major-mode 'emacs-lisp-mode))
            (should-not hook-ran)
            (should-not delayed-mode-hooks)
            (font-lock-ensure)
            (should (eq (get-text-property 2 'face) 'font-lock-keyword-face)))
        (remove-hook 'emacs-lisp-mode-hook hook)))))

;;;; Computing the differences

(defun git-proofread-test--hunk-list (hunk)
  "Return HUNK as (BASE-START BASE-COUNT WORK-START WORK-COUNT)."
  (list (git-proofread-hunk-base-start hunk) (git-proofread-hunk-base-count hunk)
        (git-proofread-hunk-work-start hunk) (git-proofread-hunk-work-count hunk)))

(defun git-proofread-test--parse (diff)
  "Parse DIFF and return its hunks as lists."
  (mapcar #'git-proofread-test--hunk-list (git-proofread--parse-hunks diff)))

(defmacro git-proofread-test--with-git-config (config &rest body)
  "Run BODY with CONFIG as the only git configuration.
CONFIG is the text of a gitconfig file, or nil for an empty one."
  (declare (indent 1) (debug t))
  (let ((file (make-symbol "file")))
    `(let* ((,file (make-temp-file "git-proofread-test-config" nil nil ,config))
            (process-environment
             (append (list "GIT_CONFIG_NOSYSTEM=1"
                           (concat "GIT_CONFIG_GLOBAL=" ,file))
                     process-environment)))
       (unwind-protect
           (progn ,@body)
         (delete-file ,file)))))

(defun git-proofread-test--diff (base work)
  "Return the hunks between strings BASE and WORK as lists."
  (git-proofread-test--with-git-config nil
    (with-temp-buffer
      (insert base)
      (let ((base-buffer (current-buffer)))
        (with-temp-buffer
          (insert work)
          (mapcar #'git-proofread-test--hunk-list
                  (git-proofread--diff-buffers base-buffer (current-buffer))))))))

(ert-deftest git-proofread-test-parse-hunk-headers ()
  (should (equal (git-proofread-test--parse "@@ -3,2 +3,4 @@\n") '((3 2 3 4))))
  (should (equal (git-proofread-test--parse "@@ -3,0 +4,2 @@\n") '((4 0 4 2))))
  (should (equal (git-proofread-test--parse "@@ -0,0 +1,2 @@\n") '((1 0 1 2))))
  (should (equal (git-proofread-test--parse "@@ -5,2 +4,0 @@\n") '((5 2 5 0))))
  (should (equal (git-proofread-test--parse "@@ -3 +3 @@\n") '((3 1 3 1)))))

(ert-deftest git-proofread-test-parse-hunks-in-diff ()
  (should (equal (git-proofread-test--parse "\
diff --git a/base b/work
--- a/base
+++ b/work
@@ -1,0 +2 @@ (defun foo ()
+@@ -9 +9 @@
@@ -3 +4 @@ (defun bar ()
-x
+y
\\ No newline at end of file
")
                 '((2 0 2 1) (3 1 4 1))))
  (should (equal (git-proofread-test--parse "") nil)))

(ert-deftest git-proofread-test-diff-buffers ()
  (should (equal (git-proofread-test--diff "a\nb\nc\n" "a\nb\nc\n") nil))
  (should (equal (git-proofread-test--diff "a\nb\nc\n" "a\nB\nc\n") '((2 1 2 1))))
  (should (equal (git-proofread-test--diff "a\nc\n" "a\nb1\nb2\nc\n") '((2 0 2 2))))
  (should (equal (git-proofread-test--diff "a\nb\nc\n" "a\nc\n") '((2 1 2 0))))
  (should (equal (git-proofread-test--diff "b\n" "a\nb\n") '((1 0 1 1))))
  (should (equal (git-proofread-test--diff "a\n" "a\nb\n") '((2 0 2 1))))
  (should (equal (git-proofread-test--diff "a\nb\nc\nd\n" "A\nb\nc\nD\n")
                 '((1 1 1 1) (4 1 4 1)))))

(ert-deftest git-proofread-test-diff-buffers-empty ()
  (should (equal (git-proofread-test--diff "" "") nil))
  (should (equal (git-proofread-test--diff "" "a\nb\n") '((1 0 1 2))))
  (should (equal (git-proofread-test--diff "a\nb\n" "") '((1 2 1 0)))))

(ert-deftest git-proofread-test-diff-buffers-no-final-newline ()
  (should (equal (git-proofread-test--diff "a\nb\n" "a\nb") '((2 1 2 1)))))

(ert-deftest git-proofread-test-diff-buffers-japanese ()
  (should (equal (git-proofread-test--diff ";; 値を返す\n" ";; 値を返却する\n")
                 '((1 1 1 1)))))

(ert-deftest git-proofread-test-diff-buffers-ignores-coding-system ()
  (git-proofread-test--with-git-config nil
    (with-temp-buffer
      (insert ";; 値を返す\n")
      (setq buffer-file-coding-system 'utf-8-unix)
      (let ((base-buffer (current-buffer)))
        (with-temp-buffer
          (insert ";; 値を返す\n")
          (setq buffer-file-coding-system 'japanese-shift-jis-dos)
          (should (equal (git-proofread--diff-buffers base-buffer (current-buffer))
                         nil)))))))

(ert-deftest git-proofread-test-diff-buffers-ignores-narrowing ()
  (git-proofread-test--with-git-config nil
    (with-temp-buffer
      (insert "a\nb\n")
      (let ((base-buffer (current-buffer)))
        (with-temp-buffer
          (insert "a\nB\n")
          (narrow-to-region (point-min) 2)
          (should (equal (mapcar #'git-proofread-test--hunk-list
                                 (git-proofread--diff-buffers base-buffer
                                                              (current-buffer)))
                         '((2 1 2 1)))))))))

(ert-deftest git-proofread-test-diff-buffers-ignores-user-config ()
  (git-proofread-test--with-git-config "\
[diff]
	context = 5
	interHunkContext = 5
	algorithm = minimal
	external = false
	noprefix = true
[color]
	diff = always
	ui = always
"
    (with-temp-buffer
      (insert "a\nb\nc\nd\n")
      (let ((base-buffer (current-buffer)))
        (with-temp-buffer
          (insert "A\nb\nc\nD\n")
          (should (equal (mapcar #'git-proofread-test--hunk-list
                                 (git-proofread--diff-buffers base-buffer
                                                              (current-buffer)))
                         '((1 1 1 1) (4 1 4 1)))))))))

(ert-deftest git-proofread-test-diff-buffers-binary ()
  (should-error (git-proofread-test--diff "" "a\0b\n") :type 'user-error))

(provide 'git-proofread-test)
;;; git-proofread-test.el ends here
