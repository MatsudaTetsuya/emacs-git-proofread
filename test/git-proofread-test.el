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

(ert-deftest git-proofread-test-parse-hunks ()
  (should (equal (git-proofread-test--parse "@@ -3,2 +3,4 @@\n") '((3 2 3 4))))
  (should (equal (git-proofread-test--parse "@@ -3,0 +4,2 @@\n") '((4 0 4 2))))
  (should (equal (git-proofread-test--parse "@@ -0,0 +1,2 @@\n") '((1 0 1 2))))
  (should (equal (git-proofread-test--parse "@@ -5,2 +4,0 @@\n") '((5 2 5 0))))
  (should (equal (git-proofread-test--parse "@@ -3 +3 @@\n") '((3 1 3 1))))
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
  (should (equal (git-proofread-test--diff "a\n値を返す\nc\n" "a\n値を返却する\nc\n")
                 '((2 1 2 1))))
  (should (equal (git-proofread-test--diff "a\nc\n" "a\nb1\nb2\nc\n") '((2 0 2 2))))
  (should (equal (git-proofread-test--diff "a\nb\nc\n" "a\nc\n") '((2 1 2 0))))
  (should (equal (git-proofread-test--diff "b\n" "a\nb\n") '((1 0 1 1))))
  (should (equal (git-proofread-test--diff "a\n" "a\nb\n") '((2 0 2 1))))
  (should (equal (git-proofread-test--diff "a\nb\nc\nd\n" "A\nb\nc\nD\n")
                 '((1 1 1 1) (4 1 4 1))))
  (should (equal (git-proofread-test--diff "" "") nil))
  (should (equal (git-proofread-test--diff "" "a\nb\n") '((1 0 1 2))))
  (should (equal (git-proofread-test--diff "a\nb\n" "") '((1 2 1 0))))
  (should (equal (git-proofread-test--diff "a\nb\n" "a\nb") '((2 1 2 1)))))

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

;;;; Refining the hunks

(defun git-proofread-test--tokenize (text &optional syntax-table)
  "Return the tokens of TEXT with SYNTAX-TABLE as a list."
  (with-temp-buffer
    (with-syntax-table (or syntax-table emacs-lisp-mode-syntax-table)
      (insert text)
      (append (git-proofread--tokenize (point-min) (point-max)) nil))))

(ert-deftest git-proofread-test-tokenize ()
  (should (equal (git-proofread-test--tokenize "  (foo-bar 1)\n")
                 '("  " "(" "foo-bar" " " "1" ")" "\n")))
  (let ((table (make-syntax-table)))
    (modify-syntax-entry ?- "." table)
    (should (equal (git-proofread-test--tokenize "foo-bar_1" table)
                   '("foo" "-" "bar_1"))))
  (should (equal (git-proofread-test--tokenize ";; 値を返す\n")
                 '(";" ";" " " "値" "を" "返" "す" "\n")))
  (should (equal (git-proofread-test--tokenize "abc日本 x")
                 '("abc" "日" "本" " " "x")))
  (should (equal (git-proofread-test--tokenize "a\t　 \n\nb")
                 '("a" "\t　 " "\n" "\n" "b")))
  (should (equal (git-proofread-test--tokenize "") nil))
  (with-temp-buffer
    (insert "foo bar baz")
    (should (equal (git-proofread--tokenize 3 10) ["o" " " "bar" " " "b"]))))

(defun git-proofread-test--changed (a b)
  "Return the changed text of A and B, strings of Emacs Lisp."
  (let ((chars (git-proofread--changed-chars
                (vconcat (git-proofread-test--tokenize a))
                (vconcat (git-proofread-test--tokenize b)))))
    (and chars
         (cl-flet ((texts (text ranges)
                     (mapcar (lambda (range) (substring text (car range) (cdr range)))
                             ranges)))
           (list (texts a (car chars)) (texts b (cdr chars)))))))

(ert-deftest git-proofread-test-token-diff ()
  (should (equal (git-proofread--token-diff ["a" "b" "c"] ["a" "b" "c"]) '(nil)))
  (should (equal (git-proofread--token-diff ["a" "b" "c"] ["a" "x" "c"])
                 '(((1 . 2)) . ((1 . 2)))))
  (should (equal (git-proofread--token-diff ["a" "b"] ["x" "a" "y" "y" "b" "z"])
                 '(nil . ((0 . 1) (2 . 4) (5 . 6)))))
  (should (equal (git-proofread--token-diff ["a" "b" "c" "d"] ["c" "d" "a" "b"])
                 '(((0 . 2)) . ((2 . 4)))))
  (should (equal (git-proofread--token-diff [] ["a"]) '(nil . ((0 . 1)))))
  (let ((git-proofread-refine-max-tokens 2))
    (should (equal (git-proofread--token-diff ["s" "a" "b" "s"] ["s" "x" "y" "s"])
                   '(((1 . 3)) . ((1 . 3)))))
    (should-not (git-proofread--token-diff ["a" "b" "c"] ["x"]))
    (should-not (git-proofread--token-diff ["x"] ["a" "b" "c"])))
  (should (equal (git-proofread-test--changed "(bar x)\n" "(bar (baz x))\n")
                 '(nil ("(baz " ")"))))
  (should (equal (git-proofread-test--changed ";; 値を返す\n" ";; 値を返却する\n")
                 '(nil ("却" "る"))))
  (should (equal (git-proofread-test--changed "  (foo)\n" "    (foo)  \n")
                 '(("  ") ("    " "  "))))
  (should (equal (git-proofread-test--changed "(setq a 1)\nb\n" "(setq x 1)\nc\nb\n")
                 '(("a") ("x" "c\n"))))
  (should (equal (git-proofread-test--changed "(setq x 1)\nc\nb\n" "(setq a 1)\nb\n")
                 '(("x" "c\n") ("a")))))

;;;; Mapping lines between the sides

(defconst git-proofread-test--mapping-hunks
  (list (make-git-proofread-hunk :base-start 3 :base-count 0 :work-start 3 :work-count 3)
        (make-git-proofread-hunk :base-start 6 :base-count 1 :work-start 9 :work-count 2)
        (make-git-proofread-hunk :base-start 9 :base-count 2 :work-start 13 :work-count 0))
  "Hunks with rows laid out as follows (F is a filler row):
row   0 1 2 3 4 5 6 7 8 9 10 11 12 13 14
base  1 2 F F F 3 4 5 6 F 7  8  9  10 11
work  1 2 3 4 5 6 7 8 9 10 11 12 F  F  13")

(ert-deftest git-proofread-test-hunk-at ()
  (let ((hunks git-proofread-test--mapping-hunks))
    (cl-flet ((hunk-at (side line)
                (cl-position (git-proofread--hunk-at hunks side line) hunks)))
      (should (equal (mapcar (lambda (line) (hunk-at 'base line)) '(2 3 4 6 7 9 10 11))
                     '(nil 0 nil 1 nil 2 2 nil)))
      (should (equal (mapcar (lambda (line) (hunk-at 'work line)) '(2 3 5 6 9 10 11 13 14))
                     '(nil 0 0 nil 1 1 nil 2 nil))))))

(ert-deftest git-proofread-test-row-mapping ()
  (let ((hunks git-proofread-test--mapping-hunks))
    (should (equal (mapcar (lambda (line) (git-proofread--line-row hunks 'base line))
                           '(1 2 3 6 7 10 11))
                   '(0 1 5 8 10 13 14)))
    (should (equal (mapcar (lambda (line) (git-proofread--line-row hunks 'work line))
                           '(1 3 10 12 13))
                   '(0 2 9 11 14)))
    (should (equal (mapcar (lambda (row) (git-proofread--row-line hunks 'base row))
                           '(1 2 3 5 6 9 10 14 15))
                   '((2 . 0) (3 . 0) (3 . 1) (3 . 3) (4 . 0) (7 . 0) (7 . 1)
                     (11 . 0) (12 . 0))))
    (should (equal (mapcar (lambda (row) (git-proofread--row-line hunks 'work row))
                           '(9 11 12 13 14))
                   '((10 . 0) (12 . 0) (13 . 0) (13 . 1) (13 . 2))))
    (should (equal (git-proofread--row-line nil 'base 4) '(5 . 0)))
    (should (equal (mapcar (lambda (line) (git-proofread--map-line hunks 'work line))
                           '(1 3 5 6 9 10 11 13))
                   '(1 3 3 3 6 7 7 11)))
    (should (equal (mapcar (lambda (line) (git-proofread--map-line hunks 'base line))
                           '(2 3 6 7 9 10 11))
                   '(2 6 9 11 13 13 13)))
    (should (= (git-proofread--clamp-line hunks 'base 4 5 3) 4))
    (should (= (git-proofread--clamp-line hunks 'base 4 3 3) 3))
    (should (= (git-proofread--clamp-line hunks 'base 1 3 3) 3))
    (should (= (git-proofread--clamp-line hunks 'base 3 1 3) 2))
    (should (= (git-proofread--clamp-line hunks 'base 7 9 3) 7))
    (should (= (git-proofread--clamp-line hunks 'base 11 9 3) 8))
    (should (= (git-proofread--clamp-line hunks 'work 13 10 3) 12))))

;;;; Sessions

(defun git-proofread-test--base-buffers ()
  "Return the live base buffers."
  (cl-remove-if-not (lambda (buffer)
                      (string-prefix-p "*git-proofread " (buffer-name buffer)))
                    (buffer-list)))

(defmacro git-proofread-test--with-session (base work &rest body)
  "Commit BASE as a.el, change it to WORK and compare them in BODY.
BODY runs in the work buffer, shown alone in the selected window when
the comparison started."
  (declare (indent 2) (debug t))
  `(git-proofread-test--with-repo
     (git-proofread-test--write "a.el" ,base)
     (git-proofread-test--commit "a.el")
     (git-proofread-test--write "a.el" ,work)
     (save-window-excursion
       (delete-other-windows)
       (switch-to-buffer (find-file-noselect "a.el"))
       (unwind-protect
           (progn (git-proofread) ,@body)
         (mapc #'kill-buffer (git-proofread-test--base-buffers))))))

(defun git-proofread-test--overlays (property)
  "Return the overlays of git-proofread having PROPERTY, in buffer order."
  (sort (cl-remove-if-not (lambda (overlay)
                            (and (overlay-get overlay 'git-proofread)
                                 (overlay-get overlay property)))
                          (save-restriction
                            (widen)
                            (overlays-in (point-min) (point-max))))
        (lambda (a b) (< (overlay-start a) (overlay-start b)))))

(defun git-proofread-test--highlighted (&optional faces)
  "Return the text and face of each overlay with FACES in the current buffer.
FACES defaults to the faces of hunks."
  (let ((faces (or faces '(git-proofread-removed git-proofread-added))))
    (mapcan (lambda (overlay)
              (when (memq (overlay-get overlay 'face) faces)
                (list (list (buffer-substring-no-properties
                             (overlay-start overlay) (overlay-end overlay))
                            (overlay-get overlay 'face)))))
            (git-proofread-test--overlays 'face))))

(defun git-proofread-test--refined ()
  "Return the text of each overlay of changed tokens in the current buffer."
  (mapcar #'car (git-proofread-test--highlighted
                 '(git-proofread-refine-removed git-proofread-refine-added))))

(defun git-proofread-test--fillers ()
  "Return the line and text of each filler in the current buffer."
  (mapcar (lambda (overlay)
            (list (line-number-at-pos (overlay-start overlay) t)
                  (substring-no-properties (overlay-get overlay 'before-string))))
          (git-proofread-test--overlays 'before-string)))

(ert-deftest git-proofread-test-session-refine ()
  (git-proofread-test--with-session
      "(setq a 1)\n;; 値を返す\nkeep\nold\nkeep\n"
      "(setq b 1)\n;; 値を返却する\nkeep\nkeep\nnew\n"
    (should (equal (git-proofread-test--highlighted '(git-proofread-refine-added))
                   '(("b" git-proofread-refine-added)
                     ("却" git-proofread-refine-added)
                     ("る" git-proofread-refine-added))))
    (with-current-buffer (car (git-proofread-test--base-buffers))
      (should (equal (git-proofread-test--highlighted
                      '(git-proofread-refine-removed))
                     '(("a" git-proofread-refine-removed)))))
    (let ((computed 0)
          (changed-chars (symbol-function 'git-proofread--changed-chars)))
      (cl-letf (((symbol-function 'git-proofread--changed-chars)
                 (lambda (a b)
                   (cl-incf computed)
                   (funcall changed-chars a b))))
        (goto-char (point-max))
        (insert "more\n")
        (narrow-to-region (point-min) (git-proofread--line-position 2))
        (git-proofread-refresh)
        (should (= computed 0))
        (widen)
        (goto-char (point-min))
        (insert ";")
        (git-proofread-refresh)
        (should (= computed 1))
        (should (equal (git-proofread-test--refined) '(";" "b" "却" "る")))
        (let ((git-proofread-refine-max-tokens 0))
          (insert ";")
          (git-proofread-refresh)
          (git-proofread-refresh)
          (should (= computed 2))
          (should-not (git-proofread-test--refined)))))))

(defun git-proofread-test--line (buffer)
  "Return the line of the point of BUFFER's window."
  (with-current-buffer buffer
    (line-number-at-pos (window-point (get-buffer-window buffer)) t)))

(ert-deftest git-proofread-test-session-layout ()
  (git-proofread-test--with-session "a\n" "b\n"
    (let ((work (current-buffer))
          (base (car (git-proofread-test--base-buffers))))
      (should (equal (mapcar #'window-buffer (window-list nil 'nomini (frame-first-window)))
                     (list base work)))
      (should (eq (window-buffer (selected-window)) work))
      (should (with-current-buffer base buffer-read-only))
      (should (with-current-buffer base git-proofread-mode))
      (should git-proofread-mode)
      (should (eq (with-current-buffer base (key-binding "n"))
                  #'git-proofread-next-hunk))
      (should (eq (with-current-buffer base (key-binding "r"))
                  #'git-proofread-revert-hunk))
      (should (eq (key-binding "n") #'self-insert-command))
      (should-not (key-binding (kbd "C-c p")))
      (unwind-protect
          (progn
            (keymap-set git-proofread-mode-map "C-c p" git-proofread-command-map)
            (should (eq (key-binding (kbd "C-c p r")) #'git-proofread-revert-hunk)))
        (keymap-unset git-proofread-mode-map "C-c p" t))
      (should (eq (get 'git-proofread-next-hunk 'repeat-map)
                  'git-proofread-command-map))
      (should-not (get 'git-proofread-quit 'repeat-map)))))

(ert-deftest git-proofread-test-session-highlight ()
  (git-proofread-test--with-session "1\n2\n3\n4\n5\n6\n" "1\nX\n3\n4\nY\n5\n"
    (should (equal (git-proofread-test--highlighted)
                   '(("X\n" git-proofread-added) ("Y\n" git-proofread-added))))
    (with-current-buffer (car (git-proofread-test--base-buffers))
      (should (equal (git-proofread-test--highlighted)
                     '(("2\n" git-proofread-removed) ("6\n" git-proofread-removed)))))))

(ert-deftest git-proofread-test-session-fillers ()
  (git-proofread-test--with-session "1\n2\n3\n4\n5\n6\n" "1\nX\n3\n4\nY\n5\n"
    (should (equal (git-proofread-test--fillers) '((7 "\n"))))
    (with-current-buffer (car (git-proofread-test--base-buffers))
      (should (equal (git-proofread-test--fillers) '((5 "\n"))))
      (let ((filler (overlay-get (car (git-proofread-test--overlays 'before-string))
                                 'before-string)))
        (should (eq (get-text-property 0 'face filler) 'git-proofread-filler)))))
  (git-proofread-test--with-session "a\nb\nc\n" "a\nB1\nB2\nB3\nc\n"
    (should-not (git-proofread-test--fillers))
    (with-current-buffer (car (git-proofread-test--base-buffers))
      (should (equal (git-proofread-test--fillers) '((3 "\n\n"))))))
  (git-proofread-test--with-session "" "a\nb\n"
    (with-current-buffer (car (git-proofread-test--base-buffers))
      (should (equal (git-proofread-test--fillers) '((1 "\n\n"))))))
  (git-proofread-test--with-session "a\nb\nc\n" "a\nb"
    (should (equal (git-proofread-test--fillers) '((2 " \n\n"))))
    (let ((filler (overlay-get (car (git-proofread-test--overlays 'before-string))
                               'before-string)))
      (should (get-text-property 0 'cursor filler))
      (should-not (get-text-property 1 'face filler))
      (should (eq (get-text-property 2 'face filler) 'git-proofread-filler)))
    (goto-char (point-max))
    (insert "!")
    (should (= (overlay-start (car (git-proofread-test--overlays 'before-string)))
               (point-max)))))

(ert-deftest git-proofread-test-session-settings ()
  (git-proofread-test--with-session "1\n" "2\n"
    (setq-default scroll-margin 3)
    (unwind-protect
        (progn
          (git-proofread)
          (should truncate-lines)
          (should (= scroll-margin 0))
          (with-current-buffer (car (git-proofread-test--base-buffers))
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

(defun git-proofread-test--numbered (lines)
  "Return LINES, a list of strings, as the text of a file."
  (mapconcat (lambda (line) (concat line "\n")) lines ""))

(defun git-proofread-test--start-line (window)
  "Return the line at the start of WINDOW."
  (with-current-buffer (window-buffer window)
    (line-number-at-pos (window-start window) t)))

(ert-deftest git-proofread-test-session-sync ()
  (let ((base (mapcar #'number-to-string (number-sequence 1 40))))
    (git-proofread-test--with-session
        (git-proofread-test--numbered base)
        (git-proofread-test--numbered (append (take 2 base) '("a" "b" "c") (nthcdr 2 base)))
      (let* ((work-window (selected-window))
             (base-window (window-in-direction 'left work-window)))
        (set-window-start work-window (git-proofread--line-position 10))
        (run-hooks 'post-command-hook)
        (should (= (git-proofread-test--start-line base-window) 7))
        (set-window-start work-window (git-proofread--line-position 4))
        (run-hooks 'post-command-hook)
        (should (= (git-proofread-test--start-line base-window) 3))
        (goto-char (git-proofread--line-position 12))
        (forward-char 1)
        (run-hooks 'post-command-hook)
        (with-current-buffer (window-buffer base-window)
          (should (= (window-point base-window)
                     (1+ (git-proofread--line-position 9)))))
        (with-current-buffer (window-buffer base-window)
          (set-window-start base-window (git-proofread--line-position 20))
          (set-window-point base-window (git-proofread--line-position 25)))
        (run-hooks 'post-command-hook)
        (should (= (git-proofread-test--start-line work-window) 23))
        (should (= (line-number-at-pos (window-point work-window) t) 23))
        (with-current-buffer (window-buffer base-window)
          (should (= (git-proofread-test--start-line base-window) 20))
          (should (= (line-number-at-pos (window-point base-window) t) 25))
          (set-window-start base-window (git-proofread--line-position 3)))
        (run-hooks 'post-command-hook)
        (should (= (git-proofread-test--start-line work-window) 3))
        (with-current-buffer (window-buffer base-window)
          (set-window-start base-window (git-proofread--line-position 30)))
        (set-window-start work-window (git-proofread--line-position 10))
        (run-hooks 'post-command-hook)
        (should (= (git-proofread-test--start-line base-window) 7))
        (set-window-start work-window (git-proofread--line-position 33))
        (goto-char (git-proofread--line-position 36))
        (run-hooks 'post-command-hook)
        (with-current-buffer (window-buffer base-window)
          (should (= (line-number-at-pos (window-point base-window) t) 33)))))))

(ert-deftest git-proofread-test-session-sync-tall-filler ()
  (let ((base (mapcar #'number-to-string (number-sequence 1 40))))
    (git-proofread-test--with-session
        (git-proofread-test--numbered base)
        (git-proofread-test--numbered
         (append (take 2 base) (make-list 100 "new") (nthcdr 2 base)))
      (let* ((work-window (selected-window))
             (base-window (window-in-direction 'left work-window)))
        (set-window-start work-window (git-proofread--line-position 10))
        (goto-char (git-proofread--line-position 11))
        (run-hooks 'post-command-hook)
        (should (= (git-proofread-test--start-line base-window) 2))
        (with-current-buffer (window-buffer base-window)
          (should (= (line-number-at-pos (window-point base-window) t) 2)))))))

(ert-deftest git-proofread-test-session-sync-end-without-newline ()
  (git-proofread-test--with-session "1\n2\n3\n4\n5" "1\n2\n3\n4\n5\n6\n7\n8\n"
    (let* ((work-window (selected-window))
           (base-window (window-in-direction 'left work-window)))
      (set-window-start work-window (git-proofread--line-position 6))
      (run-hooks 'post-command-hook)
      (with-current-buffer (window-buffer base-window)
        (should (= (window-start base-window) (git-proofread--line-position 5)))))))

(ert-deftest git-proofread-test-session-navigation ()
  (git-proofread-test--with-session "1\n2\n3\n4\n5\n6\n" "1\nX\n3\n4\nY\n5\n"
    (let ((work (current-buffer))
          (base (car (git-proofread-test--base-buffers))))
      (cl-flet ((lines () (list (git-proofread-test--line base)
                                (git-proofread-test--line work)))
                (run (command)
                  (funcall command)
                  (run-hooks 'post-command-hook)))
        (goto-char (point-min))
        (run #'git-proofread-next-hunk)
        (should (equal (lines) '(2 2)))
        (run #'git-proofread-next-hunk)
        (should (equal (lines) '(5 5)))
        (run #'git-proofread-next-hunk)
        (should (equal (lines) '(6 7)))
        (should-error (git-proofread-next-hunk) :type 'user-error)
        (forward-line -1)
        (run #'git-proofread-previous-hunk)
        (should (equal (lines) '(5 5)))
        (with-selected-window (get-buffer-window base)
          (goto-char (point-max))
          (run #'git-proofread-previous-hunk)
          (should (equal (lines) '(6 7)))
          (run #'git-proofread-previous-hunk)
          (should (equal (lines) '(5 5)))
          (run #'git-proofread-previous-hunk)
          (should (equal (lines) '(2 2)))
          (should-error (git-proofread-previous-hunk) :type 'user-error))
        (goto-char (point-min))
        (narrow-to-region (point-min) (line-end-position))
        (run #'git-proofread-next-hunk)
        (run #'git-proofread-next-hunk)
        (should (equal (lines) '(5 5)))
        (should-not (buffer-narrowed-p))
        (forward-line -1)
        (run-hooks 'post-command-hook)
        (should (equal (lines) '(4 4)))))))

(ert-deftest git-proofread-test-session-revert ()
  (git-proofread-test--with-session "1\n2\n3\n4\n5\n6\n" "1\nX\n3\n4\nY\n5\n"
    (cl-flet ((revert (line)
                (goto-char (git-proofread--line-position line))
                (git-proofread-revert-hunk)
                (buffer-string)))
      (with-current-buffer (car (git-proofread-test--base-buffers))
        (narrow-to-region (point-min) (git-proofread--line-position 2)))
      (should (equal (revert 2) "1\n2\n3\n4\nY\n5\n"))
      (with-current-buffer (car (git-proofread-test--base-buffers))
        (widen))
      (should (= (line-number-at-pos) 2))
      (should (equal (git-proofread-test--highlighted) '(("Y\n" git-proofread-added))))
      (undo-boundary)
      (setq last-command nil)
      (undo)
      (should (equal (buffer-string) "1\nX\n3\n4\nY\n5\n"))
      (should (equal (revert 7) "1\nX\n3\n4\nY\n5\n6\n"))
      (goto-char (point-min))
      (insert "0\n")
      (should (equal (revert 3) "0\n1\n2\n3\n4\nY\n5\n6\n"))
      (narrow-to-region (point-min) (git-proofread--line-position 2))
      (with-selected-window (window-in-direction 'left)
        (should (equal (revert 5) "1\n2\n3\n4\n5\n6\n"))
        (should (equal (with-current-buffer (window-buffer (window-in-direction 'right))
                         (save-restriction (widen) (buffer-string)))
                       "0\n1\n2\n3\n4\n5\n6\n")))
      (widen)
      (should-error (revert 2) :type 'user-error)))
  (git-proofread-test--with-session "1\n2\n3\n4\n" "1\nA\nB\nC\n2\n3\n4\n"
    (let ((work (current-buffer)))
      (with-selected-window (window-in-direction 'left)
        (goto-char (git-proofread--line-position 2))
        (run-hooks 'post-command-hook)
        (should (= (git-proofread-test--line work) 5))
        (git-proofread-revert-hunk)
        (should (= (git-proofread-test--line work) 2)))))
  (pcase-dolist (`(,base ,work ,line)
                 '(("a\nb" "a\nB\n" 2)
                   ("a\nb\n" "a\nB" 2)
                   ("a\nb\n" "a\n" 2)
                   ("a\n" "a\nb" 2)))
    (git-proofread-test--with-session base work
      (goto-char (git-proofread--line-position line))
      (git-proofread-revert-hunk)
      (should (equal (buffer-string) base)))))

(ert-deftest git-proofread-test-session-auto-update ()
  (git-proofread-test--with-session "1\n2\n3\n" "1\nX\n3\n"
    (let ((session git-proofread--session))
      (should (memq #'git-proofread--after-change after-change-functions))
      (with-current-buffer (car (git-proofread-test--base-buffers))
        (should-not (memq #'git-proofread--after-change after-change-functions)))
      (should-not (git-proofread-session-timer session))
      (goto-char (point-min))
      (insert "0\n")
      (let ((timer (git-proofread-session-timer session)))
        (should (memq timer timer-idle-list))
        (insert "0\n")
        (should (eq (git-proofread-session-timer session) timer))
        (should (equal (git-proofread-test--highlighted) '(("X\n" git-proofread-added))))
        (goto-char (git-proofread--line-position 4))
        (string-match "b" "abc")
        (timer-event-handler timer)
        (should (equal (match-data) '(1 2)))
        (should-not (memq timer timer-idle-list)))
      (should-not (git-proofread-session-timer session))
      (should (equal (git-proofread-test--highlighted)
                     '(("0\n0\n" git-proofread-added) ("X\n" git-proofread-added))))
      (with-current-buffer (car (git-proofread-test--base-buffers))
        (should (equal (git-proofread-test--fillers) '((1 "\n\n")))))
      (should (= (git-proofread-test--line (car (git-proofread-test--base-buffers))) 2))
      (let ((git-proofread-update-delay nil))
        (insert "0\n")
        (should-not (git-proofread-session-timer session)))
      (insert "0\n")
      (let ((timer (git-proofread-session-timer session)))
        (git-proofread-quit)
        (should-not (memq timer timer-idle-list))))))

(ert-deftest git-proofread-test-session-refresh ()
  (git-proofread-test--with-session "1\n2\n3\n" "1\nX\n3\n"
    (goto-char (point-min))
    (insert "0\n")
    (git-proofread-refresh)
    (should (equal (git-proofread-test--highlighted)
                   '(("0\n" git-proofread-added) ("X\n" git-proofread-added))))
    (with-current-buffer (car (git-proofread-test--base-buffers))
      (should (equal (git-proofread-test--highlighted)
                     '(("2\n" git-proofread-removed)))))))

(ert-deftest git-proofread-test-session-quit ()
  (git-proofread-test--with-session "1\n2\n3\n" "1\nX\n3\n"
    (let ((work (current-buffer)))
      (with-current-buffer (car (git-proofread-test--base-buffers))
        (git-proofread-quit))
      (should-not (git-proofread-test--base-buffers))
      (should (equal (window-list nil 'nomini) (list (selected-window))))
      (should (eq (window-buffer (selected-window)) work))
      (should-not git-proofread-mode)
      (should-not (git-proofread-test--highlighted))))
  (git-proofread-test--with-session "1\n2\n3\n" "1\nX\n3\n"
    (forward-line 2)
    (git-proofread-quit)
    (should (= (line-number-at-pos (window-point (selected-window))) 3)))
  (git-proofread-test--with-session "1\n" "2\n"
    (split-window)
    (git-proofread-quit)
    (should-not (git-proofread-test--base-buffers))
    (should (= (length (window-list nil 'nomini)) 3))))

(ert-deftest git-proofread-test-session-killed ()
  (git-proofread-test--with-session "1\n" "2\n"
    (kill-buffer (current-buffer))
    (should-not (git-proofread-test--base-buffers)))
  (git-proofread-test--with-session "1\n" "2\n"
    (kill-buffer (car (git-proofread-test--base-buffers)))
    (should-not git-proofread-mode)
    (should-not (git-proofread-test--highlighted))
    (should-error (git-proofread-refresh) :type 'user-error)))

(ert-deftest git-proofread-test-session-ended-by-mode ()
  (git-proofread-test--with-session "1\n" "2\n"
    (with-current-buffer (car (git-proofread-test--base-buffers))
      (git-proofread-mode -1))
    (should-not (git-proofread-test--base-buffers))
    (should-not git-proofread-mode)
    (should-not (git-proofread-test--highlighted)))
  (git-proofread-test--with-session "1\n" "2\n"
    (fundamental-mode)
    (should-not (git-proofread-test--base-buffers)))
  (git-proofread-test--with-session "1\n" "2\n"
    (with-current-buffer (car (git-proofread-test--base-buffers))
      (fundamental-mode))
    (should-not git-proofread-mode)
    (accept-process-output nil 0)
    (should-not (git-proofread-test--base-buffers)))
  (with-temp-buffer
    (should-error (git-proofread-mode 1) :type 'user-error)
    (should-not git-proofread-mode)))

(ert-deftest git-proofread-test-session-restart ()
  (git-proofread-test--with-session "1\n" "2\n"
    (let ((work (current-buffer))
          (old-base (car (git-proofread-test--base-buffers))))
      (with-current-buffer old-base
        (git-proofread))
      (should-not (buffer-live-p old-base))
      (should (= (length (git-proofread-test--base-buffers)) 1))
      (should (eq (window-buffer (selected-window)) work))
      (should (= (length (window-list nil 'nomini)) 2))
      (git-proofread-quit)
      (should (equal (window-list nil 'nomini) (list (selected-window)))))))

(ert-deftest git-proofread-test-session-failure ()
  (git-proofread-test--with-repo
    (git-proofread-test--write "a.bin" "a\0b\n")
    (git-proofread-test--commit "a.bin")
    (git-proofread-test--write "a.bin" "a\0c\n")
    (save-window-excursion
      (delete-other-windows)
      (switch-to-buffer (find-file-noselect "a.bin"))
      (should-error (git-proofread) :type 'user-error)
      (should-not (git-proofread-test--base-buffers))
      (should-not git-proofread-mode)
      (should (= (length (window-list nil 'nomini)) 1))
      (git-proofread-test--write "a.txt" "a\n")
      (git-proofread-test--commit "a.txt")
      (git-proofread-test--write "a.txt" "b\n")
      (switch-to-buffer (find-file-noselect "a.txt"))
      (split-window)
      (let ((window-min-width 1000))
        (should-error (git-proofread)))
      (should-not (git-proofread-test--base-buffers))
      (should (= (length (window-list nil 'nomini)) 2)))))

(provide 'git-proofread-test)
;;; git-proofread-test.el ends here
