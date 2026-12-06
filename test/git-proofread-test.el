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

(require 'cl-lib)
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

(ert-deftest git-proofread-test-repository-root ()
  (git-proofread-test--with-repo
    (make-directory "sub")
    (should (file-equal-p (git-proofread--repository-root
                           (expand-file-name "sub/"))
                          default-directory))))

(ert-deftest git-proofread-test-repository-root-outside ()
  (let ((dir (make-temp-file "git-proofread-test" t)))
    (unwind-protect
        (let ((process-environment
               (cons (concat "GIT_CEILING_DIRECTORIES="
                             (directory-file-name
                              (file-name-directory (directory-file-name dir))))
                     process-environment)))
          (should-error (git-proofread--repository-root dir)
                        :type 'user-error))
      (delete-directory dir t))))

(ert-deftest git-proofread-test-relative-path ()
  (git-proofread-test--with-repo
    (should (equal (git-proofread--relative-path
                    (expand-file-name "sub/a b.el") default-directory)
                   "sub/a b.el"))))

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

(ert-deftest git-proofread-test-not-visiting-file ()
  (with-temp-buffer
    (should-error (git-proofread--make-base-buffer (current-buffer) "HEAD")
                  :type 'user-error)))

(ert-deftest git-proofread-test-remote-file ()
  (with-temp-buffer
    (setq buffer-file-name "/ssh:example.com:/tmp/a.el")
    (should-error (git-proofread--local-file (current-buffer))
                  :type 'user-error)))

(ert-deftest git-proofread-test-git-not-found ()
  (git-proofread-test--with-repo
    (let ((git-proofread-git-executable "git-proofread-no-such-git"))
      (should-error (git-proofread--git "status") :type 'user-error))))

;;;; Reading the base version

(ert-deftest git-proofread-test-base-content ()
  (git-proofread-test--with-repo
    (git-proofread-test--write "a.el" "old\n")
    (git-proofread-test--commit "a.el")
    (git-proofread-test--write "a.el" "new\n")
    (git-proofread-test--with-base "a.el" "HEAD"
      (should (equal (buffer-string) "old\n"))
      (should buffer-read-only)
      (should-not (buffer-modified-p))
      (should (= (point) (point-min))))))

(ert-deftest git-proofread-test-base-older-revision ()
  (git-proofread-test--with-repo
    (git-proofread-test--write "a.el" "first\n")
    (git-proofread-test--commit "a.el")
    (git-proofread-test--write "a.el" "second\n")
    (git-proofread-test--commit "a.el")
    (git-proofread-test--with-base "a.el" "HEAD~1"
      (should (equal (buffer-string) "first\n")))))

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

(ert-deftest git-proofread-test-base-buffer-killed-on-error ()
  (git-proofread-test--with-repo
    (git-proofread-test--write "a.el" "old\n")
    (git-proofread-test--commit "a.el")
    (let ((work-buffer (find-file-noselect "a.el"))
          (buffers (buffer-list)))
      (cl-letf (((symbol-function 'git-proofread--insert-revision-file)
                 (lambda (&rest _) (user-error "Simulated failure"))))
        (should-error (git-proofread--make-base-buffer work-buffer "HEAD")
                      :type 'user-error))
      (should (equal (buffer-list) buffers)))))

(ert-deftest git-proofread-test-base-crlf ()
  (git-proofread-test--with-repo
    (git-proofread-test--git "config" "core.autocrlf" "true")
    (git-proofread-test--write "a.el" "one\r\ntwo\r\n")
    (git-proofread-test--commit "a.el")
    (git-proofread-test--with-base "a.el" "HEAD"
      (should (equal (buffer-string) "one\ntwo\n"))
      (should (eq (coding-system-eol-type buffer-file-coding-system) 1)))))

(ert-deftest git-proofread-test-base-japanese-utf-8 ()
  (git-proofread-test--with-repo
    (git-proofread-test--write "a.el" ";; 値を返す\n")
    (git-proofread-test--commit "a.el")
    (git-proofread-test--with-base "a.el" "HEAD"
      (should (equal (buffer-string) ";; 値を返す\n")))))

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
            (font-lock-ensure)
            (should (eq (get-text-property 2 'face) 'font-lock-keyword-face)))
        (remove-hook 'emacs-lisp-mode-hook hook)))))

(provide 'git-proofread-test)
;;; git-proofread-test.el ends here
