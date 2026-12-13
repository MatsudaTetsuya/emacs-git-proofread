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
;; The commands of a comparison are in `git-proofread-command-map'.
;; Its keys work as they are in the base buffer.  No key is bound in
;; the working buffer by default; to use the keys there under C-c p:
;;
;;   (keymap-set git-proofread-mode-map "C-c p" git-proofread-command-map)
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

(defcustom git-proofread-update-delay 1.0
  "Seconds of idle time after an edit before the hunks are updated.
If nil, they are updated only by `git-proofread-refresh'."
  :type '(choice (number :tag "Seconds")
                 (const :tag "Only by `git-proofread-refresh'" nil)))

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

(defface git-proofread-refine-removed '((t :inherit diff-refine-removed))
  "Face for the changed tokens in a hunk of the base version.")

(defface git-proofread-refine-added '((t :inherit diff-refine-added))
  "Face for the changed tokens in a hunk of the working file.")

(defface git-proofread-filler
  '((((class color) (background light)) :background "grey90" :extend t)
    (((class color) (background dark)) :background "grey20" :extend t)
    (t :inverse-video t :extend t))
  "Face for the empty lines that keep the two sides aligned.")

(defconst git-proofread--hunk-priority -60
  "Overlay priority of hunks.
It is below `hl-line-overlay-priority' so that the current line stays
visible inside a hunk.")

(defconst git-proofread--refine-priority -40
  "Overlay priority of the changed tokens in a hunk.
It is above `hl-line-overlay-priority' so that they stay visible on the
current line.")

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

(defun git-proofread--hunk-missing (hunk side)
  "Return how many lines HUNK has fewer on SIDE than on the other side."
  (max 0 (- (git-proofread--hunk-count hunk (git-proofread--other-side side))
            (git-proofread--hunk-count hunk side))))

(defun git-proofread--line-position (line)
  "Return the position of the start of LINE in the current buffer.
LINE counts from 1 in the whole buffer, ignoring narrowing."
  (save-restriction
    (widen)
    (save-excursion
      (goto-char (point-min))
      (forward-line (1- line))
      (point))))

(defun git-proofread--hunk-region (hunk side)
  "Return (START . END) of the lines of HUNK on SIDE in the current buffer."
  (let ((start (git-proofread--hunk-start hunk side)))
    (cons (git-proofread--line-position start)
          (git-proofread--line-position
           (+ start (git-proofread--hunk-count hunk side))))))

(defun git-proofread--hunk-at (hunks side line)
  "Return the hunk of HUNKS on LINE of SIDE, or nil if there is none.
A hunk without lines on SIDE is on the line its filler is shown before."
  (cl-find-if (lambda (hunk)
                (let ((start (git-proofread--hunk-start hunk side))
                      (count (git-proofread--hunk-count hunk side)))
                  (if (zerop count)
                      (= line start)
                    (and (<= start line) (< line (+ start count))))))
              hunks))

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
    (let ((start (git-proofread--hunk-start hunk side))
          (count (git-proofread--hunk-count hunk side))
          (missing (git-proofread--hunk-missing hunk side)))
      (unless (zerop count)
        (let ((overlay (make-overlay
                        (git-proofread--line-position start)
                        (git-proofread--line-position (+ start count)))))
          (overlay-put overlay 'git-proofread t)
          (overlay-put overlay 'face face)
          (overlay-put overlay 'priority git-proofread--hunk-priority)))
      (when (> missing 0)
        (git-proofread--add-filler (+ start count) missing)))))

;;;; Refining the hunks

(defcustom git-proofread-refine-max-tokens 1000
  "The most tokens on each side of a hunk whose changed tokens are shown.
Tokens shared at the start and the end of both sides are not counted.
The time to find the changed tokens grows with the product of the two
numbers."
  :type 'natnum)

(defun git-proofread--tokenize (start end)
  "Return the tokens of the current buffer from START to END.
The value is a vector of strings.  A token is a run of blanks, a run of
ASCII word and symbol constituents, or any other single character."
  (save-excursion
    (goto-char start)
    (let ((tokens nil))
      (while (< (point) end)
        (let ((token-start (point)))
          (when (zerop (skip-chars-forward "[:blank:]" end))
            (let ((word-end (progn (skip-syntax-forward "w_" end) (point))))
              (goto-char token-start)
              ;; Words of non-ASCII text, such as Japanese, are split
              ;; into characters, so that a change of one character in
              ;; a sentence does not show as a change of the sentence.
              (when (zerop (skip-chars-forward "[:ascii:]" word-end))
                (forward-char 1))))
          (push (buffer-substring-no-properties token-start (point)) tokens)))
      (vconcat (nreverse tokens)))))

(defun git-proofread--slide (tokens changed)
  "Move each run of changed TOKENS as far forward as it can go.
CHANGED is a vector of flags, non-nil for each changed token of
TOKENS; it is modified.  A run moves forward by one token when its
first token is equal to the token after it, which keeps the rest of
the tokens a common subsequence."
  ;; Trimming the common end makes a run of added lines start with the
  ;; newline before them, highlighting the end of the line above.
  (let ((i 0)
        (n (length tokens)))
    (while (< i n)
      (if (not (aref changed i))
          (cl-incf i)
        (let ((end (or (cl-position nil changed :start i) n)))
          (if (and (< end n) (equal (aref tokens i) (aref tokens end)))
              (progn
                (aset changed i nil)
                (aset changed end t)
                (cl-incf i))
            (setq i end)))))
    changed))

(defun git-proofread--ranges (flags)
  "Return the indices of the non-nil elements of FLAGS, a vector, as ranges.
Each range is (FROM . TO) for the consecutive indices from FROM to TO,
excluding TO."
  (let ((ranges nil))
    (dotimes (i (length flags))
      (when (aref flags i)
        (if (and ranges (= (cdar ranges) i))
            (setcdr (car ranges) (1+ i))
          (push (cons i (1+ i)) ranges))))
    (nreverse ranges)))

(defun git-proofread--token-diff (a b)
  "Return the tokens of A and B that are not in a longest common subsequence.
A and B are vectors of strings.  The value is (A-RANGES . B-RANGES),
ranges of indices as returned by `git-proofread--ranges'.  It is nil
when either side has more tokens than `git-proofread-refine-max-tokens'
between the tokens shared at the start and the end."
  (let* ((prefix (or (cl-mismatch a b :test #'equal) (length a)))
         (a-end (length a))
         (b-end (length b)))
    (while (and (> a-end prefix) (> b-end prefix)
                (equal (aref a (1- a-end)) (aref b (1- b-end))))
      (cl-decf a-end)
      (cl-decf b-end))
    (let ((n (- a-end prefix))
          (m (- b-end prefix)))
      (when (and (<= n git-proofread-refine-max-tokens)
                 (<= m git-proofread-refine-max-tokens))
        ;; Element (I, J) is the length of a longest common subsequence
        ;; of the middle parts of A from I and B from J.
        (let* ((width (1+ m))
               (table (make-vector (* (1+ n) width) 0))
               (a-changed (make-vector (length a) nil))
               (b-changed (make-vector (length b) nil))
               (i 0)
               (j 0))
          (cl-flet ((same (i j) (equal (aref a (+ prefix i)) (aref b (+ prefix j))))
                    (length-at (i j) (aref table (+ (* i width) j))))
            (cl-loop for i from (1- n) downto 0 do
                     (cl-loop for j from (1- m) downto 0 do
                              (aset table (+ (* i width) j)
                                    (if (same i j)
                                        (1+ (length-at (1+ i) (1+ j)))
                                      (max (length-at (1+ i) j)
                                           (length-at i (1+ j)))))))
            (while (or (< i n) (< j m))
              (cond
               ((and (< i n) (< j m) (same i j))
                (cl-incf i)
                (cl-incf j))
               ((and (< i n)
                     (or (= j m)
                         (>= (length-at (1+ i) j) (length-at i (1+ j)))))
                (aset a-changed (+ prefix i) t)
                (cl-incf i))
               (t
                (aset b-changed (+ prefix j) t)
                (cl-incf j)))))
          (cons (git-proofread--ranges (git-proofread--slide a a-changed))
                (git-proofread--ranges (git-proofread--slide b b-changed))))))))

(defun git-proofread--changed-chars (a b)
  "Return the characters of the tokens of A and B not in their common part.
A and B are vectors of tokens as returned by `git-proofread--tokenize'.
The value is (A-RANGES . B-RANGES), each a list of (FROM . TO) offsets
of characters from the start of the first token, excluding TO.  It is
nil when `git-proofread--token-diff' gives nil."
  (cl-flet ((chars (tokens ranges)
              (let ((offsets (make-vector (1+ (length tokens)) 0)))
                (dotimes (i (length tokens))
                  (aset offsets (1+ i) (+ (aref offsets i) (length (aref tokens i)))))
                (mapcar (lambda (range)
                          (cons (aref offsets (car range)) (aref offsets (cdr range))))
                        ranges))))
    (when-let* ((ranges (git-proofread--token-diff a b)))
      (cons (chars a (car ranges)) (chars b (cdr ranges))))))

(defun git-proofread--add-refinements (start ranges face)
  "Highlight RANGES of characters from START in the current buffer with FACE.
RANGES is a list of (FROM . TO) offsets from START, excluding TO."
  (pcase-dolist (`(,from . ,to) ranges)
    (let ((overlay (make-overlay (+ start from) (+ start to))))
      (overlay-put overlay 'git-proofread t)
      (overlay-put overlay 'face face)
      (overlay-put overlay 'priority git-proofread--refine-priority))))

;;;; Mapping lines between the sides

;; The two sides are aligned row by row: a hunk takes as many rows on
;; both sides as it has lines on its longer side, the fillers making up
;; the rest.  Rows count from 0 at the top of the buffer.

(defun git-proofread--filler-before (hunks side line)
  "Return the number of filler rows shown before LINE on SIDE of HUNKS."
  (let ((hunk (cl-find-if (lambda (hunk)
                            (= (+ (git-proofread--hunk-start hunk side)
                                  (git-proofread--hunk-count hunk side))
                               line))
                          hunks)))
    (if hunk (git-proofread--hunk-missing hunk side) 0)))

(defun git-proofread--line-row (hunks side line)
  "Return the row of LINE on SIDE of HUNKS."
  (+ (1- line)
     (cl-loop for hunk in hunks
              when (<= (+ (git-proofread--hunk-start hunk side)
                          (git-proofread--hunk-count hunk side))
                       line)
              sum (git-proofread--hunk-missing hunk side))))

(defun git-proofread--row-line (hunks side row)
  "Return (LINE . SKIP) for ROW on SIDE of HUNKS.
LINE is the first line at or after ROW, and SKIP is how many of the
filler rows before LINE are above ROW."
  (let ((offset 0)
        (line nil))
    (cl-dolist (hunk hunks)
      (let ((after (+ (git-proofread--hunk-start hunk side)
                      (git-proofread--hunk-count hunk side)))
            (missing (git-proofread--hunk-missing hunk side)))
        (unless (zerop missing)
          (cond
           ((< row (+ after -1 offset))
            (setq line (+ row (- offset) 1))
            (cl-return))
           ((<= row (+ after -1 offset missing))
            (setq line after)
            (cl-return))
           (t
            (cl-incf offset missing))))))
    (unless line
      (setq line (+ row (- offset) 1)))
    (cons line (- row (- (git-proofread--line-row hunks side line)
                         (git-proofread--filler-before hunks side line))))))

(defun git-proofread--clamp-line (hunks side line top height)
  "Return the line on SIDE of HUNKS nearest to LINE shown from row TOP.
A line is shown if its row is one of the HEIGHT rows from TOP."
  (let ((bottom (+ top height -1)))
    (cond
     ((< (git-proofread--line-row hunks side line) top)
      (car (git-proofread--row-line hunks side top)))
     ((> (git-proofread--line-row hunks side line) bottom)
      (let ((last (car (git-proofread--row-line hunks side bottom))))
        (if (and (> (git-proofread--line-row hunks side last) bottom) (> last 1))
            (1- last)
          last)))
     (t line))))

(defun git-proofread--other-side (side)
  "Return the side opposite to SIDE."
  (if (eq side 'base) 'work 'base))

(defun git-proofread--map-line (hunks side line)
  "Return the line on the other side of HUNKS facing LINE on SIDE."
  (car (git-proofread--row-line hunks (git-proofread--other-side side)
                                (git-proofread--line-row hunks side line))))

;;;; Sessions

(defconst git-proofread--buffer-settings
  '(;; A wrapped line takes more rows on one side only.
    (truncate-lines . t)
    ;; A margin makes redisplay scroll the other window by itself when
    ;; its point is kept at an edge.
    (scroll-margin . 0))
  "Variables set in both buffers during a comparison, with their values.")

(cl-defstruct git-proofread-session
  "The state shared by the two buffers of a comparison.
HUNKS-TICK is the `buffer-chars-modified-tick' of the working buffer
when HUNKS were computed.
WINDOW-CONFIG is the window configuration to restore when it ends.
BASE-WINDOW and WORK-WINDOW are the windows it was shown in.
SAVED-SETTINGS has (VARIABLE LOCAL . VALUE) for each variable of
`git-proofread--buffer-settings' in the working buffer before it,
LOCAL meaning it had a local value.
BASE-VIEW and WORK-VIEW are the views of the two windows, as returned
by `git-proofread--window-view', when they were last kept in step.
FACING is (SIDE POINT . LINE): the other window's point was last put
on LINE, unless out of view, for POINT on SIDE.
REFINED maps (BASE-TEXT . WORK-TEXT) of each hunk changing lines to its
changed characters, as returned by `git-proofread--changed-chars'.
TIMER is the idle timer to update the hunks after an edit, if any."
  base-buffer work-buffer hunks hunks-tick window-config base-window work-window
  saved-settings base-view work-view facing refined timer)

(defvar-local git-proofread--session nil
  "The `git-proofread-session' the current buffer belongs to.")

(defvar-keymap git-proofread-command-map
  :doc "Keymap of the commands of a comparison.
Its keys work as they are in the read-only base buffer.  To use them in
the working buffer, bind this keymap to a prefix key in
`git-proofread-mode-map'.  With `repeat-mode', its keys can then be
repeated without the prefix."
  :repeat (:exit (git-proofread-quit))
  "n" #'git-proofread-next-hunk
  "p" #'git-proofread-previous-hunk
  "r" #'git-proofread-revert-hunk
  "g" #'git-proofread-refresh
  "q" #'git-proofread-quit)

(defvar-keymap git-proofread-mode-map
  :doc "Keymap of `git-proofread-mode'.
It binds no keys, so as not to hide the keys of other modes.  To use
`git-proofread-command-map' under \\`C-c p', add:

  (keymap-set git-proofread-mode-map \"C-c p\" git-proofread-command-map)")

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

(defun git-proofread--side-buffer (session side)
  "Return the buffer of SESSION on SIDE."
  (if (eq side 'base)
      (git-proofread-session-base-buffer session)
    (git-proofread-session-work-buffer session)))

(defun git-proofread--side-window (session side)
  "Return the window of SESSION on SIDE."
  (if (eq side 'base)
      (git-proofread-session-base-window session)
    (git-proofread-session-work-window session)))

(defun git-proofread--windows-live-p (session)
  "Return non-nil if the windows of SESSION still show its buffers."
  (cl-every (lambda (side)
              (let ((window (git-proofread--side-window session side)))
                (and (window-live-p window)
                     (eq (window-buffer window)
                         (git-proofread--side-buffer session side)))))
            '(base work)))

(defun git-proofread--side (session)
  "Return the side of SESSION shown in the current buffer: `base' or `work'."
  (if (eq (current-buffer) (git-proofread-session-base-buffer session))
      'base
    'work))

(defun git-proofread--compute (session)
  "Compute the hunks of SESSION from the current buffer contents."
  (let ((work-buffer (git-proofread-session-work-buffer session)))
    (setf (git-proofread-session-hunks session)
          (git-proofread--diff-buffers
           (git-proofread-session-base-buffer session) work-buffer)
          (git-proofread-session-hunks-tick session)
          (buffer-chars-modified-tick work-buffer)
          ;; The line it keeps is of the old hunks.
          (git-proofread-session-facing session) nil)))

(defun git-proofread--update (session)
  "Compute and highlight the hunks of SESSION again."
  (git-proofread--compute session)
  (git-proofread--highlight session))

(defun git-proofread--highlight (session)
  "Highlight the hunks of SESSION in both of its buffers."
  (let ((hunks (git-proofread-session-hunks session)))
    (with-current-buffer (git-proofread-session-base-buffer session)
      (git-proofread--highlight-side hunks 'base 'git-proofread-removed))
    (with-current-buffer (git-proofread-session-work-buffer session)
      (git-proofread--highlight-side hunks 'work 'git-proofread-added))
    (git-proofread--refine session)))

(defun git-proofread--refine (session)
  "Highlight the changed tokens in the hunks of SESSION changing lines.
The results for hunks whose text has not changed are reused."
  (let ((old (git-proofread-session-refined session))
        (new (make-hash-table :test #'equal)))
    (cl-flet ((in-side (side function &rest args)
                (with-current-buffer (git-proofread--side-buffer session side)
                  (save-restriction
                    (widen)
                    (apply function args)))))
      (dolist (hunk (git-proofread-session-hunks session))
        (unless (or (zerop (git-proofread-hunk-base-count hunk))
                    (zerop (git-proofread-hunk-work-count hunk)))
          (pcase-let*
              ((`(,base-start . ,base-end)
                (in-side 'base #'git-proofread--hunk-region hunk 'base))
               (`(,work-start . ,work-end)
                (in-side 'work #'git-proofread--hunk-region hunk 'work))
               (key (cons (in-side 'base #'buffer-substring-no-properties
                                   base-start base-end)
                          (in-side 'work #'buffer-substring-no-properties
                                   work-start work-end)))
               (chars (or (gethash key new)
                          (and old (gethash key old))
                          (git-proofread--changed-chars
                           (in-side 'base #'git-proofread--tokenize base-start base-end)
                           (in-side 'work #'git-proofread--tokenize work-start work-end))
                          ;; A hunk with too many tokens is kept as having
                          ;; none changed, so that it is not tried again.
                          '(nil))))
            (puthash key chars new)
            (in-side 'base #'git-proofread--add-refinements
                     base-start (car chars) 'git-proofread-refine-removed)
            (in-side 'work #'git-proofread--add-refinements
                     work-start (cdr chars) 'git-proofread-refine-added)))))
    (setf (git-proofread-session-refined session) new)))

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
                        :saved-settings
                        (with-current-buffer work-buffer
                          (mapcar (lambda (setting)
                                    (let ((variable (car setting)))
                                      (cons variable
                                            (cons (local-variable-p variable)
                                                  (symbol-value variable)))))
                                  git-proofread--buffer-settings)))))
          (git-proofread--compute session)
          (git-proofread--show session)
          (dolist (buffer (list base-buffer work-buffer))
            (with-current-buffer buffer
              (setq git-proofread--session session)
              (add-hook 'kill-buffer-hook #'git-proofread--abandon nil t)
              (add-hook 'change-major-mode-hook #'git-proofread--abandon nil t)
              (add-hook 'post-command-hook #'git-proofread--post-command nil t)
              (add-hook 'window-scroll-functions #'git-proofread--window-scrolled nil t)
              (pcase-dolist (`(,variable . ,value) git-proofread--buffer-settings)
                (set (make-local-variable variable) value))
              (git-proofread-mode 1)))
          (with-current-buffer work-buffer
            (add-hook 'after-change-functions #'git-proofread--after-change nil t))
          (with-current-buffer base-buffer
            (use-local-map (make-composed-keymap git-proofread-command-map
                                                 (current-local-map))))
          (git-proofread--highlight session)
          (git-proofread--sync session 'work)
          (setq done t))
      (unless done
        (set-window-configuration window-config)
        (kill-buffer base-buffer)))))

(defun git-proofread--teardown (session &optional busy)
  "End SESSION, removing its overlays and killing its base buffer.
BUSY is a buffer of SESSION that is being killed or is changing its
major mode."
  (let ((base-buffer (git-proofread-session-base-buffer session)))
    (when-let* ((timer (git-proofread-session-timer session)))
      (cancel-timer timer))
    (dolist (buffer (list base-buffer (git-proofread-session-work-buffer session)))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (when (eq git-proofread--session session)
            ;; Cleared first so that turning off the mode does not come
            ;; back here.
            (setq git-proofread--session nil)
            (remove-hook 'kill-buffer-hook #'git-proofread--abandon t)
            (remove-hook 'change-major-mode-hook #'git-proofread--abandon t)
            (remove-hook 'post-command-hook #'git-proofread--post-command t)
            (remove-hook 'window-scroll-functions #'git-proofread--window-scrolled t)
            (git-proofread--delete-overlays)
            (when (eq buffer (git-proofread-session-work-buffer session))
              (remove-hook 'after-change-functions #'git-proofread--after-change t)
              (pcase-dolist (`(,variable ,local . ,value)
                             (git-proofread-session-saved-settings session))
                (if local
                    (set variable value)
                  (kill-local-variable variable))))
            (git-proofread-mode -1)))))
    (when (buffer-live-p base-buffer)
      (if (eq base-buffer busy)
          ;; Killing it from `change-major-mode-hook' would make the
          ;; new major mode run in whatever buffer becomes current.
          (run-at-time 0 nil #'kill-buffer base-buffer)
        (kill-buffer base-buffer)))))

(defun git-proofread--windows-unchanged-p (session)
  "Return non-nil if SESSION's frame still has only the windows it made."
  (let ((frame (window-frame (git-proofread-session-work-window session))))
    (and (git-proofread--windows-live-p session)
         (eq frame (window-configuration-frame
                    (git-proofread-session-window-config session)))
         (= (length (window-list frame 'nomini)) 2))))

;;;; Keeping the windows in step

(defun git-proofread--window-view (window)
  "Return (START . VSCROLL) of WINDOW, VSCROLL in pixels."
  (cons (window-start window) (window-vscroll window t)))

(defun git-proofread--record-views (session)
  "Record the current views of SESSION's windows."
  (setf (git-proofread-session-base-view session)
        (git-proofread--window-view (git-proofread-session-base-window session))
        (git-proofread-session-work-view session)
        (git-proofread--window-view (git-proofread-session-work-window session))))

(defun git-proofread--top-row (session side)
  "Return the row at the top of SESSION's window on SIDE."
  (let* ((hunks (git-proofread-session-hunks session))
         (window (git-proofread--side-window session side))
         (line (with-current-buffer (window-buffer window)
                 (line-number-at-pos (window-start window) t))))
    (+ (- (git-proofread--line-row hunks side line)
          (git-proofread--filler-before hunks side line))
       (round (window-vscroll window t) (window-default-line-height window)))))

(defun git-proofread--scroll-to-row (session side row)
  "Scroll SESSION's window on SIDE so that ROW is at its top.
Part of a filler can only be scrolled off on graphical displays.  The
top moves down when a filler would otherwise fill the whole window."
  (pcase-let* ((window (git-proofread--side-window session side))
               (hunks (git-proofread-session-hunks session))
               (`(,line . ,skip) (git-proofread--row-line hunks side row))
               (filler (git-proofread--filler-before hunks side line))
               (height (window-body-height window)))
    (with-current-buffer (window-buffer window)
      ;; Past the last line of a file without a final newline, LINE
      ;; starts on that line.  Its row comes before the filler and holds
      ;; the only positions left to show, so it is not scrolled off.
      (unless (save-restriction
                (widen)
                (save-excursion
                  (goto-char (git-proofread--line-position line))
                  (bolp)))
        (setq line (1- line)
              skip 0
              filler 0))
      ;; Redisplay scrolls a window by itself when no text of the buffer
      ;; can be shown in it, which a filler as tall as it would cause.
      (cond
       ((display-graphic-p (window-frame window))
        (setq skip (max skip (- filler height -1))))
       ((and (>= filler height) (> line 1))
        (setq line (1- line)
              skip 0)))
      ;; A forced start would reset the vscroll in the next redisplay,
      ;; and an unforced one is kept only while point is in view.
      (set-window-start window (git-proofread--line-position line) t)
      (set-window-vscroll window (* skip (window-default-line-height window)) t)
      (let* ((line (line-number-at-pos (window-point window) t))
             (shown (git-proofread--clamp-line
                     hunks side line (git-proofread--top-row session side) height)))
        (unless (= shown line)
          (set-window-point window (git-proofread--line-position shown)))))))

(defun git-proofread--sync-point (session side)
  "Move the point of SESSION's window opposite SIDE to face point.
If the facing line is out of view, point goes to the nearest line in
view instead, as redisplay would otherwise scroll the window."
  (let* ((hunks (git-proofread-session-hunks session))
         (other (git-proofread--other-side side))
         (window (git-proofread--side-window session other))
         (column (current-column))
         (facing (git-proofread-session-facing session))
         ;; Kept while point stays, so that it is not mapped again after
         ;; `git-proofread--goto-hunk' put it on the start of a hunk.
         (wanted (if (equal (list side (point)) (take 2 facing))
                     (cddr facing)
                   (git-proofread--map-line hunks side (line-number-at-pos nil t))))
         (line (git-proofread--clamp-line
                hunks other wanted
                (git-proofread--top-row session other)
                (window-body-height window))))
    (setf (git-proofread-session-facing session) (cons side (cons (point) wanted)))
    (with-current-buffer (git-proofread--side-buffer session other)
      (set-window-point window (save-excursion
                                 (goto-char (git-proofread--line-position line))
                                 (move-to-column column)
                                 (point))))))

(defun git-proofread--sync (session &optional source)
  "Keep the windows of SESSION in step with the one on SOURCE.
Without SOURCE, it is the side whose window scrolled since the last
call, the selected one if both did.  Point follows the selected
window unless the other one scrolled."
  (when (git-proofread--windows-live-p session)
    (let* ((selected (cl-find (selected-window) '(base work)
                              :key (lambda (side)
                                     (git-proofread--side-window session side))))
           (moved (cl-remove-if
                   (lambda (side)
                     (equal (git-proofread--window-view
                             (git-proofread--side-window session side))
                            (if (eq side 'base)
                                (git-proofread-session-base-view session)
                              (git-proofread-session-work-view session))))
                   '(base work)))
           (source (or source
                       (if (memq selected moved) selected (car moved)))))
      (when source
        (git-proofread--scroll-to-row session (git-proofread--other-side source)
                                      (git-proofread--top-row session source)))
      (when (and selected (memq source (list nil selected)))
        (with-current-buffer (git-proofread--side-buffer session selected)
          (git-proofread--sync-point session selected)))
      (git-proofread--record-views session))))

(defun git-proofread--post-command ()
  "Keep the windows in step after a command."
  (when git-proofread--session
    (git-proofread--sync git-proofread--session)))

(defun git-proofread--window-scrolled (window _start)
  "Keep the windows in step after redisplay scrolled WINDOW."
  (when (and git-proofread--session (eq window (selected-window)))
    (git-proofread--sync git-proofread--session)))

;;;; Updating after edits

(defun git-proofread--after-change (&rest _)
  "Update the hunks of the current buffer's session once idle."
  (let ((session git-proofread--session))
    (when (and session
               git-proofread-update-delay
               (not (git-proofread-session-timer session)))
      (setf (git-proofread-session-timer session)
            (run-with-idle-timer git-proofread-update-delay nil
                                 #'git-proofread--auto-update session)))))

(defun git-proofread--auto-update (session)
  "Update the hunks of SESSION if the working buffer changed since."
  (setf (git-proofread-session-timer session) nil)
  (unless (= (git-proofread-session-hunks-tick session)
             (buffer-chars-modified-tick
              (git-proofread-session-work-buffer session)))
    ;; Timers do not save the match data, and the command being typed,
    ;; such as `query-replace', may still use it.
    (save-match-data
      (git-proofread--update session)
      (git-proofread--sync session
                           (if (eq (selected-window)
                                   (git-proofread-session-base-window session))
                               'base
                             'work)))))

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
    (git-proofread--update session)
    (git-proofread--sync session (git-proofread--side session))))

(defun git-proofread--goto-hunk (session hunk)
  "Move point to the start of HUNK in both buffers of SESSION.
A buffer narrowed to exclude the hunk is widened."
  (let ((side (git-proofread--side session)))
    (setf (git-proofread-session-facing session)
          (cons side (cons (git-proofread--line-position
                            (git-proofread--hunk-start hunk side))
                           (git-proofread--hunk-start
                            hunk (git-proofread--other-side side))))))
  (dolist (side '(base work))
    (let ((buffer (git-proofread--side-buffer session side)))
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

(defun git-proofread-revert-hunk ()
  "Replace the hunk at point in the working file with the base version."
  (interactive)
  (let* ((session (git-proofread--current-session))
         (base-buffer (git-proofread-session-base-buffer session))
         (work-buffer (git-proofread-session-work-buffer session)))
    ;; Line numbers of hunks computed before an edit would replace
    ;; lines unrelated to the hunk at point.
    (unless (= (git-proofread-session-hunks-tick session)
               (buffer-chars-modified-tick work-buffer))
      (git-proofread--update session))
    (let* ((hunk (or (git-proofread--hunk-at (git-proofread-session-hunks session)
                                             (git-proofread--side session)
                                             (line-number-at-pos nil t))
                     (user-error "No hunk at point")))
           (text (with-current-buffer base-buffer
                   (save-restriction
                     (widen)
                     (pcase-let ((`(,start . ,end)
                                  (git-proofread--hunk-region hunk 'base)))
                       (buffer-substring-no-properties start end))))))
      (with-current-buffer work-buffer
        (save-restriction
          (widen)
          (pcase-let ((`(,start . ,end) (git-proofread--hunk-region hunk 'work)))
            (save-excursion
              (goto-char start)
              (delete-region start end)
              (insert text))))))
    (git-proofread--update session)
    (git-proofread--sync session (git-proofread--side session))))

(provide 'git-proofread)
;;; git-proofread.el ends here
