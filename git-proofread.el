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

(defgroup git-proofread nil
  "Proofread git changes in a side-by-side diff."
  :group 'vc
  :prefix "git-proofread-")

(provide 'git-proofread)
;;; git-proofread.el ends here
