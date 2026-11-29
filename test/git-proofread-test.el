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

(ert-deftest git-proofread-test-feature ()
  (should (featurep 'git-proofread)))

(provide 'git-proofread-test)
;;; git-proofread-test.el ends here
