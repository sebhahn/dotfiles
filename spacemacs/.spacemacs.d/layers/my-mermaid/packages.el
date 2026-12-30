;;; packages.el --- my-mermaid layer packages file for Spacemacs.  -*- lexical-binding: t -*-
;;
;; Copyright (c) 2012-2021 Sylvain Benner & Contributors
;;
;; Author: Sebastian Hahn <sebastian.hahn@gmail.com>
;; URL: https://github.com/syl20bnr/spacemacs
;;
;; This file is not part of GNU Emacs.
;;
;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Code:

(defconst my-mermaid-packages
  '(ob-mermaid))

(defun my-mermaid/post-init-ob-mermaid ()
  ;; ob-mermaid is installed by the org layer (`org-enable-mermaid-support');
  ;; resolve the CLI when it loads.  Hard-coding a path breaks whenever the
  ;; node install moves; nil would also work (ob-mermaid falls back to
  ;; `executable-find' itself), but resolving here keeps the failure visible
  ;; in this file.
  (with-eval-after-load 'ob-mermaid
    (setq ob-mermaid-cli-path (executable-find "mmdc"))))
