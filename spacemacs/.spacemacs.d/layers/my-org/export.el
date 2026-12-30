;;; export.el --- my-org layer export for Spacemacs.  -*- lexical-binding: t -*-

;;; Commentary:

;; Export backends, LaTeX classes and Beamer filters.  Loaded from funcs.el and,
;; for async exports, from org-async-init.el.

;;; Code:

(defun my-org/beamer-bold (contents backend _info)
  (when (eq backend 'beamer)
    (replace-regexp-in-string "\\`\\\\[A-Za-z0-9]+" "\\\\textbf" contents)))

(defun my-org/beamer-structure (contents backend _info)
  (when (eq backend 'beamer)
    (replace-regexp-in-string "\\`\\\\[A-Za-z0-9]+" "\\\\structure" contents)))

(defun my-org//setup-export ()
  "Configure the export backends."
  (require 'ox-odt)
  (require 'ox-texinfo)
  (require 'ox-beamer)
  (require 'ox-extra)
  (require 'ox-html)
  (require 'ox-md)
  (require 'ox-typst)

  (ox-extras-activate '(ignore-headlines))
  (require 'ox-latex)

  (setq org-latex-src-block-backend 'minted)

  (setq org-latex-pdf-process
        '("latexmk -pdflatex='%latex -shell-escape -interaction nonstopmode' -pdf -output-directory=%o %f"))
  (setq org-latex-table-caption-above nil)
  (setq org-html-table-caption-above nil)

  (setq org-export-async-init-file "~/.spacemacs.d/layers/my-org/org-async-init.el")

  (add-to-list 'org-latex-classes
               '("koma-article"
                 "\\documentclass{scrartcl}"
                 ("\\section{%s}" . "\\section*{%s}")
                 ("\\subsection{%s}" . "\\subsection*{%s}")
                 ("\\subsubsection{%s}" . "\\subsubsection*{%s}")
                 ("\\paragraph{%s}" . "\\paragraph*{%s}")
                 ("\\subparagraph{%s}" . "\\subparagraph*{%s}")))

  (add-to-list 'org-latex-classes
               '("koma-report"
                 "\\documentclass{scrreprt}"
                 ("\\section{%s}" . "\\section*{%s}")
                 ("\\subsection{%s}" . "\\subsection*{%s}")
                 ("\\subsubsection{%s}" . "\\subsubsection*{%s}")
                 ("\\paragraph{%s}" . "\\paragraph*{%s}")
                 ("\\subparagraph{%s}" . "\\subparagraph*{%s}")))

  (add-to-list 'org-export-filter-bold-functions 'my-org/beamer-bold)
  (add-to-list 'org-export-filter-strike-through-functions 'my-org/beamer-structure))
