;;; funcs.el --- my-org-roam layer functions file for Spacemacs.  -*- lexical-binding: t -*-

(defun my-org-roam/doi-to-zotero (doi)
  "Fetch BibTeX for DOI and append to zotero.bib, opening the file at the new entry."
  (interactive "sDOI: ")
  (require 'biblio-doi)               ; not autoloaded
  (biblio-doi-forward-bibtex
   doi
   (lambda (bibtex)
     (let ((bib-file (expand-file-name my-org-roam-bibliography)))
       (with-current-buffer (find-file-noselect bib-file)
         (goto-char (point-max))
         (insert "\n" bibtex)
         (save-buffer))
       (find-file bib-file)
       (goto-char (point-max))
       (search-backward "@" nil t)
       (message "Entry appended - adjust citekey to authorYYYY, then M-x citar-refresh")))))
