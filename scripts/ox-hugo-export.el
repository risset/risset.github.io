;;; ox-hugo-export.el --- Batch-export the Org sources to Hugo Markdown -*- lexical-binding: t; -*-

(require 'ox-hugo)

(let ((files (directory-files "org" t "\\.org\\'")))
  (unless files (error "No Org sources found under org/"))
  (dolist (file files)
    (message "ox-hugo: exporting %s" file)
    (with-current-buffer (find-file-noselect file)
      (org-hugo-export-wim-to-md :all-subtrees))))

(message "ox-hugo: export complete")

;;; ox-hugo-export.el ends here
