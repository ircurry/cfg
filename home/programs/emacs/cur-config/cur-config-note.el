;;; cur-config-note.el --- Emacs Note Taking Configuration -*- lexical-binding: t -*-
;;; Commentary:
;;; Code:

(use-package denote
  :after (dired)
  :hook
  (dired-mode . denote-dired-mode)
  ;; TODO dont know how dired and denote will interact yet
  ;; :bind 
  ;; ( :map dired-mode-map
  ;;   ("C-c C-d C-i" . denote-dired-link-marked-notes)
  ;;   ("C-c C-d C-r" . denote-dired-rename-files)
  ;;   ("C-c C-d C-k" . denote-dired-rename-marked-files-with-keywords)
  ;;   ("C-c C-d C-R" . denote-dired-rename-marked-files-using-front-matter))
  )

(use-package denote
  :after (text-mode)
  :hook
  (text-mode . denote-fontify-links-mode))

(use-package denote
  :bind
  ( :map cur/note-map
    ("n" . denote)
    ("d" . denote-dired)
    ("s" . denote-grep)
    ("i" . denote-link)
    ("l" . denote-link-open-at-point)
    ;; ("L" . denote-add-links) ; adding links in bulk defeats the purpose of having meaningful links
    ("b" . denote-backlinks) ; still a little on the fence about this one
    ("Q" . denote-query-contents-link)
    ("q" . denote-query-filenames-link)
    ("r" . denote-rename-file)
    ("R" . denote-rename-file-using-front-matter)
    ("k" . denote-rename-file-keywords)
    ("f" . denote-open-or-create))
  :config
  (setq denote-file-type 'text)
  (setq denote-directory (expand-file-name "~/dox/notes/")) ; Fix this to be in my documents directory with xdg
  (setq denote-save-buffers nil)
  (setq denote-known-keywords 
	'(;; Semantic Tags
	  "wip"
	  "volt"
	  "meta"
	  ;; Content Tags
	  ))
  (setq denote-infer-keywords t)
  (setq denote-sort-keywords t)
  (setq denote-prompts '(title keywords))
  (setq denote-excluded-directories-regexp nil)
  (setq denote-keywords-to-not-infer-regexp nil)
  (setq denote-rename-confirmations '(rewrite-front-matter modify-file-name))
  (denote-rename-buffer-mode 1))

(provide 'cur-config-note)
