;;; -*- lexical-binding: t; -*-
;;; text-editing.el --- Text editing behavior and utilities
;;; Commentary:
;;; Configures general text editing behavior including indentation, whitespace handling,
;;; string manipulation, visual regexp, undo-tree, and multiple cursors.

;;; Code:

;; strip whitespace
(add-hook 'before-save-hook 'delete-trailing-whitespace )

;; add final newline automaticaly
(setq require-final-newline t)

;; M-q wrapping
(setq-default fill-column 90)
;; indenting
(setq-default indent-tabs-mode nil)
(setq-default tab-width 2)
(setq-default standard-indent 2)

(define-key global-map (kbd "RET") 'newline-and-indent)

(define-key global-map (kbd "C-c R") 'revert-buffer)

(defun lk/select-line ()
  "Select current line"
  (interactive)
  (end-of-line)
  (set-mark (line-beginning-position)))

(defun lk/join-lines ()
  (interactive)
  (next-line)
  (end-of-line)
  (join-line))

;; Disable certain commands
(put 'downcase-region 'disabled nil)
(put 'upcase-region 'disabled nil)
(put 'magit-clean 'disabled nil)

;; disable c-z which maps to minimize
(global-unset-key (kbd "C-z"))
(global-unset-key (kbd "C-x z"))
(global-unset-key (kbd "C-x C-z"))

(global-set-key (kbd "C-x =") 'indent-according-to-mode)
(global-set-key (kbd "C-x l") 'lk/select-line)
(global-set-key (kbd "C-x j") 'lk/join-lines)

;; Editing and general syntax highlighting

;; bind awkard M-[ & M-] to something better
(global-set-key (kbd "M-n") 'forward-paragraph)
(global-set-key (kbd "M-p") 'backward-paragraph)

;; override C-x C-o with a variant which:
;; deletes all blank lines and inserts a new one
(defun lk/reduce-blank-lines ()
  (interactive)
  (delete-blank-lines)
  (end-of-line)
  (insert-char "\n" 1))

(use-package visual-regexp
  :ensure t
  :init (global-set-key (kbd "C-x R") 'vr/replace)
  :bind (( "C-x R" . vr/replace)))

;; no backup files
(setq-default make-backup-files nil)
;; no lockfiles
(setq create-lockfiles nil)
;; autosaves
(make-directory "~/.emacs_autosave/" t)
(setq auto-save-file-name-transforms
      '((".*" "~/.emacs_autosave/" t)))

(use-package string-inflection :ensure t)

(require 'transient)
(transient-define-prefix lk/string-inflection
  ()
  "Inflect all the things"
  [["camelCase"
    ("l" "lowerCamelCase"  string-inflection-lower-camelcase)
    ("u" "UpperCamelCase"  string-inflection-camelcase)]
   ["snake_case/underscore"
    ("s" "snake_case"  string-inflection-snake-case)
    ("k" "SCREAMING_SNAKE_CASE"  string-inflection-upcase)]
   ["kebab-case" ("d" "kebab-case"  string-inflection-kebab-case)]])

(global-set-key (kbd "C-x c l") 'lk/string-inflection)

(defun lk/emoji-insert ()
  "Pick an emoji from nav's cache (populated by `nav emoji') and insert it."
  (interactive)
  (let* ((db (with-temp-buffer
               (insert-file-contents (expand-file-name "~/.config/nav/emoji.json"))
               (json-parse-buffer :object-type 'alist)))
         (cands (mapcar (lambda (e)
                          (cons (format "%s  %s" (car e) (alist-get 'slug (cdr e)))
                                (symbol-name (car e))))
                        db)))
    (insert (cdr (assoc (completing-read "Emoji: " cands nil t) cands)))))

(global-set-key (kbd "C-x c e") 'lk/emoji-insert)

(use-package undo-tree
  :ensure t
  :init (global-undo-tree-mode nil)
  :config (setq undo-tree-visualizer-timestamps t)
  (setq undo-tree-auto-save-history nil)
  :bind (("C-c u" . undo-tree-visualize)))

(put 'narrow-to-region 'disabled nil)


;; Source - https://stackoverflow.com/a/22116480
;; Posted by user2053036
;; Retrieved 2026-08-26, License - CC BY-SA 3.0

(defun lk/flyspell-learn-word ()
  (interactive)
  (let ((current-location (point))
         (word (flyspell-get-word)))
    (when (consp word)
      (flyspell-do-correct 'save nil (car word) current-location (cadr word) (caddr word) current-location))))


(use-package flyspell
  :ensure t
  :config (progn
            (transient-define-prefix lk/flyspell
              ()
              "Spell check actions"
              [("w" "Spell check/correct word" flyspell-correct-word-before-point)
               ("b" "Spellcheck/correct buffer" flyspell-buffer)
               ("l" "Learn word-at-point" lk/flyspell-learn-word)])

            (global-set-key (kbd "C-c f") 'lk/flyspell)))


(use-package which-key
  :ensure nil
  :init
  ;; Enable the built-in visual cheat-sheet
  (which-key-mode 1)
  :config
  (setq which-key-idle-delay 0.4)
  (setq which-key-popup-type 'side-window))



(provide 'lk/text-editing)
;;; text-editing.el ends here
