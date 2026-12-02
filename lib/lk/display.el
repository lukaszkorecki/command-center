;;; -*- lexical-binding: t -*-
;;; display.el --- Display configuration: frames, fonts, colors, window management
;;; Commentary:
;;; Configures the visual appearance of Emacs including fonts, frame settings,
;;; theme, window management, and custom display functions.
(require 'transient)

;;; Code:
(setq switch-to-buffer-obey-display-actions t)
(blink-cursor-mode t)
(setq tool-bar-mode nil)
(setq warning-minimum-level :error)
(setq ring-bell-function 'ignore)

(setq default-frame-alist
      '((vertical-scroll-bars . nil)
        (horizontal-scroll-bars . nil)
        (ns-appearance . dark)
        (ns-transparent-titlebar . t)
        (alpha-background . 50)))
(setq echo-keystrokes 0.1 use-dialog-box nil visible-bell nil)
(setq frame-inhibit-implied-resize t)
(setq pixel-scroll-precision-mode t)

(setq-default indicate-empty-lines nil)
(setq-default indicate-buffer-boundaries 'left)

(use-package nerd-icons
  :ensure t
  :custom
   (nerd-icons-font-family "OpenMono Nerd"))

(use-package nerd-icons-ibuffer
  :ensure t
  :hook (ibuffer-mode . nerd-icons-ibuffer-mode))

(use-package nerd-icons-dired
  :ensure t
  :hook
  (dired-mode . nerd-icons-dired-mode))

(use-package nerd-icons-completion
  :ensure t
  :config
  (nerd-icons-completion-mode))

(defun lk/set-frame-font-size (height)
  (interactive "nFont size: ")
  (let* ((frame (selected-frame)))
    (set-face-attribute 'default nil
                        :height height)
    (set-frame-font (font-spec :height height) t `(,frame))))

(defvar lk/font-size-regular 120 "Regular font size.")
(defvar lk/font-size-xl 170 "eXtra Large font size.")

(defun lk/set-font (name)
  (interactive)
  (when (display-graphic-p)
    (set-face-attribute 'default nil
                        :family name
                        :height lk/font-size-regular)))

(defun lk/standard-font ()
  (interactive)
  (lk/set-frame-font-size lk/font-size-regular))

(defun lk/screen-sharing-font ()
  (interactive)
  (lk/set-frame-font-size lk/font-size-xl))

(defun on-after-init ()
  (lk/set-font "OpenMono Nerd")
  (unless (display-graphic-p (selected-frame))
    (set-face-background 'default "unspecified-bg" (selected-frame))))

(add-hook 'window-setup-hook 'on-after-init)

;; yes/no -> y/n
(defalias 'yes-or-no-p 'y-or-n-p)
(setq confirm-kill-emacs 'y-or-n-p)
(setopt use-short-answers t)
;; turn off splash screen
(setq inhibit-startup-message t)

;; turn off the bell
(setq ring-bell-function 'ignore)

;; show buffer file name in title bar
(setq frame-title-format
      '((:eval
         (if (buffer-file-name)
             (abbreviate-file-name (buffer-file-name))
           "%b"))))

;; turn off initial scratch buffer message
(setq initial-scratch-message "")

;; always match parens
(show-paren-mode t)
(setq show-paren-delay 0)

(use-package unicode-fonts :ensure t :config (unicode-fonts-setup))

;; custom transient-back window management thing - transpose/rotate/flip/flop/resize

(use-package transient :ensure t)
(require 'transient)

(defun lk/absolute-resize-window (width)
  "Set the window's size to 80 (or prefix arg WIDTH) columns wide."
  (interactive "P")
  (enlarge-window (- (or width 80) (window-width)) 'horizontal))

(defun lk/proportionally-resize-window (percentage)
  "Set the window's size to percentage of the frame's width."
  (interactive "P")
  (let* ((frame-width (frame-width))
         (current-window-width (window-width))
         (desired-window-width (round (* frame-width percentage)))
         (resize-amount (- desired-window-width current-window-width)))
    (window-resize nil resize-amount t)))

(defun lk/absolute-resize-window-height (height)
  "Set the window's size to 20 (or prefix arg HEIGHT) lines tall."
  (interactive "P")
  (enlarge-window (- (or height 20) (window-height)) 'vertical))

(defun lk/proportionally-resize-window-height (percentage)
  "Set the window's size to percentage of the frame's height."
  (interactive "P")
  (let* ((frame-height (frame-height))
         (current-window-height (window-height))
         (desired-window-height (round (* frame-height percentage)))
         (resize-amount
          (- desired-window-height current-window-height)))
    (window-resize nil resize-amount nil)))

;; preset functions:
(defun lk/resize-window-33pct ()
  (interactive)
  (lk/proportionally-resize-window 0.33))

(defun lk/resize-window-50pct ()
  (interactive)
  (lk/proportionally-resize-window 0.50))

(defun lk/resize-window-75pct ()
  (interactive)
  (lk/proportionally-resize-window 0.75))

(defun lk/resize-window-81chars ()
  (interactive)
  (lk/absolute-resize-window 81))

(defun lk/resize-window-121chars ()
  (interactive)
  (lk/absolute-resize-window 121))

(defun lk/resize-window-16pct-height ()
  (interactive)
  (lk/proportionally-resize-window-height 0.16))

(defun lk/resize-window-33pct-height ()
  (interactive)
  (lk/proportionally-resize-window-height 0.33))

(defun lk/resize-window-50pct-height ()
  (interactive)
  (lk/proportionally-resize-window-height 0.50))

;; frame (the macOS app window) placement/resizing - all values are fractions of
;; the monitor's work area, so the dock/menu bar are accounted for

(defun lk/frame-place (x-pct y-pct width-pct height-pct)
  "Place the selected frame within its monitor's work area.
X-PCT and Y-PCT are the top-left corner, WIDTH-PCT and HEIGHT-PCT the
size - all as fractions (0.0-1.0) of the work area."
  (let* ((frame (selected-frame))
         (area (frame-monitor-workarea frame))
         (area-x (nth 0 area))
         (area-y (nth 1 area))
         (area-width (nth 2 area))
         (area-height (nth 3 area)))
    (when (frame-parameter frame 'fullscreen)
      (set-frame-parameter frame 'fullscreen nil))
    (set-frame-size frame
                    (round (* area-width width-pct))
                    (round (* area-height height-pct))
                    t)
    (set-frame-position frame
                        (+ area-x (round (* area-width x-pct)))
                        (+ area-y (round (* area-height y-pct))))))

(defun lk/frame-left-half ()
  (interactive)
  (lk/frame-place 0.0 0.0 0.5 1.0))

(defun lk/frame-right-half ()
  (interactive)
  (lk/frame-place 0.5 0.0 0.5 1.0))

(defun lk/frame-left-66pct ()
  "Left two thirds - leaves a Rectangle.app 1/3 slot free on the right."
  (interactive)
  (lk/frame-place 0.0 0.0 0.66 1.0))

(defun lk/frame-left-75pct ()
  (interactive)
  (lk/frame-place 0.0 0.0 0.75 1.0))

(use-package transpose-frame
  :ensure t
  :config (require 'transient)
  (transient-define-prefix lk/window-mgr
    ()
    "Shortcuts for moving windows/frames around"
    [["Frame (app window)"
      ("!" "Toggle maximized" toggle-frame-maximized)
      ("*" "Toggle fullscreen" toggle-frame-fullscreen)
      ("<" "Left half" lk/frame-left-half)
      (">" "Right half" lk/frame-right-half)
      ("l" "Left 2/3" lk/frame-left-66pct)
      ("L" "Left 3/4" lk/frame-left-75pct)
      ]

     ["Window Management"
      ("t" "Transpose" transpose-frame)
      ("r" "Rotate" rotate-frame)
      ("f" "Flip" flip-frame)
      ("F" "Flop" flop-frame)
      ]

     ["Resize Window Width"
      ("3" "33%"  lk/resize-window-33pct)
      ("5" "50%" lk/resize-window-50pct)
      ("7" "75%" lk/resize-window-75pct)
      ("8" "81 chars" lk/resize-window-81chars)
      ("1" "121 chars" lk/resize-window-121chars)
      ]

     ["Resize Window Height"
      ("@" "16%" lk/resize-window-16pct-height)
      ("#" "33%"  lk/resize-window-33pct-height)
      ("%" "50%" lk/resize-window-50pct-height)
      ]])

  (define-key global-map (kbd "C-c t") 'lk/window-mgr))

(use-package ace-window
  :ensure t
  :config ;
  (setq aw-keys '(?q ?w ?e ?r ?t ?y ?u ?i ?o))
  (setq aw-ignore-current nil)
  (setq aw-dispatch-always t)
  (setq aw-minibuffer-flag t)
  (set-face-foreground 'aw-background-face "gray70")
  (ace-window-display-mode t)
  :hook (term-mode .
                   (lambda ()
                     (define-key term-raw-map (kbd "M-o") 'ace-window)
                     (define-key term-raw-map (kbd "H-o") 'ace-window)))
  :bind ( "H-o" . ace-window)
  ("M-o" . ace-window))

;; Window and buffer management
(global-set-key (kbd "C-x |") 'split-window-horizontally)
(global-set-key (kbd "C-x -") 'split-window-vertically)
(global-set-key (kbd "H-`") 'ns-next-frame)

(use-package ibuffer-project :ensure t)

(defun lk/ibuffer-toggle-never-show ()
  "Clear the list of never show predicates."
  (interactive)
  (if ibuffer-never-show-predicates
      (setq ibuffer-never-show-predicates nil)
    (setq ibuffer-never-show-predicates
          '("^\\*Messages"
            "^\\*Warnings"
            "^\\*Help\\*"
            "^\\*Apropos"
            "*Completions*"
            "^\\*cider-"
            "^\\*nrepl-"
            "*Async-native-compile-log*"
            "^magit"
            "^\\*EGLOT")))
  (ibuffer-update nil t))

(use-package ibuffer
  :after (ibuffer-project)
  :bind (("C-x C-b" . ibuffer)
         :map ibuffer-mode-map
         ("C-c C-t" . lk/ibuffer-toggle-never-show))
  :init (add-hook 'ibuffer-hook
                  (lambda ()
                    (setq ibuffer-filter-groups
                          (ibuffer-project-generate-filter-groups))
                    (unless (eq ibuffer-sorting-mode 'project-file-relative)
                      (ibuffer-do-sort-by-project-file-relative))))

  (setq ibuffer-formats
        '((mark
           modified
           read-only
           " "
           (name 18 18 :left :elide)
           " "
           " "
           (mode 16 16 :left :elide)
           " "
           filename-and-process
           " "
           project-file-relative))))

(use-package modus-themes
  :ensure t
  :init (load-theme 'modus-operandi t))

(provide 'lk/display)
;;; display.el ends here
