;;; -*- lexical-binding: t; -*-

(use-package time-zones
  :vc (:url "https://github.com/xenodium/time-zones"))

(use-package org-social
  :ensure t
  :config ;;
  (setq org-social-file "~/Projects/lukaszkorecki/sites/web/korecki.me/social.org")
  (setq org-social-relay "https://relay.org-social.org/")
  (setq org-social-my-public-url "https://korecki.me/social.org"))

(provide 'lk/apps)
