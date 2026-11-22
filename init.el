;;; init.el --- Load personal configuration -*- lexical-binding: nil; -*-

(setq config-dir (file-name-directory
                  (file-truename (or load-file-name (buffer-file-name)))))

(add-to-list 'load-path config-dir)

(add-hook 'after-init-hook
          `(lambda ()
             (require 'org)
             (require 'ox-beamer)
             ;; load up the starter kit
             (org-babel-load-file (expand-file-name "emacs-config.org"
                                                    config-dir))))
