;;; early-init.el --- Distribution startup compatibility -*- lexical-binding: nil; -*-

;; Emacs 31 warns about distribution startup files that have not declared
;; their Lisp dialect yet. Keep other file and startup warnings visible.
(dolist (file '("asy-init.el" "cmake-init.el" "systemtap-init.el"))
  (add-to-list 'warning-inhibit-types
	       `(files missing-lexbind-cookie
		       ,(concat "/usr/share/emacs/site-lisp/site-start.d/" file))))
