;;;  -*- lexical-binding: t; -*-
;;; c-family-setup.el -- Configurations for C-like languages
;;;

(add-hook 'c-ts-base-mode-hook
	  (=> (c-ts-mode-set-style 'k&r)
	      (filladapt-mode 1)))
