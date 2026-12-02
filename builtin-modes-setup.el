;;;  -*- lexical-binding: t; -*-
;;; builtin-modes-setup.el -- (Dis/En)ablement of builtin modes
;;;

(setopt
 ;; Disable the following enabled-by-default modes:
 blink-cursor-mode nil
 global-auto-revert-mode nil
 indent-tabs-mode nil
 menu-bar-mode nil
 scroll-bar-mode nil
 size-indication-mode nil
 tool-bar-mode nil
 tooltip-mode nil

 ;; Enable the following disabled-by-default modes:
 column-number-mode t
 display-battery-mode t
 electric-pair-mode t
 global-goto-address-mode t
 recentf-mode t
 repeat-mode t
 savehist-mode t
 show-paren-mode t)
