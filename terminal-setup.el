;;;  -*- lexical-binding: t; -*-
;;; terminal-setup.el -- Setup for (multiple) terminals
;;;

;; Use the excellent `vterm' terminal emulator. Fetch it from Github
;; since it's not on `elpa' or `melpa'.
(use-package vterm
  :demand t
  :vc (:url "https://github.com/akermu/emacs-libvterm" :rev :newest)
  :config
  (setq vterm-timer-delay nil
	vterm-max-scrollback 10000)
  (define-key vterm-mode-map (kbd "C-z") nil)
  (define-key vterm-mode-map (kbd "C-z C-z") #'vterm--self-insert))

;; The Elisp code below implements an interface to making and managing
;; terminal emulator buffers that I've called `terminal-session'.

;; Since we're using `vterm' as our terminal emulator, we'll have the
;; string "*vterm* " prefix the names of our terminal session buffers:

(setq terminal-session/terminal-emulator-name
      vterm-buffer-name

      terminal-session/buffer-name-prefix
      (concat terminal-session/terminal-emulator-name " "))

;; We'll also hook into the functionality of the `vterm-other-window'
;; function:

(defalias 'terminal-session/open-in-other-window #'vterm-other-window)

;; Below are some helper functions that will be used in the
;; definitions of the key-bound `terminal-session/*' functions:

(defun collapse-tilde (path)
  "Un-expand the `~' character in a path, i.e. `string-replace' the full
home directory path with a `~/'."
  (string-replace (expand-file-name "~/") "~/" path))

(defmacro projectify (body)
  "If we're in a project, set the current working directory to the root
directory of that project. This \"projectifies\" the BODY by making it
think it's in the root of the project (if there is a project), which
causes functions that look out from the current directory to have vision
over the whole project tree"
  `(let ((proj (project-current nil)))
     (let ((default-directory (if proj
				  (project-root proj)
				default-directory)))
       ,body)))

(defun cwd ()
  "Get the current working directory. Implemented as `pwd' with the
returned string's tilde collapsed."
  (let ((inhibit-message t))
     (mapconcat #'identity
		(cdr (split-string
		      (collapse-tilde (pwd))
		      " "))
		" ")))

(defun cwd-project ()
  "Get the current working directory, or the root directory of the
current project (in the case that we're in a project). Implemented as
`pwd' with the returned string's tilde collapsed."
  (let ((inhibit-message t))
    (projectify
     (mapconcat #'identity
		(cdr (split-string
		      (collapse-tilde (pwd))
		      " "))
		" "))))

(defun buffer-names-matching-regexp (regexp)
  "Return a list of buffers whose names match `regexp'."
  (require 'cl-lib)
  (cl-remove-if-not
   (lambda (buf-name)
     (string-match-p regexp buf-name))
   (mapcar #'buffer-name (buffer-list))))

(defun terminal-session/go (dir &optional force-new)
  "Go to a terminal session for the directory DIR. If a session already
exists for DIR, jump to it; else, create a new terminal session in DIR.
If FORCE-NEW is `t', then a new session will be created unconditionally
(even if one already exists for DIR).

In the case that DIR is subdirectory of a project, the following logic
applies:

- If a terminal session already exists for DIR, then jump to it. Else,
- If a terminal session already exists for the project root directory,
  then jump to that. Else,
- Create a new terminal session for the project root directory.
│
└──> (This raises the question of how to create a new terminal session
in DIR itself -- that is done by passing FORCE-NEW as `t'.)"
  (let ((default-directory dir)
	(session-buf-name
         (concat terminal-session/buffer-name-prefix dir)))
    (if (and (get-buffer session-buf-name) (not force-new))
	(pop-to-buffer session-buf-name)
      (let ((project-dir (cwd-project)))
	(if (and (not (equal dir project-dir))
		 (not force-new))
	    (let ((session-proj-buf-name
                   (concat terminal-session/buffer-name-prefix project-dir)))
	      (if (get-buffer session-proj-buf-name)
		  (pop-to-buffer session-proj-buf-name)
		(projectify (terminal-session/open-in-other-window
                             session-proj-buf-name))))
	  (terminal-session/open-in-other-window
           session-buf-name))))))

(defun terminal-session/in-session-buffer-for-dir-p (dir)
  "Check whether we're currently in a terminal session buffer for the
directory DIR."
  (string-match
   (rx string-start
       (literal terminal-session/buffer-name-prefix)
       (literal (collapse-tilde dir))
       (optional " <"
		 (one-or-more digit)
		 ">"))
   (buffer-name (current-buffer))))

;; Now we reach the commands that will be keybound. These commands
;; enable the user to:
;; - create new sessions with descriptive names
;;   (`terminal-session/create-*')
;; - switch to existing sessions by way of a completing-read
;;   (`terminal-session/select')

(defun terminal-session/create-in-current-directory (arg)
  "Create or jump to a new terminal session in the current directory
(meaning, that from which this command was executed). If one already
exists there, then jump to it, else create a new session and name the
buffer after the current directory.

If a prefix argument is passed, then a new session will be created
unconditionally (even if one already exists for the current directory)."
  (interactive "P")
  (let ((current-directory (cwd)))
    (terminal-session/go current-directory
		      (or arg
			  (terminal-session/in-session-buffer-for-dir-p
			   current-directory)))))

(defun terminal-session/create-in-chosen-directory (arg)
  "Prompt for a directory in which to create a new, or jump to an
existing, terminal session.

If a prefix argument is passed, then a new session will be created
unconditionally."
  (interactive "P")
  (let ((dir (read-directory-name "Open a terminal in: ")))
    (if dir
        (terminal-session/go dir arg))))

(defun terminal-session/select (arg)
  "Provide a completion menu of all active terminal sessions (whose names
match the format used by `terminal-session/go'), and jump to the selected
candidate.

If a prefix argument is passed, then the jump will happen in the current
window, instead of popping to another window"
  (interactive "P")
  (let ((session-buffer-names (buffer-names-matching-regexp
			     (rx string-start
				 (literal terminal-session/buffer-name-prefix)
				 (one-or-more nonl)
				 (optional " <"
					   (one-or-more digit)
					   ">")))))
    (if (not session-buffer-names)
	(message "No terminal sessions to choose from.")
      (let ((buf-name (completing-read
		       "Select terminal session: " session-buffer-names)))
	(if arg
	    (switch-to-buffer buf-name)
	  (pop-to-buffer buf-name
			 #'display-buffer-use-least-recent-window))))))

(keybinds
 "C-z ,"   terminal-session/create-in-current-directory
 "C-z M-," terminal-session/create-in-chosen-directory
 "C-z C-," terminal-session/select)
