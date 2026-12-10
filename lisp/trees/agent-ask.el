;; -*- lexical-binding: t; -*-

(require 'agent-shell)
(require 'seq)

(defconst ns/agent-search-directory "~/code/agent-search/")

(defvar ns/staged-agent-shell nil
  "Agent search shell reserved for `ns/pickup-agent-shell'.")

(defun ns/stage-agent-shell ()
  "Start a fresh agent search session without displaying it."
  (unless (and (buffer-live-p ns/staged-agent-shell)
               (process-live-p (get-buffer-process ns/staged-agent-shell)))
    (let ((directory (expand-file-name ns/agent-search-directory)))
      (unless (file-directory-p directory)
        (user-error "Agent search directory does not exist: %s" directory))
      (let ((agent-shell-cwd-function (lambda () directory))
            (config (or (agent-shell--auto-preferred-config)
                        (user-error "Set a preferred agent for agent search"))))
        (setq ns/staged-agent-shell
          (agent-shell--new-shell :location directory :config config :no-display t))
        (bury-buffer ns/staged-agent-shell))))
  ns/staged-agent-shell)

(defun ns/agent-shell-unstaged-buffers (buffers)
  "Keep the reserved shell out of agent-shell's normal buffer selection."
  (delq ns/staged-agent-shell buffers))

(advice-add 'agent-shell-buffers :filter-return #'ns/agent-shell-unstaged-buffers)

(defun ns/pickup-agent-shell ()
  "Open a fresh agent search shell in a new window and stage its replacement."
  (interactive)
  (let* ((buffer (ns/stage-agent-shell))
         (window (or (split-window-sensibly (selected-window))
                     (let ((split-height-threshold 0)
                           (split-width-threshold 0))
                       (seq-some #'split-window-sensibly
                                 (window-list nil 'no-minibuffer)))
                     (user-error "No window on this frame has room to split for agent search"))))
    (select-window window)
    (switch-to-buffer buffer)
    (setq ns/staged-agent-shell nil)
    (run-at-time 0 nil #'ns/stage-agent-shell)))

(when (and (not noninteractive) (file-directory-p ns/agent-search-directory))
  (run-at-time 0 nil #'ns/stage-agent-shell))

(ns/bind "qq" 'ns/pickup-agent-shell)
