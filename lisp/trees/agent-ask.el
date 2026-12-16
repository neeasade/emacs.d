;; -*- lexical-binding: t; -*-
;; this file is "agent managed"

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

(defun ns/agent-search--jump (step)
  (let* ((directory (file-name-as-directory
                     (expand-file-name ns/agent-search-directory)))
         (buffers (sort (seq-filter
                         (lambda (buffer)
                           (with-current-buffer buffer
                             (string= directory
                                      (file-name-as-directory
                                       (expand-file-name default-directory)))))
                         (agent-shell-buffers))
                        (lambda (a b)
                          (string-version-lessp (buffer-name a) (buffer-name b)))))
         (index (seq-position buffers (current-buffer) #'eq)))
    (unless buffers
      (user-error "No agent search buffers; start one with SPC q q"))
    (let* ((target (cond (index (mod (+ index step) (length buffers)))
                         ((> step 0) 0)
                         (t (1- (length buffers)))))
           (buffer (nth target buffers))
           (window (get-buffer-window buffer)))
      (if window
          (select-window window)
        (switch-to-buffer buffer)))))

(defun ns/agent-search-next-buffer ()
  "Jump to the next agent search buffer by name, wrapping at the end."
  (interactive)
  (ns/agent-search--jump 1))

(defun ns/agent-search-previous-buffer ()
  "Jump to the previous agent search buffer by name, wrapping at the start."
  (interactive)
  (ns/agent-search--jump -1))

(when (and (not noninteractive) (file-directory-p ns/agent-search-directory))
  (run-at-time 0 nil #'ns/stage-agent-shell))

(ns/bind "qq" 'ns/pickup-agent-shell)
(global-set-key (kbd "M-<left>") #'ns/agent-search-previous-buffer)

(global-set-key (kbd "M-<right>") #'ns/agent-search-next-buffer)
