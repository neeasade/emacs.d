;; -*- lexical-binding: t; -*-

;; terminal clipboard syncing

;; clipetty works one way (emacs -> clip, not clip -> emacs)
(ns/use clipetty
  (setenv "SSH_TTY" nil)                  ; pretty much never want this?
  (global-clipetty-mode (if ns/term? t -1))) ; osc 52

(defun clipetty--emit (string)
  "Emit STRING, optionally wrapped in a DCS, to an appropriate tty."
  (let ((tmux    (getenv "TMUX" (selected-frame)))
         (term    (getenv "TERM" (selected-frame)))
         (ssh-tty (getenv "SSH_TTY" (selected-frame))))
    ;; foot's osc52 limit is like 2gb
    ;; alacritty - unsure, but the default is too low by far
    (if (or (s-starts-with? "foot" term)
          (s-starts-with? "alacritty" term)
          (<= (length string) clipetty--max-cut))
      (write-region
        (clipetty--dcs-wrap string tmux term ssh-tty)
        nil
        (clipetty--tty ssh-tty tmux)
        t
        0)
      (message "Selection too long for osc52 (length: %d)" (length string)))))

(defun ns/osc52-read ()
  ;; taken from xterm.el
  (let* ((type 'CLIPBOARD)
          (query (concat "\e]52;" (xterm--selection-char type) ";")))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (xterm--query
        ;; Use ST as query terminator to get ST as reply terminator (bug#36879).
        (concat query "?\e\\")
        (list (cons query
                (lambda ()
                  ;; Read data up to the string terminator, ST.
                  (let (char last)
                    (while (and (setq char (read-char
                                             nil nil
                                             xterm-query-timeout))
                             (not (and (eq char ?\\)
                                    (eq last ?\e))))
                      (when last
                        (insert last))
                      (setq last char))))))
        'no-async)
      (base64-decode-region (point-min) (point-max))
      (decode-coding-region (point-min) (point-max) 'utf-8-unix t))))

(defun my-frame-ssh-p (&optional frame)
  "Return non-nil if FRAME (or the selected frame) was opened via an emacsclient over SSH."
  (let ((env (frame-parameter (or frame (selected-frame)) 'environment)))
    (and env
      (seq-some (lambda (str)
                  (string-match-p "^SSH_\\(CONNECTION\\|CLIENT\\|TTY\\)=" str))
        env))))

(defun ns/get-clipboard ()
  ;; nb: osc52-read not working on windows alacritty
  ;; if wslg is stuck, wl-paste just hangs forever
  (llet [result (if (and ns/enable-wsl-p
                      (not (my-frame-ssh-p)))
                  (with-temp-buffer
                    (let ((coding-system-for-read 'utf-8-dos))
                      (when (eq 0 (call-process "timeout" nil '(t nil) nil
                                    "1" "wl-paste" "--type" "text" "--no-newline"))
                        (buffer-string))))
                  (ns/osc52-read))]
    (when-not (s-blank? result)
      result)))

;; nb: focus hook not working on dtach resume - workaround by connecting with emacsclient
(defun ns/sync-terminal-clipboard ()
  (interactive)
  (when (frame-focus-state)
    (when-let (clip (ns/get-clipboard))
      ;; (message (ns/str "killing " clip))
      (kill-new clip))))

(when ns/term?
  (add-function :after after-focus-change-function #'ns/sync-terminal-clipboard))

;; (remove-function after-focus-change-function #'ns/sync-terminal-clipboard)

;; (ns/bind "ip" (fn!! paste-gui (insert (sh "wl-paste | dos2unix"))))

(defun! ns/insert-from-kill-ring ()
  (->> kill-ring
    (reverse)
    (ns/pick)
    (insert)))

;; funny that this binding ended up in "terminal clipboard"
(ns/bind "ip" (defun ia/paste-clipboard (arg)
                (interactive "P")
                (if arg (ns/insert-from-kill-ring)
                  (-if-let (c (ns/get-clipboard))
                    (insert c)
                    (message "empty clipboard!")))))
