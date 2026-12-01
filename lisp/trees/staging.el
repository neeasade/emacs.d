;; -*- lexical-binding: t; -*-

;; defer font locking until a delay in typing:
(setq jit-lock-defer-time 0.10)

;; do 0 unless we get hurt:
(setq jit-lock-defer-time 0)

(comment
  (setq jit-lock-defer-time nil))

(setq etcc-use-color t)

;; want: kill file buffers contained within folder
;; fzf project folders?

(ns/use jenkinsfile-mode
  ;; todo: starts with:
  ;; ("Jenkinsfile\\'" . jenkinsfile-mode)
  )

(ns/use buffer-terminator
  ;; seeing if the default setup is OK
  (buffer-terminator-mode t))

(defun ns/remove-blank-lines ()
  "Remove whitespace-only lines in the active region, or the whole buffer."
  (interactive)
  (let ((beg (if (use-region-p) (region-beginning) (point-min)))
         (end (if (use-region-p) (region-end) (point-max))))
    (save-excursion
      (flush-lines "^[ \t]*$" beg end))))

(ns/use nov
  (evil-define-key 'normal nov-mode-map "i" nil) ; annoying

  (ns/file-mode "epub" 'nov-mode)

  ;; todo: should we have a different prefix for generated fns
  (defun ns/nov-render-p (dom)
    (let* ((children (dom-children dom))
            (text (and (= (length children) 1)
                    (stringp (car children))
                    (car children)))
            ;; This book uses a paragraph containing only &nbsp; as a scene break.
            (scene-break
              (and text
                (string-match-p
                  "\\`[ \t\r\n\u00a0]*\u00a0[ \t\r\n\u00a0]*\\'"
                  text)))
            (classes (split-string (or (dom-attr dom 'class) "")
                       "[ \t\r\n]+" t)))
      (if scene-break
        (shr-ensure-paragraph)
        (shr-ensure-newline)
        (when (--any (s-starts-with-p "indent" it)
                classes)
          (insert "  "))
        ;; (insert "  ")
        ;; (when (--any (s-starts-with-p "indent" it)
        ;;         classes)
        ;;   (insert "  "))
        ;; (when (member "indentx" classes)
        ;;   (insert "  "))
        (shr-generic dom)
        (shr-ensure-newline))))

  (setq nov-header-line-format " ")
  (setq nov-shr-rendering-functions
    '((img . nov-render-img)
       (svg . nov-render-svg)
       (title . nov-render-title)
       (p . ns/nov-render-p)))

  (setq nov-header-line-format " ")

  (add-hook 'nov-mode-hook
    (fn! nov-fill
      (setq-local evil-normal-state-cursor (list (myron-get :background) 'hbar))

      (setq mode-line-format nil)
      (setq-local evil-normal-state-cursor 'hbar)
      ;; fake top margin
      (face-remap-set-base 'header-line 'default)

      (setq-local fill-column 60)
      (olivetti-mode 1)))

  (ns/face 'shr-abbreviation :underline nil)

  ;; cw: borked an epub when an error was thrown in this zone
  ;; might have been from a tweak to 'nov-shr-rendering-functions
  (defun ns/epub-fix ()
    (save-excursion
      (->> '(" " ""
              "﻿" ""
              ".…" "…"
              " . . ." "...")
        (-partition 2)
        (-map (-lambda ((one two))
                (replace-string-in-region
                  one two
                  (point-min) (point-max)))))))

  (remove-hook 'nov-post-html-render-hook 'ns/epub-fix)

  (add-hook 'nov-post-html-render-hook 'ns/epub-fix))

;; a pox on microsoft
(ns/file-mode "vcxproj" 'xml-mode)

(setq magit-diff-refine-hunk 'all)
(setq magit-diff-highlight-hunk-body nil)

(defun ns/window-back-split ()
  "split window and go back"
  (interactive)
  (delete-other-windows)
  (split-window-sensibly)
  (other-window 1)
  ;; todo: why nil
  (ns/goto-marker ns/saved-marker)
  (other-window 1))

(ns/bind "ww" 'ns/window-back-split)

;; this is an okay default because we are sandboxing:
(setq agent-shell-permission-responder-function 'agent-shell-permission-allow-always)

(comment
  ;; when feeling sensy
  (setq agent-shell-permission-responder-function nil)
  )

;; ~10x the default
(setq kill-ring-max 1000)

;; 2026 and I'm only just now noticing this setting.!
(setq evil-kill-on-visual-paste nil)

(defun! ns/insert-from-comint-input-ring ()
  (->> (ns/buffers-by-mode 'agent-shell-mode)
    (--map (with-current-buffer it
             (ring-elements comint-input-ring)))
    (-flatten)
    (ns/pick)
    (insert)))

(ns/use kirigami
  ;; pretty slick. suggested binds taken from readme:
  (define-key evil-normal-state-map "zo" 'kirigami-open-fold)
  (define-key evil-normal-state-map "zO" 'kirigami-open-fold-rec)
  (define-key evil-normal-state-map "zc" 'kirigami-close-fold)
  (define-key evil-normal-state-map "za" 'kirigami-toggle-fold)
  (define-key evil-normal-state-map "zr" 'kirigami-open-folds)
  (define-key evil-normal-state-map "zm" 'kirigami-close-folds))

(add-hook 'window-size-change-functions
  (fn! set-scroll-margin
    (setq scroll-margin (/ (frame-height) 5))))

;; new keyboard stuff:
(evil-define-key 'normal magit-section-mode-map (kbd "<down>") 'magit-section-forward)
(evil-define-key 'normal magit-section-mode-map (kbd "<up>") 'magit-section-backward)

;; doesn't work:
;; (evil-define-key 'normal ghostel-mode-map (kbd "<down>") (lambda () (interactive) (ghostel-send-key "down")))
;; (evil-define-key 'normal ghostel-mode-map (kbd "<up>") (lambda () (interactive) (ghostel-send-key "up")))

(setq multiple-terminals-merge-keyboards t)

;; kkp not working?
(evil-define-key 'normal org-mode-map (kbd "TAB")
  (fn!! org-dwim-tab
    (evil-ex-nohighlight)
    (funcall-interactively
      (if (or (s-starts-with-p "org-level" (ns/str (face-at-point)))
            (s-starts-with-p "org-drawer" (ns/str (face-at-point))))
        'org-cycle
        'better-jumper-jump-forward))))

;; (when (and ns/enable-wsl-p ns/term?)
;;   ;; C-i and tab are the same here, dwim
;;   ;; todo: undef tab?
;;   )

(when ns/enable-wsl-p
  (load-file "/home/neeasade/code/term-keys/term-keys.el")
  (load-file "/home/neeasade/code/term-keys/term-keys-alacritty.el")
  (term-keys-mode t))

;; lsp launches company-mode all over the place
(add-hook 'company-mode-hook
  (fn! nope
    (when company-mode
      (company-mode -1))))

(defun ns/grab-current-position-marker ()
  (interactive)
  (setq ns/saved-marker
    (set-marker (make-marker)
      (point)
      (current-buffer)))
  (message "grabbed current buffer marker!"))

(ns/bind-leader-mode 'profiler-report "a" 'profiler-report-toggle-entry)

;; ugh
(ns/bind "qb" 'ns/grab-current-position-marker)

;; "buffer put"
;; this should be something like "im" or "ib" (marker/buffer)
(ns/bind "bp" (fn! buffer-put (ns/goto-marker ns/saved-marker)))

;; maybe this one makes more sense
(ns/bind "qB" (fn! buffer-put (ns/goto-marker ns/saved-marker)))

;; hmmm
(defun ns/fn-with-point-change (f)
  (lambda ()
    (interactive)
    (llet [before (point)]
      (funcall-interactively f)
      (when (= (point) before)
        (message "point didn't change!")))))

;; arbitrary - this binding feels bad but it's a start
(general-nmap
  "]a" (ns/fn-with-point-change 'symbol-overlay-jump-next)
  "[a" (ns/fn-with-point-change 'symbol-overlay-jump-last))

(ns/use clj-refactor)

(ns/use caser
  ;; why do these functions move the point
  (evil-define-key 'normal 'global (kbd "<leader>tc") (fn! tc (save-excursion (call-interactively 'caser-camelcase-dwim))))
  (evil-define-key 'normal 'global (kbd "<leader>ts") (fn! ts (save-excursion (call-interactively 'caser-snakecase-dwim))))
  ;; using k because it's "kebab" in my head
  (evil-define-key 'normal 'global (kbd "<leader>tk") (fn! td (save-excursion (call-interactively 'caser-dashcase-dwim)))))

;; nb: this is sort of point-sensitive
(evil-define-key 'normal 'global (kbd "<leader>f") #'ff-find-other-file)

(evil-define-key 'normal 'global (kbd "<leader>r")
  (fn! dcu
    (save-buffer)
    (sh "bash -ic 'scu-restart dcu'")
    (message "queued dcu run!")))

(ns/use timeout)

(ns/use dumb-jump)

;; for mx-compile
(setq compilation-always-kill t)

(general-nmap
  "]c" 'next-error
  "[c" 'previous-error)

;; set or browse
(ns/bind "l" 'consult-bookmark)
(ns/bind "L" 'bookmark-delete)

(ns/bind "nk" (fn!! goto-theme
                (find-file (~ ".dotfiles/bin/bin/themes/" (sh "hostname")))))

;; https://github.com/szermatt/emacs-bash-completion
;; comprehensive bash completion in emacs
;; testing out [Fri Dec 20 15:13:58 2019]
;; todo: this is broken, just freezes the shell
;; (ns/use bash-completion)
;; (bash-completion-setup)

;; M-x direnv-update-environment
;; sync from the pov of the current file
(ns/use direnv)

;; whether or not to rely on notifications from the fs that files have changed
;; when set to nil, checks every 5 seconds
(setq auto-revert-use-notify nil)
(global-auto-revert-mode t)

;; (let ((org-super-agenda-groups
;;         '((:auto-group t))))
;;   (org-agenda-list))

;; make timestamp processing functions aware of this
;; (setq org-use-effective-time nil)

;; todo: I'm not sure why we set this
(setq org-duration-format (quote h:mm))

(defun! ns/toggle-modeline ()
  "toggle the modeline in the current buffer"
  (setq mode-line-format
    (if mode-line-format nil
      (copy-tree ns/mode-line-format)))
  (redraw-frame))

(ns/bind "tm" 'ns/toggle-modeline)

(setq undo-tree-enable-undo-in-region t)

(defun! ns/straight-check-sync-status ()
  (let ((versions-alist (straight--lockfile-read-all))
         (out-of-sync '()))
    (straight--map-repos
      ;; repo is eg (:type git :flavor melpa :host github :repo "spotify/dockerfile-mode" :package "dockerfile-mode" :local-repo "dockerfile-mode")
      (-lambda ((&plist :package :local-repo :type))
        (-when-let (recipe (ht-get straight--recipe-cache package))
          (when (and local-repo
                  (straight--repository-is-available-p recipe))
            (-when-let (commit (cdr (assoc local-repo versions-alist)))
              ;; todo: probably want to check if repo has unstaged changes too
              (when-not (string= (straight-vc-get-commit type local-repo) commit)
                (add-to-list 'out-of-sync package)))))))
    (-map 'message out-of-sync)
    (message "straight packages out of sync: %s" (length out-of-sync))))

(defhydra hydra-expand-region ()
  ("n" er/expand-region "expand")
  ("e" er/contract-region "contract"))

(general-define-key :states 'visual "v" #'hydra-expand-region/body)

(defun ns/browse-url-slack (original-browse &rest args)
  (let* ((url (first args))
          (slack? (string-match-p (regexp-quote "slack.com") url))
          (original-url-generic-program browse-url-generic-program)
          (return (if (and slack? ns/enable-mac-p (boundp 'ns/slack-map))
                    (progn
                      (setq browse-url-generic-program "open")
                      (-let* (((_ domain channel-id message-id) (s-match (rx "https://" (group (+ any)) "/archives/" (group (+ any)) "/" (group (+ any)) eol) url))
                               (slack-app-id (ht-get ns/slack-map domain)))
                        (funcall original-browse (format "slack://channel?team=%s&id=%s&message=%s" slack-app-id channel-id message-id))))
                    (apply original-browse args))))
    (setq browse-url-generic-program original-url-generic-program)
    return))

(advice-add 'browse-url :around #'ns/browse-url-slack)

;; fun
(defmacro ns/let-setqs (kvs sexp)
  (llet [syms (-map 'first (-partition 2 kvs))
          syms-old (--map (intern (format "%s-old" it)) syms)]
    `(llet [,@(-interleave syms-old syms)
             ret nil]
       (setq ,@kvs
         ret ,sexp
         ,@(-interleave syms syms-old))
       ret)))

;; todo: revert all file buffers interactive fn

;; doesn't feel quite right to turn off warnings AND errors, but it's really annoying
(setq native-comp-async-report-warnings-errors nil)

(defadvice flycheck-error-list-refresh (around shrink-error-list activate)
  (-when-let (window (flycheck-get-error-list-window t))
    (with-selected-window window
      (fit-window-to-buffer window 30))))

(setq server-window 'pop-to-buffer)

(ns/use
  (eat :type git
    :host codeberg
    :repo "akib/emacs-eat"
    :files ("*.el" ("term" "term/*.el") "*.texi"
             "*.ti" ("terminfo/e" "terminfo/e/*")
             ("terminfo/65" "terminfo/65/*")
             ("integration" "integration/*")
             (:exclude ".dir-locals.el" "*-tests.el"))))

(ns/use smart-dash)
(ns/use lorem-ipsum)
(ns/use devdocs)

(add-hook 'prog-mode-hook 'outline-minor-mode)

;; this should really be in sanity lmao
(ns/use symbol-overlay (add-hook 'prog-mode-hook 'symbol-overlay-mode))

;; (ns/inmap 'debugger-mode-map "q" 'delete-window)

(ns/use org-anki)

(progn
  ;; https://coredumped.dev/2025/06/18/making-tramp-go-brrrr./
  (setq remote-file-name-inhibit-locks t
    tramp-use-scp-direct-remote-copying t
    remote-file-name-inhibit-auto-save-visited t
    tramp-copy-size-limit (* 1024 1024) ;; 1MB
    tramp-verbose 2)

  (defun ns/magit-tramp-check ()
    (when (file-remote-p default-directory)
      ;; don't show the diff by default in the commit buffer. Use `C-c C-d' to display it
      (setq magit-commit-show-diff nil)
      ;; don't show git variables in magit branch
      (setq magit-branch-direct-configure nil)
      ;; don't automatically refresh the status buffer after running a git command
      (setq magit-refresh-status-buffer nil)))

  (add-hook 'magit-status-mode-hook 'ns/magit-tramp-check)

  (connection-local-set-profile-variables
    'remote-direct-async-process
    '((tramp-direct-async-process . t)))

  (connection-local-set-profiles
    '(:application tramp :protocol "scp")
    'remote-direct-async-process)

  (setq magit-tramp-pipe-stty-settings 'pty)

  ;; adding this one - caution, default is 10s, risky?
  (setq remote-file-name-inhibit-cache (ns/t 10m))

  ;; never expire tramp password entries
  (setq password-cache-expiry nil))

;; not working - some evil-bind ret takes precedence
(general-define-key
  :states '(normal insert)
  :keymaps 'comint-mode-map
  (kbd "<return>")
  (fn!! comint-send-input
    (and (shx-point-on-input-p)
      (comint-send-input))))

(defun ns/random-splash-message ()
  (with-current-buffer (find-file-noselect (ns/path org-directory "reminders.org"))
    (->> (org-ml-parse-headlines 'all )
      (-map 'org-ml-to-trimmed-string)
      (ns/random-list))))

(defun! ns/splash (message)
  "display a splash message"
  (and (get-buffer "*tip*")
    (kill-buffer "*tip*"))
  (switch-to-buffer (get-buffer-create "*tip*"))
  (dotimes (i (/ (window-height) 4))
    (insert "\n"))
  (insert message)
  (delete-other-windows)
  (special-mode)
  (olivetti-mode)

  (setq-local mode-line-format nil))

;; this interferes with too many things
;; (ns/inmap 'special-mode-map "q" (fn!! window-revert
;;                                   (kill-buffer)
;;                                   (winner-undo)))

;; (ns/inmap 'special-mode-map "q" 'evil-delete-buffer)
;; (ns/inmap 'special-mode-map "q" 'previous-buffer)

;; (run-at-time "11:59:00pm" (ns/t 24h)
;;   (fn!! message-delimiter
;;     (message "|")
;;     (message "------------------- %s the %s -------------------"
;;       (ts-day-name (ts-now))
;;       (ts-day (ts-now)))
;;     (message "|")))

(named-timer-idle-run :splash-screen (ns/t 30m) t
  (lambda ()
    (interactive)
    (ns/splash (ns/random-splash-message))))

(defun ns/diff-last-two-kills (&optional ediff?)
  "Diff last couple of things in the kill-ring. With prefix open ediff."
  (interactive "P")
  (let ((old-buffer (generate-new-buffer " *old-kill*"))
         (new-buffer (generate-new-buffer " *new-kill*")))
    (with-current-buffer new-buffer
      (insert (current-kill 0 t)))
    (with-current-buffer old-buffer
      (insert (current-kill 1 t)))
    (if ediff?
      (ediff-buffers old-buffer new-buffer)
      (diff old-buffer new-buffer nil t))))

(comment ns/use gptel
  (setq
    gptel-default-mode 'org-mode
    gptel-model 'claude-sonnet-4-5-20250929
    gptel-backend (gptel-make-anthropic "Claude"
                    :stream t :key chatgpt-shell-anthropic-key)))


;; todo: consider buffer-terminator
(setq create-lockfiles nil)

;; (ns/use typescript-mode)
;; (ns/use vue-mode)
(ns/use web-mode)
(ns/file-mode "vue" 'web-mode)

;; hilarious - ts for translation files
(when ns/enable-wsl-p
  (ns/file-mode "ts" 'xml-mode))


(defun my-display-buffers-equally (buffers)
  "Display BUFFERS in approximately equal windows in the selected frame."
  (unless buffers
    (user-error "No buffers supplied"))
  (delete-other-windows)
  (switch-to-buffer (car buffers))
  (dolist (buffer (cdr buffers))
    (let ((window (split-window-sensibly (get-largest-window))))
      (unless window
        (user-error "Frame is too small to display all buffers"))
      (set-window-buffer window buffer)))
  (balance-windows-area))

(defun! ns/shell-show () ;; todo: split windows in some nice fashion
  (my-display-buffers-equally
    (ns/buffers-by-mode 'shell-mode)))


(ns/face 'mmm-default-submode-face :background nil)

(setq scroll-error-top-bottom t)
(setq scroll-preserve-screen-position t)

(ns/use activities
  (activities-mode)
  (activities-tabs-mode)

  (add-hook 'ns/theme-hook
    (fn! (ns/face 'activities-tabs :foreground (myron-get :foreground nil))))

  ;; default bindings to consider
  ;; Prevent `edebug' default bindings from interfering.
  ;; (setq edebug-inhibit-emacs-lisp-mode-bindings t)

  ;; :bind
  ;; (("C-x C-a C-n" . activities-new)
  ;;   ("C-x C-a C-d" . activities-define)
  ;;   ("C-x C-a C-a" . activities-resume)
  ;;   ("C-x C-a C-s" . activities-suspend)
  ;;   ("C-x C-a C-k" . activities-kill)
  ;;   ("C-x C-a RET" . activities-switch)
  ;;   ("C-x C-a b" . activities-switch-buffer)
  ;;   ("C-x C-a g" . activities-revert)
  ;;   ("C-x C-a l" . activities-list))
  )

(ns/bind
  "iP" (fn!! paste-second-kill-ring (insert (second kill-ring)))
  "ib" (fn!! git-branches (insert (ns/pick (sh-lines "git" "branch" "--format" "%(refname:short)"))))
  "iB" (fn!! git-bug-or-branch
         (llet [branch-name (sh "git" "rev-parse" "--abbrev-ref" "HEAD")
                 bug (first (s-match "[A-Z]+-[0-9]+" branch-name))]
           (insert (if bug (format "[%s]" bug)
                     branch-name)))))

(ns/use (term-title :host github :repo "CyberShadow/term-title")
  (term-title-mode ns/term?))

(defun! ns/unix2dos-current-file ()
  (sh "unix2dos" (buffer-file-name)))

(defun! ns/dos2unix-current-file ()
  (sh "dos2unix" (buffer-file-name)))

;; there's a motion thing here that makes it easy to accidentally jump around
(setq lsp-ui-doc-show-with-mouse nil)

;; stop popping up please
(add-hook 'lsp-mode-hook
  (lambda () (setq lsp-ui-doc-enable nil)))

(add-hook 'ns/theme-hook
  (fn!
    (ns/face 'xref-file-header :foreground (myron-get :foreground))
    (ns/face 'match
      :background (myron-get :background :strong)
      :foreground (myron-get :foreground :strong)
      :inverse-video nil)))

;; (ns/use qml-mode)
(ns/use (qml-ts-mode :type git :host github :repo "xhcoding/qml-ts-mode"
          :files ("*.el")))

(ns/use typit
  (defun ns/display-buffer-at-top (b a)
    (display-buffer-in-direction b (a-assoc a 'direction 'above)))
  (setq typit-display-action 'ns/display-buffer-at-top))

(when ns/enable-wsl-p
  (defun! ns/fake-float ()
    (send-string-to-terminal (format "\e]11;%s\a" (myron-get :background :focused))))

  (add-hook 'ns/theme-hook 'ns/fake-float))

;; coworker said "wouldn't it be nice if this existed":
(defun ns/relevant-hunk-view ()
  (interactive)
  (let ((point-line (line-number-at-pos))
         (point-content (s-chomp (thing-at-point 'line)))
         (point-column (1+ (current-column))))
    (vc-diff)
    (let* ((hunk-line (->> (s-lines (buffer-string))
                        (reverse)
                        (-first
                          (lambda (line)
                            (when (s-starts-with? "@@" line)
                              ;; @@ -79,3 +78,7 @@ ....
                              (-let (((_ _ _ minimum-line) (s-split "[, ]" line)))
                                (< (read minimum-line) point-line))))))))
      (search-forward hunk-line)
      (diff-restrict-view)
      (search-forward point-content)
      (move-to-column point-column))))

;; de-prior ctags vs lsp for definition jump via hyperbole
(with-eval-after-load 'hui-mouse
  (require 'cl-lib)
  (let* ((cpp-rule
           (cl-find-if
             (lambda (entry)
               (equal (cdr entry)
                 '((smart-c++) . (smart-c++ nil 'next-tag))))
             hkey-alist)))
    (when cpp-rule
      (setq hkey-alist (delq cpp-rule hkey-alist))
      (setq hkey-alist (append hkey-alist (list cpp-rule))))))

(comment

  (add-to-list 'treesit-language-source-alist
    '(cpp "https://github.com/tree-sitter/tree-sitter-cpp"
       "v0.23.4"))

  ;; as a reminder to try later (prettier)
  ;; nb: for vue this seems aggressively wrong (or at least, disagrees with the vscode interpretation)
  (ns/use apheleia)

  ;; todo: try this w/ eglot
  (add-to-list 'eglot-server-programs
	  '(vue-ts-mode . ("vue-language-server" "--stdio" :initializationOptions '(:vue (:hybridMode :json-false)))))

  (ns/use tree-sitter-langs)

  (treesit-install-language-grammar 'cpp)

  ;; todo: checkout
  ;; https://github.com/8uff3r/vue-ts-mode
  (comment
    (setq treesit-language-source-alist
      '((vue "https://github.com/ikatyang/tree-sitter-vue")
         (css "https://github.com/tree-sitter/tree-sitter-css")
         (typescript "https://github.com/tree-sitter/tree-sitter-typescript"
           "master" "tsx/src"
           )))

    (treesit-install-language-grammar 'vue)

    (treesit-install-language-grammar 'typescript)

    (-map 'treesit-install-language-grammar '(vue css typescript))

    (ns/use (vue-ts-mode :type git :host github :repo "8uff3r/vue-ts-mode" :files ("*.el")))
    )

  (ns/use ethan-wspace)

  ;; todo: deadgreap-match face and match face generally
  (ns/face 'isearch :foreground nil)

  (ns/face 'match :foreground nil :background nil :inverse-video nil)
  (comment
    (add-hook 'qml-ts-mode-hook (lambda ()
                                  (setq-local electric-indent-chars '(?\n ?\( ?\) ?{ ?} ?\[ ?\] ?\; ?,))
                                  ;; (lsp-deferred)
                                  )))
  (ns/use (org-todoist
            :host github
            :repo "lillenne/org-todoist"
            :branch "main"
            :files ("org-todoist.el"))

    (org-todoist-background-sync)))
