;; -*- lexical-binding: t; -*-
;;; dirt.el --- Lay the plot
;;; Commentary:
;;; I'm a sugar lover. This file is about getting emacs-lisp sugar to use everywhere else.
;;; Code:

(setq load-prefer-newer t)

(defvar bootstrap-version)
(let ((bootstrap-file
        (expand-file-name "straight/repos/straight.el/bootstrap.el" user-emacs-directory))
       (bootstrap-version 5))
  (unless (file-exists-p bootstrap-file)
    (with-current-buffer
      (url-retrieve-synchronously
        "https://raw.githubusercontent.com/raxod502/straight.el/develop/install.el"
        'silent 'inhibit-cookies)
      (goto-char (point-max))
      (eval-print-last-sexp)))
  (load bootstrap-file nil 'nomessage))

(straight-use-package 'dash)
(require 'dash)
(straight-use-package 's)
(require 's)

(setq
  ns/enable-windows-p (eq system-type 'windows-nt)
  ns/enable-linux-p (eq system-type 'gnu/linux)
  ns/enable-mac-p (eq system-type 'darwin)
  ns/enable-home-p (string= (getenv "USER") "neeasade")
  ns/enable-wsl-p (or (getenv "WSL_DISTRO_NAME") (s-contains? "microsoft" (shell-command-to-string "uname --kernel-release")))
  ns/enable-work-p nil

  ns/term? (not window-system)

  ns/home-directory (getenv (if ns/enable-windows-p "USERPROFILE" "HOME"))
  ns/emacs-directory user-emacs-directory
  )

(defun ns/message-buffer (buffer-name &rest message-args)
  (let ((messages-buffer-name buffer-name)
         (inhibit-message t))         ; don't show in modeline
    (apply 'message message-args)))

(defun ns/message (&rest message-args)
  (apply 'ns/message-buffer "*ns-init-log*" message-args))

(defmacro ns/use (pkg-def &rest body)
  "Load a PKG-DEF with straight, require it, and then eval BODY."
  (-let* ((pkg (-first-item (-list pkg-def)))
           (pkg-mode (intern (format "%s-mode" (s-chop-suffix "-mode" (prin1-to-string pkg))))))
    `(let ((ns-use-time (current-time)))
       (ns/message ": ns/use: %s..." ',pkg)
       (straight-use-package ',pkg-def)
       (require ',pkg nil t)
       (require ',pkg-mode nil t)
       ,@body
       ;; (ns/message ": ns/use: %s... done." ',pkg)
       (let ((time-passed (float-time (time-since ns-use-time))))
         (if (> time-passed 2)
           (ns/message ": ns/use: %s... done (%.02fs) 🕑." ',pkg time-passed)
           (ns/message ": ns/use: %s... done." ',pkg))))))

;; use the builtin org that ships with emacs
(add-to-list 'straight-built-in-pseudo-packages 'org)
(require 'org)

(defvar ns/theme-hook nil
  "Hook run when a theme is loaded (for myron-get readiness)")

;; org-element--list-struct: Tab width in Org files must be 8, not 4
(defun ns/org-mode-tab-width () (setq-local tab-width 8))
(add-hook 'org-mode-hook 'ns/org-mode-tab-width)

;; load org early so that require's use the correct package
;; (ns/use org)

;; elisp enhancers
(ns/use fn)      ; function
(ns/use f)       ; file
(ns/use ht)      ; hash table
(ns/use a)       ; assoc lists
(ns/use async)   ; async
(ns/use ts)      ; timestamps
(ns/use pcre2el) ; sane regex
(ns/use memoize) ; caching
;; (ns/use plz)     ; curl-backed request interface (nice in theory, unused in practice)

;; other/emacs enhancers
(ns/use hydra)
(ns/use general (general-override-mode t))

(ns/use request)
(ns/use shut-up)

(require 'xml)
(require 'man)
(require 'seq)
(require 'cl-macs)
(require 'cl-seq)
(require 'cl-lib)

(ns/use named-timer)

(defmacro ns/comment (&rest body) nil)
(defmacro comment (&rest body) nil)

(defalias 'first 'car)
(defalias 'second 'cadr)
(defalias 'third 'caddr)
(defalias 'fourth 'cadddr)

(defalias 'when-not 'unless)
(defalias 'which 'executable-find)

(defmacro if-not (condition &rest body)
  `(if (not ,condition)
     ,@body))

(defalias 'pr-str 'prin1-to-string)
(defalias '-join '-interpose)

(defun prn (&rest sexp)
  (message "%s" (s-join " " (-map 'pr-str sexp))) nil)

(defmacro measure-time (&rest body)
  "Measure the time (in seconds) it takes to evaluate BODY."
  `(let ((time (current-time)))
     ,@body
     (message "%.06f" (float-time (time-since time)))))

(defmacro llet (args &rest body)
  ;; the append is to convert [vectors] to lists
  `(-let* ,(-partition-all 2 (append args nil)) ,@body))

(defmacro defun! (label args &rest body)
  (llet [docstring (when (stringp (first body))
                     (first body))
          body (if docstring (-drop 1 body) body)]
    `(defalias ',label
       (lambda ,args
         (interactive)
         ,@body)
       ,docstring)))

(defmacro fn!! (&rest body)
  "Create an interactive function prefixed with ia/ and no arguments (optionally, infer name from first sexp)"
  ;; todo: should this yell if there's a naming conflict?
  (let* ((has-name? (symbolp (first body)))
          (fnname (intern (format "ia/%s" (prin1-to-string
                                            (if has-name?
                                              (first body)
                                              (first (first body))))))))
    `(defun! ,fnname ()
       ,@(if has-name?
           (-drop 1 body)
           body))))

(defmacro setq-ns (namespace &rest pairs)
  `(setq ,@(->> (-partition 2 pairs)
             (-mapcat (-lambda ((k v))
                        (list (intern (format "%s-%s" namespace k)) v))))))

(defun sh-impl (toss? &rest args)
  ;; 🤪
  (if (= 1 (length args))
    (sh-impl toss? (which "bash") "-c" (first args))
    (llet [process-environment (if toss? process-environment (cons "CALLED_FROM_EMACS=t" process-environment))
            (cmd . args) args
            result (s-trim
                     (with-output-to-string
                       (with-current-buffer standard-output
                         (apply 'call-process cmd nil
                           (list (if toss? 0 t)
                             t)         ; nil to discard stderr, t to mix
                           nil args))))]
      (when-not (s-blank? result)
        result))))

(defun sh (&rest args)
  "Run shell command and return trimmed output.
Given (CMD ARGS...), runs CMD with ARGS. Given string, runs via bash."
  (apply 'sh-impl nil args))

(defun sh-toss (&rest args)
  "Run shell command asynchronously, discarding output.
Given (CMD ARGS...), runs CMD with ARGS. Given string, runs via bash."
  (apply 'sh-impl t args))

(defun sh-lines (&rest args)
  (s-lines (apply 'sh args)))

(defun ns/path (&rest paths)
  "Make a path normal. Normal means:
- call expand-file-name (~ to $HOME)
- replace '//' ('/+') with '/'
- end in '/' if a directory
- if path doesn't exist, returns without trailing '/'"

  ;; when (f-exists? path)
  (llet [p (s-join "/" paths)
          p (expand-file-name p)
          p (s-replace-regexp "/+" "/" p)
          slashed? (s-ends-with-p "/" p)
          ;; this has perf implications, use ns/path when correctness is
          ;; prio, not necessarily on a hot/interactive path
          dir? (when (f-exists? p) (f-directory? p))
          ;; dir? slashed?
          ]
    (if dir?
      (if slashed? p (concat p "/"))
      (if slashed? (substring p 0 (1- (length p))) p))))

(defun ~ (&rest args)
  (apply 'ns/path ns/home-directory args))

(defun ~e (&rest args)
  (apply 'ns/path ns/emacs-directory args))

(defun ns/bind (&rest binds)
  (llet [states '(normal visual)
          keymap 'general-override-mode-map]
    (apply 'general-define-key
      :states states
      :keymaps keymap
      :prefix "SPC"
      binds)))

(defun ns/bind-mode (mode &rest binds)
  (llet [states '(normal visual)
          keymap (intern (format "%s-mode-map" (symbol-name mode)))] ; convention
    (apply 'general-define-key
      :states states
      :keymaps keymap
      :prefix "SPC"
      binds)))

;; todo: reconsider
(defun ns/bind-leader-mode (mode &rest binds)
  (llet [states '(normal visual)
          keymap (intern (format "%s-mode-map" (symbol-name mode)))]
    (apply 'general-define-key
      :states states
      :keymaps keymap
      :prefix ","
      binds)))

;; this was removed
;; cf https://github.com/abo-abo/swiper/pull/1570/files#diff-c7fad2f9905e642928fa92ae655e23d0L4500
(defun ns/switch-to-buffer-or-window (buffer-name)
  "Display buffer BUFFER-NAME and select its window.

 This behaves as `switch-to-buffer', except when the buffer is
 already visible; in that case, select the window corresponding to
 the buffer."
  (let ((buffer (get-buffer buffer-name)))
    (if (not buffer)
      (shell buffer-name)
      (let (window-of-buffer-visible)
        (catch 'found
          (walk-windows (lambda (window)
                          (and (equal (window-buffer window) buffer)
                            (throw 'found (setq window-of-buffer-visible window))))))
        (if window-of-buffer-visible
          (select-window window-of-buffer-visible)
          (switch-to-buffer buffer))))))

(defun! ns/find-or-open (filepath)
  "If FILEPATH is open in a buffer, switch to that."
  (llet (filename (file-name-nondirectory filepath))
    (if (get-buffer filename)
      (ns/switch-to-buffer-or-window filename)
      (find-file filepath))))

(defun pass (key)
  (cond
    ;; todo: rbw doesn't play nice with tui pw request popup
    ((which "rbw") (sh "timeout" "20" "rbw" "get" key))
    ((which "passage") (sh "passage" key))))

(defun! ns/reload-init ()
  "Reload init.el with straight.el."
  (load user-init-file nil 'nomessage))

(defun ns/inmap (keymap &rest key-func-pairs)
  "imap + nmap"
  (-map (-lambda ((key fn))
          (general-imap :keymaps keymap key fn)
          (general-nmap :keymaps keymap key fn))
    (-partition 2 key-func-pairs)))

;; this is overridden with eros eval later on
(defun! ns/smart-elisp-eval ()
  (if (use-region-p)
    (eval-region (region-beginning) (region-end))
    (if (s-blank-p (s-trim (thing-at-point 'line)))
      (eval-last-sexp nil)
      (eval-defun nil))))

(ns/bind-mode 'emacs-lisp "e" 'ns/smart-elisp-eval)

(defmacro ns/defconfig (label &rest body)
  (let* ((conf-string (pr-str label))
          (enabled-symbol (intern (format "ns/enable-%s-p" conf-string )))
          (function-name (intern (format "ns/conf-%s" conf-string))))
    `(progn
       (setq ,enabled-symbol nil)
       (defun ,function-name nil
         (interactive)
         (let ((config-name ,conf-string)
                (config-start-time (current-time)))
           (ns/message (format "::: %s..." ',function-name))
           ,@body
           (let ((time-passed (float-time (time-since config-start-time))))
             (if (> time-passed 2)
               (ns/message (format "::: %s... done (%.02fs) slow 🕑.." ',function-name time-passed))
               (ns/message (format "::: %s... done." ',function-name)))))))))

(defun ns/file-mode (file-extension mode)
  (let ((pattern (format  "\\.%s\\'" file-extension)))
    (add-to-list 'auto-mode-alist `(,pattern . ,mode))))

(defun s-clean (s)
  "Remove text properies from S."
  (set-text-properties 0 (length s) nil s) s)

(defun -ht (&rest kvs)
  "A builder for ht.el with less parentheses"
  (let ((table (ht-create)))
    (-map (-applify (-partial 'ht-set table))
      (reverse (-partition 2 kvs)))
    table))

(defun ht-get-cache (ht key fn)
  "return val in HT from KEY, or set value with FN."
  (when-not (ht-contains? ht key)
    (ht-set ht key (funcall fn)))
  (ht-get ht key))

(defun ht-keep (&rest args)
  (-non-nil (apply 'ht-map args)))

(defalias 'slurp 'f-read)

(defun spit (f content &optional append?)
  (if append?
    (f-append content 'utf-8 f)
    (f-write content 'utf-8 f)))

(defun ns/str (&rest vals)
  "Coerce VALS to string. nil is empty string.

NOTE: doesn't handle chars, because chars are ints (they get turned into numbers and stringified)"
  (apply 'concat
    (-map (lambda (val)
            (s-clean
              (cond
                ((stringp val) val)
                ((keywordp val) (substring (pr-str val) 1))
                ((bufferp val) (buffer-name val))
                ((numberp val) (number-to-string val))
                ;; ((characterp val) (char-to-string val))
                ;; ((listp val) (ns/make-lines val))
                ((hash-table-p val) (s-join "\n" (ht-map (lambda (k v) (ns/str k " " v)) val)))
                ((eq val nil) "")
                (t (pr-str val)))))        ; ?
      vals)))

(defmacro fn! (&rest body)
  "Create a function prefixed with ip/ that takes no arguments, return it"
  (let* ((has-name? (symbolp (first body)))
          (fnname (ns/str (if has-name?
                            (first body)
                            (md5 (ns/str body)))))
          (fnname (intern (ns/str "ip/" fnname)))) ; "in place"
    `(defun! ,fnname (&rest args)                  ; ignore args
       "docstring"
       ,@(if has-name?
           (-drop 1 body)
           body))))

(defmacro condp (pred expr &rest clauses)
  `(cond
     ,@(-map (-lambda ((p1 p2))
               `((,pred ,expr ,p1) ,p2))
         (-partition 2 clauses))
     (t ,(when (cl-oddp (length clauses))
           (-last-item clauses)))))

(defmacro ns/t (time-in)
  "Get value as seconds such as: 30m, 2h45m, 2d, 10s"
  (->> (ns/str time-in)
    (s-match-strings-all (pcre-to-elisp "(([^0-9]|^)([0-9]+)([a-zA-Z]{1}))+"))
    (-map (-lambda ((_ _ _ count type))
            (llet [count (string-to-number count)
                    type (string-to-char type)]
              (* count (condp = type
                         ?s 1
                         ?m 60
                         ?h (* 60 60)
                         ?d (* 60 60 24))))))
    (apply '+)))

(ns/comment
  (ns/t 10m)   ;; => 600
  (ns/t 1d)    ;; => 86400
  (ns/t 1h30m)) ;; => 5400

(ns/use persist
  ;; upstream doesn't seem to like / in symbols names
  ;; (tries to make it a nested dir/fails to write)
  (defun persist--file-location (symbol)
    (ns/path persist--directory-location
      (s-replace "/" "___" (symbol-name symbol))))

  (defmacro ns/persist (symbol &optional initial)
    "Persist symbol between emacs sessions"
    `(persist-defvar ,symbol ,initial
       ,(format "docstring value for %s" symbol)))

  ;; the default is to only persist on quit
  (named-timer-idle-run :persist-save (* 60 5) t 'persist--save-all))

(defun ns/face (faces &rest kvs)
  (llet [new-kvs (->> kvs
                   (-partition 2)
                   ;; nil -> 'unspecified
                   (-mapcat (-lambda ((k v)) (list k (or v 'unspecified)))))]
    (--map (if (facep it) (apply 'set-face-attribute it nil new-kvs)
             (message (ns/str "ns/face: face not found! " it)))
      (-list faces))))

(ns/use alert
  (setq alert-default-style 'libnotify)

  ;; I could not get the (alert :persistent t keyword to work)
  (defun alert! (&rest alert-args)
    (let ((alert-fade-time 0))
      (apply 'alert alert-args))))

;; in anticipation of it existing one day
;; https://github.com/magnars/dash.el/pull/404
(when-not (fboundp '-shuffle)
  (defun -to-head (n list)
    "Return a new list that move the element at Nth to the head of old LIST."
    (declare (pure t) (side-effect-free t))
    (if (> n (1- (length list)))
      (error "Index %d out of the range of list %S" n list))
    (let* ((head (-take n list))
            (rest (-drop n list))
            (target (pop rest)))
      (cons target (nconc head rest))))

  (defun -shuffle (list &optional rng)
    "Return a new shuffled LIST, shuffling using RNG. "
    (declare (pure t) (side-effect-free t))
    (let* ((len (length list))
            (random-nums (-map (or rng #'random) (number-sequence len 1 -1)))
            result)
      (--each random-nums
        (setq list (-to-head it list))
        (push (pop list) result))
      (nreverse result))))

(defun ns/random-list (list)
  "pick random item from list"
  (first (-shuffle list)))

;; more useful+intuitive than -iota
(defun range (one &optional two step)
  (let* ((start (if two one 0))
          (end (if two two one))
          (step (or step (if (> end start) 1 -1))))
    (cond
      ((= end start) (list start))
      ((> end start)
        (number-sequence start (- end 1) step))
      ((< end start)
        (number-sequence start (+ 1 end) step)))))

;; ugh
(defun ns/plist-keys (plist) (-map 'first (-partition 2 plist)))
(defun ns/plist-values (plist) (-map 'second (-partition 2 plist)))

(defun ns/tap (v)
  "print val and return it"
  (message (ns/str v))
  v)

(defun ns/kill-loudly (string)
  "kill a string and message it"
  (interactive)
  (if string
    (progn
      (kill-new string)
      (message (s-truncate 200 (ns/str "copied: " (s-replace "%" "%%" string)))))
    (message "copy: nothing to copy!")))

(defmacro ns/sqlite (sqlite-file query &rest args)
  "Open sqlite file and run QUERY with `sqlite-select, return result"
  ;; to consider: if the file doesn't exist, just return empty list?
  `(llet [f ,sqlite-file
           _ (when-not (f-exists? f)
               (error (ns/str "ns/sqlite: not found! " f)))
           db (sqlite-open f)]
     (unwind-protect
       (sqlite-select db ,query (list ,@args))
       (sqlite-close db))))

(defun ns/det-pick (list seed-obj)
  ;; deterministically pick item from list based on hash of seed-obj
  (nth (mod (string-to-number (md5 (ns/str seed-obj)) 16)
         (length list))
    list))

(setenv "ATUIN_SESSION" (-last-item (sh-lines "bash" "-ic" "echo $ATUIN_SESSION")))

(defun ns/atuin-add-dir (cwd)
  (when (which "atuin")
    (sh-toss "atuin" "kv" "set" "-n"
      (if (file-remote-p cwd) "dirs_remote" "dirs")
      "--key" (ns/path cwd) "_")))

;; it would be nice if sexp was an anaphoric template using 'it'
(defun ns/apply-n (n sexp &rest inputs)
  (->> (-partition n inputs)
    (--map (-concat (-list sexp) it))
    (--map (apply (first it) (-drop 1 it)) )))

(defun ns/atuin-list-dirs (&optional remote?)
  (when (which "atuin")
    (->> (-concat
           (ns/sqlite (~ "/.local/share/atuin/kv.db")
             "SELECT DISTINCT key FROM kv where namespace = 'dirs';")
           (ns/sqlite (~ "/.local/share/atuin/history.db")
             "SELECT DISTINCT cwd || '/' FROM history;"))
      (-flatten)
      (funcall (if remote? '-filter '-remove) 'file-remote-p)
      (-distinct)
      ;; (--remove (not (f-exists-p it)))  ; perf
      (--map (if (file-remote-p it) it
               (consult--fast-abbreviate-file-name it))))))
