;; -*- lexical-binding: t; -*-

(ns/use nov)

;; annoying
(evil-define-key 'normal nov-mode-map "i" nil)
(evil-define-key 'normal nov-mode-map "t" nil)
(evil-define-key 'normal nov-mode-map "u" 'nov-goto-toc)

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

      ;; conditionally insert
      ;; (when (--any (s-starts-with-p "indent" it)
      ;;         classes)
      ;;   (insert "  "))

      (insert "  ")                   ; always insert

      (shr-generic dom)
      (shr-ensure-newline))))

(setq nov-header-line-format " ")
(setq nov-shr-rendering-functions
  '((img . nov-render-img)
     (svg . nov-render-svg)
     (title . nov-render-title)
     (p . ns/nov-render-p)))

(defun ns/nov-terminal-margin (window-or-frame)
  (when (and (windowp window-or-frame)
             (not (display-graphic-p (window-frame window-or-frame))))
    (with-current-buffer (window-buffer window-or-frame)
      (when (and olivetti-mode (derived-mode-p 'nov-mode))
        (set-window-margins window-or-frame 1 0)))))

(with-eval-after-load 'olivetti
  (advice-add 'olivetti-set-window :after #'ns/nov-terminal-margin))

(add-hook 'nov-mode-hook
  (fn! nov-fill
    (setq-local evil-normal-state-cursor (list (myron-get :background) 'hbar))

    (setq mode-line-format nil)
    (setq-local evil-normal-state-cursor 'hbar)
    ;; fake top margin
    (face-remap-set-base 'header-line 'default)

    (setq-local fill-column 60)
    (setq-local olivetti-body-width (+ fill-column 3))

    (olivetti-mode 1)

    (when (fboundp 'org-present-hide-cursor)
      ;; nb: this applies at the window, not buffer level
      (org-present-hide-cursor))))

(ns/face 'shr-abbreviation
  :underline nil
  :inherit nil)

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

(add-hook 'nov-post-html-render-hook 'ns/epub-fix)
