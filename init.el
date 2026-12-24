;;; init.el --- init file   -*- lexical-binding: t -*-
;
;
;;;;
;;; Code:

;---- package ----
(when (locate-library "package")
  (require 'package)
;   (add-to-list 'package-archives '("marmalade" . "http://marmalade-repo.org/packages/"))
;   (add-to-list 'package-archives '("melpa" . "http://melpa.milkbox.net/packages/"))
;   (add-to-list 'package-archives '("org" . "http://orgmode.org/elpa/"))
   (add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/"))
   (setq package-check-signature nil)
   (package-initialize)
)

;---- 0. load-path ----
(dolist (subdir '("local-lisp" "external"))
  (let ((dir (expand-file-name subdir user-emacs-directory)))
    (when (file-directory-p dir)
      (add-to-list 'load-path dir)
      (let ((default-directory dir))
        (when (fboundp 'normal-top-level-add-subdirs-to-load-path)
          (normal-top-level-add-subdirs-to-load-path))))))

(add-to-list 'load-path "~/.emacs.private.d")

;; ~/.local/bin is only added to PATH by login shells (~/.profile); make sure
;; tools installed there (e.g. copilot-language-server) are always found.
(let ((dir (expand-file-name "~/.local/bin")))
  (when (and (file-directory-p dir) (not (member dir exec-path)))
    (add-to-list 'exec-path dir)
    (setenv "PATH" (concat dir path-separator (getenv "PATH")))))

;(setenv "PATH" (concat "c:/msys64/mingw64/bin;c:/msys64/usr/bin;" (getenv "PATH")))

;---- 0. checking environment ----
(defun raspberry-pi-p ()
  ""
  (and (eq system-type 'gnu/linux)
       (file-readable-p "/proc/device-tree/model")
       (with-temp-buffer
         (insert-file-contents "/proc/device-tree/model")
         (goto-char (point-min))
         (search-forward "Raspberry Pi" nil t))))

; ---- 1. startup frame, mode line ----

;; frame-setup
(setq ls-lisp-dirs-first t) ;; display directories first with dired
(tool-bar-mode -1) ; Show/hide toolbar with icons (t[default]/nil)
(auto-image-file-mode) ; display image files; use find-file to see images
(menu-bar-mode -1) ;show/hide menu bar (t[default]/nil)

;; cursor
(setq-default cursor-type 'bar) ; box/bar/(bar . WIDTH)/hollow
(setq-default cursor-in-non-selected-windows nil) ; show/not show cursor in other windows

;; saveplace
(save-place-mode 1)

(let ((my-background-color))
;  (if (featurep 'w32) ; NTEmacs
;      (setq my-background-color "dark slate gray")
;    (setq my-background-color "gray15"))
  (setq my-background-color "gray15")

  (setq default-frame-alist
        (append
         (list
          '(foreground-color . "peach puff") ;text-color
          `(background-color . ,my-background-color) ;background-color
          '(top . 0) ;frame top-left position Y-coordinate
          '(left . 0) ;frame top-left position X coordinate
          '(vertical-scroll-bars . nil) ;scroll-bars left/right/hide (left[default]/right/nil)
          '(cursor-color . "white") ;cursor color (can be set for box/bar)
          '(line-spacing . 0)
          )
         default-frame-alist)))
;;

; determine the default width and height of the frame from the screen resolution
(when (display-graphic-p)
  (let (my-width my-height)
    (if (featurep 'w32) ; NTEmacs
        (cond ((and (>= (x-display-pixel-width) 2560) (>= (x-display-pixel-height) 1440))
               (setq my-width 316)
               (setq my-height 75))
              ((and (eq (x-display-pixel-width) 1680) (eq (x-display-pixel-height) 1050))
               (setq my-width 205)
               (setq my-height 54))
              (t
               (setq my-width 165)
               (setq my-height 57))
              )
      (cond ((and (>= (x-display-pixel-width) 2560) (>= (x-display-pixel-height) 1440))
             (setq my-width 210)
             (setq my-height 56))
            ((and (eq (x-display-pixel-width) 1680) (eq (x-display-pixel-height) 1050))
             (setq my-width 210)
             (setq my-height 56))
            (t
             (setq my-width 210)
             (setq my-height 56))
            ))

    (setq default-frame-alist
          (append `((width . ,my-width) (height . ,my-height)) default-frame-alist))))

; Fixed a bug that the size of the initial display frame was not set to the default-frame-alist setting size. (NTEmacs23.2)
(add-hook 'window-setup-hook
          (lambda ()
            (modify-frame-parameters (selected-frame) default-frame-alist)))

;;mode-line setting
(modify-face 'mode-line "LightGoldenrod1" "DeepSkyBlue4" nil nil nil nil) ;;color
(line-number-mode t) ;show how many lines the cursor is on (default)
(column-number-mode 1)
(setq display-time-24hr-format t) ;in 24-hour notation,
(display-time) ;display time in mode line
;

; ---- 2. Japanese language environment ----
;(set-language-environment "Japanese")

(unless (featurep 'meadow)
  (set-keyboard-coding-system 'japanese-shift-jis)

  (dolist (coding-system '(sjis euc-jp iso-2022-jp iso-2022-7bit shift_jis-2004 euc-jis-2004 iso-2022-jp-2004))
    (coding-system-put coding-system :decode-translation-table 'japanese-ucs-jis-to-cp932-map)
    (coding-system-put coding-system :encode-translation-table 'japanese-ucs-cp932-to-jis-map))

  ;; encode-translation-table setting
  (coding-system-put 'euc-jp      :encode-translation-table (get 'japanese-ucs-cp932-to-jis-map 'translation-table))
  (coding-system-put 'iso-2022-jp :encode-translation-table (get 'japanese-ucs-cp932-to-jis-map 'translation-table))
  (coding-system-put 'cp932       :encode-translation-table (get 'japanese-ucs-jis-to-cp932-map 'translation-table))
  ;; Set charset and coding-system priority
  (set-charset-priority 'ascii 'japanese-jisx0208 'latin-jisx0201 'katakana-jisx0201 'iso-8859-1 'cp1252 'unicode)
  (set-coding-system-priority 'utf-8 'euc-jp 'iso-2022-jp 'cp932)
)

;(set-locale-environment "C") ; in order to set the week of a day in English like "Sunday"

; ---- 3. Windows IME ----
(setq quail-japanese-use-double-n t)

; ---- 4. font ----
(if (featurep 'w32) ; NTEmacs
    (progn
      (progn
        (add-to-list 'default-frame-alist '(font . "Consolas-11"))
        (add-to-list 'default-frame-alist '(line-spacing . 0))
        (add-to-list 'default-frame-alist '(letter-spacing . 0.1)  )
        (add-to-list 'default-frame-alist '(cursor-type . box)     )
        (add-to-list 'default-frame-alist '(cursor-color . "white"))
        (add-to-list 'default-frame-alist '(cursor-height . 2)     )
        (add-to-list 'default-frame-alist '(default-text-properties . '(line-height 1.2)))
        (add-to-list 'default-frame-alist '(font-lock-global-modes . '(not text-mode)))
      )))

;---- 5. key-set ---
;;<function-key>
;[f1] defaults to help-command

(define-key global-map "\C-c\C-r" 'replace-string) ; (custom)
(define-key global-map "\C-c\C-s" 'shell-command) ; (custom)
(global-set-key "\C-c;r" 'revert-buffer) ; (custom) update-file
(global-set-key "\C-cu" 'revert-buffer) ; (custom) update file
(define-key global-map "\C-x\C-b" 'buffer-menu) ; (custom)

(define-key global-map "\M-v" 'scroll-down)        ; (custom) scroll-down


;; C-x 2,C-x 3 when window is split by C-x 2,C-x 3
(define-key global-map [?\C-\;] 'other-window) ;Move between divided windows (forward direction)
(define-key global-map [?\C-:]
  #'(lambda (arg) (interactive "p") (other-window (- arg)))) ;move between divided windows (negative direction))

(define-key global-map [C-S-tab] 'other-frame) ;(custom)

;; Kitty keyboard protocol so chords like C-; / C-: reach `emacs -nw'
(use-package kkp
  :ensure t
  :config
  (global-kkp-mode +1))

(define-key global-map [C-tab] 'other-frame) ;(custom)

(define-key global-map [C-backspace] 'backward-kill-word) ; (custom)
(define-key global-map "\C-xk" 'kill-current-buffer) ; (default)
(define-key global-map [C-delete] 'kill-current-buffer) ; (my assign / my function)

(define-key global-map [C-S-delete] 'my-dired-kill-dired-buffers) ;delete all directory entries from buffers
(define-key global-map "\C-c;d" 'my-dired-kill-dired-buffers) ;delete all directory entries from buffer
;
(define-key global-map "\C-t" 'scroll-down)          ; (custom)
;
(define-key global-map "\M-g" 'goto-line)
;
(define-key global-map "\C-h" 'backward-delete-char-untabify)    ; (custom)

(define-key emacs-lisp-mode-map (kbd "C-c C-f") nil) ; To disable elisp-byte-compile-file
(define-key global-map "\C-cf" 'up-list) ;(custom) move to corresponding parenthesis (down)
(define-key global-map "\C-c\C-o" 'backward-up-list) ;(custom) move to the corresponding parenthesis (upward)

(define-key global-map "\M-?" 'help-command) ;(custom) help-command


;;;mode-switching
(define-key global-map "\C-cmh" 'hide-ifdef-mode) ; hide-ifdef-mode
(define-key global-map "\C-cmx" 'hexl-mode)       ; hexl-mode


;; [global unset key]
(global-unset-key "\e\e") ; Disable ESC ESC
(global-unset-key "\C-x\C-n") ; Disable narrow-to-region (if default)
(global-unset-key "\C-x\C-u") ; Prevent upcase-region (by default)
;;

;;;==== 6. Set display color (specifying font-lock-mode) ====
(global-set-key "\C-c;l" 'global-font-lock-mode)

(define-key global-map "\C-l" 'update-buffer-display) ;recenter(default)

(global-font-lock-mode t)

(setq font-lock-support-mode
      '(
        (t        . jit-lock-mode)))

;
;; Some new Colors for Font-lock.
(setq font-lock-mode-maximum-decoration t)
(require 'font-lock)

(setq font-lock-use-default-fonts nil)
(setq font-lock-use-default-colors nil)

; comment
(set-face-foreground 'font-lock-comment-face "orange")
(set-face-bold-p 'font-lock-comment-face nil)

; string
(set-face-foreground 'font-lock-string-face "SkyBlue")
(set-face-bold-p 'font-lock-string-face nil)

; function-name
(set-face-foreground 'font-lock-function-name-face "DodgerBlue")
(set-face-bold-p 'font-lock-function-name-face t)

; keyword
(set-face-foreground 'font-lock-keyword-face "SteelBlue")
(set-face-bold-p 'font-lock-keyword-face nil)

; type-name
(set-face-foreground 'font-lock-type-face "Green")
(set-face-bold-p 'font-lock-type-face t)

; variable-name
(set-face-foreground 'font-lock-variable-name-face "Yellow")
(set-face-bold-p 'font-lock-variable-name-face nil)

; warning ??
(set-face-foreground 'font-lock-warning-face "Red")
(set-face-bold-p 'font-lock-warning-face nil)

; const (case labels, etc.)
(set-face-foreground 'font-lock-constant-face "Red")
(set-face-bold-p 'font-lock-constant-face nil)

; (include,ifdef etc.)
(set-face-foreground 'font-lock-builtin-face "magenta")
(set-face-bold-p 'font-lock-builtin-face t)

(set-face-foreground 'font-lock-negation-char-face "magenta")
(set-face-foreground 'font-lock-preprocessor-face "magenta")
(set-face-foreground 'font-lock-comment-delimiter-face "orange")
(set-face-foreground 'font-lock-doc-face "orange")
(set-face-foreground 'font-lock-doc-markup-face "orange")

;(add-hook 'font-lock-mode-hook
;	  '(lambda ()
;	     (local-set-key "\C-l" 'font-lock-fontify-buffer)
;	     ))



;;; Highlight "tabs" and "full-width spaces" and "spaces and tabs before line breaks".
;(defface my-face-b-1 '((t (:background "#375757"))) nil) ; "full-width spaces"
;(defface my-face-b-2 '((t (:background "#375757"))) nil) ; "tabs"
;(defface my-face-u-1 '((t (:foreground "SteelBlue" :underline t))) nil) ; "space or tab before newline"
;
;(defvar my-face-b-1 'my-face-b-1)
;(defvar my-face-b-2 'my-face-b-2)
;(defvar my-face-u-1 'my-face-u-1)
;;;;
; Referring to https://cortyuming.hateblo.jp/entry/2016/07/17/160238
(use-package whitespace
  :ensure t
  :hook
  (yaml-mode . whitespace-mode)
  (c-mode . whitespace-mode)
  (java-mode . whitespace-mode)
  (emacs-lisp-mode . whitespace-mode)
  :config
  (setq whitespace-style
        '(
          face ; to be visible by face
          trailing ; end of line
          tabs
          spaces
          space-mark ; display mapping
          tab-mark
          ))
  (setq whitespace-display-mappings
        '(
          (space-mark ?\u3000 [?\u2423])
          (tab-mark ?\t [?\u00BB ?\t] [?\\ ?\t])
          ))
  (setq whitespace-trailing-regexp  "\\([ \u00A0]+\\)$")
  (setq whitespace-space-regexp "\\(\u3000+\\)")
  (set-face-attribute 'whitespace-trailing nil
                      :foreground "RoyalBlue4"
                      :background "RoyalBlue4"
                      :underline nil)
  (set-face-attribute 'whitespace-tab nil
                      :foreground "yellow4"
                      :background "yellow4"
                      :underline nil)
  (set-face-attribute 'whitespace-space nil
                      :foreground "gray40"
                      :background "gray20"
                      :underline nil)
;  (global-whitespace-mode t)
  )

;;;;; Automatic insertion of last-modified date
;;;; If within 8 lines (default, but can be changed) from the beginning of the file, you can write Time-stamp: <> or
;;;; Time-stamp: " ", the date will be automatically inserted when saving the file.
(if (not (memq 'time-stamp write-file-hooks))
    (setq write-file-hooks
          (cons 'time-stamp write-file-hooks)))
(setq time-stamp-active t)
(setq time-stamp-line-limit 20) ;Number of lines for which time-stamp rewrite is active
;
(setq time-stamp-start "Last Update:")
;
;;Time-stamp format
(setq time-stamp-format " %Y/%02m/%02d %02H:%02M:%02S")
(setq time-stamp-end "$")
;;


;---- dired ----
;;; display the full path or buffer name of the currently open file in the title bar
(defvar dired-mode-p nil)
(add-hook 'dired-mode-hook
	  (lambda ()
	    (make-local-variable 'dired-mode-p)
	    (setq dired-mode-p t)))
(setq frame-title-format-orig frame-title-format)
(setq frame-title-format
  '((:eval
     (let ((file-name (buffer-file-name)))
       (if file-name
           (concat (abbreviate-file-name file-name) " - " user-login-name "@" system-name)
         (concat "%b - " user-login-name "@" system-name))))))

;;; wdired
(when (locate-library "wdired")
  (require 'wdired)
  (define-key global-map "\C-cmd" 'wdired-change-to-wdired-mode)
)
;

;; bubble-buffer ()
; Buffer Switcher, which switches buffers sequentially.
;
(defvar LIMIT 1)
(defvar time 0)
(defvar mylist nil)
;
(defun time-now ()
   (car (cdr (current-time))))
;
(defun bubble-buffer ()
  (interactive)

  (if (or (> (- (time-now) time) LIMIT) (null mylist))
      (progn (setq mylist (copy-alist (buffer-list)))
	     (delq (get-buffer " *Minibuf-0*") mylist)
	     (delq (get-buffer " *Minibuf-1*") mylist)))

  (bury-buffer (car mylist))
  (setq mylist (cdr mylist))
  (setq newtop (car mylist))
  (switch-to-buffer (car mylist))
  (setq rest (cdr (copy-alist mylist)))
  (while rest
    (bury-buffer (car rest))
    (setq rest (cdr rest)))
  (setq time (time-now)))
;
;;


;---- kill-buffer (omit confirmation) ----
(defun kill-current-buffer ()
  "Kill the current buffer, without confirmation."
  (interactive)
  (kill-buffer (current-buffer)))
;

;---- default mode for new buffers ----
(setq default-major-mode 'text-mode)
(setq text-mode-hook
      '(lambda ()
	 (auto-fill-mode 0)
	 ))

;;;

;---Scroll settings ---
; Number of lines to scroll when the cursor moves up and down out of the window.
; 0 means always center (scroll-step is an old variable, not used now). It is not used now.)
(setq scroll-conservatively 1)
(setq scroll-margin 4)

;
;;;

;---- hexl-mode ----
(setq auto-mode-alist
      (append '(
                ("\\.bin$" . hexl-mode) ; .bin file : hexl-mode
                ("\\.prg$" . hexl-mode) ; .prg file : hexl-mode
                ) auto-mode-alist))


;--- c-mode ----
(setq-default tab-width 4)
(setq indent-tabs-mode nil)
(setq-default indent-tabs-mode nil)

(setq auto-mode-alist
      (append '(
                ("\\.h$" . c-mode) ; .h file : c-mode
                ("\\.cmn$" . c-mode) ; .cmn file : c-mode
                ) auto-mode-alist))
;
(defun my-init-on-c-mode ()
  (progn
  (c-set-style "k&r") ;style for "Programming Language C (aka K&R)
  (hide-ifdef-mode 1) ;in c-mode, hide-ifdef-mode is on
  (hs-minor-mode 1)

  (setq c-basic-offset 4)
  (setq tab-width 4)
  (setq indent-tabs-mode nil)

;  (semantic-mode 1)
  )
)

;
(add-hook
 'c-mode-hook
 '(lambda()
    (my-init-on-c-mode)
))

(add-hook
 'c++-mode-hook
 '(lambda()
    (my-init-on-c-mode)
))
;;;

(when (locate-library "electric")
  (setq electric-indent-mode nil)
  )

;------ Using the shell from Emacs -----
(global-set-key "\C-cR" 'rename-buffer)
;
;;; If you use Cygwin's bash
(if (featurep 'w32) ; NTEmacs
    (let ((my-shell-exec-path ""))
      (if (file-exists-p "c:/msys64")
          (setq my-shell-exec-path "c:/msys64")
        (if (file-exists-p "c:/usr/git")
            (setq my-shell-exec-path "c:/usr/git")
          ))

      (progn
        (setq explicit-shell-file-name (concat my-shell-exec-path "/usr/bin/bash.exe")) ;; For shell mode
        (setq shell-file-name (concat my-shell-exec-path "/usr/bin/sh.exe")) ; for shell commands
        (setq shell-command-switch "-c")
      ))
)
;

;;; argument-editing configuration
(when (locate-library "mw32script")
  (require 'mw32script)
  (mw32script-init)
)

;
;;; coding-system configuration
(add-hook 'shell-mode-hook
          (lambda ()
;       (set-buffer-process-coding-system 'undecided-dos 'sjis-unix) ; which was OK in Meadow 1.15
;       (set-buffer-process-coding-system 'sjis-dos 'sjis-unix)   ; Meadow 2.XX and later must do this
;       (set-buffer-process-coding-system 'utf-8-unix 'utf-8-unix) ; cygwin 1.7 support
;       (set-buffer-process-coding-system 'sjis-unix 'utf-8-unix) ; cygwin 1.7 support
;       (set-buffer-process-coding-system 'utf-8-unix 'sjis-unix) ; cygwin 1.7 support
        )
      )

(add-hook 'shell-mode-hook 'ansi-color-for-comint-mode-on)

;;; ^Take M
(add-hook 'comint-output-filter-functions 'shell-strip-ctrl-m nil t)
;
;;; completion in shell-mode (for drive letter)
(setq shell-file-name-chars "~/A-Za-z0-9_^$!#%&{}@'`.,;()-")
;

;---- shell-command (M-!) ----
(when (locate-library "shell-command")
  (require 'shell-command) ; M-! completion with shell-command in (shell-command.el)
)

; ---- Backup ----
;
(setq make-backup-files nil) ;create backup files or
(setq backup-inhibited t)
;
(defconst my-backup-save-dir "~/trash")

(if (file-exists-p my-backup-save-dir)
 (define-key global-map "\C-x\C-s" 'my-backup-save2) ;Create backups in a specific directory.
)

;;
;; my-backup-save-dir/%y%m%d/ filename. Create backup at %H%M%S.
;;
; (ex) ~/trash/031020/test.txt.143300 (save test.txt at 2003/10/20 14:33:00)
;;
(defun my-backup-save ()
(interactive)
(let( (my-backup-save-path (directory-file-name (expand-file-name (concat my-backup-save-dir "/" (format-time-string "%y%m%d" (current-time))))))
      )
  (unless (file-exists-p my-backup-save-path) ;create only if it does not exist
      (make-directory my-backup-save-path)
      )
  (if (buffer-modified-p (current-buffer))
      (append-to-file 1 (1+ (buffer-size))
		      (expand-file-name
		       (concat (car (split-string (buffer-name) "<")) "." (format-time-string "%H%M%S" (current-time)))
		       my-backup-save-path)))
  (save-buffer)
    )
)
;;

;;
;; Create backup at my-backup-save-dir/%Y/%m/%d/%H%M%S. filename.
;;
; (ex) ~/trash/2003/10/20/143300.test.txt (save test.txt at 2003/10/20 14:33:00)
;;
(defun my-backup-save2 ()
(interactive)
(let(
     (my-backup-save-path-year  (directory-file-name (expand-file-name (concat my-backup-save-dir "/" (format-time-string "%Y" (current-time)) ))))
     (my-backup-save-path-month (directory-file-name (expand-file-name (concat my-backup-save-dir "/" (format-time-string "%Y" (current-time)) "/" (format-time-string "%m" (current-time)) ))))
     (my-backup-save-path-day   (directory-file-name (expand-file-name (concat my-backup-save-dir "/" (format-time-string "%Y" (current-time)) "/" (format-time-string "%m" (current-time)) "/" (format-time-string "%d" (current-time))))))
      )
  (unless (file-exists-p my-backup-save-path-year) ;create only if it does not exist
      (make-directory my-backup-save-path-year)
      )

  (unless (file-exists-p my-backup-save-path-month) ;create only if it does not exist
      (make-directory my-backup-save-path-month)
      )

  (unless (file-exists-p my-backup-save-path-day) ;create only if it does not exist
      (make-directory my-backup-save-path-day)
      )

  (if (buffer-modified-p (current-buffer))
      (append-to-file 1 (1+ (buffer-size))
		      (expand-file-name
		       (concat (format-time-string "%H%M%S" (current-time)) "." (car (split-string (buffer-name) "<")))
		       my-backup-save-path-day)))
  (save-buffer)
    )
)
;;


;---- kill/yank ----
;;Do not put multiple strings with the same content in a kill-ring.
;;(If the content is already in kill-ring when you do kill-ring-save etc., the content will be merged into one string at the top of kill-ring,
;;kill-ring-save, etc., if the content is already in the kill-ring, it will be combined into one string at the top of the kill-ring).
(defadvice kill-new (before ys:no-kill-new-duplicates activate)
  (setq kill-ring (delete (ad-get-arg 0) kill-ring)))
;
;;browse-kill-ring.el
(use-package browse-kill-ring
  :ensure t
  :config
  (global-set-key (kbd "C-c y") 'browse-kill-ring)
  )
;
(global-set-key "\M-y" 'yank-pop-forward)
(global-set-key "\C-\M-y" 'yank-pop-backward)

;---- isearch ----
;While isearch is running, press C-k to edit the string in the minibuffer
;C-k to edit the string in the minibuffer.
;This allows you to use Japanese characters as well.
(define-key isearch-mode-map "\C-k" 'isearch-edit-string)

;;highlight all matched strings in i-search (requires ishl.el)
(and window-system
     (not (boundp 'isearch-lazy-highlight-search))
     (locate-library "ishl")
     (autoload 'ishl-mode "ishl" nil t)
     (setq ishl-initial-delay 0.25
           ishl-delay 0.05)
     (add-hook 'isearch-mode-hook
               #'(lambda () (ishl-mode 1))))


;---- bookmark ----
(setq bookmark-save-flag 1)
(let ((my-bookmark-file "~/.emacs.private.d/.emacs.bmk"))
       (when (file-exists-p my-bookmark-file)
         (setq bookmark-default-file my-bookmark-file)))

;---- other ----
(transient-mark-mode 1) ;highlight-region
(show-paren-mode 1) ;highlight corresponding parentheses
(setq next-line-add-newlines nil) ;Disallow adding new lines with newline at the end of buffer
(setq kill-whole-line t) ;kill-line(C-k) to include newlines at the end of a line
(setq visible-bell t) ;Flash the screen instead of sounding (visible bell)
(setq-default auto-save-interval 1000) ;Number of keyboard input characters between auto-saves (default:300)
(setq-default truncate-lines t)
(setq-default truncate-partial-width-windows nil) ;Wrap off-screen text when splitting window

; display part of the path of the open file to distinguish between buffers with the same name
(require 'uniquify)
(setq uniquify-buffer-name-style 'post-forward-angle-brackets)
;;

;;
; display line numbers on the left side
;(require 'wb-line-number)
;(wb-line-number-toggle)

;---- redo ----
;(when (locate-library "redo")
;  (require 'redo)
;  (define-key global-map [?\C-.] 'redo)
;)
;;
(define-key global-map [?\C-.] 'undo-redo)

;;;; When region is active, use Backspace to remove it
(when transient-mark-mode
  (defadvice backward-delete-char-untabify
    (around ys:backward-delete-region activate)
    (if mark-active
        (delete-region (region-beginning) (region-end))
      ad-do-it)))
;;

;---- abbrev (abbreviation expansion) ----
;(static)
(cond
 ((file-exists-p "~/.abbrev_defs") ; only if .abbrev_defs exists in home directory
  (setq abbrev-file-name "~/.abbrev_defs")
  (read-abbrev-file)
    )
 )
(setq save-abbrevs t) ; Set to save .abbrev_defs when exiting Emacs
;
;(dynamic)

(define-key global-map "\C-c\C-j" 'dabbrev-expand)  ; (custom)

(define-key global-map "\C-j" 'dabbrev-expand)  ; (custom)

(setq dabbrev-abbrev-char-regexp "\\w\\|\\s_") ;Use Japanese
(setq dabbrev-case-replace nil) ; Set case
;;

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Auto Lookup
;;;
;; Programs used to obtain translations
(setq auto-lookup-backend 'sdic)
; (setq auto-lookup-backend 'sdic)

;
;; auto-lookup-mode, global-autolookup-mode
(autoload 'auto-lookup-mode "autolookup"
          "Minor mode to automatically display translations of words under point" t)
(autoload 'global-auto-lookup-mode "autolookup"
          "Activate a minor mode on all buffers that automatically displays the translation of the word below the point.
Activate on all buffers." t)
;
;; Time (in seconds) before displaying the translation
(setq auto-lookup-interval 1)
;
(global-set-key "\C-cml" 'auto-lookup-mode)
;;; Auto Lookup configuration ends here


;----ediff----
(global-set-key "\C-cdd" 'ediff)
(global-set-key "\C-cdr" 'ediff-revision)
(setq ediff-window-setup-function 'ediff-setup-windows-plain) ; don't show toolbar in a separate frame
(setq-default ediff-auto-refine-limit 10000) ; maximum bytes to highlight changes
(setq ediff-split-window-function 'split-window-horizontally)

(custom-set-faces
 ;; custom-set-faces was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(ansi-color-black ((t (:background "Gray" :foreground "White"))))
 '(ansi-color-blue ((t (:background "blue2" :foreground "deep sky blue"))))
 '(ansi-color-yellow ((t (:background "yellow3" :foreground "Yellow"))))
 '(ediff-current-diff-A ((t (:foreground "firebrick" :background "pale green"))))
 '(ediff-current-diff-B ((t (:foreground "DarkOrchid" :background "Yellow"))))
 '(ediff-fine-diff-A ((t (:foreground "Navy" :background "sky blue"))))
 '(ediff-fine-diff-B ((t (:foreground "Black" :background "cyan"))))
 '(magit-reflog-checkout ((t (:foreground "green"))))
 '(transient-blue ((t (:foreground "deep sky blue" :inherit transient-key))))
 '(which-func ((t (:foreground "Green")))))



;;

;;---- grep-find ----
(setq grep-find-command "/bin/find . -type f \\( -name \"*.c\" -o -name \"*.h\" -o -name \"*.hpp\" -o -name \"*.cpp\" -o -name \"*.java\" -o -name \"*.py\" -o -name \"*.rst\" -o -name \"*.sh\" -o -name \"*.el\" -o -name \"*.yaml\" -o -name \"*.yml\" -o -name \"*.json\" -o -name \"Makefile\" -o -name \"*.mk\" -o -name \"*.js\" -o -name \"*.go\" -o -name \"Kconfig*\" -o -name \"*.rs\" \\) | xargs grep -n ")
;;
;(global-set-key "\C-cgg" 'grep-find)

;; Save settings and exit. Load on startup.
;(desktop-load-default)
;(desktop-read)
;; The first time you do this, you need to save the state explicitly with M-x desktop-save.
;;

;---- disable function ----
(put 'narrow-to-region 'disabled nil) ;disable narrowing (only allow access to region selections)

;---- function redefined ----
;previous-line (arg)
;defun warning when moving the cursor up at the beginning of a buffer
(defun previous-line (arg)
 (interactive "p")
 (condition-case nil
  (line-move (- arg))
  (beginning-of-buffer)))
;
;;

; ---- custom function ----
(define-key global-map "\C-x7" 'insert-date)       ; (custom)
;
(defun insert-date ()
  "Insert the date."
  (interactive)
  (shell-command "date '+%y%m%d(%k:%M)'" t)
  (end-of-line)
  (delete-char 1)
)
;

;; my-dired-kill-dired-buffers ()
; kill all Dired-mode buffers in buffer-list
;
(defun my-dired-kill-dired-buffers ()
  "Remove dired-mode buffers."
  (interactive)
  (let ((bl (buffer-list)) (kill-list '()))
    (setq temp-buffer (current-buffer))
    (while bl
      (set-buffer (car bl))

      (if (and (stringp mode-name) (string-match "Dired by \\(name\\|date\\)" mode-name))
	  (add-to-list 'kill-list (car bl)))

      (setq bl (cdr bl)))
    (while kill-list
      (kill-buffer (car kill-list))
      (setq kill-list (cdr kill-list))))
  )
;
;;

(unless (featurep 'w32)
  ; To build this, you need to install "cmake" and "libtool-bin" first
  (use-package vterm
    :ensure t
    )
  )

;; Start/switch shell
(global-set-key "\C-cs" 'char_select_shell)
(defun char_select_shell (arg)
  ""
  (interactive "c")
  (let ((my-shell-name))
    (setq my-shell-name (concat "*shell(" (char-to-string arg) ")*"))
    (if (eq (get-buffer my-shell-name) nil) ;if shell does not exist, start and name it
    (progn
      (if (locate-library "vterm")
          (vterm)
        (shell))
      (rename-buffer my-shell-name)
      )
      (switch-to-buffer (get-buffer my-shell-name)) ;if it exists, just switch
      )
    )
  )

;--- Window-related ---
(define-key global-map [S-left]  'shrink-window-horizontally) ;Resize split window (shift + <-)
(define-key global-map [S-right] 'enlarge-window-horizontally) ;resize split window (shift +->)
(define-key global-map [S-up] 'shrink-window) ;resize divided window (shift + up)
(define-key global-map [S-down] 'enlarge-window) ;resize divided window (shift + down)
;

;;; recenter + font-lock-fontify-buffer (not used)
(defun my-recenter-and-fontify-buffer ()
  (interactive)
  (recenter)
  (font-lock-fontify-buffer))
;;



; ---- personal settings ----

;--- remove "Encoded-kbd" from mode-line ----
(let ((elem (assq 'encoded-kbd-mode minor-mode-alist)))
  (when elem
    (setcar (cdr elem) "")))

;;reverse the upcase-word and downcase-word arguments +/-.
(define-key global-map "\M-u" 'my-upcase-word) ;Convert the word before the cursor to upper case
(define-key global-map "\M-l" 'my-downcase-word) ;Convert word before cursor to lowercase
;M-- M-u to convert word behind cursor to upper case
;M-- M-l to lowercase the word behind the cursor
(defun my-upcase-word (arg)
  (interactive "p")
  (upcase-word (- arg))
)
;
(defun my-downcase-word (arg)
  (interactive "p")
  (downcase-word (- arg))
)
;;

;=== occur ===
(when (locate-library "color-occur")
  (load "color-occur")
)

;---- w3m ----
;(use-package w3m
;  :ensure t
;  :config
;  (add-hook 'w3m-mode-hook
;            '(lambda ()
;               (set-face-foreground 'w3m-anchor "DodgerBlue")
;               (set-face-foreground 'w3m-arrived-anchor "SteelBlue")
;               ))
;  )
;(autoload 'w3m "w3m" "Interface for w3m on Emacs." t)
;(autoload 'w3m-find-file "w3m" "w3m interface function for local file." t)
;(autoload 'w3m-browse-url "w3m" "Ask a WWW browser to show a URL." t)
;(autoload 'w3m-search "w3m-search" "Search QUERY using SEARCH-ENGINE." t)
;(autoload 'w3m-weather "w3m-weather" "Display weather report." t)
;(autoload 'w3m-antenna "w3m-antenna" "Report chenge of WEB sites." t)
;
;(add-hook 'w3m-mode-hook
;	  '(lambda ()
;	     (set-face-foreground 'w3m-anchor-face "DodgerBlue")
;	     (set-face-foreground 'w3m-arrived-anchor-face "SteelBlue")
;	     ))
;;;
;(global-set-key "\C-cmw" 'w3m)

;---- xwidget-webkit ----
(when (featurep 'xwidget-internal)
  (setq browse-url-browser-function 'xwidget-webkit-browse-url))

;;=== speedbar ===
(define-key global-map "\C-cbs" 'speedbar)
(define-key global-map "\C-cbb" 'speedbar-get-focus)
(define-key global-map "\C-cba" 'speedbar-toggle-show-all-files)

(add-hook 'speedbar-load-hook (lambda ()
                                (require 'semantic/sb)
                                (setq speedbar-update-flag nil)
                                (speedbar-disable-update)
                                (define-key global-map "\C-c:" 'speedbar-get-focus)
;                                (define-key global-map "\C-cg" 'speedbar-update-contents)
                                ))

;;=== mew ===
(autoload 'mew "mew" nil t)
(autoload 'mew-send "mew" nil t)

(setq mew-auto-get nil) ;; Don't fetch mail on startup

(setq mew-icon-directory "c:/usr/mew-3.3/etc")

  ;; Optional setup (Read Mail menu for Emacs 21):
  (if (boundp 'read-mail-command)
      (setq read-mail-command 'mew))

  ;; Optional setup (e.g. C-xm for sending a message):
  (autoload 'mew-user-agent-compose "mew" nil t)
  (if (boundp 'mail-user-agent)
      (setq mail-user-agent 'mew-user-agent))
  (if (fboundp 'define-mail-user-agent)
      (define-mail-user-agent
        'mew-user-agent
        'mew-user-agent-compose
        'mew-draft-send-message
        'mew-draft-kill
        'mew-send-hook))

(setq mew-user "username")
(setq mew-mail-domain "example.co.jp")
(setq mew-smtp-server "smtp.example.co.jp")  ;; if not localhost
(setq mew-pop-user "user")                   ;; (user-login-name)
(setq mew-pop-server "pop3.example.co.jp")   ;; if not localhost
(setq mew-pop-auth 'pass)

(setq mew-use-cached-passwd t) ;;temporarily store passwords
(setq mew-passwd-reset-timer nil)
(setq mew-use-timer t) ; Password storage time

(setq mew-pop-delete nil) ;;;; Leave mail on server


;;; === mhc ====
;Mew (since 1.94) user: ;Mew (since 1.94) user: ;Mew (since 1.94) user
(setq mhc-mailer-package 'mew)
(autoload 'mhc-mode "mhc" nil t)
(add-hook 'mew-summary-mode-hook 'mhc-mode)
(add-hook 'mew-virtual-mode-hook 'mhc-mode)
(add-hook 'mew-message-hook      'mhc-misc-hdr-decode)

(setq mhc-base-folder "+schedule")


;; === recentf ===
(when (locate-library "recentf")
  (require 'recentf)
  (let ((my-recentf-file "~/.emacs.private.d/.recentf"))
    (when (file-exists-p my-recentf-file)
      (setq recentf-save-file my-recentf-file)))
  (setq recentf-auto-cleanup 'never)
  (if (featurep 'w32) ; NTEmacs
      (progn
        (setq recentf-save-file-coding-system 'japanese-shift-jis)
        ))
  (recentf-mode 1)
  (setq recentf-max-menu-items 50) ;Number to display in the menu bar
  (setq recentf-max-saved-items 70) ;maximum number of saved items
  (define-key global-map "\C-crf" 'recentf-open-files)
  (define-key global-map "\C-cre" 'recentf-edit-list)
  (setq recentf-exclude '(".*\.cache"))
)

;; === hide-ifdef ===
(add-hook 'hide-ifdef-mode-hook
	  (function (lambda ()
		      (define-key hide-ifdef-mode-submap "@" 'hide-ifdef-block)
		      (define-key hide-ifdef-mode-submap "a" 'show-ifdef-block)

		      (define-key hide-ifdef-mode-submap "f" 'forward-ifdef )
		      (define-key hide-ifdef-mode-submap "b" 'backward-ifdef)
		      (define-key hide-ifdef-mode-submap "n" 'next-ifdef    )
		      (define-key hide-ifdef-mode-submap "p" 'previous-ifdef)
)))


(setq hide-ifdef-mode-hook
      (lambda ()
        (if (not hide-ifdef-define-alist)
            (setq hide-ifdef-define-alist
                  '((default1 CONFIG_BOARD1 \1)
                    (default2 CONFIG_BOARD2 \1)
                    )))
        (hide-ifdef-use-define-alist 'default1)
        ))

(setq hide-ifdef-initially t)
(setq hide-ifdef-lines nil) ; if t, do not show #if, #ifdef, #ifndef, #else, #endif, etc. lines
(setq hide-ifdef-shadow t)

;; === hideshow.el ===
(setq hs-hide-comments-when-hiding-all nil)

(when (locate-library "filecache")
  (require 'filecache)
)
(add-hook 'minibuffer-setup-hook
          '(lambda ()
             (local-set-key "\C-c\C-i" 'file-cache-minibuffer-complete)))

(define-key global-map [home] 'beginning-of-buffer)
(define-key global-map [end] 'end-of-buffer)

;;;--- w32-symlinks (06.05.10)---
;---Windows links can be used to navigate directories.
;
(when (locate-library "w32-symlinks")
  (require 'w32-symlinks)
  (setq w32-symlinks-shortcut-target t))


;;; ---- toggle tab width (06.05.10) ---
(define-key global-map "\C-ct4"
  #'(lambda (arg) (interactive "p") (setq tab-width 4)))

(define-key global-map "\C-ct8"
  #'(lambda (arg) (interactive "p") (setq tab-width 8)))

;---- vc-svn ----
(when (locate-library "vc-svn")
  (require 'vc-svn)
  )

;---- AUCTex ----
(when (locate-library "tex-site")
  (require 'tex-site)
  (require 'tex)

  (setq TeX-default-mode 'japanese-Latex-mode)
  (setq japanese-LaTeX-default-style "jsarticle")
  (setq japanese-LaTeX-command-default "pLaTeX")
  (setq kinsoku-limit 10)
  (setq LaTeX-indent-level 4)
  (setq LaTeX-item-indent 2)
                                        ;(add-to-list 'TeX-output-view-style
                                        ;             '("^dvi$" "." "dvipdfmx %dS %d && open %s.pdf"))
;  (add-to-list 'TeX-output-view-style
;               '("^dvi$" "." "dvipdfmx.exe %dS %d && \"C:/Program Files/Adobe/Reader 9.0/Reader/AcroRd32.exe\" %s.pdf" ))

;  (setq TeX-view-program-selection '((output-dvi "DVIviewer")))
)

;---- org-mode ----
(setq org-startup-with-inline-images t)
(let ((my-org-mode-init-file "~/.emacs.private.d/init-org.el"))
  (when (file-exists-p my-org-mode-init-file)
    (load-file my-org-mode-init-file)))

;---- tramp ----
;(when (locate-library "tramp")
;  (require 'tramp)
;  )
;(setq ange-ftp-ftp-program-name "c:/usr/ftp.exe")

;(setq tramp-debug-to-file t)
;(customize-set-variable 'tramp-default-method "ftp")
;(setq remote-file-name-inhibit-locks t)
;(setq tramp-default-method "ftp")
;(when (eq window-system 'w32)
;;  (setq tramp-default-method "pscp")
;;  (setq tramp-default-method "ftp")
;;  (setq tramp-use-ssh-controlmaster-options nil)
;)

(dolist (rx-mode '(("/docker:.*\\.c\\'"   . c-mode)
                   ("/docker:.*\\.h\\'"   . c-mode)
                   ("/docker:.*\\.cc\\'"  . c++-mode)
                   ("/docker:.*\\.cxx\\'" . c++-mode)
                   ("/docker:.*\\.cpp\\'" . c++-mode)
                   ("/docker:.*\\.hpp\\'" . c++-mode)
                   ("/docker:.*\\.hh\\'"  . c++-mode)))
  (add-to-list 'auto-mode-alist rx-mode))

(defun explorer-current-directory ()
  "explorer current diretory"
  (interactive)
  (let (now-command-opt-str)
    (setq now-command-opt-str (concat (mapcar '(lambda (x) (if(= x ?/) ?\\ x)) (string-to-list default-directory))))
    (start-process "*explorer*" nil "explorer.exe" now-command-opt-str)
    )
  )
(global-set-key "\C-ce" 'explorer-current-directory)

;---- ECB(Emacs Code Browser) ----
;(when (locate-library "ecb")
;  (require 'ecb)
;;  (custom-set-variables '(ecb-options-version "2.40"))
;  )

;---- auto-complete ----
;(when (locate-library "auto-complete")
;  (require 'auto-complete-config)
;  (ac-config-default)
;  )

;---- company ----
(use-package company
  :ensure t
  :config
  (global-company-mode t)
  (setq company-transformers '(company-sort-by-backend-importance)) ;; sort order
  (setq company-idle-delay nil) ; Default is 0.5
  (setq company-minimum-prefix-length 3) ; Default is 4
  (setq company-selection-wrap-around t) ; Back to the top when going to the below further on the most candidate bottom
  (setq completion-ignore-case t)
  (setq company-dabbrev-downcase nil)
  (global-set-key (kbd "C-M-i") 'company-complete)
  (define-key company-active-map (kbd "C-n") 'company-select-next) ;; Select next or privious candidate with C-n, C-p
  (define-key company-active-map (kbd "C-p") 'company-select-previous)
  (define-key company-search-map (kbd "C-n") 'company-select-next)
  (define-key company-search-map (kbd "C-p") 'company-select-previous)
  (define-key company-active-map (kbd "C-s") 'company-filter-candidates) ;; Narrow down with C-s
  (define-key company-active-map (kbd "C-i") 'company-complete-selection) ;; Determin the candidate with TAB
  (define-key company-active-map [tab] 'company-complete-selection) ;; Determin the candidate with TAB
  (define-key company-active-map (kbd "C-f") 'company-complete-selection) ;; Determin the candidate with C-f
  (define-key emacs-lisp-mode-map (kbd "C-M-i") 'company-complete) ;; Use company-mode completion with C-M-i on various major-mode

;  ;; Relation with yasnippet
;  (defvar company-mode/enable-yas t
;    "Enable yasnippet for all backends.")
;  (defun company-mode/backend-with-yas (backend)
;    (if (or (not company-mode/enable-yas) (and (listp backend) (member 'company-yasnippet backend)))
;        backend
;      (append (if (consp backend) backend (list backend))
;              '(:with company-yasnippet))))
;  (setq company-backends (mapcar #'company-mode/backend-with-yas company-backends))
  )

;(when (locate-library "completion-preview")
;  (completion-preview-mode 1)
;  ;; Enable Completion Preview mode in code buffers
;  (add-hook 'prog-mode-hook #'completion-preview-mode)
;  ;; also in text buffers
;  (add-hook 'text-mode-hook #'completion-preview-mode)
;  ;; also in eshell-buffers
;  (add-hook 'eshell-mode-hook #'completion-preview-mode)
;
;  ;; and in \\[shell] and friends
;  (with-eval-after-load 'comint
;    (add-hook 'comint-mode-hook #'completion-preview-mode))
;
;  (setq completion-preview-minimum-symbol-length 3)
;
;  ;; Non-standard commands to that should show the preview:
;
;  ;; Org mode has a custom `self-insert-command'
;  (push 'org-self-insert-command completion-preview-commands)
;  ;; Paredit has a custom `delete-backward-char' command
;  (push 'paredit-backward-delete completion-preview-commands)
;
;  ;; Bindings that take effect when the preview is shown:
;
;  ;; Cycle the completion candidate that the preview shows
;  (keymap-set completion-preview-active-mode-map
;              "C-M-n" #'completion-preview-next-candidate)
;  (keymap-set completion-preview-active-mode-map
;              "C-M-p" #'completion-preview-prev-candidate)
;
;  ;; Convenient alternative to C-i after typing one of the above
;  ;; (keymap-set completion-preview-active-mode-map
;  ;;             "M-i" #'completion-preview-insert)
;
;  (keymap-set completion-preview-active-mode-map
;              "C-M-i" #'completion-preview-complete)
;
;  (keymap-set completion-preview-active-mode-map
;              "<remap> <forward-word>" #'completion-preview-insert-word)
;  (keymap-set completion-preview-active-mode-map
;              "<remap> <forward-sexp>" #'completion-preview-insert-sexp)
;  )

;---- about buffer ----
(defun update-buffer-display ()
  "update buffer display"
  (interactive)
  (font-lock-fontify-buffer)
)

;---- calfw ----
(when (locate-library "calfw")
  (require 'calfw)
  )

;---- c-doc ----
(when (locate-library "c-doc")
  (require 'c-doc)
  (add-hook 'c-mode-common-hook
            '(lambda ()
               (local-set-key "\C-ci" 'c-doc-insert)))
  )

;---- plantuml ----
; you need to install "plantuml" first
(use-package plantuml-mode
  :ensure t
  :config
  (require 'plantuml-mode)
  (if (featurep 'w32)
      (setq plantuml-jar-path "C:\\usr\\gnu\\bin\\plantuml.jar")
    (setq plantuml-jar-path "/usr/share/plantuml/plantuml.jar"))
  (setq plantuml-default-exec-mode 'jar)
  (setq plantuml-output-type "png")
  (setq auto-mode-alist
        (append '(
                  ("\\.pu$" . plantuml-mode)
                  ("\\.puml$" . plantuml-mode)
                  ) auto-mode-alist))
  (global-set-key "\C-cpp" 'plantuml-preview-current-block)
  )

(use-package flycheck
  :ensure t
  :config
  (global-flycheck-mode)
;  (setq flycheck-check-syntax-automatically '(save idle-change mode-enabled))
;  (setq flycheck-idle-change-delay 3)

;  (flycheck-define-checker my-gcc
;    "A C/C++ checker using g++."
;    :command ("gcc" "-c" "-I../../inc" "-I." "-Ic:/msys64/mingw32/i686-w64-mingw32/include""-O1" "-Wall" source "-o" temporary-file-name)
;    :error-patterns  ((error line-start
;                             (file-name) ":" line ":" column ":" " Error: " (message)
;                             line-end)
;                      (error line-start
;                             (file-name) ":" line ":" column ":" " Fatal Error: " (message)
;                             line-end)
;                      (warning line-start
;                               (file-name) ":" line ":" column ":" " Warning: " (message)
;                               line-end))
;    :modes (c-mode c++-mode))
;
;  (add-hook 'c-mode-common-hook
;            '(lambda()
;               (flycheck-select-checker 'my-gcc)))

  (when (fboundp 'define-fringe-bitmap)
    (define-fringe-bitmap 'my-flycheck-fringe-indicator
      (vector #b00000000
              #b00000000
              #b00000000
              #b00000000
              #b00000000
              #b00001000
              #b00011100
              #b00111110
              #b01111111
              #b00111110
              #b00011100
              #b00001000
              #b00000000
              #b00000000
              #b00000000
              #b00000000
              #b00000000))

    (define-fringe-bitmap 'my-flycheck-fringe-indicator2
      (vector #b00000000
              #b00000000
              #b00000000
              #b00000000
              #b01000001
              #b01100011
              #b00110110
              #b00011100
              #b00011100
              #b00011100
              #b00110110
              #b01100011
              #b01000001
              #b00000000
              #b00000000
              #b00000000
              #b00000000))
    )

  (flycheck-define-error-level 'error
    :overlay-category 'flycheck-error-overlay
    :fringe-bitmap 'my-flycheck-fringe-indicator2
    :fringe-face 'flycheck-fringe-error)

  (flycheck-define-error-level 'warning
    :overlay-category 'flycheck-warning-overlay
    :fringe-bitmap 'my-flycheck-fringe-indicator
    :fringe-face 'flycheck-fringe-warning)

  (flycheck-define-error-level 'info
    :overlay-category 'flycheck-info-overlay
    :fringe-bitmap 'my-flycheck-fringe-indicator
    :fringe-face 'flycheck-fringe-info)

  (set-face-foreground 'flycheck-fringe-error "red")
  (set-face-foreground 'flycheck-fringe-warning "magenta")
  (set-face-foreground 'flycheck-fringe-info "lightblue")
)

(use-package flycheck-pos-tip
  :ensure t
  :after flycheck-mode
  :config
  (with-eval-after-load 'flycheck
    (flycheck-pos-tip-mode))
)

(use-package fringe-helper
  :ensure t
)

(use-package git-gutter
  :ensure t
  :config
  (global-git-gutter-mode t)
)

(use-package git-gutter-fringe
  :ensure t
)

(use-package counsel
  :ensure t
  :config
  (counsel-mode 1)
)

(use-package swiper
  :ensure t
  :config
  (global-set-key (kbd "C-c a") 'swiper)
)

;---- bazel-mode ----
(when (locate-library "bazel-mode")
  (require 'bazel-mode)
;  (add-hook 'bazel-mode-hook (lambda () (add-hook 'before-save-hook #'bazel-format nil t)))

  (setq auto-mode-alist
        (append '(
;                  ("\\BUILD.*" . bazel-mode)
                  ("\\.BUILD$" . bazel-mode)
                  ("\\.bazelrc$" . bazel-mode)
                  ) auto-mode-alist))

)

;---- emojify ----
;(when (locate-library "emojify")
;  (require 'emojify)
;  (global-emojify-mode)
;  )

(use-package rust-mode
  :ensure t
  :custom rust-format-on-save t)

(use-package cargo
  :ensure t
  :hook (rust-mode . cargo-minor-mode))

(defun my/copilot-regenerate-commit-message ()
  "Clear the commit message body and regenerate it with Copilot."
  (interactive)
  (when (fboundp 'copilot-chat-stop) (ignore-errors (copilot-chat-stop)))
  (widen)
  (let ((cc (or comment-start "#")))
    (goto-char (point-min))
    (delete-region (point-min)
                   (if (re-search-forward (concat "^" (regexp-quote cc)) nil t)
                       (line-beginning-position)
                     (point-max))))
  (goto-char (point-min))
  (insert "\n")
  (goto-char (point-min))
  (message "Copilot: generating... do not move point until it lands")
  (copilot-chat-insert-commit-message))

(use-package magit
  :ensure t
  :config
  (define-key global-map "\M-o" 'magit)
  (define-key magit-mode-map (kbd "q")
              (lambda () (interactive) (magit-mode-bury-buffer t)))
  (defun mu-magit-kill-buffers ()
    "Restore window configuration and kill all Magit buffers."
    (interactive)
    (let ((buffers (magit-mode-get-buffers)))
      (magit-restore-window-configuration)
      (mapc #'kill-buffer buffers)))
  (bind-key "q" #'mu-magit-kill-buffers magit-status-mode-map)
  (with-eval-after-load 'git-commit
    ;; C-c m : re-make (remove original message and re-generate)
    (define-key git-commit-mode-map (kbd "C-c m") #'my/copilot-regenerate-commit-message)
    ;; C-c M : insert instantly (original behavior)
    (define-key git-commit-mode-map (kbd "C-c M") #'copilot-chat-insert-commit-message))
;  (add-hook 'git-commit-setup-hook 'copilot-chat-insert-commit-message)
  (magit-add-section-hook 'magit-status-sections-hook
                          'magit-insert-worktrees nil t)
  (if (featurep 'w32) ; NTEmacs
      (setq magit-refresh-status-buffer nil)))

(use-package forge
  :ensure t
  :after magit-mode
)

(use-package lsp-mode
  :ensure t
  :demand t
  :hook
  (java-mode . lsp)
  (rust-mode . lsp-deferred)
  (c-mode . lsp)
  (c++-mode . lsp)
  (python-mode . lsp)
  (sh-mode . lsp)
  (js-mode . lsp)
  (typescript-mode . lsp)
  (go-mode . lsp)
  (zig-mode . lsp-deferred)
  :custom
  (lsp-rust-server 'rust-analyzer)
  (lsp-zig-zls-executable "zls")
  :config
  (setq lsp-references-exclude-definition t) ; "If non-nil, exclude declarations when finding references."
  (setq exec-path (cons (expand-file-name "~/bin") exec-path))

  (global-set-key [?\C-,] 'xref-go-back)

;  (setq lsp-keymap-prefix "C-c l")

;  (global-set-key "\M-t" 'lsp-goto-implementation)
;  (global-set-key "\M-r" 'lsp-find-references)
;  (global-set-key "\M-s" 'lsp-find-definition)
  (global-set-key "\C-cli" 'lsp-goto-implementation    )
  (global-set-key "\C-cld" 'lsp-find-definition        )
  (global-set-key "\C-clr" 'lsp-find-references        )
  (global-set-key "\C-clh" 'lsp-describe-thing-at-point)
  (global-set-key "\C-cls" 'lsp-workspace-restart)

;  (setq lsp-enable-symbol-highlighting t)    ; 1. Symbol highlighting
;  (setq lsp-ui-doc-enable t)                 ; 2. lsp-ui-doc - on hover dialogs. * disable via
;  (setq lsp-ui-doc-show-with-cursor nil)     ;    * disable cursor hover (keep mouse hover)
;  (setq lsp-ui-doc-show-with-mouse nil)      ;    * disable mouse hover (keep cursor hover)
;  (setq lsp-lens-enable t)                   ; 3. Lenses
;  (setq lsp-headerline-breadcrumb-enable t)  ; 4. Headerline
;  (setq lsp-ui-sideline-enable t)            ; 5. Sideline code actions * disable whole sideline via
  (setq lsp-ui-sideline-show-code-actions t) ;    * hide code actions
;  (setq lsp-ui-sideline-enable t)            ; 6. Sideline hover symbols * disable whole sideline via
;  (setq lsp-modeline-code-actions-enable t)  ; 7. Modeline code actions
;  (setq lsp-diagnostics-provider :auto)      ; 8. Flycheck (or flymake if no flycheck is present)
;  (setq lsp-ui-sideline-enable t)            ; 9. Sideline diagnostics * disable whole sideline via
;  (setq lsp-ui-sideline-show-diagnostics t)  ;    * hide only errors
;  (setq lsp-eldoc-enable-hover t)            ; 10. Eldoc
;  (setq lsp-modeline-diagnostics-enable t)   ; 11. Modeline diagnostics statistics
;  (setq lsp-signature-auto-activate nil)     ; 12. Signature help
;  '(lsp-signature-auto-activate '(:on-trigger-char :on-trigger-char));; you could manually request them via `lsp-signature-activate`
;  (setq lsp-signature-render-documentation t); 13. Signature help documentation (keep the signatures)
;  (setq lsp-completion-provider :capf)       ; 14. Completion (company-mode)
;  (setq lsp-completion-show-detail t)        ; 15. Completion item detail
;  (setq lsp-completion-show-kind t)          ; 16. Completion item kind

;  (setq lsp-clients-clangd-executable "/snap/bin/clangd")
;  (with-eval-after-load 'lsp-mode
;    (require 'lsp-clangd))

  (setq lsp-rust-analyzer-server-command
        '("~/.cargo/bin/rust-analyzer"))
)

(with-eval-after-load 'lsp-mode
  (unless (gethash 'clangd lsp-clients)
    (lsp-register-client
     (make-lsp-client
      :new-connection (lsp-stdio-connection '("clangd"))
      :major-modes '(c-mode c++-mode objc-mode cuda-mode
                            c-ts-mode c++-ts-mode)
      :server-id 'clangd))))

(use-package lsp-docker
  :ensure t
  :after lsp-mode
  :config
  (defun my/lsp-docker-start-if-project ()
    (when (and (fboundp 'lsp-workspace-root) (lsp-workspace-root))
      (lsp-docker-start)))
  (add-hook 'c-mode-common-hook #'my/lsp-docker-start-if-project))

;(setq lsp-clients-clangd-executable "clangd")
;(setq lsp-clients-clangd-args '("--background-index" "--header-insertion-decorators=0"))

;(setq lsp-clients-clangd-executable "")
;(setq lsp-clients-clangd-args '(""))

;(add-hook 'lsp-mode-hook #'lsp-docker-start)
;(setq lsp-disabled-clients '(clangd))
;(setq lsp-disabled-clients '(clangd semgrep-ls))

(use-package lsp-java
  :ensure t
  :after lsp-mode
  )

(use-package lsp-ui
  :ensure t
  :after lsp-mode
  )

(use-package dap-mode
  :ensure t
  :after lsp-mode
  :config
  (dap-auto-configure-mode)
  (global-set-key "\C-cpdd" 'dap-java-debug)
  (global-set-key "\C-cpdm" 'dap-java-debug-test-method)
  (global-set-key "\C-cpdc" 'dap-java-debug-test-class )
  (global-set-key "\C-cprm" 'dap-java-run-test-method  )
  (global-set-key "\C-cprt" 'dap-java-run-last-test    )
  (global-set-key "\C-cprc" 'dap-java-run-test-class   )
  )

(use-package dap-cpptools
  :after dap-mode
  )

(use-package lsp-pyright
  :ensure t
  :after lsp-mode
  )

;(use-package ccls
;  :ensure t
;  :hook ((c-mode c++-mode objc-mode cuda-mode) .
;         (lambda () (require 'ccls) (lsp))))
;
;(setq ccls-executable "~/bin/ccls")
;(setq ccls-args '("--init={\"cache\": {\"directory\": \"/tmp/ccls-cache\"}}"))

(defvar wl-copy-process nil) ; This variable must be outside the following block.
(when (and (featurep 'pgtk)
           (let ((wd (getenv "WAYLAND_DISPLAY")))
             (and wd (not (string-empty-p wd)))))
    ; you need to install "wl-clipboard" first
    (if (and (zerop (call-process "which" nil nil nil "wl-copy"))
             (zerop (call-process "which" nil nil nil "wl-paste")))
        ;; credit: yorickvP on Github
        (progn
          (setq wl-copy-process nil)
          (defun wl-copy (text)
            (setq wl-copy-process (make-process :name "wl-copy"
                                                :buffer nil
                                                :command '("wl-copy" "-f" "-n")
                                                :connection-type 'pipe))
            (process-send-string wl-copy-process text)
            (process-send-eof wl-copy-process))
          (defun wl-paste ()
            (if (and wl-copy-process (process-live-p wl-copy-process))
                nil ; should return nil if we're the current paste owner
              (with-temp-buffer
                (unless (zerop (call-process "wl-paste" nil t nil "-n"))
                  (error "Failed to call wl-paste"))
                (let ((result (buffer-substring-no-properties (point-min) (point-max))))
                  (replace-regexp-in-string "\r" "" result)))))
          ;; Avoid wl-paste on remote tramp buffers
          (defun my-tramp-aware-paste-function ()
            (if (tramp-tramp-file-p default-directory)
                (let ((local-buffer (get-buffer-create "*local-paste-temp*")))
                  (with-current-buffer local-buffer
                    (erase-buffer)
                    (let ((paste-content (wl-paste)))
                      (if (not paste-content)
                          (message "Paste content is nil. Skipping paste operation.")
                        (insert paste-content) ; Paste on local
                        (wl-copy (buffer-string))))) ; copy again
                  ;; Return nil for tramp buffers
                  nil)
              (wl-paste))) ; Use wl-paste as-is on local env
          (setq interprogram-cut-function 'wl-copy)
          (setq interprogram-paste-function 'my-tramp-aware-paste-function)))
      (message "wl-copy or wl-paste is not installed. Clipboard integration is disabled."))

;(defun wsl-copy-to-clipboard (text &optional push)
;  ""
;  (let ((process-connection-type nil))
;    (let ((proc (start-process "clip.exe" "*Messages*" "/mnt/c/Windows/System32/clip.exe")))
;      (process-send-string proc text)
;      (process-send-eof proc))))
;
;(setq interprogram-cut-function 'wsl-copy-to-clipboard)
;
;(defun wsl-paste-from-clipboard ()
;  ""
;  (let* ((raw (shell-command-to-string
;               "/mnt/c/Windows/System32/WindowsPowerShell/v1.0/powershell.exe -NoProfile -Command Get-Clipboard"))
;         (decoded (if (and raw (> (length raw) 0))
;                      (decode-coding-string raw 'cp932)
;                    "")))
;    decoded))
;
;(setq interprogram-paste-function 'wsl-paste-from-clipboard)


;---- buffer-history ----
(when (locate-library "buffer-history")
  (require 'buffer-history)
  (global-set-key "\C-cbm" 'buffer-history-save-current-position)
  (global-set-key "\C-cbl" 'buffer-history-list-display)
;  (global-set-key [?\C-,] 'buffer-history-pop-stack)
  ;; Add advice to run our function after `switch-to-buffer`
;  (advice-add 'switch-to-buffer :around 'my-switch-to-buffer)
)

;;---- private settings ----
(let ((my-private-init-file "~/.emacs.private.d/init-private-setting.el"))
  (when (file-exists-p my-private-init-file)
    (load-file my-private-init-file)))

(use-package kubernetes
  :ensure t
  )

(use-package docker
  :ensure t
  :config
  (global-set-key "\M-d" 'docker)
  ;;; --- Docker list: keep column widths even after `g` (revert-buffer) -------
  (defvar my-docker-images-widths '(("Repository" . 80))
    "Widths for docker images buffer.")
  (defvar my-docker-containers-widths '(("Image" . 60))
    "Widths for docker containers buffer.")

  (defun my-docker--set-widths (mapping)
    "Apply column WIDTHs per MAPPING ((\"Name\" . WIDTH) ...) to current tabulated list."
    (let* ((fmt (copy-sequence tabulated-list-format))
           (changed nil))
      (dotimes (i (length fmt))
        (let* ((col  (aref fmt i))
               (name (if (vectorp col) (aref col 0) (car col)))
               (w    (cdr (assoc name mapping))))
          (when w
            (setq changed t)
            (if (vectorp col) (aset col 1 w) (setcar (cdr col) w))
            (aset fmt i col))))
      (when changed
        (setq tabulated-list-format fmt)
        (setq-local truncate-lines t)
        (tabulated-list-init-header)
        (tabulated-list-print t))))

  (defun my-docker--apply-widths-for-current-mode (&rest _)
    "Detect docker list buffer kind and apply widths.
Designed to be used in `after-revert-hook` and on initial setup."
    (cond
     ((memq major-mode '(docker-images-mode docker-image-mode))
      (my-docker--set-widths my-docker-images-widths))
     ((memq major-mode '(docker-containers-mode docker-container-mode))
      (my-docker--set-widths my-docker-containers-widths))))

  (defun my-docker--setup ()
    "Install local hooks so `g` (revert-buffer) reapplies widths."
    (run-at-time 0 nil #'my-docker--apply-widths-for-current-mode)
    (add-hook 'after-revert-hook #'my-docker--apply-widths-for-current-mode nil t)
    (add-hook 'tabulated-list-revert-hook #'my-docker--apply-widths-for-current-mode nil t))

  (with-eval-after-load 'docker
    (dolist (hk '(docker-images-mode-hook docker-image-mode-hook
                                          docker-containers-mode-hook docker-container-mode-hook))
      (when (boundp hk)
        (add-hook hk #'my-docker--setup))))
  )

(use-package yaml-mode
  :ensure t
  )

(use-package dockerfile-mode
  :ensure t
  )

(use-package kconfig-mode
  :ensure t
  )

(use-package markdown-mode
  :ensure t
  :config
  (define-key markdown-mode-map (kbd "C-c C-t") nil)
  )

(use-package go-mode
  :ensure t
  )

; for emacsclient
(unless (server-running-p) (server-start))

;;---- mozc.el ----
;; you need to install "emacs-mozc" first
;(use-package mozc
;  :ensure t
;  :config
;  (setq default-input-method "japanese-mozc")
;  (setq mozc-leim-title "[あ]")
;;  (global-set-key [zenkaku-hankaku] 'toggle-input-method)
;;  (global-set-key (kbd "<zenkaku-hankaku>") 'toggle-input-method)
;  )

;;---- fcitx5 ----
; you need to install "fcitx5-mozc" first
(defun my-fcitx5-set-english ()
  "Switch fcitx5 to English mode (input off) at Emacs startup."
  (shell-command "fcitx5-remote -o"))
(add-hook 'after-init-hook #'my-fcitx5-set-english)

(defun my-fcitx5-indicator ()
  "Function to return a string indicating the status of fcitx5."
  (unless (file-remote-p default-directory)
    (let ((state (string-trim (shell-command-to-string "fcitx5-remote"))))
    (if (string= state "2")
        "[A]"
      "[あ]"))))

(unless (featurep 'w32)
  (setq-default mode-line-format
		(cons '(:eval (my-fcitx5-indicator)) mode-line-format))
  )

;;---- mermaid ----
(use-package ob-mermaid
  :ensure t
  :config
  (setq ob-mermaid-cli-path "/usr/bin/mmdc")
  )

(use-package mermaid-mode
  :ensure t
  )

; you need to install "markdown" first
(use-package markdown-preview-mode
  :ensure t
  :config
;  (add-to-list 'markdown-preview-stylesheets "https://raw.githubusercontent.com/richleland/pygments-css/master/emacs.css")
  (setq markdown-preview-stylesheets (list "http://thomasf.github.io/solarized-css/solarized-light.min.css"))
;  (setq markdown-preview-stylesheets (list "https://cdn.jsdelivr.net/npm/github-markdown-css@3.0.1/github-markdown.min.css"))
  (add-to-list 'markdown-preview-javascript "http://cdn.mathjax.org/mathjax/latest/MathJax.js?config=TeX-MML-AM_CHTML")
  )

(use-package repo
  :ensure t
  )

;---- github-tool ----
(use-package gh
  :ensure t
  )

(when (locate-library "github-tool")
  (require 'github-tool)
)

(use-package org-preview-html
  :ensure t
  )

;---- txl ----
;(use-package txl
;  :ensure t
;  :config
;  (setq txl-languages '(JA . EN-US))
;;  (setq txl-deepl-api-key "my-api-key")
;  (setq txl-deepl-api-url "https://api-free.deepl.com/v2/translate")
;  )

;---- go-translate ----
(use-package gt
  :ensure t
  :config
  ;; Initialize the default translator, let it translate between en and ja via Google Translate,
  (setq gt-langs '(en ja))

  ;; the result will be displayed in the Echo Area.
;  (setq gt-default-translator (gt-translator :engines (gt-google-engine)))

;  (setq gt-default-translator (gt-translator
;   :engines (gt-google-engine)
;   :render (list (gt-posframe-pop-render :if 'word) ; if current translation text is word, render with posframe
;                 (gt-alert-render :if '(and read-only not-word)) ; if text is not word and buffer is readonly, render with alert
;                 (gt-buffer-render))))               ; default, render with new buffer

  (setq gt-default-translator (gt-translator
   :engines (gt-google-engine)
   :render (list (gt-posframe-pop-render))
  ))
  (global-set-key "\C-c\C-t" 'gt-do-translate) ; Instead, disable this key combination in markdown-mode
)

(use-package terraform-mode
  :ensure t
  )

(use-package treemacs
  :ensure t
  :bind
  ("M-0" . treemacs)
  :config
  (setq treemacs-width 40
        treemacs-width-is-initially-locked nil
        treemacs--width-is-locked nil)
  )

(use-package lsp-treemacs
  :after (lsp-mode treemacs)
  :ensure t
  :bind
  ("C-c l t" . lsp-treemacs-symbols))
(add-hook 'c-mode-hook #'lsp)

(use-package projectile
  :ensure t
  )

(use-package treemacs-projectile
  :ensure t
  :after treemacs projectile
  :config
  (treemacs-project-follow-mode)
  (setq treemacs--project-follow-delay 0.1)
  (setq treemacs-file-follow-delay 0.1)
  )

(use-package adoc-mode
  :ensure t
  :config
  (require 'hi-lock)
  (defface adoc-acc-yellow     '((t :foreground "yellow"))       "")
  (defface adoc-acc-lime       '((t :foreground "YellowGreen"))   "")
  (defface adoc-acc-orange     '((t :foreground "orange"))        "")
  (defface adoc-acc-magenta    '((t :foreground "magenta"))       "")

  (defvar-local adoc-acc--patterns nil)

  (defun adoc-acc--apply ()
    ""
    (hi-lock-mode 1)
    (let ((rules
           ;; (REGEXP FACE SUBEXP)
           '(("\\bhttps?://[^][[:space:])>}\"]+"                     adoc-acc-lime    0)
             ("\\(\\[#[^]]+\\]\\)"                                   adoc-acc-cyan    1)
             ("\\(\\[.*width=\\)\\(\"[^\"]*\"\\)"                    adoc-acc-lightyellow 2)
             ("\\(\\[.*cols=\\)\\(\"[^\"]*\"\\)"                     adoc-acc-lightyellow 2)
             ("\\(\\[.*options=\\)\\(\"[^\"]*\"\\)"                  adoc-acc-lightyellow 2)
             ("\\(\\[.*width\\|cols\\|options\\)\\(=\\)"             adoc-acc-lightgreen 1)
             ("\\_<image:\\{1,2\\}\\>"                               adoc-acc-yellow  0)
             ("\\_<image:\\{1,2\\}[[:space:]]*\\([^ \t\[]+\\)"       adoc-acc-yellow  1)
             ("^\\(=+\\)\\s-.*$"                                     adoc-acc-yellow  1)
             ("^\\(<<<\\)\\s-*$"                                     adoc-acc-yellow  1)
             ("^\\(:[^[:space:]\n:]+:\\)"                            adoc-acc-orange  1)
             ("^:[^:\n]+:\\s-*\\(.*\\S.*\\)\\s-*$"                   adoc-acc-magenta 1)
             ("\\(\\[\\|,\\)\\s*\\(\\_<[[:alpha:]_][[:alnum:]_:-]*\\_>\\)\\s*=" adoc-acc-lime 2)
             ("\\(\\[\\|,\\)\\s*[[:alpha:]_][[:alnum:]_:-]*\\s*=\\s*\\(\"[^\"]*\"\\)" adoc-acc-lime 2)
             ("\\(\\[\\|,\\)\\s*[[:alpha:]_][[:alnum:]_:-]*\\s*=\\s*\\([0-9]+%\\)"    adoc-acc-lime 2)
             ("\\(\\[\\|,\\)\\s*[[:alpha:]_][[:alnum:]_:-]*\\s*=\\s*\\(\\_<[[:alpha:]_][[:alnum:]_:-]*\\_>\\)" adoc-acc-lime 2) ; center 等
             )))
      (dolist (p adoc-acc--patterns)
        (ignore-errors (unhighlight-regexp (car p))))
      (setq adoc-acc--patterns nil)
      (dolist (r rules)
        (let ((rx (nth 0 r)) (face (nth 1 r)) (sub (nth 2 r)))
          (highlight-regexp rx face sub)
          (push r adoc-acc--patterns)))))

  (define-minor-mode adoc-accents-mode
    ""
    :init-value t :lighter " ADoc+"
    (if adoc-accents-mode
        (adoc-acc--apply)
      (dolist (p adoc-acc--patterns)
        (ignore-errors (unhighlight-regexp (car p))))
      (setq adoc-acc--patterns nil)))
  (add-hook 'adoc-mode-hook #'adoc-accents-mode)
  )

(use-package yasnippet
  :ensure t
  :init
  (yas-global-mode)
  :config
  (define-key yas-minor-mode-map (kbd "C-c & C-s") nil)
  (define-key yas-minor-mode-map (kbd "C-c & C-n") nil)
  (define-key yas-minor-mode-map (kbd "C-c & C-v") nil)
  )

;(setq max-lisp-eval-depth 20000)

(use-package rg
  :ensure t
  :config
  (setq rg-keymap-prefix "\C-cgm")
  (setq rg-ignore-case nil)
  (with-eval-after-load 'rg
    (rg-define-toggle "--glob=!**/*test* --glob=!**/sample/**" "X" nil)
    (rg-define-toggle "--hidden" "H" t))
  (rg-enable-default-bindings))

(global-set-key "\C-cgg" 'rg-project)

(cl-defmethod project-root ((project (head repo)))
  "Return the root directory of the repo project."
  (cdr project))

(defun my/project-try-repo (dir)
  "Detect the root of a repo project by locating the .repo directory."
  (let ((repo-root (locate-dominating-file dir ".repo")))
    (when repo-root
      (cons 'repo repo-root))))

(add-hook 'project-find-functions #'my/project-try-repo)

(defun my/project-name ()
  "Get the name of the current project."
  (when-let ((project (project-current)))
    (file-name-nondirectory (directory-file-name (project-root project)))))

(setq-default mode-line-format
  (let ((insert-pos 5))
    (append
     (cl-subseq mode-line-format 0 insert-pos)
     `((:eval
        (when (and (not (file-remote-p default-directory))
                   (project-current))
          (propertize
           (format " [%s]" (my/project-name))
           'face '(:foreground "cyan" :weight bold)))))
     (nthcdr insert-pos mode-line-format))))

; (use-package find-file-rg
;   :ensure t
;   )

;(use-package find-file-in-project
;  :ensure t
;  :config
;  (setq ffip-use-rust-fd t)) ; use 'sharkdp/fd'

(use-package find-file-in-project
  :ensure t
  :config
;  (defun my/ffip-project-root ()
;    "Return the root directory of the project, preferring .repo but falling back to default methods."
;    (or (locate-dominating-file default-directory ".repo")
;        (ffip-get-project-root-directory)))

  (defun my/ffip-project-root ()
    "Return the root directory of the project, preferring .repo but falling back to default methods."
    (let ((repo-root (locate-dominating-file default-directory ".repo")))
      (if repo-root
          repo-root
        (let ((original-root-function ffip-project-root-function))
          (setq ffip-project-root-function nil)
          (unwind-protect
              (ffip-get-project-root-directory)
            (setq ffip-project-root-function original-root-function))))))

  (setq ffip-project-root-function #'my/ffip-project-root)
  (setq ffip-use-rg t)
  (setq ffip-rg-options "-s")
  (add-to-list 'ffip-prune-patterns "*/.repo/*")
  (add-to-list 'ffip-prune-patterns "*/.git/*")
  )

(global-set-key (kbd "C-c g f") 'find-file-in-project)

;; --- clean-buffers for Magit buffers ---
;(use-package clean-buffers
;  :ensure t
;  :custom
;  (clean-buffers-useful-buffer-names
;   '("^\\*scratch\\*$"
;     "*Tree*"))
;  ;; List of Magit-related buffer name patterns to clean
;  (clean-buffers-useless-buffer-names
;   '("^magit\\(?:-.*\\)?$"   ; *magit*, *magit-status*, etc.
;     "^magit-diff\\(?:-.*\\)?$"          ; *magit-diff*
;     "^magit-log\\(?:-.*\\)?$"           ; *magit-log*
;     "^magit-process\\(?:-.*\\)?$"))     ; *magit-process*
;  ;; Time in seconds before an unused buffer is considered old (10 minutes)
;  (clean-buffers-useless-buffer-time-out (* 10 60))
;  ;; Interval in seconds between automatic clean checks (1 minute)
;  (clean-buffers-auto-clean-interval 60)
;  :config
;  ;; Turn on automatic cleaning of useless buffers
;  (clean-buffers-turn-on-auto-clean-buffers))

; you have to run M-x copilot-install-server and copilot-login before using
(use-package copilot
  :ensure t
  :hook (prog-mode . copilot-mode)
  :bind (:map copilot-completion-map
              ("<tab>" . copilot-accept-completion)
              ("TAB"   . copilot-accept-completion))
  :config
  (global-set-key (kbd "M-c") 'copilot-menu)
  (global-set-key (kbd "M-C") 'copilot-mode))

;(use-package copilot-chat
;  :ensure t
;  :config
;  (global-set-key "\M-c" 'copilot-chat-transient)
;  (global-set-key "\M-C" 'copilot-mode)
;)

(when (raspberry-pi-p)
  (setq gnutls-algorithm-priority "NORMAL-VERS-TLS1.3")

  (when (display-graphic-p)
    (start-process "xkb" nil
                   "setxkbmap" "-model" "pc105"   "-layout" "jp"
                   "-option" "custom:henkan_ctrl,custom:muhenkan_ctrl"))

  ;;   turn Henkan/Muhenkan (and their repeats) into Control modifiers,
  ;;   but swallow the pure repeat events so they're never dispatched
  (define-key key-translation-map (kbd "<henkan>")     'event-apply-control-modifier)
  (define-key key-translation-map (kbd "C-<henkan>")   #'ignore)
  (define-key key-translation-map (kbd "<muhenkan>")   'event-apply-control-modifier)
  (define-key key-translation-map (kbd "C-<muhenkan>") #'ignore)
  )

(use-package meson-mode
  :ensure t
)

(use-package cmake-mode
  :ensure t
)

(use-package gptel
  :ensure t
  :pin melpa
  :bind (
         ("\C-cgd" . gptel)
         ("\C-cga" . gptel-add)
         ("\C-cgs" . gptel-send)
         ("\C-cgm" . gptel-menu)
         ("\C-cgr" . gptel-rewrite)
         )
  :config
;  (setq gptel-api-key (getenv "OPENAI_API_KEY"))
;  (setq gptel-model 'gpt-4.1-mini)
  (gptel-make-gh-copilot "Copilot")
  (setq gptel-model 'claude-3.7-sonnet-thought
        gptel-backend (gptel-make-gh-copilot "Copilot"))

  (setq gptel-default-mode 'org-mode)
  (setq gptel-directives
        '(
          (default . "あなたはEmacs上で動作するアシスタントです。日本語で簡潔に応答してください。")
          (programming . "コードのみを出力し、追加のテキスト、プロンプト、説明は一切行わないでください。コードブロックは必要ありません。")
          (writing . "与えられたテキストを読みやすく、誤りのない文章に校正してください。必要に応じて適切に改行を入れてください。")
          ))
  (setq gptel--system-message "あなたはEmacs上で動作するアシスタントです。日本語で簡潔に応答してください。")
  )

;; iimage
(use-package iimage
  :ensure t
  :config
  (autoload 'iimage-mode "iimage" "Inlined images" t)

  (setq iimage-mode-image-regex-alist nil)  ;;

  (add-to-list 'iimage-mode-image-regex-alist
               (cons "image::\\([^][[:space:]]+\\)\\(\\[.*\\]\\)?" 1))

  (add-to-list 'iimage-mode-image-regex-alist
               (cons "\\(\\[\\[\\|<\\)\\(\\([^]>]+\\)\\(.png\\|.jp[e]?g\\)\\)\\(\\]\\]\\|>\\)" 2))

  (add-to-list 'iimage-mode-image-regex-alist
               (cons "!\\[\\(.*?\\)\\](\\([^)]+\\))" 2))

  (add-hook 'adoc-mode-hook 'iimage-mode)
  (add-hook 'markdown-mode-hook 'iimage-mode)
)

(defun refresh-iimages ()
  "Refresh inline images in current buffer."
  (interactive)
  (when iimage-mode
    (turn-off-iimage-mode)
    (turn-on-iimage-mode)))

;(global-set-key (kbd "C-c C-r") 'refresh-iimages)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; disable everything if there is a mistake in this file
(put 'eval-expression 'disabled t)
(put 'eval-expression 'disabled nil)
(custom-set-variables
 ;; custom-set-variables was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(Buffer-menu-name-width 50)
 '(org-id-link-to-org-use-id t)
 '(org-publish-use-timestamps-flag nil)
 '(org2blog/wp-show-post-in-browser 'show)
 '(package-selected-packages nil)
 '(vterm-max-scrollback 100000)
 '(zenn-cli-default-directory "~/project_doc/wurly-zenn-contents/"))
(put 'dired-find-alternate-file 'disabled nil)
