;; -*- lexical-binding: t -*-

;;
;; Package management
;;
(defvar elpaca-installer-version 0.12)
(defvar elpaca-directory (expand-file-name "elpaca/" user-emacs-directory))
(defvar elpaca-builds-directory (expand-file-name "builds/" elpaca-directory))
(defvar elpaca-sources-directory (expand-file-name "sources/" elpaca-directory))
(defvar elpaca-order '(elpaca :repo "https://github.com/progfolio/elpaca.git"
                              :ref nil :depth 1 :inherit ignore
                              :files (:defaults "elpaca-test.el" (:exclude "extensions"))
                              :build (:not elpaca-activate)))
(let* ((repo  (expand-file-name "elpaca/" elpaca-sources-directory))
       (build (expand-file-name "elpaca/" elpaca-builds-directory))
       (order (cdr elpaca-order))
       (default-directory repo))
  (add-to-list 'load-path (if (file-exists-p build) build repo))
  (unless (file-exists-p repo)
    (make-directory repo t)
    (when (<= emacs-major-version 28) (require 'subr-x))
    (condition-case-unless-debug err
        (if-let* ((buffer (pop-to-buffer-same-window "*elpaca-bootstrap*"))
                  ((zerop (apply #'call-process `("git" nil ,buffer t "clone"
                                                  ,@(when-let* ((depth (plist-get order :depth)))
                                                      (list (format "--depth=%d" depth) "--no-single-branch"))
                                                  ,(plist-get order :repo) ,repo))))
                  ((zerop (call-process "git" nil buffer t "checkout"
                                        (or (plist-get order :ref) "--"))))
                  (emacs (concat invocation-directory invocation-name))
                  ((zerop (call-process emacs nil buffer nil "-Q" "-L" "." "--batch"
                                        "--eval" "(byte-recompile-directory \".\" 0 'force)")))
                  ((require 'elpaca))
                  ((elpaca-generate-autoloads "elpaca" repo)))
            (progn (message "%s" (buffer-string)) (kill-buffer buffer))
          (error "%s" (with-current-buffer buffer (buffer-string))))
      ((error) (warn "%s" err) (delete-directory repo 'recursive))))
  (unless (require 'elpaca-autoloads nil t)
    (require 'elpaca)
    (elpaca-generate-autoloads "elpaca" repo)
    (let ((load-source-file-function nil)) (load "./elpaca-autoloads"))))
(add-hook 'after-init-hook #'elpaca-process-queues)
(elpaca `(,@elpaca-order))

(elpaca elpaca-use-package
  ;; Enable use-package :ensure support for Elpaca.
  (elpaca-use-package-mode))

(setq inhibit-startup-message t)
(scroll-bar-mode -1)
(tool-bar-mode -1)
(tooltip-mode -1)
(menu-bar-mode -1)
(set-fringe-mode 10)
(save-place-mode 1)
(winner-mode 1)
(global-display-fill-column-indicator-mode 1)

(setq custom-file (locate-user-emacs-file "custom.el"))
(load custom-file :no-error-if-file-is-missing)

(defvar dz-backup-directory (concat user-emacs-directory "backups"))
(if (not (file-exists-p dz-backup-directory))
        (make-directory dz-backup-directory t))
(setq backup-directory-alist `(("." . ,dz-backup-directory)))
(setq make-backup-files t               ; backup of a file the first time it is saved.
      backup-by-copying t               ; don't clobber symlinks
      version-control t                 ; version numbers for backup files
      delete-old-versions t             ; delete excess backup files silently
      kept-old-versions 6               ; oldest versions to keep when a new numbered backup is made (default: 2)
      kept-new-versions 9               ; newest versions to keep when a new numbered backup is made (default: 2)
      auto-save-default t               ; auto-save every buffer that visits a file
      )

(setq-default indent-tabs-mode nil)
(setq-default dabbrev-case-fold-search nil)
(setq-default fill-column 150)
(setq-default show-paren-context-when-offscreen 'overlay)

(setq host-bitrix-mac-p
      (or
       (string-equal (system-name) "MacBook-Pro-Dmitry.local")
       (string-equal (system-name) "suzdalev-macbook-pro")))

;; Setup PATH
(add-to-list 'exec-path "/usr/local/bin")
(setenv "PATH" (concat "/usr/local/bin:" (getenv "PATH")))
(when host-bitrix-mac-p
  (add-to-list 'exec-path (expand-file-name "~/code/Odin"))
  (setenv "PATH" (concat (expand-file-name "~/code/Odin:") (getenv "PATH"))))

;; Delete the selected text upon text insertion
(use-package delsel
  :ensure nil ; no need to install it as it is built-in
  :hook (elpaca-after-init . delete-selection-mode))

(defun prot/keyboard-quit-dwim ()
  "Do-What-I-Mean behaviour for a general `keyboard-quit'.

The generic `keyboard-quit' does not do the expected thing when
the minibuffer is open.  Whereas we want it to close the
minibuffer, even without explicitly focusing it.

The DWIM behaviour of this command is as follows:

- When the region is active, disable it.
- When a minibuffer is open, but not focused, close the minibuffer.
- When the Completions buffer is selected, close it.
- In every other case use the regular `keyboard-quit'."
  (interactive)
  (cond
   ((region-active-p)
    (keyboard-quit))
   ((derived-mode-p 'completion-list-mode)
    (delete-completion-window))
   ((> (minibuffer-depth) 0)
    (abort-recursive-edit))
   (t
    (keyboard-quit))))

(define-key global-map (kbd "C-g") #'prot/keyboard-quit-dwim)

;; Makes keymap work when using russian layout, source:
;; https://www.alexkorablev.com/emacs-got-keys.html
(defun reverse-input-method (input-method)
  "Build the reverse mapping of single letters from INPUT-METHOD."
  (interactive
   (list (read-input-method-name "Use input method (default current): ")))
  (if (and input-method (symbolp input-method))
      (setq input-method (symbol-name input-method)))
  (let ((current current-input-method)
        (modifiers '(nil (control) (meta) (control meta))))
    (when input-method
      (activate-input-method input-method))
    (when (and current-input-method quail-keyboard-layout)
      (dolist (map (cdr (quail-map)))
        (let* ((to (car map))
               (from (quail-get-translation
                      (cadr map) (char-to-string to) 1)))
          (when (and (characterp from) (characterp to))
            (dolist (mod modifiers)
              (define-key local-function-key-map
                (vector (append mod (list from)))
                (vector (append mod (list to)))))))))
    (when input-method
      (activate-input-method current))))
;; commented out because it causes issues with meow: SPC-, calls meow-cheatsheet for some reason
;; (reverse-input-method 'russian-computer)

;; Fonts
(if host-bitrix-mac-p
    (set-face-attribute 'default nil :font "Jetbrains Mono" :height 150)
  (set-face-attribute 'default nil :font "Jetbrains Mono" :height 130))

;; Make ESC quit prompts
(global-set-key (kbd "<escape>") 'keyboard-escape-quit)

(defun dz/switch-other-buffer ()
  (interactive)
  (if (and current-prefix-arg
           (< (prefix-numeric-value current-prefix-arg) 0))
      (save-selected-window
        (switch-to-buffer-other-window (other-buffer (current-buffer) t)))
    (switch-to-buffer (other-buffer (current-buffer) t))))

(defun dz/yank-buffer-path (&optional root)
  "Copy the current buffer's path to the kill ring."
  (interactive)
  (if-let* ((filename (or (buffer-file-name (buffer-base-buffer))
                          (bound-and-true-p list-buffers-directory))))
      (let ((path (if root
                      (file-relative-name filename root)
                    filename)))
        (kill-new path)
        (if (string= path (car kill-ring))
            (message "Copied path: %s" path)
          (user-error "Couldn't copy filename in current buffer")))
    (error "Couldn't find filename in current buffer")))

(defun dz/yank-whole-buffer ()
  "Copy current buffer's content to the kill ring"
  (interactive)
  (save-excursion
    (kill-ring-save (point-min) (point-max)))
  (message "Buffer content copied."))

(defun dz/move-current-buffer-other-window ()
  "Move the current buffer to other window and switch to previous buffer in current window"
  (interactive)
  (display-buffer (current-buffer) '((display-buffer-use-some-window) (inhibit-same-window . t)))
  (dz/switch-other-buffer))

(defun dz/duplicate-line ()
  (interactive)
  (save-excursion
    (let ((beg (progn (beginning-of-line) (point)))
          (end (progn (end-of-line) (point))))
      (kill-ring-save beg end))
    (open-line 1)
    (forward-line 1)
    (yank)))

(defun dz/save-some-buffers-silently ()
  (interactive)
  (save-some-buffers 't))

(defun dz/kill-buffer-and-window-when-no-prev-buffers (buffer)
  "Kill buffer and its window, but only if there were no other buffers displayed in this window, otherwise kill only buffer"
  (with-current-buffer buffer
    (if (null (window-prev-buffers (get-buffer-window buffer)))
        (kill-buffer-and-window)
      (kill-buffer buffer))))

(defun dz/auto-close-compile-buffer (buffer status)
  "Auto-close the compilation buffer if there are no errors or warnings.
BUFFER is the compilation buffer, STATUS is the exit status string."
  (unless (string-match "exited abnormally" status)
    (with-current-buffer buffer
      (let ((has-errors (text-property-search-forward 'face 'compilation-error-face))
            (has-warnings (text-property-search-forward 'face 'compilation-warning-face)))
        (cond
         ((and (not has-errors) (not has-warnings))
          (message "Compilation successful")
          (dz/kill-buffer-and-window-when-no-prev-buffers buffer))
         ((and (not has-errors) has-warnings)
          (message "Compilation finished with warnings"))
         ;; Errors: keep buffer open (default behavior)
         (t nil))))))

(defun dz/backward-kill-whitespace ()
  (interactive)
  (let ((end (point)))
    (skip-chars-backward " \t\n")
    (kill-region (point) end)))

(defun dz/kill-whitespace-or-word-backward ()
  (interactive)
  (cond
   ((looking-back (rx (char blank)) 1)
    (dz/backward-kill-whitespace))
   (t
    (backward-kill-word 1))
   )
  )

(add-to-list 'compilation-finish-functions 'dz/auto-close-compile-buffer)

(defun dz/mark-ring-pop ()
  "Pop the mark"
  (interactive)
  (set-mark-command 0))

;; Global key bindings
(global-set-key (kbd "C-c f i") (lambda () (interactive) (find-file user-init-file)))
(global-set-key (kbd "C-c C-f i") (lambda () (interactive) (find-file user-init-file)))
(global-set-key (kbd "C-c f y") #'dz/yank-buffer-path)
(global-set-key (kbd "C-c f c") #'dz/yank-whole-buffer)
(global-set-key (kbd "C-c s'") #'vertico-repeat)
(global-set-key (kbd "C-c sw") #'isearch-forward-thing-at-point)
(global-set-key (kbd "C-c ws") #'ace-swap-window)
(global-set-key (kbd "C-c wm") #'dz/move-current-buffer-other-window)
(global-set-key (kbd "C-c c") #'recompile)
;; NOTE(dz) added for hel
(global-set-key (kbd "C-c C-c") #'recompile)
(global-set-key (kbd "C-c C-i") #'imenu)
(global-set-key (kbd "C-c f .") (lambda () (interactive) (dired ".")))
(global-set-key (kbd "C-c f b j") #'bookmark-jump)
(global-set-key (kbd "C-c f b c") #'bookmark-set)
(global-set-key (kbd "C-;") #'other-window)
;; NOTE(dz) added for hel
(global-set-key (kbd "C-c o") #'delete-other-windows)
(global-set-key (kbd "C-c d") #'dz/duplicate-line)
(global-set-key (kbd "C-x C-s") #'dz/save-some-buffers-silently)
(global-set-key (kbd "M-DEL") #'dz/kill-whitespace-or-word-backward)
(global-set-key (kbd "<f2>") #'next-error)
(global-set-key (kbd "C-c t 1") (lambda () (interactive) (tab-bar-select-tab 1)))
(global-set-key (kbd "C-c t 2") (lambda () (interactive) (tab-bar-select-tab 2)))
(global-set-key (kbd "C-c t 3") (lambda () (interactive) (tab-bar-select-tab 3)))
(global-set-key (kbd "C-c t 4") (lambda () (interactive) (tab-bar-select-tab 4)))
(global-set-key (kbd "C-c t 5") (lambda () (interactive) (tab-bar-select-tab 5)))
(global-set-key (kbd "C-c t `") #'tab-previous)
(global-unset-key (kbd "C-z"))
(global-unset-key (kbd "C-x C-z"))

;; Projects
(defvar project-bitrix-android nil)

(setq display-buffer-alist
      '(("\\*compilation\\*"
         (display-buffer-reuse-window display-buffer-use-some-window display-buffer-in-direction)
         (direction . right)
         (reusable-frames . nil)
         (inhibit-same-window . t))
        ;; Do not show native compilation warnings
        ("\\`\\*\\(Warnings\\|Compile-Log\\)\\*\\'"
         (display-buffer-no-window)
         (allow-no-window . t))
        ))

(setq compilation-ask-about-save nil)
(setq compile-command "./run dm")
(setq compilation-scroll-output 'first-error)

(defun dz/c-mode-hook ()
  (c-set-style "ellemtel")
  (setq c-basic-offset 2)
  (setq c-indent-level 2)
)

(use-package cc-mode
  :ensure nil
  :bind
  (:map c-mode-map
        ("C-c C-c" . nil)
        ("C-c c" . nil)
        :map java-mode-map
        ("C-c ." . nil)
        )
  :hook
  (c-mode-common . dz/c-mode-hook)
  )

(use-package nerd-icons
  :ensure t)

(use-package nerd-icons-completion
  :ensure t
  :after marginalia
  :config
  (add-hook 'marginalia-mode-hook #'nerd-icons-completion-marginalia-setup))

(use-package nerd-icons-corfu
  :ensure t
  :after corfu
  :config
  (add-to-list 'corfu-margin-formatters #'nerd-icons-corfu-formatter))

(use-package nerd-icons-dired
  :ensure t
  :hook
  (dired-mode . nerd-icons-dired-mode))

;; Line numbers
(column-number-mode)
(global-display-line-numbers-mode t)
;; Disable line numbers for some modes
(dolist (mode '(org-mode-hook
                term-mode-hook
                shell-mode-hook
                treemacs-mode-hook
                eshell-mode-hook))
  (add-hook mode (lambda () (display-line-numbers-mode 0))))

;;
;; Undo
;;
(use-package vundo
  :ensure t
  :defer t
  :config
  (setq vundo-glyph-alist vundo-unicode-symbols))

(global-subword-mode 1)

(electric-pair-mode)
(setq electric-pair-inhibit-predicate
      (lambda (c)
        (or (eq (char-syntax (following-char)) ?w)
            (electric-pair-default-inhibit c))))

(use-package expreg
  :ensure t
  ;; key binding is currently configured as part of meow-setup
  )

(defun dz/magit-commit-mode-setup ()
  (setq-local fill-column 80))

(use-package transient
  :ensure t)

(use-package magit
  :ensure t
  :commands magit-status
  :bind
  (:map magit-status-mode-map
        ("C-c C-c" . nil))
  (:map global-map
        ("C-M-g" . magit-status))
  :hook
  (git-commit-mode . dz/magit-commit-mode-setup)
  ;; :hook
  ;; (magit-section-set-visibility . (lambda (section) 'show))
  :config
  (setq magit-list-refs-sortby '("-creatordate"))
  :custom
  (magit-display-buffer-function #'magit-display-buffer-same-window-except-diff-v1)
  (magit-log-margin '(t "%Y-%m-%d %H:%M " magit-log-margin-width t 18)))

;;
;; Meow mode
;;
(defvar dz/last-keyboard-layout-was-ru-p nil)
(defun dz/switch-back-to-us-keyboard-layout ()
  (let ((current-layout (shell-command-to-string "qdbus6 org.kde.kglobalaccel /Layouts org.kde.KeyboardLayouts.getLayout")))
    (if (string= "1\n" current-layout)
        (progn
          (shell-command-to-string "qdbus6 org.kde.kglobalaccel /Layouts org.kde.KeyboardLayouts.setLayout 0")
          (setq dz/last-keyboard-layout-was-ru-p 't))
      (setq dz/last-keyboard-layout-was-ru-p nil))))

(defun dz/maybe-switch-to-ru-keyboard-layout ()
  (if dz/last-keyboard-layout-was-ru-p
      (shell-command-to-string "qdbus6 org.kde.kglobalaccel /Layouts org.kde.KeyboardLayouts.setLayout 1")))

(defun dz/meow-indent-curly ()
  (interactive)
  ;; 99 is curly (codepoint of 'c')
  (save-excursion
    (meow-inner-of-thing 99)
    (indent-for-tab-command)))

(defun dz/meow-change-till-round ()
  (interactive)
  ;; 114 is round (codepoint of 'r')
  (meow-end-of-thing 114)
  (meow-kill)
  (meow-insert))

(defun dz/meow-yank-line ()
  (interactive)
  (save-excursion
    (beginning-of-line)
    (meow-yank)))

(defun dz/meow-search-forward-word-at-point ()
  "Search forward word under point"
  (interactive)
  (meow-mark-symbol 1)
  (meow-search 0))

(defun dz/meow-search-backward-word-at-point ()
  "Search forward word under point"
  (interactive)
  (meow-mark-symbol 1)
  (meow-search -1)
  (meow-search 0))

(defun dz/meow-change-line ()
  "Kill to the end of the line and enter insert mode"
  (interactive)
  (meow-C-k)
  (meow-insert))

(defun dz/meow-surround-curly ()
  "Surround the word under point or selected region with curly braces"
  (interactive)
  (unless (use-region-p)
    (message "No active region"))
  (let* ((beg (region-beginning))
         (end (region-end)))
    (save-excursion
      (goto-char beg)
      (beginning-of-line)
      (setq brace-marker (point))
      (insert "{\n")
      (setq end (+ end 2))

      (goto-char end)
      (end-of-line)
      (insert "\n}")

      (indent-region
       (save-excursion
         (goto-char beg)
         (beginning-of-line)
         (point))
       (point))
      )
    (goto-char brace-marker)
    (back-to-indentation)))

(defun meow-setup ()
  ;; free this key (opens FAQ by default) to be easier to run C-h f from meow-keypad
  (global-unset-key (kbd "C-h C-f"))
  ;; free this key (opens FAQ by default) to be easier to run C-h f from meow-keypad
  (global-unset-key (kbd "C-x C-p"))

  (setq meow-use-clipboard 't)
  (setq meow-cheatsheet-layout meow-cheatsheet-layout-qwerty)
  (setq meow-keypad-leader-dispatch "C-c")
  ;; Выключил, как будто всё равно не пользуюсь
  ;; (add-hook 'meow-insert-exit-hook #'dz/switch-back-to-us-keyboard-layout)
  ;; (add-hook 'meow-insert-enter-hook #'dz/maybe-switch-to-ru-keyboard-layout)
  (add-hook 'meow-insert-exit-hook
          (lambda ()
            (when (and (boundp 'multiple-cursors-mode) multiple-cursors-mode)
              (multiple-cursors-mode -1))))

  (meow-motion-overwrite-define-key
   '("j" . meow-next)
   '("k" . meow-prev)
   '("h" . meow-left)
   '("l" . meow-right)
   '("`" . dz/switch-other-buffer)
   '("<escape>" . ignore)
   '("*" . dz/meow-search-forward-word-at-point)
   '("#" . dz/meow-search-backward-word-at-point)
   )
  (meow-leader-define-key
   ;; Use SPC (0-9) for digit arguments.
   '("1" . meow-digit-argument)
   '("2" . meow-digit-argument)
   '("3" . meow-digit-argument)
   '("4" . meow-digit-argument)
   '("5" . meow-digit-argument)
   '("6" . meow-digit-argument)
   '("7" . meow-digit-argument)
   '("8" . meow-digit-argument)
   '("9" . meow-digit-argument)
   '("0" . meow-digit-argument)
   '("/" . meow-keypad-describe-key)
   '("?" . meow-cheatsheet)
   '("o" . delete-other-windows)
   '("r" . revert-buffer-quick)
   '("<" . beginning-of-buffer)
   '(">" . end-of-buffer)
   )
  (meow-normal-define-key
   '("0" . meow-expand-0)
   '("9" . meow-expand-9)
   '("8" . meow-expand-8)
   '("7" . meow-expand-7)
   '("6" . meow-expand-6)
   '("5" . meow-expand-5)
   '("4" . meow-expand-4)
   '("3" . meow-expand-3)
   '("2" . meow-expand-2)
   '("1" . meow-expand-1)
   '("-" . negative-argument)
   '(";" . meow-reverse)
   '(":" . avy-goto-char-2)
   '("." . meow-inner-of-thing)
   '("," . meow-bounds-of-thing)
   '("<" . meow-beginning-of-thing)
   '(">" . meow-end-of-thing)
   '("a" . meow-append)
   '("A" . meow-open-below)
   '("B" . meow-back-word)
   '("b" . meow-back-symbol)
   '("c" . meow-change)
   '("d" . meow-delete)
   '("D" . meow-backward-delete)
   '("E" . meow-next-word)
   '("e" . meow-next-symbol)
   '("f" . meow-find)
   '("g" . meow-cancel-selection)
   '("G" . meow-grab)
   '("h" . meow-left)
   '("H" . meow-left-expand)
   '("i" . meow-insert)
   '("I" . meow-open-above)
   '("j" . meow-next)
   '("J" . meow-next-expand)
   '("k" . meow-prev)
   '("K" . meow-prev-expand)
   '("l" . meow-right)
   '("L" . meow-right-expand)
   '("m" . meow-join)
   '("n" . meow-search)
   '("N" . dz/mark-ring-pop)
   '("o" . expreg-expand)
   '("M-o" . expreg-contract)
   '("O" . meow-to-block)
   '("P" . dz/meow-yank-line)
   '("p" . meow-yank)
   '("q" . meow-quit)
   '("Q" . meow-goto-line)
   '("r" . meow-replace)
   '("R" . dz/meow-change-till-round)
   '("s" . meow-kill)
   '("S" . dz/meow-change-line)
   '("t" . meow-till)
   '("u" . meow-undo)
   '("U" . meow-undo-in-selection)
   '("v" . meow-visit)
   '("W" . meow-mark-word)
   '("w" . meow-mark-symbol)
   '("x" . meow-line)
   '("X" . meow-goto-line)
   '("y" . meow-save)
   '("Y" . meow-sync-grab)
   '("z" . meow-pop-selection)
   '("'" . repeat)
   '("F" . meow-page-down)
   '("V" . meow-page-up)
   '("<escape>" . ignore)
   '("`" . dz/switch-other-buffer)
   '("=" . dz/meow-indent-curly)
   '("*" . dz/meow-search-forward-word-at-point)
   '("#" . dz/meow-search-backward-word-at-point)
   '("{" . dz/meow-surround-curly)
   '("/" . dz/consult-line-then-meow-search)
   '("M-[" . dz/open-line-above)
   ))

(defvar dz/use-hel-instead-of-meow nil
  "Whether to enable hel mode instead of meow-mode")

(use-package meow
  :if (not dz/use-hel-instead-of-meow)
  :ensure (:host github :repo "meow-edit/meow" :branch "master")
  :hook
  (calc-mode . (lambda ()
                 (meow-motion-overwrite-define-key
                  '("*" . calc-times))
                 (meow-normal-define-key
                  '("*" . calc-times))
                 ))
  :config
  (meow-setup)
  (meow-global-mode 1))

(use-package hel
  :if dz/use-hel-instead-of-meow
  :ensure (:host github :repo "helheim-emacs/hel" :branch "main")
  :custom
  (hel-normal-state-cursor-type 'box)
  (hel-insert-state-cursor-type 'bar)
  :config
  (hel-mode)
  (hel-keymap-global-set :state 'normal
    "`"   #'dz/switch-other-buffer
    "C-x s" #'dz/save-some-buffers-silently
    "C-c r" #'revert-buffer-quick
    "C-s" nil
    "C-r" nil
    "C-e" nil
    "C-;" nil))

(use-package hel-leader
  :if dz/use-hel-instead-of-meow
  :ensure (:host github :repo "helheim-emacs/hel-leader" :branch "main")
  :after hel
  )

(use-package hel-collection
  :if dz/use-hel-instead-of-meow
  :ensure (:host github :repo "helheim-emacs/hel-collection" :branch "main")
  :after hel
  :config (hel-collection-init))

(use-package yasnippet
  :ensure nil
  :load-path "plugins/yasnippet"
  :config
  (setq yas-wrap-around-region t)
  (yas-global-mode 1))

(use-package wgrep
  :ensure nil
  :load-path "plugins"
  :config
  (setq wgrep-enable-key "r"))

(use-package ace-window
  :ensure t
  :config
  (global-set-key (kbd "C-x C-o") #'ace-window)
  (setq aw-scope 'frame))

(use-package avy
  :ensure t
  :config
  (global-set-key (kbd "C-c jj") #'avy-goto-char-2)
  (global-set-key (kbd "C-c ja") #'avy-goto-line))

;;
;; Themes
;;
(use-package doom-themes
  :ensure t
  :disabled
  :config
  ;; Global settings (defaults)
  (setq doom-themes-enable-bold t    ; if nil, bold is universally disabled
        doom-themes-enable-italic t) ; if nil, italics is universally disabled
  ;; commented: using another one
  ;; (load-theme 'doom-solarized-light t)

  ;; Enable flashing mode-line on errors
  ;;(doom-themes-visual-bell-config)
  ;; Enable custom neotree theme (all-the-icons must be installed!)
  ;; (doom-themes-neotree-config)
  ;; or for treemacs users
  ;; (setq doom-themes-treemacs-theme "doom-atom") ; use "doom-colors" for less minimal icon theme
  ;; (doom-themes-treemacs-config)
  ;; Corrects (and improves) org-mode's native fontification.
  (doom-themes-org-config))

(defun dz/disable-italic-fonts ()
  (set-face-attribute 'italic nil :slant 'normal)
  (set-face-attribute 'bold-italic nil :slant 'normal :weight 'bold)
  ;; bold can be disabled too:
  ;; (set-face-attribute 'bold nil :weight 'normal)
  )

(use-package modus-themes
  :ensure t)

(use-package ef-themes
  :ensure t
  :config
  ;; (load-theme 'ef-spring :no-confirm)
  )

(use-package doric-themes
  :ensure t
  :demand t
  :hook
  (prog-mode . dz/disable-italic-fonts)
  :config
  (doric-themes-select 'doric-almond)

  (let ((default-bg "#fdf6e3")
        (default-fg "#495b61"))
    (set-face-attribute 'default nil :foreground default-fg :background default-bg)
    (set-face-attribute 'font-lock-keyword-face nil :foreground "#268bd2" :weight 'semi-bold)
    (set-face-attribute 'font-lock-variable-name-face nil :foreground default-fg :inherit 'default)
    (set-face-attribute 'font-lock-constant-face nil :foreground default-fg :inherit 'default)
    (set-face-attribute 'font-lock-type-face nil :foreground "#6a6098" :weight 'normal)
    (set-face-attribute 'font-lock-comment-face nil :foreground "#718f99" :weight 'normal))

  ;; ;; To load a random theme instead, use something like one of these:
  ;;
  ;; (doric-themes-load-random)
  ;; (doric-themes-load-random 'light)
  ;; (doric-themes-load-random 'dark)

  ;; ;; For optimal results, also define your preferred font family (or use my `fontaine' package):
  ;;
  ;; (set-face-attribute 'default nil :family "Aporetic Sans Mono" :height 160)
  ;; (set-face-attribute 'variable-pitch nil :family "Aporetic Sans" :height 1.0)
  ;; (set-face-attribute 'fixed-pitch nil :family "Aporetic Sans Mono" :height 1.0)
  )

;; Delimeters
(use-package rainbow-delimiters
  :ensure t
  :hook (prog-mode . rainbow-delimiters-mode))

;;
;; Helpful
;;
(use-package helpful
  :ensure t
  :commands (helpful-callable helpful-variable helpful-command helpful-key)
  :bind
  ([remap describe-function] . helpful-callable)
  ([remap describe-command] . helpful-command)
  ([remap describe-variable] . helpful-variable)
  ([remap describe-key] . helpful-key))

;;
;; Org
;;
(defun dz/org-font-setup ()
  ;; Replace list hyphen with dot
  (font-lock-add-keywords 'org-mode
                          '(("^ *\\([-]\\) "
                             (0 (prog1 () (compose-region (match-beginning 1) (match-end 1) "•"))))))

  ;; Set faces for heading levels
  (dolist (face '((org-level-1 . 1.2)
                  (org-level-2 . 1.1)
                  (org-level-3 . 1.05)
                  (org-level-4 . 1.0)
                  (org-level-5 . 1.1)
                  (org-level-6 . 1.1)
                  (org-level-7 . 1.1)
                  (org-level-8 . 1.1)))
    (set-face-attribute (car face) nil :font "Jetbrains Mono" :weight 'regular :height (cdr face)))

  ;; Ensure that anything that should be fixed-pitch in Org files appears that way
  (set-face-attribute 'org-block nil    :foreground nil :inherit 'fixed-pitch)
  (set-face-attribute 'org-table nil    :inherit 'fixed-pitch)
  (set-face-attribute 'org-formula nil  :inherit 'fixed-pitch)
  (set-face-attribute 'org-code nil     :inherit '(shadow fixed-pitch))
  (set-face-attribute 'org-table nil    :inherit '(shadow fixed-pitch))
  (set-face-attribute 'org-verbatim nil :inherit '(shadow fixed-pitch))
  (set-face-attribute 'org-special-keyword nil :inherit '(font-lock-comment-face fixed-pitch))
  (set-face-attribute 'org-meta-line nil :inherit '(font-lock-comment-face fixed-pitch))
  (set-face-attribute 'org-checkbox nil  :inherit 'fixed-pitch)
  (set-face-attribute 'line-number nil :inherit 'fixed-pitch)
  (set-face-attribute 'line-number-current-line nil :inherit 'fixed-pitch)
  )

(defun dz/org-mode-setup ()
  (org-indent-mode)
  (visual-line-mode 1))

(use-package org
  :ensure nil
  :commands (org-capture org-agenda)
  :hook (org-mode . dz/org-mode-setup)
  :bind
  (:map org-mode-map
        ("C-c ," . nil))
  :config
  (setq org-ellipsis " ▾")

  (setq org-agenda-start-with-log-mode t)
  (setq org-log-done 'time)
  (setq org-log-into-drawer t)
  (setq org-return-follows-link t)
  (setq org-confirm-babel-evaluate nil)

  (require 'org-habit)
  (add-to-list 'org-modules 'org-habit)
  (setq org-habit-graph-column 60)

  (setq org-todo-keywords
        '((sequence "TODO(t)" "NEXT(n)" "|" "DONE(d!)")
          (sequence "BACKLOG(b)" "PLAN(p)" "READY(r)" "ACTIVE(a)" "REVIEW(v)" "WAIT(w@/!)" "HOLD(h)" "|" "COMPLETED(c)" "CANC(k@)")))

  (org-babel-do-load-languages
   'org-babel-load-languages
   '((shell . t)))

  ;; (dz/org-font-setup)
  )

(use-package org-bullets
  :ensure t
  :hook (org-mode . org-bullets-mode)
  :custom
  (org-bullets-bullet-list '("◉" "○" "●" "○" "●" "○" "●")))

;; (defun dz/org-mode-visual-fill ()
;;   (setq visual-fill-column-width 100
;;         visual-fill-column-center-text t)
;;   (visual-fill-column-mode 1))

;; (use-package visual-fill-column
;;   :hook (org-mode . dz/org-mode-visual-fill))

(use-package org-roam
  :ensure t
  :custom
  (org-roam-directory (file-truename "~/Documents/org-roam"))
  :bind (("C-c n l" . org-roam-buffer-toggle)
         ("C-c n f" . org-roam-node-find)
         ("C-c n g" . org-roam-graph)
         ("C-c n i" . org-roam-node-insert)
         ("C-c n c" . org-roam-capture)
         ;; Dailies
         ("C-c n j" . org-roam-dailies-capture-today))
  :config
  ;; If you're using a vertical completion framework, you might want a more informative completion interface
  (setq org-roam-node-display-template (concat "${title:*} " (propertize "${tags:10}" 'face 'org-tag)))
  (org-roam-db-autosync-mode)
  )

(use-package org-cliplink
  :ensure t
  :defer t
  )

;;
;; Modeline
;;
;; TODO customize modeline
;; (use-package all-the-icons
;;   :if (display-graphic-p))

(use-package doom-modeline
  :ensure t
  :init (doom-modeline-mode 1))

;; Which key
(use-package which-key
  :diminish which-key-mode
  :ensure t
  :config
  (which-key-mode)
  (setq which-key-idle-delay 1))

;;
;; Vertico
;;
(use-package vertico
  :ensure t
  :init
  :hook
  (elpaca-after-init . vertico-mode)
  (minibuffer-setup . vertico-repeat-save))

(use-package marginalia
  :ensure t
  :hook (elpaca-after-init . marginalia-mode))

(defun dz/embark-dwim-other-window ()
  (interactive)
  (other-window-prefix)
  (embark-dwim))

(use-package embark
  :ensure t

  :bind
  (([f1] . embark-act)
   ;; ("M-." . embark-dwim)
   ("C-c M-." . dz/embark-dwim-other-window)
   ("C-h B" . embark-bindings)) ;; alternative for `describe-bindings'

  :init

  ;; Optionally replace the key help with a completing-read interface
  (setq prefix-help-command #'embark-prefix-help-command)

  ;; Show the Embark target at point via Eldoc. You may adjust the
  ;; Eldoc strategy, if you want to see the documentation from
  ;; multiple providers. Beware that using this can be a little
  ;; jarring since the message shown in the minibuffer can be more
  ;; than one line, causing the modeline to move up and down:

  ;; (add-hook 'eldoc-documentation-functions #'embark-eldoc-first-target)
  ;; (setq eldoc-documentation-strategy #'eldoc-documentation-compose-eagerly)

  ;; Add Embark to the mouse context menu. Also enable `context-menu-mode'.
  ;; (context-menu-mode 1)
  ;; (add-hook 'context-menu-functions #'embark-context-menu 100)

  :config

  ;; Hide the mode line of the Embark live/completions buffers
  (add-to-list 'display-buffer-alist
               '("\\`\\*Embark Collect \\(Live\\|Completions\\)\\*"
                 nil
                 (window-parameters (mode-line-format . none)))))

(use-package embark-consult
  :ensure t
  :hook
  (embark-collect-mode . consult-preview-at-point-mode))

(use-package orderless
  :ensure t
  :custom
  ;; Configure a custom style dispatcher (see the Consult wiki)
  ;; (orderless-style-dispatchers '(+orderless-consult-dispatch orderless-affix-dispatch))
  ;; (orderless-component-separator #'orderless-escapable-split-on-space)
  (completion-styles '(orderless basic))
  (completion-category-defaults nil)
  (completion-category-overrides '((file (styles partial-completion)))))

(defun dz/consult-ripgrep ()
  (interactive)
  (if (use-region-p)
      (consult-ripgrep nil (buffer-substring-no-properties (region-beginning) (region-end)))
    (consult-ripgrep)))

(defun dz/consult-ripgrep-kotlin-class ()
  (interactive)
  (consult-ripgrep nil (concat "\\(class\\|interface\\)\\ " (thing-at-point 'symbol))))

(defun dz/consult-ripgrep-kotlin-fun ()
  (interactive)
  (consult-ripgrep nil (concat "fun\\ " (thing-at-point 'symbol))))

(use-package consult
  :ensure t
  ;; Replace bindings. Lazily loaded by `use-package'.
  :bind (;; C-c bindings in `mode-specific-map'
         ("C-c M-x" . consult-mode-command)
         ("C-c h" . consult-history)
         ;; ("C-c k" . consult-kmacro)
         ("C-c m" . consult-man)
         ("C-c i" . consult-info)
         ([remap Info-search] . consult-info)
         ;; C-x bindings in `ctl-x-map'
         ("C-x M-:" . consult-complex-command)     ;; orig. repeat-complex-command
         ("C-x b"   . consult-buffer)                ;; orig. switch-to-buffer
         ("C-x C-b" . consult-buffer)                ;; orig. switch-to-buffer
         ("C-c ,"   . consult-buffer)
         ("C-c ."   . consult-buffer-other-window) ;; orig. switch-to-buffer-other-window
         ("C-x 4 b" . consult-buffer-other-window) ;; orig. switch-to-buffer-other-window
         ("C-x 5 b" . consult-buffer-other-frame)  ;; orig. switch-to-buffer-other-frame
         ("C-x t b" . consult-buffer-other-tab)    ;; orig. switch-to-buffer-other-tab
         ("C-x r b" . consult-bookmark)            ;; orig. bookmark-jump
         ;; ("C-x p b" . consult-project-buffer)      ;; orig. project-switch-to-buffer
         ;; Custom M-# bindings for fast register access
         ("M-#" . consult-register-load)
         ("M-'" . consult-register-store)          ;; orig. abbrev-prefix-mark (unrelated)
         ("C-M-#" . consult-register)
         ;; Other custom bindings
         ("M-y" . consult-yank-pop)                ;; orig. yank-pop
          ;;; M-g bindings in `goto-map'
         ("M-g e" . consult-compile-error)
         ("M-g f" . consult-flymake)               ;; Alternative: consult-flycheck
         ("M-g g" . consult-goto-line)             ;; orig. goto-line
         ("M-g M-g" . consult-goto-line)           ;; orig. goto-line
         ("M-g o" . consult-outline)               ;; Alternative: consult-org-heading
         ("M-g m" . consult-mark)
         ("M-g k" . consult-global-mark)
         ("C-c si" . consult-imenu)
         ("M-g I" . consult-imenu-multi)
         ;; M-s bindings in `search-map'
         ("M-s d" . consult-find)                  ;; Alternative: consult-fd
         ("M-s c" . consult-locate)
         ("M-s g" . consult-grep)
         ("M-s G" . consult-git-grep)
         ("C-c s s" . dz/consult-ripgrep)
         ("M-s l" . consult-line)
         ;; search integration
         ("M-s e" . consult-isearch-history)
         :map isearch-mode-map
         ("M-e" . consult-isearch-history)         ;; orig. isearch-edit-string
         ("M-s e" . consult-isearch-history)       ;; orig. isearch-edit-string
         ("M-s l" . consult-line)                  ;; needed by consult-line to detect isearch
         ("M-s L" . consult-line-multi)            ;; needed by consult-line to detect isearch
         ;; Minibuffer history
         :map minibuffer-local-map
         ("M-s" . consult-history)                 ;; orig. next-matching-history-element
         ("M-r" . consult-history))                ;; orig. previous-matching-history-element

  ;; Enable automatic preview at point in the *Completions* buffer. This is
  ;; relevant when you use the default completion UI.
  :hook (completion-list-mode . consult-preview-at-point-mode)

  ;; The :init configuration is always executed (Not lazy)
  :init

  ;; Tweak the register preview for `consult-register-load',
  ;; `consult-register-store' and the built-in commands.  This improves the
  ;; register formatting, adds thin separator lines, register sorting and hides
  ;; the window mode line.
  (advice-add #'register-preview :override #'consult-register-window)
  (setq register-preview-delay 0.5)

  ;; Use Consult to select xref locations with preview
  (setq xref-show-xrefs-function #'consult-xref
        xref-show-definitions-function #'consult-xref)

  ;; Configure other variables and modes in the :config section,
  ;; after lazily loading the package.
  :config
  (when host-bitrix-mac-p
    (setq consult-ripgrep-args "/opt/homebrew/bin/rg --null --line-buffered --color=never --max-columns=1000 --path-separator /   --smart-case --no-heading --with-filename --line-number --search-zip"))

  ;; Optionally configure preview. The default value
  ;; is 'any, such that any key triggers the preview.
  ;; (setq consult-preview-key 'any)
  ;; (setq consult-preview-key "M-.")
  ;; (setq consult-preview-key '("S-<down>" "S-<up>"))
  ;; For some commands and buffer sources it is useful to configure the
  ;; :preview-key on a per-command basis using the `consult-customize' macro.
  (consult-customize
   consult-theme :preview-key '(:debounce 0.2 any)
   consult-ripgrep consult-git-grep consult-grep
   consult-bookmark consult-recent-file consult-xref
   consult--source-bookmark consult--source-file-register
   consult--source-recent-file consult--source-project-recent-file
   ;; :preview-key "M-."
   :preview-key '(:debounce 0.4 any))

  ;; Optionally configure the narrowing key.
  ;; Both < and C-+ work reasonably well.
  (setq consult-narrow-key "<") ;; "C-+"

  ;; Optionally make narrowing help available in the minibuffer.
  ;; You may want to use `embark-prefix-help-command' or which-key instead.
  ;; (keymap-set consult-narrow-map (concat consult-narrow-key " ?") #'consult-narrow-help)
  )

(use-package savehist
  :ensure nil ; it is built-in
  :hook (elpaca-after-init . savehist-mode))

(use-package corfu
  :ensure t
  ;; disabled for now, until emacs 31 will be available on MacOS, otherwise an error
  :hook (elpaca-after-init . global-corfu-mode)
  :bind
  (:map corfu-map
        ("<tab>" . corfu-next)
        ("[tab]" . corfu-next)
        ("S-TAB" . corfu-previous)
        )
  :custom
  (corfu-cycle t)
  (corfu-preselect 'prompt)
  :config
  (setq tab-always-indent 'complete)
  (setq corfu-preview-current t)
  (setq corfu-min-width 20)

  (setq corfu-popupinfo-delay '(1.25 . 0.5))
  (corfu-popupinfo-mode 1) ; shows documentation after `corfu-popupinfo-delay'

  ;; Sort by input history (no need to modify `corfu-sort-function').
  (with-eval-after-load 'savehist
    (corfu-history-mode 1)
    (add-to-list 'savehist-additional-variables 'corfu-history)))

(use-package cape
  :ensure t
  ;; Bind prefix keymap providing all Cape commands under a mnemonic key.
  ;; Press C-c p ? to for help.
  :bind ("M-p" . cape-prefix-map) ;; Alternative key: M-<tab>, M-p, M-+
  ;; Alternatively bind Cape commands individually.
  ;; :bind (("C-c p d" . cape-dabbrev)
  ;;        ("C-c p h" . cape-history)
  ;;        ("C-c p f" . cape-file)
  ;;        ...)
  :init
  ;; Add to the global default value of `completion-at-point-functions' which is
  ;; used by `completion-at-point'.  The order of the functions matters, the
  ;; first function returning a result wins.  Note that the list of buffer-local
  ;; completion functions takes precedence over the global list.
  (add-hook 'completion-at-point-functions #'cape-dabbrev)
  (add-hook 'completion-at-point-functions #'cape-file)
  (add-hook 'completion-at-point-functions #'cape-emoji)
  (add-hook 'completion-at-point-functions #'cape-keyword)
  (add-hook 'completion-at-point-functions #'cape-history)
  ;; ...
  )

(use-package completion-preview
  :ensure nil
  :hook (elpaca-after-init . global-completion-preview-mode)
  :bind
  (:map completion-preview-active-mode-map
        ("C-n" . completion-preview-next-candidate)
        ("C-p" . completion-preview-prev-candidate))
  :custom
  (completion-preview-minimum-symbol-length 3)
  (completion-preview-sort-function #'identity)
  ;; (completion-preview-idle-delay 0.15)
  :config
  (require 'dabbrev)                ; `dabbrev-capf' is not autoloaded
  (set-face-attribute 'completion-preview nil
                      :foreground (face-attribute 'font-lock-comment-face :foreground))
  ;; Optional: plain grey, no underlined common prefix / green exact match.
  (set-face-attribute 'completion-preview-common nil
                      :inherit 'completion-preview :underline nil)
  (set-face-attribute 'completion-preview-exact nil
                      :inherit 'completion-preview :underline nil))

;; (use-package eglot
;;   :ensure nil
;;   :config
;;   ;; disable highlight on hover
;;   (setq eglot-ignored-server-capabilities '(:documentHighlightProvider)))

(use-package dired
  :ensure nil
  :commands (dired)
  :hook
  ((dired-mode . dired-hide-details-mode)
   (dired-mode . hl-line-mode)
   (dired-mode . (lambda () (whitespace-mode -1))))
  :bind
  (:map dired-mode-map
        ("-" . dired-up-directory))
  :config
  (setq dired-recursive-copies 'always)
  (setq dired-recursive-deletes 'always)
  (setq delete-by-moving-to-trash t)
  (setq dired-dwim-target t))

(use-package dired-subtree
  :ensure t
  :after dired
  :bind
  (:map dired-mode-map
	("<tab>" . dired-subtree-toggle)
	("TAB" . dired-subtree-toggle)
	("<backtab>" . dired-subtree-remove)
	("S-TAB" . dired-subtree-remove))
  :config
  (setq dired-subtree-use-backgrounds nil)
  ;; (advice-add 'dired-subtree-toggle :after (lambda ()
  ;;                                            (interactive)
  ;;                                            (when nerd-icons-dired-mode
  ;;                                              (revert-buffer))))
  )

(use-package dired-collapse
  :ensure t
  :after dired)

(use-package trashed
  :ensure t
  :commands (trashed)
  :config
  (setq trashed-action-confirmer 'y-or-n-p)
  (setq trashed-use-header-line t)
  (setq trashed-sort-key '("Date deleted" . t))
  (setq trashed-date-format "%Y-%m-%d %H:%M:%S"))

(use-package project
  :ensure nil
  :config
  (define-key mode-specific-map "p" project-prefix-map)
  (add-to-list 'project-switch-commands '(magit-project-status "Magit" ?m)))

;; (use-package format-all
;;   :hook ((format-all-mode . format-all-ensure-formatter)
;; 	 (prog-mode . format-all-mode)))

(use-package git-gutter
  :ensure t
  :hook (prog-mode . git-gutter-mode)
  :config
  (setq git-gutter:update-interval 0.5))

(use-package git-gutter-fringe
  :ensure t
  :config
  (define-fringe-bitmap 'git-gutter-fr:added [224] nil nil '(center repeated))
  (define-fringe-bitmap 'git-gutter-fr:modified [224] nil nil '(center repeated))
  (define-fringe-bitmap 'git-gutter-fr:deleted [128 192 224 240] nil nil 'bottom))

(use-package treesit
  :ensure nil ; it is built-in
  :config
  (add-to-list 'treesit-language-source-alist
               '(kotlin . ("https://github.com/fwcd/tree-sitter-kotlin")))
  (add-to-list 'treesit-language-source-alist
               '(odin . ("https://github.com/tree-sitter-grammars/tree-sitter-odin")))
  (add-to-list 'treesit-language-source-alist
               '(typescript . ("https://github.com/tree-sitter/tree-sitter-typescript" "master" "typescript/src")))
  (add-to-list 'treesit-language-source-alist
               '(tsx . ("https://github.com/tree-sitter/tree-sitter-typescript" "master" "tsx/src")))
  )

;; This is a copy of the same function from the js.el with fixed
;; switch/case indent when using Allman braces style
;; Changed parts are marked with @dz comments
;; js-indent-line which calls this function is used in "odin-mode"
(defun js--proper-indentation (parse-status)
  "Return the proper indentation for the current line."
  (save-excursion
    (back-to-indentation)
    (cond ((nth 4 parse-status)    ; inside comment
           (js--get-c-offset 'c (nth 8 parse-status)))
          ((nth 3 parse-status) 0) ; inside string
          ((when (and js-jsx-syntax (not js-jsx--indent-col))
             (save-excursion (js-jsx--indentation parse-status))))
          ((and (eq (char-after) ?#)
                (save-excursion
                  (forward-char 1)
                  (looking-at-p cpp-font-lock-keywords-source-directives)))
           0)
          ((save-excursion (js--beginning-of-macro)) 4)
          ;; Indent array comprehension continuation lines specially.
          ((let ((bracket (nth 1 parse-status))
                 beg)
             (and bracket
                  (not (js--same-line bracket))
                  (setq beg (js--indent-in-array-comp bracket))
                  ;; At or after the first loop?
                  (>= (point) beg)
                  (js--array-comp-indentation bracket beg))))
          ((js--chained-expression-p))
          ((js--ctrl-statement-indentation))
          ((js--multi-line-declaration-indentation))
          ((nth 1 parse-status)
	   ;; A single closing paren/bracket should be indented at the
	   ;; same level as the opening statement. Same goes for
	   ;; "case" and "default".
           (let ((same-indent-p (looking-at "[]})]"))
                 (switch-keyword-p (looking-at "default\\_>\\|case\\_>"))
                 (continued-expr-p (js--continued-expression-p)))
             (goto-char (nth 1 parse-status)) ; go to the opening char
             (if (or (not js-indent-align-list-continuation)
                     (looking-at "[({[]\\s-*\\(/[/*]\\|$\\)")
                     (save-excursion (forward-char) (js--broken-arrow-terminates-line-p)))
                 (progn ; nothing following the opening paren/bracket
                   (skip-syntax-backward " ")
                   (when (eq (char-before) ?\)) (backward-list))
                   (back-to-indentation)
                   (js--maybe-goto-declaration-keyword-end parse-status)
                   (let* ((in-switch-p (unless same-indent-p
                                         ;; @dz this part is modified to also check for switch keyword
                                         ;; on the previous line (in case of "allman" brace style)
                                         (or (looking-at "\\_<switch\\_>")
                                             (save-excursion
                                               (previous-line)
                                               (back-to-indentation)
                                               (looking-at "\\_<switch\\_>")))))
                          (same-indent-p (or same-indent-p
                                             (and switch-keyword-p
                                                  in-switch-p)))
                          (indent
                           (+
                            (cond
                             ((and js-jsx--indent-attribute-line
                                   (eq js-jsx--indent-attribute-line
                                       (line-number-at-pos)))
                              js-jsx--indent-col)
                             (t
                              (current-column)))
                            (cond (same-indent-p 0)
                                  (continued-expr-p
                                   (+ (* 2 js-indent-level)
                                      js-expr-indent-offset))
                                  (t
                                   (+ js-indent-level
                                      (pcase (char-after (nth 1 parse-status))
                                        (?\( js-paren-indent-offset)
                                        (?\[ js-square-indent-offset)
                                        (?\{ js-curly-indent-offset))))))))
                     ;; @dz always add indent for switch, removed var
                     (if in-switch-p
                         (+ indent js-indent-level)
                       indent)))
               ;; If there is something following the opening
               ;; paren/bracket, everything else should be indented at
               ;; the same level.
               (unless same-indent-p
                 (forward-char)
                 (skip-chars-forward " \t"))
               (current-column))))

          ((js--continued-expression-p)
           (+ js-indent-level js-expr-indent-offset))
          (t (prog-first-column)))))

(use-package odin-mode
  :ensure (:host github :repo "mattt-b/odin-mode")
  :config
  :disabled -- for odin-ts-mode
  (setq indent-tabs-mode nil)
  (setq js-indent-level 2)
  ;; this enables 'gc' to use the correct comment style
  (setq comment-start "// "
        comment-end ""))

(use-package odin-ts-mode
  :ensure nil
  :load-path "plugins"
  :mode "\\.odin\\'"
  :config
  (setq odin-ts-mode-indent-offset 2)
  (with-eval-after-load 'compile
    (add-to-list 'compilation-error-regexp-alist
                 '("^\\(.*?\\)(\\([0-9]+\\):\\([0-9]+\\).*" 1 2 3))))

(use-package kotlin-mode
  :ensure t
  :disabled
  :bind
  (:map kotlin-mode-map
        ("C-c C-c" . nil)
        ("C-c sc" . dz/consult-ripgrep-kotlin-class)
        ("C-c sf" . dz/consult-ripgrep-kotlin-fun)
        )
  :config
  (setq kotlin-tab-width 4)
  (setq kotlin-mode-parenthesized-expression-offset 4)
  (setq kotlin-mode-multiline-statement-offset 4)
  )

(defun dz/kotlin-move-to-last-import ()
  (interactive)
  (search-backward "import " nil t))

(use-package kotlin-ts-mode
  :ensure nil
  :load-path "plugins"
  :mode "\\.kt\\'" ; if you want this mode to be auto-enabled
  :bind
  (:map kotlin-ts-mode-map
        ("C-c sc" . dz/consult-ripgrep-kotlin-class)
        ("C-c sf" . dz/consult-ripgrep-kotlin-fun)
        ("C-c ji" . dz/kotlin-move-to-last-import)
        ))

(use-package typescript-ts-mode
  :ensure nil
  :mode "\\.ts\\'")

(use-package tsx-ts-mode
  :ensure nil
  :mode "\\.tsx\\'")

(use-package go-mode
  :ensure nil
  :load-path "plugins"
  :mode "\\.go\\'"
  )

(use-package posframe
  :ensure nil
  :load-path "plugins"
  )

(use-package ws-butler
  :ensure nil
  :load-path "plugins"
  :hook (prog-mode . ws-butler-mode))

(use-package nxml-mode
  :ensure nil
  :custom
  (setq nxml-child-indent 4)
  (setq nxml-attribute-indent 4)
  (setq nxml-outline-child-indent 4)
  )

(use-package hideshow
  :ensure nil ; it is built-in
  :hook (prog-mode . hs-minor-mode))

(use-package multiple-cursors
  :ensure t
  :bind
  (
   ("C-." . mc/mark-next-like-this)
   ("C-," . mc/mark-next-like-this-symbol)
   ("C-<down-mouse-1>" . nil)
   ("C-<mouse-1>" . mc/toggle-cursor-on-click)
   :map mc/keymap
   ("C-n" . mc/skip-to-next-like-this)
   ("C-p" . mc/skip-to-previous-like-this)
   ))

(use-package markdown-mode
  :ensure t
  :config
  (setq markdown-command "/opt/homebrew/bin/cmark-gfm -e footnotes -e table -e strikethrough -e autolink -e tagfilter -e tasklist")
  )

(use-package glsl-mode
    :ensure t)

(use-package php-mode
  :ensure t)

(use-package gptel
  :ensure t)

(add-hook 'xref-backend-functions #'dumb-jump-xref-activate)
(use-package dumb-jump
  :ensure t
  )

(use-package super-save
  :ensure t
  :config
  (setq super-save-all-buffers t)
  (setq super-save-auto-save-when-idle t)
  (setq auto-save-default nil)
  (super-save-mode 1))

(use-package olivetti
  :ensure t
  :config
  (olivetty-set-width 150)
  :hook (prog-mode . olivetti-mode))

(add-hook 'whitespace-mode-hook
          (lambda ()
            (setq whitespace-style '(face tabs tab-mark))))
(global-whitespace-mode 1)

;; TODO write this!
(defun dz/open-build-gradle ()
  "Opens closest build.gradle file found in parent directories"
  (interactive)
  (let ((dir (file-name-directory (buffer-file-name))))
    (message dir))
  )

(defun dz/magit-open-bx-gitlab-revision ()
  (interactive)
  (let ((revision (magit-buffer-revision)))
    (when revision
      (browse-url (format "http://mobile.git.bx/main/android/-/commit/%s" revision)))))

(defun dz/bx-open-local-install-playground ()
  "Open playground/component.js in BX local install folder"
  (interactive)
  (find-file "/Users/suzdalev/code/bitrix24/local/modules/mobile/install/mobileapp/mobile/components/bitrix/playground/component.js"))

(defun dz/slurp-statement ()
  (interactive)
  (with-undo-amalgamate
    (if (and (eq (char-before) ?{) (eq (char-after) ?}))
        (execute-kbd-macro (kbd "C-n C-a C-k C-k C-p C-e C-b <return> C-y <backspace> <tab>"))
      (execute-kbd-macro (kbd "C-s } C-n M-m C-a 2*C-k C-p C-e C-a C-s } C-b <return> C-p C-y <backspace> <tab>")))))
(define-key prog-mode-map (kbd "M-RET") 'dz/slurp-statement)

(defun dz/android-add-log-import ()
  "Insert 'import android.util.Log' into a Kotlin file if not already present."
  (interactive)
  (save-excursion
    (let ((log-import "import android.util.Log"))
      (goto-char (point-min))
      (if (search-forward log-import nil t)
          (message "Уже здесь-с. Как и я в чужой спальне.")
        (goto-char (point-max))
        (cond
         ((re-search-backward "^import \\(android\\|androidx\\)\\." nil t)
          (end-of-line)
          (insert "\n" log-import))

         ((re-search-backward "^import " nil t)
          (end-of-line)
          (insert "\n" log-import))

         ((progn
            (goto-char (point-min))
            (re-search-forward "^package " nil t))
          (end-of-line)
          (insert "\n\n" log-import))

         (t
          (goto-char (point-min))
          (insert log-import "\n")))

        (message "Вставил-с. Не впервой.")))))

(defun dz/consult-line-then-meow-search (&optional arg)
  "Run `consult-line', then make the query the current meow search.
The next `meow-search' (n) jumps to the following occurrence."
  (interactive "P")
  (let ((history consult--line-history)
        (ok (condition-case nil
                (progn (consult-line nil arg) t)
              (quit nil))))
    (when (and ok (not (eq history consult--line-history)))
      (let ((query (car consult--line-history)))
        (when (and (stringp query) (not (string-blank-p query)))
          ;; meow-search reads (car regexp-search-ring)
          (meow--push-search (regexp-quote query))
          ;; an active meow selection would be taken by meow-search as a new query
          (when (region-active-p)
            (meow--cancel-selection))
          ;; point is at match-beginning after consult-line: move it to the
          ;; end of the current match so the first `n' finds the next one
          (meow-search 0))))))

(defun dz/align-numbers (beg end)
  "Align numbers in the region on their decimal point."
  (interactive "r")
  (align-regexp beg end
                "\\(?:^[ \t]*\\|[^A-Za-z0-9_]\\)\\([-+]?[0-9]+\\)\\(?:\\.[0-9]*\\)?"
                -1 0 t))

(defun dz/open-line-above ()
  (interactive)
  (if (use-region-p)
      (let ((beg (copy-marker (region-beginning) t))
            (end (copy-marker (region-end) t)))
        (save-excursion
          (goto-char beg)
          (beginning-of-line)
          (open-line 1))
        (goto-char end)
        (set-mark beg))
    (save-excursion
      (if (memq last-command '(meow-yank yank yank-pop))
          (let* ((m (mark t))
                 (beg (min m (point))))
            (goto-char beg)
            (beginning-of-line)
            (open-line 1)
            )
        (progn
          (beginning-of-line)
          (open-line 1)))))
  (setq deactivate-mark nil))


(defun dz/bitrix-find-develop-context-dir ()
  "Open .ai/develop-context directory"
  (interactive)
  (let ((default-directory "~/code/bitrix24/android/.ai/develop-context/"))
   (call-interactively #'find-file )))
