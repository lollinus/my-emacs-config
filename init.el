;;; package --- emacs initialization script; -*- mode: emacs-lisp; coding: utf-8-unix; lexical-binding: t; -*-
;;; Commentary:
;; Load all configuration parts

;;; Code:

(message "** Init entered")

;; useful for quickly debugging Emacs
(when init-file-debug (setq debug-on-error t))
;; (setenv "LSP_USE_PLISTS" "true")

;;; Startup
(add-hook 'emacs-startup-hook
          (lambda () (message "*** Emacs loaded in %s seconds with %d garbage collections." (emacs-init-time "%.2f") gcs-done)))

;; TODO:
;;  Check this init
;; https://github.com/alexmurray/dot_emacs.d/blob/master/init.el
;; https://github.com:jcs-emacs/jcs-emacs.git

(when (version< emacs-version "27.1")
  (error "This requires Emacs 27.1 and above!"))

;; Suppress "Missing lexical-binding cookie" warnings from third-party packages.
(add-to-list 'warning-suppress-types '(files))

(defgroup kb-config nil
  "Custom options for KB config."
  :group 'convenience
  :link '(url-link :tag "Github" "https://github.com/lollinus/my-emacs-config"))

;; =========================== leaf bootstrap ==========================
;; <leaf-install-code>
(message "** leaf bootstrap begin")
(eval-and-compile
  (customize-set-variable
   'package-archives '(("org" . "https://orgmode.org/elpa/")
                       ("melpa" . "https://melpa.org/packages/")
                       ("gnu" . "https://elpa.gnu.org/packages/")))
  (package-initialize)
  (unless (package-installed-p 'leaf)
    (package-refresh-contents)
    (package-install 'leaf))

  (leaf leaf-keywords
    :ensure t
    :init
    ;; optional packages if you want to use :hydra, :el-get, :blackout,,,
    (leaf blackout :ensure t)

    :config
    ;; initialize leaf-keywords.el
    (leaf-keywords-init)
    ;; Custom keywords for on-demand treesitter grammar and mason package installation.
    ;; Both wrap their calls in eval-after-load so they always defer to package load time.
    ;; :treesit-src SPEC...  calls (kb/treesit-register-grammar 'SPEC) for each spec immediately at init
    ;; :treesit LANG...      calls (kb/treesit-ensure 'LANG) for each language symbol after package load
    ;; :mason (EXEC PKG [MSG])...  calls (kb/mason-ensure EXEC PKG MSG) for each spec
    (customize-set-variable
     'leaf-keywords-after-config
     (append
      leaf-keywords-after-config
      (leaf-list
       :treesit-src `(,@(mapcar (lambda (spec) `(kb/treesit-register-grammar ',spec)) leaf--value)
                      ,@leaf--body)
       :treesit `((eval-after-load ',leaf--name
                    (lambda () ,@(mapcar (lambda (lang) `(kb/treesit-ensure ',lang)) leaf--value)))
                  ,@leaf--body)
       :mason   `((eval-after-load ',leaf--name
                    (lambda () ,@(mapcar (lambda (spec) `(kb/mason-ensure ,@spec)) leaf--value)))
                  ,@leaf--body)
       :font    `((eval-after-load ',leaf--name
                    (lambda () ,@(mapcar (lambda (spec) `(kb/font-ensure ,@spec)) leaf--value)))
                  ,@leaf--body))))))
;; </leaf-install-code>
;; =========================== leaf bootstrap ==========================

;; Now you can use leaf!
;; (leaf leaf-tree :ensure t)
(leaf leaf-convert :ensure t)

;; Make rc/ directory available for autoloads
(when (version< emacs-version "31.1")
  (add-to-list 'load-path (expand-file-name "rc" user-emacs-directory))
  (autoload 'kb/treesit-register-grammar "rc-functions" nil t)
  (autoload 'kb/treesit-ensure "rc-functions" nil t)
  (autoload 'kb/mason-ensure "rc-functions" nil t)
  (autoload 'kb/font-ensure "rc-functions" nil t)
  (autoload 'match-parenthesis "match-paren" nil t)
  )

;; Contrary to what many Emacs users have in their configs, you don't need
;; more than this to make UTF-8 the default coding system:
(set-language-environment "UTF-8")


;;; Basics
(leaf emacs-basic-settings
  :doc "Basic startup setting for emacs"
  :config
  (put 'downcase-region 'disabled nil)
  (put 'narrow-to-page 'disabled nil)
  (put 'narrow-to-region 'disabled nil)
  (put 'upcase-region 'disabled nil)
  )

(setopt package-archive-priorities '(("nongnu" . 10)))

;; Fix: prevent VC from probing ~/.emacs.d/ via async git processes.
;; When shell-maker (or any tool) opens a "Write file:" prompt defaulting
;; to ~/.emacs.d/, Emacs VC spawns a background git process; if git exits
;; with code 128 (fatal error), vc-exec-after throws "Unexpected process
;; state".  Excluding user-emacs-directory stops those probes entirely.
(leaf vc
  :config
  ;; Prevent VC from probing ~/.emacs.d/ via async git processes.
  (setq vc-ignore-dir-regexp
        (format "%s\\|%s"
                locate-dominating-stop-dir-regexp
                (regexp-quote (expand-file-name user-emacs-directory))))
  ;; Safety-net: silence "Unexpected process state" so a stale/failed git
  ;; process never raises a top-level error while other commands are running.
  (with-eval-after-load 'vc-git
    (advice-add 'vc-exec-after :around
      (lambda (fn &rest args)
        (condition-case err
            (apply fn args)
          (error
           (unless (string= (cadr err) "Unexpected process state")
             (signal (car err) (cdr err)))))))))

(use-package ace-window
  :ensure t
  :bind
  ("M-o" . 'ace-window)
  :config
  (ace-window-display-mode +1))

(use-package auto-dim-other-buffers
  :ensure t
  :config
  (auto-dim-other-buffers-mode +1))

(leaf frame
  :doc "multi-frame management independent of window systems"
  :tag "builtin" "internal"
  :added "2025-09-01"
  :config
  (blink-cursor-mode -1))

(leaf simple
  :doc "basic editing commands for Emacs"
  :tag "builtin" "internal"
  :added "2025-09-01"
  :custom ((kill-read-only-ok . t)
           ;; (global-mark-ring-max . 5000)         ; increase mark ring to contains 5000 entries
           ;; (mark-ring-max . 5000)                ; increase kill ring to contains 5000 entries
           ;; (kill-ring-max . 5000) ; increase kill-ring capacity
           (kill-whole-line . t)
           ;; (transient-mark-mode . t)
           (indent-tabs-mode . nil)
           ;; (eval-expression-print-length . nil)
           ;; (eval-expression-print-level . nil)
           )
  :custom
  ;; Hide commands in M-x which do not apply to the current
  ;; mode. Vertico and Corfu commands are hidden, since they are not used
  ;; via M-x. This setting is useful beyond Corfu and Vertico.
  (read-extended-command-predicate . #'command-completion-default-include-p)

  :bind (("C-;" . kill-whole-line)
         ("C-j" . kb/join-line))
  :preface
  (defun kb/join-line()
    "Join current and next line.

     Remove tralinig spaces leaving only one.  Similar to Vim Ctrl-j."
    (interactive)
    (join-line 'forward-line))

  :global-minor-mode ((column-number-mode line-number-mode size-indication-mode) . simple)
  :config
  (put 'set-goal-column 'disabled nil)

  ;; Emacs "updates" its ui more often than it needs to, so slow it down slightly
  (if (version< emacs-version "30.1")
      (setopt idle-update-delay 1.0)  ; default is 0.5
    (setopt which-func-update-delay 1.0))
  )

(leaf cus-start
  :doc "define customization properties of builtins"
  :tag "builtin" "internal"
  :added "2025-09-01"
  ;; user-mail-address / user-login-name are machine-specific: set in local.el
  :custom ((user-full-name . "Karol Barski")
           (create-lockfiles . nil)
           (init-file-debug . t)
           (truncate-lines . t)
           (tab-width . 4)                       ; default to 4 visible spaces to display a tab
           (menu-bar-mode . nil)
           (tool-bar-mode . nil)
           ;; Resizing the Emacs frame can be a terribly expensive part of changing the
           ;; font. By inhibiting this, we halve startup times, particularly when we use
           ;; fonts that are larger than the system default (which would resize the frame).
           (frame-inhibit-implied-resize . t)
           (frame-resize-pixelwise . t)
           ;; Support opening new minibuffers from inside existing minibuffers.
           (enable-recursive-minibuffers . t)
           (history-length . 1000)))

(leaf custom
  :doc "tools for declaring and initializing options"
  :tag "builtin" "faces" "help"
  :added "2026-11-13"
  :preface
  (defun kb/after-enable-theme (&rest _theme)
    "Reapply cursor style after theme change."
    (set-default 'cursor-type 'box)
    (set-cursor-color "#F52503"))
  :config
  (add-hook 'enable-theme-functions #'kb/after-enable-theme))

(leaf time
  :doc "display time, load and mail indicator in mode line of Emacs"
  :tag "builtin"
  :added "2025-09-01"
  :custom ((display-time-format . "%H:%M %d/%m/%Y")
           (display-time-24hr-format . t)
           (display-time-day-and-date . t)
           (display-time-default-load-average . nil) ; this information is useless for most
           )
  :global-minor-mode display-time-mode)

(leaf readline-completion
  :doc "CAPF based on GNU Readline"
  :req "emacs-29.1" "compat-31.1"
  :tag "processes" "convenience" "emacs>=29.1"
  :url "https://codeberg.org/astoff/readline-completion.el"
  :added "2026-11-13"
  :emacs>= 29.1
  :ensure t
  :config
  (leaf readline-completion
    :after shell
    :hook (shell-dynamic-complete-functions . readline-completion-at-point)))

(leaf ffap
  :doc "find file (or url) at point"
  :tag "builtin"
  :added "2025-09-01"
  :init
  (ffap-bindings)
  :config
  :custom
  ;; Don't ping things that look like domain names.
  (ffap-machine-p-known . 'reject)
)

(leaf recentf
  :doc "keep track of recently opened files"
  :tag "builtin"
  :added "2025-12-29"
  :global-minor-mode t)

(leaf files
  :doc "file input and output commands"
  :tag "builtin"
  :added "2025-09-17"
  :global-minor-mode auto-save-visited-mode
  ;; ;; According to the POSIX, a line is defined as "a sequence of zero or
  ;; ;; more non-newline characters followed by a terminating newline".
  ;; (require-final-newline . t)
  :custom `(
            ;; (auto-save-file-name-transforms . '((".*" ,(locate-user-emacs-file "backup/") t)))
            ;; (backup-directory-alist . '((".*" . ,(locate-user-emacs-file "backup")) (,tramp-file-name-regexp . nil)))
            (version-control . t)
            (delete-old-versions . t)
            (auto-save-visited-interval . 1)
            ;; A second, case-insensitive pass over `auto-mode-alist' is time wasted, and
            ;; indicates misconfiguration (don't rely on case insensitivity for file names).
            (auto-mode-case-fold . nil))
  :custom ((large-file-warning-threshold . 100000000)
           (mode-require-final-newline . t)      ; add a newline to end of file)
           (make-backup-files . nil)))

(leaf dash
  :doc "A modern list library for Emacs."
  :req "emacs-24"
  :tag "lisp" "extensions" "emacs>=24"
  :url "https://github.com/magnars/dash.el"
  :added "2026-03-03"
  :emacs>= 24
  :ensure t
  :config
  (with-eval-after-load 'info-look
    (dash-register-info-lookup)))

(leaf quick-fasd
  :doc "Integration for the command-line tool `fasd'"
  :req "emacs-26.1"
  :tag "tools" "files" "convenience" "emacs>=26.1"
  :url "https://github.com/jamescherti/quick-fasd.el"
  :added "2026-09-30"
  :emacs>= 26.1
  :when (executable-find "fasd")
  :blackout t
  :ensure t
  :bind (("C-x C-d" . quick-fasd-find-path)
         (:minibuffer-local-completion-map
          ("C-x C-d" . quick-fasd-find-path)))
  :custom
  (quick-fasd-enable-initial-prompt . nil)
  (quick-fasd-auto-add-on-buffer-change . t)
  ;; (quick-fasd-command-args . "-a")
  :global-minor-mode t)

(leaf auth-source
  :doc "authentication sources for Gnus and Emacs"
  :tag "builtin"
  :added "2026-01-12"
  :custom
  ;; (store . `,(plstore-open (expand-file-name "~/.emacs.d/auth.plist")))
  ;; (auth-source-debug . t)
  ;; (auth-source-do-cache . t)
  ;; (auth-source-save-behavior . 'ask)
  (auth-sources . '("~/.authinfo" "~/.authinfo.gpg" "~/.netrc" "~/.auth.json.gpg" "~/.emacs.d/auth.plist"))
)

(leaf password-menu
  :doc "Password Menu for auth-source secrets."
  :req "emacs-29.1"
  :tag "news" "emacs>=29.1"
  :url "https://github.com/rnadler/password-menu"
  :added "2026-01-21"
  :emacs>= 29.1
  :ensure t
  :bind (("C-x j" . 'password-menu-transient)
         ("C-x J" . 'password-menu-completing-read)))

(leaf battery
  :doc "display battery status information"
  :tag "builtin"
  :added "2023-02-02"
  :config
  (display-battery-mode))

(leaf indent
  :doc "indentation commands for Emacs"
  :tag "builtin"
  :added "2025-09-02"
  :custom
  ;; Enable indentation+completion using the TAB key.
  ;; `completion-at-point' is often bound to M-TAB.
  (tab-always-indent . 'complete))

(leaf whitespace
  :doc "minor mode to visualize TAB, (HARD) SPACE, NEWLINE"
  :tag "builtin"
  :added "2025-09-22"
  :blackout t
  :custom (
           ;; (setq whitespace-style '(face trailing lines-tail newline empty indentation big-indent space-before-tab))
           (whitespace-style . '(newline-mark newline))
           (whitespace-line-column . nil)
           (whitespace-display-mappings . '((space-mark 32 [183] [46])
                                            (newline-mark 10 [9166 10])
                                            (tab-mark 9 [9654 9] [92 9]))))
  :bind (("C-c w w" . whitespace-mode))
  :custom-face
  (whitespace-space . '((t (:foreground "DimGrey" :background unspecified))))
  (whitespace-newline . '((t (:foreground "DimGrey" :background unspecified))))
  (whitespace-indentation . '((t (:foreground "DimGrey" :background unspecified))))

  :global-minor-mode (global-whitespace-mode)
  )


(use-package match-paren
  :bind ("C-%" . match-parenthesis)
  )

(leaf subword
  :doc "Handling capitalized subwords in a nomenclature"
  :tag "builtin"
  :added "2025-09-22"
  :hook c-mode-common-hook c-ts-base-mode-hook)

(leaf display-line-numbers
  :doc "interface for display-line-numbers"
  :tag "builtin"
  :added "2025-09-04"
  :custom (display-line-numbers-width-start . t)
  :hook ((emacs-lisp-mode-hook
          lisp-mode-hook
          c-mode-common-hook
          c-ts-base-mode-hook prog-mode-hook)
         . display-line-numbers-mode))

(leaf hl-line
  :doc "highlight the current line"
  :tag "builtin"
  :added "2026-12-03"
  :custom (global-hl-line-sticky-flag . t)
  :global-minor-mode t)

(leaf dim-line-numbers
  :doc "Dim line numbers in inactive windows"
  :req "emacs-27.1"
  :tag "convenience" "faces" "emacs>=27.1"
  :url "https://github.com/mkleehammer/dim-line-numbers"
  :added "2026-12-03"
  :emacs>= 27.1
  :ensure t
  :global-minor-mode t)

;; (use-package afterglow
;;   :ensure t
;;   :config
;;   (afterglow-mode t)
;;   ;; Optional customizations
;;   (setopt afterglow-default-duration 0.5)
;;   (setopt afterglow-default-face 'hl-line)
;;   ;; Add triggers as needed
;;   (afterglow-add-triggers
;;    '((evil-previous-visual-line :thing line :width 5 :duration 0.2)
;;      (evil-next-visual-line :thing line :width 5 :duration 0.2)
;;      (previous-line :thing line :duration 0.2)
;;      (next-line :thing line :duration 0.2)
;;      (eval-buffer :thing window :duration 0.2)
;;      (eval-defun :thing defun :duration 0.2)
;;      (eval-expression :thing sexp :duration 1)
;;      (eval-last-sexp :thing sexp :duration 1)
;;      (my-function :thing my-region-function :duration 0.5
;;                   :face 'highlight))))

(use-package popterm
  :ensure t
  :bind (("C-`"  . popterm-toggle)
         ("C-~"  . popterm-toggle-cd)
         ([f9]   . popterm-window-toggle))
  :config
  (setq popterm-backend        'ghostel
        popterm-display-method 'posframe
        popterm-scope          'project
        popterm-auto-cd        t))

(leaf fancy-fill-paragraph
  :doc "Fancy paragraph fill"
  :req "emacs-29.1"
  :tag "convenience" "emacs>=29.1"
  :url "https://codeberg.org/ideasman42/emacs-fancy-fill-paragraph"
  :added "2026-02-16"
  :emacs>= 29.1
  :ensure t)

(leaf info-nav
  :doc "Browse info docs with a 2 pane layout"
  :req "emacs-29.1"
  :tag "hypermedia" "docs" "emacs>=29.1"
  :url "https://codeberg.org/ggxx/info-nav"
  :added "2026-01-22"
  :emacs>= 29.1
  :ensure t
  :bind ([remap info] . info-nav))

(leaf info-colors
  :doc "Extra colors for Info-mode"
  :req "emacs-24" "cl-lib-0.5"
  :tag "faces" "emacs>=24"
  :url "https://github.com/ubolonton/info-colors"
  :added "2026-01-22"
  :emacs>= 24
  :ensure t)

;;--------------------------------------------------------------------------------
;; iBuffer
;;--------------------------------------------------------------------------------
(leaf ibuffer
  :doc "operate on buffers like dired"
  :tag "builtin"
  :added "2025-09-11"
  :bind (("C-x C-b" . ibuffer))
  :custom ((ibuffer-saved-filter-groups .
                                        '(("default"
                                           ("Emacs Configuration" (or (filename . ".emacs.d")
                                                                      (filename . "init.el")
                                                                      (filename . "package.el")
                                                                      (filename . "private.el")
                                                                      (filename . "emacs.d")))
                                           ("Org" (or (mode . org-mode)
                                                      (filename . "OrgMode")))
                                           ("Magit" (name . "magit"))
                                           ("Help" (or (name . "*Help*")
                                                       (name . "*Apropos*")
                                                       (name . "*info*")))
                                           ("Dired" (mode . dired-mode))
                                           ;; Dev has groups for all languages you program in
                                           ("Dev" (or (mode . cc-mode)
                                                      (filename . ".c")
                                                      (filename . ".h")
                                                      (filename . ".cpp")
                                                      (filename . ".hpp")
                                                      (filename . ".java")
                                                      (filename . ".properties")
                                                      (filename . ".gradle")
                                                      (filename . ".am")
                                                      (mode . yaml-ts-mode)
                                                      (mode . yaml-mode)
                                                      (mode . yang-mode)
                                                      (mode . protobuf-mode)
                                                      (mode . prog-mode)
                                                      (mode . c-ts-mode)
                                                      )
                                            )
                                           ("Text" (or (filename . ".csv")
                                                       (filename . ".tsv")
                                                       (filename . ".txt")
                                                       (filename . ".log")
                                                       (filename . ".json")
                                                       (filename . ".md")))
                                           ("Emacs" (or (name . "^\\*scratch\\*$")
                                                        (name . "^\\*Messages\\*$")))
                                           ("Gnus" (or (mode . message-mode)
                                                       (mode . bbdb-mode)
                                                       (mode . mail-mode)
                                                       (mode . gnus-group-mode)
                                                       (mode . gnus-summary-mode)
                                                       (mode . gnus-article-mode)
                                                       (name . "^\\.bbdb$")
                                                       (name . "^\\.newsrc-dribble"))))))
           (ibuffer-formats . '((mark modified read-only " "
                                      (name 40 40 :left :elide)
                                      " "
                                      (mode 16 16 :left :elide)
                                      " "
                                      filename-and-process))))
  :preface
  (defun kb/ibuffer-switch-to-filter () (ibuffer-switch-to-saved-filter-groups "default"))
  :hook (ibuffer-mode-hook . kb/ibuffer-switch-to-filter))

;; (leaf sidebuf
;;   :doc "Buffer list sidebar panel."
;;   :req "emacs-27.1"
;;   :tag "buffers" "convenience" "emacs>=27.1"
;;   :url "https://github.com/rain-64/sidebuf"
;;   :added "2026-07-13"
;;   :emacs>= 27.1
;;   :ensure t
;;   :bind
;;   ("C-c b" . sidebuf-select-window)
;;   )

(leaf shannon-max
  :doc "Analyze your keybindings with information theory"
  :req "emacs-29.1"
  :tag "emacs>=29.1"
  :url "https://github.com/sstraust/shannonmax"
  :added "2026-05-13"
  :emacs>= 29.1
  :ensure t)

(use-package auto-side-windows
  :ensure t
  :custom
  ;; Respects display actions when switching buffers
  (switch-to-buffer-obey-display-actions t)

  ;; Top side window configurations
  (auto-side-windows-top-buffer-names
   '("^\\*Backtrace\\*$"
     "^\\*Async-native-compile-log\\*$"
     "^\\*Compile-Log\\*$"
     "^\\*Multiple Choice Help\\*$"
     "^\\*Quick Help\\*$"
     "^\\*TeX Help\\*$"
     "^\\*TeX errors\\*$"
     "^\\*Warnings\\*$"
     "^\\*Process List\\*$"))
  (auto-side-windows-top-buffer-modes
   '(flymake-diagnostics-buffer-mode
     locate-mode
     occur-mode
     grep-mode
     xref--xref-buffer-mode))

  ;; Bottom side window configurations
  (auto-side-windows-bottom-buffer-names
   '("^\\*eshell\\*$"
     "^\\*shell\\*$"
     "^\\*term\\*$"))
  (auto-side-windows-bottom-buffer-modes
   '(eshell-mode
     shell-mode
     term-mode
     comint-mode
     debugger-mode))

  ;; Right side window configurations
  (auto-side-windows-right-buffer-names
   '("^\\*eldoc.*\\*$"
     "^\\*info\\*$"
     "^\\*Metahelp\\*$"))
  (auto-side-windows-right-buffer-modes
   '(Info-mode
     TeX-output-mode
     eldoc-mode
     help-mode
     helpful-mode
     shortdoc-mode))

  ;; Example: Custom parameters for top windows (e.g., fit height to buffer)
  ;; (auto-side-windows-top-alist '((window-height . fit-window-to-buffer)))
  ;; (auto-side-windows-top-window-parameters '((mode-line-format . ...))) ;; Adjust mode-line

  ;; Maximum number of side windows on the left, top, right and bottom
  (window-sides-slots '(1 1 1 1)) ; Example: Allow one window per side

  ;; Force left and right side windows to occupy full frame height
  (window-sides-vertical t)

  ;; Make changes to tab-/header- and mode-line-format persistent when toggling windows visibility
  (window-persistent-parameters
   (append window-persistent-parameters
           '((tab-line-format . t)
             (header-line-format . t)
             (mode-line-format . t))))
  :bind ;; Example keybindings (adjust prefix as needed)
  (:map global-map ; Or your preferred keymap prefix
        ("C-c w t" . auto-side-windows-display-buffer-top)
        ("C-c w b" . auto-side-windows-display-buffer-bottom)
        ("C-c w l" . auto-side-windows-display-buffer-left)
        ("C-c w r" . auto-side-windows-display-buffer-right)
        ("C-c w w" . auto-side-windows-switch-to-buffer)
        ("C-c w a" . window-toggle-side-windows) ; Toggle all side windows
        ("C-c w T" . auto-side-windows-toggle-side-window)) ; Toggle current buffer in/out of side window
  :hook
  (after-init . auto-side-windows-mode)
  :config
  ;; Org mode: Ensure agenda buffers open in the top side window for easy access
  (setopt org-src-window-setup 'plain)
  (setopt auto-side-windows-top-buffer-names '("^\\*Org Agenda\\*$"
                                               "^\\*Org Src.*\\*"
                                               "^\\*Org-Babel Error Output\\*"))


  ;; Magit: Display Magit diff/status in the right side window, edit commit msg on top
  (setopt magit-display-buffer-function #'display-buffer
          magit-commit-diff-inhibit-same-window t)
  (setopt auto-side-windows-right-buffer-names '("^magit-diff:.*$"
                                                 "^magit-process:.*$"))
  (setopt auto-side-windows-right-buffer-modes '(magit-status-mode
                                                 magit-log-mode
                                                 magit-diff-mode
                                                 magit-process-mode))
  (setopt auto-side-windows-top-buffer-names
          '("^COMMIT_EDITMSG$"))

  )

(use-package popper
  :ensure t
  :after auto-side-windows ; Ensure auto-side-windows variables are defined
  :hook (auto-side-windows-mode . popper-mode) ; Activate popper alongside
  :preface
  (defun kb/popper-switch-to-buried-buffer (buffer)
    "Switch to buried popup BUFFER."
    (interactive
     (list
      (when-let ((buried-popups (progn (popper--find-buried-popups)
                                       (mapcar #'cdr
                                               (alist-get (funcall popper-group-function)
                                                          popper-buried-popup-alist nil nil 'equal))))
                 (pred (lambda (b)
                         (if (consp b) (setq b (car b)))
                         (setq b (get-buffer b))
                         (member b buried-popups))))
        (read-buffer "Switch to popup: " nil t pred))))
    (if buffer (display-buffer buffer)
      (message "No buried popups.")))
  :custom
  ;; Tell Popper to consider buffers matching auto-side-windows rules as popups
  (popper-reference-buffers
   (append auto-side-windows-top-buffer-names auto-side-windows-top-buffer-modes
           auto-side-windows-left-buffer-names auto-side-windows-left-buffer-modes
           auto-side-windows-right-buffer-names auto-side-windows-right-buffer-modes
           auto-side-windows-bottom-buffer-names auto-side-windows-bottom-buffer-modes))
  ;; Optional: Don't let Popper decide where to display, auto-side-windows handles that
  (popper-display-control nil) ; Or 'user if you prefer popper commands for display

  :config
  (popper-mode +1) ; Enable popper-mode
  (popper-echo-mode +1) ; Optional: echo area notifications

  :bind ;; Example bindings
  ;; (:map your-prefix-map ;; e.g. my/toggle-map
  ;;       ("p" . popper-toggle)      ; Toggle last popup
  ;;       ("P" . popper-toggle-type) ; Toggle popups of specific type
  ;;       ("C-p" . popper-cycle))   ; Cycle through visible popups

  (("C-`"   . popper-toggle)
   ("M-`"   . popper-cycle)
   ("C-M-`" . popper-toggle-type)
   ("C-'" .   kb/popper-switch-to-buried-buffer)))

;; (use-package window-box
;;   :ensure t
;;   :preface
;;   (defun kb/auto-side-windows-box (buffer &rest _)
;;     (with-current-buffer buffer (window-box-mode 1)))
;;   :hook
;;   (auto-side-windows-after-display-hook . kb/auto-side-widnows-box))

(leaf vertico
  :doc "VERTical Interactive COmpletion"
  :req "emacs-28.1" "compat-30"
  :tag "completion" "matching" "files" "convenience" "emacs>=28.1"
  :url "https://github.com/minad/vertico"
  :added "2025-09-01"
  :emacs>= 28.1
  :ensure t
  :global-minor-mode t
  :bind (vertico-map
         ;; Option 1: Additional bindings
         ("?"        . #'minibuffer-completion-help)
         ;;         ("M-RET"    . #'minibuffer-force-complete-and-exit)
         ;;         ("M-TAB"    . #'minibuffer-complete)
         ;;         ("\177"     . vertico-directory-delete-char)
         ;;         ("<return>" . vertico-directory-enter)
         ;; ("/"        . jcs-vertico-/)
         ;; (":"        . jcs-vertico-:)

         ;; Option 2: Replace `vertico-insert' to enable TAB prefix expansion.
         ;; (keymap-set vertico-map "TAB" #'minibuffer-complete)
         ("M-P" . #'consult-toggle-preview)
         )
  ;; :custom (
  ;;       (vertico-cycle . t)
  ;;          (vertico-resize . t)
  ;;          (vertico-scroll-margin . 0)
  ;;          (vertico-preselect . 'first)
  ;;          )


  ;; do not consider case significant in completion (GNU Emacs default)
  ;; (setq completion-ignore-case t
  ;;       read-file-name-completion-ignore-case t
  ;;       read-buffer-completion-ignore-case t)

  :init
  (defvar-local consult-toggle-preview-orig nil)
  (defun consult-toggle-preview ()
    "Command to enable/disable preview."
    (interactive)
    (if consult-toggle-preview-orig
        (setq consult--preview-function consult-toggle-preview-orig
              consult-toggle-preview-orig nil)
      (setq consult-toggle-preview-orig consult--preview-function
            consult--preview-function #'ignore)))


  :config
  (message "**** Configure vertico")
  (vertico-mouse-mode +1)
  )

(use-package annotated-completing-read
  :ensure t
  :config
  (annotated-completing-read-setup-history))

(use-package consult
  :ensure t
  :bind
  (("M-s r" . consult-ripgrep)
   ([remap project-switch-to-buffer] . consult-project-buffer) ;; "C-x p b" orig. project-switch-to-buffer
   ("M-s l" . consult-line)
   ;; ("M-s L" . consult-line-multi)
   ("C-s" . kb/consult-line) ;; "C-s" Isearch
   ;; GOTO
   ([remap imenu] . consult-imenu) ;; "M-g i"
   ("M-g e" . consult-compile-error)
   ("M-g f" . consult-flymake)               ;; Alternative: consult-flymake
   ([remap goto-line] . consult-goto-line)  ;; "M-g g" orig. goto-line
   ;; ("M-g M-g" . consult-goto-line)           ;; orig. goto-line
   ("M-g o" . consult-outline)               ;; Alternative: consult-org-heading
   ;; Unbind `minibuffer-complete-word'
   ("C-x M-:" . consult-complex-command)     ;; orig. repeat-complex-command
   ("C-x b" . consult-buffer)                ;; orig. switch-to-buffer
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
   ("M-g r" . consult-grep-match)
   ;; ("M-g m" . consult-mark)
   :map minibuffer-local-completion-map
   ("SPC" . nil)
   :map minibuffer-local-map
   ("M-s" . consult-history)                 ;; orig. next-matching-history-element
   ("M-r" . consult-history)                ;; orig. previous-matching-history-element
   )
  :preface
  (defun kb/consult-line (&optional at-point)
    "Consult-line uses things-at-point if set C-u prefix."
    (interactive "P")
    (if at-point
        (consult-line (thing-at-point 'symbol))
      (consult-line)))
  :custom
  ;; One column view with annotations
  (completions-format 'one-column)
  (completions-detailed t)
  (completions-group t)
  ;; Sort candidates by history position
  (completions-sort 'historical)
  ;; Allow navigating from the minibuffer
  (minibuffer-visible-completions 'up-down)
  ;; Show completions eagerly and update automatically
  (completion-eager-update t)
  (completion-eager-display t)
  (completion-auto-help 'always)
  ;; Disable noise (inline help also blocks input)
  (completion-show-help nil)
  (completion-show-inline-help nil)

  ;; Optionally configure the narrowing key.
  ;; Both < and C-+ work reasonably well.
  (consult-narrow-key "C-+") ;; "<"

  ;; The :init configuration is always executed (Not lazy)
  :init
  ;; Tweak the register preview for `consult-register-load',
  ;; `consult-register-store' and the built-in commands.  This improves the
  ;; register formatting, adds thin separator lines, register sorting and hides
  ;; the window mode line.
  (advice-add #'register-preview :override #'consult-register-window)
  ;; Use Consult to select xref locations with preview
  (setopt xref-show-xrefs-function #'consult-xref
          xref-show-definitions-function #'consult-xref)
  (setq register-preview-delay 0.5)

  ;; Configure other variables and modes in the :config section,
  ;; after lazily loading the package.
  :config
  ;; Optionally configure preview. The default value
  ;; is 'any, such that any key triggers the preview.
  ;; (setq consult-preview-key 'any)
  ;; (setq consult-preview-key "M-.")
  ;; (setq consult-preview-key '("S-<down>" "S-<up>"))
  ;; For some commands and buffer sources it is useful to configure the
  ;; :preview-key on a per-command basis using the `consult-customize' macro.
  (consult-customize
   consult-theme :preview-key '(:debounce 0.2 "M-t")
   consult-ripgrep consult-git-grep consult-grep
   consult-man consult-bookmark consult-recent-file
   consult-xref consult-source-bookmark consult-source-file-register
   consult-source-recent-file consult-source-project-recent-file
   ;; :preview-key "M-."
   :preview-key '(:debounce 0.4 "M-t"))

  ;; Unbind `minibuffer-complete-word'
  ;; (keymap-unset minibuffer-local-completion-map "SPC")
  )

(leaf orderless
  :doc "Completion style for matching regexps in any order"
  :req "emacs-27.1" "compat-31"
  :tag "completion" "matching" "emacs>=27.1"
  :url "https://github.com/oantolin/orderless"
  :added "2026-12-21"
  :emacs>= 27.1
  :ensure t
  :after compat
  :custom
  (completion-styles . '(orderless basic))
  (completion-category-overrides . '((file (styles partial-completion))))
  (completion-pcm-leading-wildcard . t) ;; Emacs 31: partial-completion behaves like substring
  )

(leaf consult-dir
  :doc "Insert paths into the minibuffer prompt"
  :req "emacs-26.1" "project-0.3.0" "consult-2.0"
  :tag "convenience" "emacs>=26.1"
  :url "https://github.com/karthink/consult-dir"
  :added "2025-10-20"
  :emacs>= 26.1
  :ensure t
  :after consult
  :bind
  (:global-map ("C-x C-d" . consult-dir))
  (:minibuffer-local-completion-map ("C-x C-d" . cnosult-dir)
                                    ("C-x C-j" . consult-dir-jump-file)))


(leaf deadgrep
  :doc "Fast, friendly searching with ripgrep."
  :req "emacs-25.1" "dash-2.12.0" "s-1.11.0" "spinner-1.7.3"
  :tag "tools" "emacs>=25.1"
  :url "https://github.com/Wilfred/deadgrep"
  :added "2026-09-25"
  :emacs>= 25.1
  :ensure t
  :after spinner
  :bind ("<f5>" . #'deadgrep))

(leaf prescient
  :doc "Better sorting and filtering"
  :req "emacs-25.1"
  :tag "extensions" "emacs>=25.1"
  :url "https://github.com/raxod502/prescient.el"
  :added "2025-09-01"
  :emacs>= 25.1
  :ensure t
  :global-minor-mode prescient-persist-mode
  )

(leaf vertico-prescient
  :doc "Prescient.el + Vertico"
  :req "emacs-27.1" "prescient-6.1.0" "vertico-0.28" "compat-29.1"
  :tag "extensions" "emacs>=27.1"
  :url "https://github.com/radian-software/prescient.el"
  :added "2025-09-01"
  :emacs>= 27.1
  :ensure t
  :global-minor-mode t)

(leaf embark
  :doc "Conveniently act on minibuffer completions"
  :req "emacs-28.1" "compat-30"
  :tag "convenience" "emacs>=28.1"
  :url "https://github.com/oantolin/embark"
  :added "2025-09-01"
  :emacs>= 28.1
  :ensure t
  :after compat
  :bind (("C-." . embark-act)         ;; pick some comfortable binding
         ;; ("C-;" . embark-dwim)        ;; good alternative: M-.
         ("M-." . embark-dwim)        ;; good alternative: M-.
         ([remap describe-bindings] . embark-bindings)  ;; "C-h B" alternative for `describe-bindings'
         ("<f2> i" . #'embark-info-lookup-symbol)
         ("<f2> u" . #'embark-save-unicode-character))
  :custom
  (prefix-help-command . #'embark-prefix-help-command)
  :config
  (defun kb/embark-preview ()
    "Previews candidate in vertico buffer, unless it's a consult command"
    (interactive)
    (unless (bound-and-true-p consult--preview-function)
      (save-selected-window
        (let ((embark-quit-after-action nil))
          (embark-dwim)))))
  (define-key minibuffer-local-map (kbd "M-.") #'kb/embark-preview)
  )

(leaf preview-tab
  :doc "Temporary file buffers, like VS Code's preview tab."
  :req "emacs-27.1"
  :tag "files" "convenience" "emacs>=27.1"
  :url "https://github.com/ismd/preview-tab.el"
  :added "2026-09-28"
  :emacs>= 27.1
  :ensure t
  :global-minor-mode preview-tab-mode)

(leaf ilist-plus
  :doc "Rich outline sidebar driven off of imenu."
  :req "emacs-31.1"
  :tag "tools" "outlines" "convenience" "emacs>=31.1"
  :url "https://github.com/benleis1/ilist-plus"
  :added "2026-12-21"
  :emacs>= 31.1
  :ensure t
  :global-minor-mode t
  :custom ((ilist-plus-tree-style . 'curved)
           (ilist-plus-auto-resize . t)))

(leaf embark-consult
  :doc "Consult integration for Embark"
  :req "emacs-28.1" "compat-30" "embark-1.1" "consult-1.8"
  :tag "convenience" "emacs>=28.1"
  :url "https://github.com/oantolin/embark"
  :added "2025-09-01"
  :emacs>= 28.1
  :ensure t
  :bind ((minibuffer-mode-map
          :package emacs
          ("M-." . embark-dwim)
          ("C-." . embark-act)))
  )

(leaf context-clues
  :doc "Easily copy context like the current file name and path."
  :req "emacs-28.1" "transient-0.3.0"
  :tag "tools" "convenience" "emacs>=28.1"
  :url "https://github.com/mrcnski/context-clues"
  :added "2026-07-23"
  :emacs>= 28.1
  :ensure t
  :bind
  ("C-c c" . context-clues)
  )

(leaf corfu
  :doc "COmpletion in Region FUnction"
  :req "emacs-28.1" "compat-30"
  :tag "text" "completion" "matching" "convenience" "abbrev" "emacs>=28.1"
  :url "https://github.com/minad/corfu"
  :added "2025-09-01"
  :emacs>= 28.1
  :ensure t
  ;; Optional customizations
  :custom
  (corfu-cycle . t)                ;; Enable cycling for `corfu-next/previous'
  (corfu-quit-at-boundary . nil)   ;; Never quit at completion boundary
  (corfu-quit-no-match . nil)      ;; Never quit, even if there is no match
  (corfu-preview-current . nil)    ;; Disable current candidate preview
  (corfu-preselect . 'prompt)      ;; Preselect the prompt
  (corfu-on-exact-match . nil)     ;; Configure handling of exact matches
  (corfu-auto . t)
  (corfu-auto-prefix . 2)
  (corfu-auto-delay . 0.1)
  (corfu-echo-delay . 0.25)
  (corfu-popupinfo-delay . '(0.25 . 0.1))
  (corfu-popupinfo-hide . nil)

  :hook (eshell-mode-hook . (lambda () (setq-local corfu-quit-at-boundary t
                                              corfu-quit-no-match t
                                              corfu-auto nil)
                              (corfu-mode)))
  :bind ((:corfu-map
          ("M-SPC" . corfu-insert-separator)
          ("RET" . nil) ; Leave my enter alone!
          ("TAB" . corfu-next)
          ("S-TAB" . corfu-previous)
          ([backtab] . corfu-previous)
          ("M-RET" . corfu-insert)
          ("S-RET" . corfu-insert)
          ("C-RET" . corfu-insert)))
  ;; Recommended: Enable Corfu globally.  Recommended since many modes provide
  ;; Capfs and Dabbrev can be used globally (M-/).  See also the customization
  ;; variable `global-corfu-modes' to exclude certain modes.
  ;; Enable optional extension modes:
  :global-minor-mode (global-corfu-mode corfu-history-mode corfu-popupinfo-mode corfu-mouse-mode)
  )

(leaf cape
  :doc "Completion At Point Extensions"
  :req "emacs-28.1" "compat-30"
  :tag "text" "completion" "matching" "convenience" "abbrev" "emacs>=28.1"
  :url "https://github.com/minad/cape"
  :added "2025-09-01"
  :emacs>= 28.1
  :ensure t
  :init
  (add-to-list 'completion-at-point-functions #'cape-dabbrev t)
  (add-to-list 'completion-at-point-functions #'cape-file t)
  :config
  ;; Make capfs composable
  (advice-add #'eglot-completion-at-point :around #'cape-wrap-nonexclusive)
  (advice-add #'comint-completion-at-point :around #'cape-wrap-nonexclusive)

  ;; Example 6: Define interactive Capf which can be bound to a key.  Here we wrap
  ;; the `elisp-completion-at-point' such that we can complete Elisp code
  ;; explicitly in arbitrary buffers.
  (keymap-global-set "C-c a e" (cape-capf-interactive #'elisp-completion-at-point))

  (when (< emacs-major-version 29)
    ;; Silence then pcomplete capf, no errors or messages!
    (advice-add 'pcomplete-completions-at-point :around #'cape-wrap-silent)
    ;; Ensure that pcomplete does not write to the buffer and behaves as
    ;; pure `completion-at-point-function'.
    (advice-add 'pcomplete-completions-at-point :around #'cape-wrap-purify))
  )

(leaf marginalia
  :doc "Enrich existing commands with completion annotations"
  :req "emacs-28.1" "compat-30"
  :tag "completion" "matching" "help" "docs" "emacs>=28.1"
  :url "https://github.com/minad/marginalia"
  :added "2025-09-02"
  :emacs>= 28.1
  :ensure t
  ;; Either bind `marginalia-cycle` globally or only in the minibuffer
  :bind (("M-A" . marginalia-cycle)
         (:minibuffer-local-map
          ("M-A" . marginalia-cycle)))
  ;; The :init configuration is always executed (Not lazy!)
  :custom (marginalia-align . 'right)
  :global-minor-mode t)

(leaf editorconfig
  :disabled t
  :doc "EditorConfig Plugin"
  :tag "builtin"
  :added "2025-10-06"
  :custom (editorconfig-trim-whitespaces-mode . t)
  :global-minor-mode editorconfig-mode)


;;; Development

(leaf prog-mode
  :doc "Generic major mode for programming"
  :tag "builtin" "internal"
  :added "2022-11-01"
  :global-minor-mode global-prettify-symbols-mode
  :font
  ("Fira Code" "https://github.com/tonsky/FiraCode/releases/download/6.2/Fira_Code_v6.2.zip")
  ("JetBrains Mono"  "https://download.jetbrains.com/fonts/JetBrainsMono-2.304.zip")
  ("Noto Sans Mono" "https://github.com/notofonts/latin-greek-cyrillic/releases/tag/NotoSansMono-v2.014")
  :config
  (set-face-attribute 'default nil :font "Fira Code"))

(use-package treesit
  :config
  ;; Grammars not tied to a specific mode leaf are registered here.
  ;; Mode-specific grammars live in their respective leaf (e.g. markdown-ts-mode).
  (dolist (src '((awk "https://github.com/Beaglefoot/tree-sitter-awk")
                 (bibtex "https://github.com/latex-lsp/tree-sitter-bibtex")
                 (blueprint "https://github.com/huanie/tree-sitter-blueprint")
                 (c-sharp "https://github.com/tree-sitter/tree-sitter-c-sharp")
                 (closure "https://github.com/sogaiu/tree-sitter-clojure")
                 (commonlisp "https://github.com/tree-sitter-grammars/tree-sitter-commonlisp")
                 (dart "https://github.com/ast-grep/tree-sitter-dart")
                 (dockerfile "https://github.com/camdencheek/tree-sitter-dockerfile")
                 (elisp "https://github.com/Wilfred/tree-sitter-elisp")
                 (elixir "https://github.com/elixir-lang/tree-sitter-elixir")
                 (glsl "https://github.com/tree-sitter-grammars/tree-sitter-glsl")
                 (go "https://github.com/tree-sitter/tree-sitter-go")
                 (gomod "https://github.com/camdencheek/tree-sitter-go-mod")
                 (haskell "https://github.com/tree-sitter/tree-sitter-haskell")
                 (heex "https://github.com/phoenixframework/tree-sitter-heex")
                 (kotlin "https://github.com/fwcd/tree-sitter-kotlin")
                 (latex "https://github.com/latex-lsp/tree-sitter-latex")
                 (lua "https://github.com/tree-sitter-grammars/tree-sitter-lua")
                 (magik "https://github.com/krn-robin/tree-sitter-magik")
                 (make "https://github.com/alemuller/tree-sitter-make")
                 (proto "https://github.com/mitchellh/tree-sitter-proto")
                 (ruby "https://github.com/tree-sitter/tree-sitter-ruby")
                 (rust "https://github.com/tree-sitter/tree-sitter-rust")
                 (sql "https://github.com/DerekStride/tree-sitter-sql")
                 (sparql "https://github.com/GordianDziwis/tree-sitter-sparql")
                 (toml "https://github.com/tree-sitter/tree-sitter-toml")
                 (wast "https://github.com/wasm-lsp/tree-sitter-wasm" "main" "wast/src")
                 (wat "https://github.com/wasm-lsp/tree-sitter-wasm" "main" "wat/src")
                 (wsgl "https://github.com/mehmetoguzderin/tree-sitter-wgsl")))
    (kb/treesit-register-grammar src)))

(leaf mason
  :doc "Package managers for LSP, DAP, linters, and more"
  :req "emacs-30.1" "s-1.13.0"
  :tag "installer" "lsp" "tools" "emacs>=30.1"
  :url "https://github.com/deirn/mason.el"
  :added "2025-10-13"
  :emacs>= 30.1
  :ensure t
  :config
  (mason-setup))

(leaf c-ts-mode
  :doc "tree-sitter support for C and C++"
  :tag "builtin"
  :added "2025-09-01"
  :custom ((c-ts-common-indent-offset . 4)
           (c-ts-mode-enable-doxygen . t)
           (c-ts-mode-indent-offset . 4))
  :preface
  (defun kb/c++-setup-symbol-compose ()
    "Define additional symbol composition rules for C++ mode."
    (push '("<=" . ?≤) prettify-symbols-alist)
    (push '(">=" . ?≥) prettify-symbols-alist)
    (push '("->" . ?→) prettify-symbols-alist)
    (push '("!=" . ?≠) prettify-symbols-alist))

  (defun kb/c++-ts-mode-hook ()
    "My style used while editing C++ sources."
    (message "**** kb/c++-ts-mode-hook")
    (kb/c++-setup-symbol-compose)
    (setq-local fill-column 120)
    ;; (tab-width . 4)
    (indent-tabs-mode -1)
    (display-fill-column-indicator-mode)
    )

  (defun kb/whitespace-progmode-setup ()
    "Enable whitespace mode for programming modes."
    (setq-local whitespace-style
                '(face
                  trailing
                  lines-tail
                  newline
                  empty
                  indentation
                  space-after-tab::tab
                  ;; space-after-tab
                  ;; big-indent
                  space-before-tab::tab
                  ;; space-before-tab
                  tab-mark
                  newline-mark
                  )))

  :init
  (add-to-list 'major-mode-remap-alist '(c-mode . c-ts-mode))
  (add-to-list 'major-mode-remap-alist '(c++-mode . c++-ts-mode))
  (add-to-list 'major-mode-remap-alist '(c-or-c++-mode . c-or-c++-ts-mode))
  :mode ("\\(\\.ii\\|\\.\\(CC?\\|HH?\\)\\|\\.[ch]\\(pp\\|xx\\|\\+\\+\\)\\|\\.\\(cc\\|hh\\)\\)\\'" . c++-ts-mode)
  :hook (((c-ts-mode-hook c++-ts-mode-hook) . kb/c++-ts-mode-hook)
         ((c-ts-mode-hook c++-ts-mode-hook) . kb/whitespace-progmode-setup))
  :treesit-src
  (c "https://github.com/tree-sitter/tree-sitter-c")
  (cpp "https://github.com/tree-sitter/tree-sitter-cpp")
  (doxygen "https://github.com/tree-sitter-grammars/tree-sitter-doxygen")
  :config
  (c-ts-mode-set-global-style 'linux)
  :treesit c cpp doxygen)

(leaf haskell-mode
  :doc "A Haskell editing mode"
  :req "emacs-25.1"
  :tag "languages" "repl" "ghc" "cabal" "haskell" "emacs>=25.1"
  :url "https://github.com/haskell/haskell-mode"
  :added "2025-10-14"
  :emacs>= 25.1
  :ensure t
  :mode "\\.hs\\'"
  :bind (:haskell-mode-map
         ("C-," . #'haskell-move-nested-left)
         ("C-." . #'haskell-move-nested-right)
         ("<f7>" . #'haskell-navigate-imports)
         ("C-c C-g" . #'haskell-interactive-bring)
         ("C-c C-l" . #'haskell-process-load-or-reload)
         ("C-c C-t" . #'haskell-process-do-type)
         ("C-c C-i" . #'haskell-process-do-info)
         ("C-c C-c" . #'haskell-process-cabal-build)
         ("C-c C-k" . #'haskell-interactive-mode-clear)
         ("C-c c" . #'haskell-process-cabal)
         ("M-n" . haskell-goto-next-error)
         ("M-p" . haskell-goto-prev-error)
         ;; ("<SPC>" . #'haskell-mode-contextual-space)
         )
  :custom ((haskell-stylish-on-save . t)
           (haskell-process-type . 'cabal-repl)
           (haskell-process-suggest-remove-import-lines . t)
           (haskell-process-auto-import-loaded-modules . t)
           (haskell-process-log . t)
           )
  :preface
  (defun kb/haskell-setup-outline-mode ()
    (make-local-variable 'outline-regexp)
    (setq outline-regexp "\\`\\|\\s-+\\S-"))
  :hook ((haskell-mode-hook . interactive-haskell-mode)
         (haskell-mode-hook . turn-on-haskell-doc-mode)
         (haskell-mode-hook . haskell-indent-mode)
         (haskell-mode-hook . kb/haskell-setup-outline-mode))
  :treesit-src (haskell "https://github.com/tree-sitter/tree-sitter-haskell"))

(leaf magit
  :doc "A Git porcelain inside Emacs."
  :req "emacs-28.1" "compat-30.1" "cond-let-0.1" "llama-1.0" "magit-section-4.3.8" "seq-2.24" "transient-0.9.3" "with-editor-3.4.4"
  :tag "vc" "tools" "git" "emacs>=28.1"
  :url "https://github.com/magit/magit"
  :added "2025-09-01"
  :emacs>= 28.1
  :ensure t
  :setq (magit-define-global-key-bindings . t)
  :defer-config
  (add-to-list 'magit-process-find-password-functions 'magit-process-password-auth-source)
  :custom (magit-repository-directories .
                                        '(("~/.emacs.d" . 0)
                                          ("~/projects" . 1)))
  )

(leaf magit-browse-commit
  :doc "Browse pull/merge requests from magit-blame."
  :req "emacs-25.1" "magit-3.0.0" "s-1.12.0"
  :tag "git" "tools" "vc" "emacs>=25.1"
  :url "https://github.com/bbw9n/magit-browse-commit"
  :added "2026-03-09"
  :emacs>= 25.1
  :ensure t
  :after magit
  :bind (:magit-blame-mode-map ("M-o" . magit-browse-commit-at-point)))

(leaf multi-magit
  :doc "Multi-repo support for Magit."
  :req "emacs-25.1" "magit-3.3.0" "dash-2.11.0"
  :tag "magit" "vc" "tools" "git" "emacs>=25.1"
  :url "https://github.com/luismbo/multi-magit"
  :added "2026-12-03"
  :emacs>= 25.1
  :ensure t
  :after magit)

(use-package consult-magit
  :ensure t
  :hook (magit-status-mode . consult-magit-record-repo)
  :bind ("C-x C-g" . consult-magit)
  :custom
  (consult-magit-include-known-repositories t)
  :config
  (with-eval-after-load 'savehist
    (add-to-list 'savehist-additional-variables 'consult-magit-repo-history)))

(leaf magit-gh
  :doc "GitHub CLI integration for Magit"
  :req "emacs-29.1" "magit-4.0.0" "transient-0.5.0"
  :tag "github" "vc" "tools" "git" "emacs>=29.1"
  :url "https://github.com/jonathanchu/magit-gh"
  :added "2026-02-09"
  :emacs>= 29.1
  :ensure t
  :after magit)

(leaf gerrit
  :doc "Emacs interface for Gerrit code review"
  :req "emacs-29.1" "magit-2.13.1" "s-1.12.0" "dash-0.2.15"
  :tag "extensions" "emacs>=29.1"
  :url "https://github.com/twmr/gerrit.el"
  :added "2026-03-23"
  :emacs>= 29.1
  :ensure t
  :after magit
  :bind ((:magit-mode-map ("U" . gerrit-upload-transient)))
  :config
  (transient-append-suffix 'magit-dispatch "!"
    '("U" "Gerrit upload" gerrit-upload-transient))
  :hook (magit-status-sections-hook . gerrit-magit-insert-status))

(leaf git-timemachine
  :doc "Walk through git revisions of a file"
  :req "emacs-24.3" "transient-0.1.0"
  :tag "vc" "emacs>=24.3"
  :url "https://codeberg.org/pidu/git-timemachine"
  :added "2025-09-01"
  :emacs>= 24.3
  :ensure t)

(leaf git-modeline
  :doc "Show the git status of the current file in the modeline."
  :req "emacs-26.1"
  :tag "convenience" "tools" "vc" "emacs>=26.1"
  :url "https://github.com/djangoliv/git-modeline"
  :added "2026-09-22"
  :emacs>= 26.1
  :ensure t
  :global-minor-mode git-modeline-mode)

(leaf git-link
  :doc "Get the GitHub/Bitbucket/GitLab URL for a buffer location"
  :req "emacs-24.3"
  :tag "convenience" "azure" "aws" "sourcehut" "gitlab" "bitbucket" "github" "vc" "git" "emacs>=24.3"
  :url "http://github.com/sshaw/git-link"
  :added "2025-09-01"
  :emacs>= 24.3
  :ensure t)

(leaf project
  :doc "Operations on the current project"
  :tag "builtin"
  :added "2025-09-01"
  :bind (("M-s M-s" . project-find-file)
         (project-prefix-map
          ;; ("D" . project-dired)
          ("M-s" . project-find-file)))
  :custom
  (project-compilation-buffer-name-function . 'project-prefixed-buffer-name)
  (project-mode-line . `,(>= emacs-major-version 30))

  :config
  ;; Added in emacs 29
  (setopt project-vc-extra-root-markers
          '("*.cabal" "pyproject.toml"
            "CMakeList.txt"
            "package.json"
            "Project.toml" ".project"
            "Cargo.toml" "mix.exs" "qlfile"))
  (setopt project-vc-ignores (append project-vc-ignores
                                     '(".idea" ".vscode" ".ensime_cache" ".eunit" ".git"
                                       ".hg" ".fslockout" "_FOSSIL_" ".bzr" "_darcs" ".tox"
                                       ".svn" ".stack-work" ".ccls-cache" ".cache" ".clangd")
                                     '(".log" ".vs" "node_modules")
                                     ))
  (setopt project-vc-merge-submodules nil)

  ;; Detect projects marked with .project at the immediate VC root, taking
  ;; priority over the superproject. This allows git submodules that contain
  ;; a .project file to be treated as independent projects instead of
  ;; resolving to the parent repository root.
  (defun kb/project-try-dot-project (dir)
    "Return project root if the immediate git root for DIR contains `.project'.
Uses `locate-dominating-file' to find `.git' without loading `vc-git'."
    (when-let* ((git-root (locate-dominating-file dir ".git"))
                (_ (file-exists-p (expand-file-name ".project" git-root))))
      (list 'vc 'Git git-root)))
  ;; (add-to-list 'project-find-functions #'kb/project-try-dot-project)
  (defun kb/superproject-root ()
    "Return root directory of Git superproject or actual project."
    (let* ((root (project-root (project-current t)))
           (default-directory root)
           (superproject
            (string-trim
             (shell-command-to-string
              "git rev-parse --show-superproject-working-tree 2>/dev/null"))))
      (if (string-empty-p superproject)
          root
        (file-name-as-directory superproject))))
  )

(leaf disproject
  :doc "Dispatch project commands with Transient"
  :req "emacs-29.4" "transient-0.9.2"
  :tag "vc" "files" "convenience" "emacs>=29.4"
  :url "https://github.com/aurtzy/disproject"
  :added "2026-02-06"
  :emacs>= 29.4
  :ensure t
  ;; Replace `project-prefix-map' with `disproject-dispatch'.
  :init
  (keymap-global-set "C-x p" #'disproject-dispatch)
  :config
  (leaf consult
    :custom
    (disproject-switch-to-buffer-command . #'consult-project-buffer)
    )
  (leaf ghostel
    :custom
    (disproject-shell-command . #'ghostel-project)
    )
  )

(leaf consult-project-extra
  :doc "Consult integration for project.el"
  :req "emacs-27.1" "consult-0.17" "project-0.8.1"
  :tag "management" "project" "convenience" "emacs>=27.1"
  :url "https://github.com/Qkessler/consult-project-extra"
  :added "2025-09-01"
  :emacs>= 27.1
  :ensure t
  :custom (consult-project-function . #'consult-project-extra-project-fn)
  :bind
  ([remap project-find-file] . consult-project-extra-find))

(use-package tabspaces
  :ensure t
  :hook (after-init . tabspaces-mode) ;; use this only if you want the minor-mode loaded at startup.
  :commands (tabspaces-switch-or-create-workspace
             tabspaces-open-or-create-project-and-workspace)
  :custom
  (tabspaces-use-filtered-buffers-as-default t)
  (tabspaces-default-tab "Default")
  (tabspaces-remove-to-default t)
  (tabspaces-include-buffers '("*scratch*"))
  (tabspaces-initialize-project-with-todo t)
  (tabspaces-todo-file-name "project-todo.org")
  (tabspaces-session-auto-save-delay 300) ; Save after 5 idle minutes
  ;; sessions
  (tabspaces-session t)  ;; Auto-restore sessions on startup and when opening projects
  (tabspaces-session-auto-restore t)
  ;; additional options
  (tabspaces-fully-resolve-paths t)  ; Resolve relative project paths to absolute
  (tabspaces-exclude-buffers '("*Messages*" "*Compile-Log*"))  ; Additional buffers to exclude
  (tab-bar-new-tab-choice "*scratch*")
  ;; project
  (tabspaces-project-switch-opens-workspace t)
  ;; Store all project sessions in a specific directory
  (tabspaces-session-project-session-store "~/.emacs.d/tabspaces-sessions/")
  :config
  ;; Filter Buffers for Consult-Buffer
  (with-eval-after-load 'consult
    ;; hide full buffer list (still available with "b" prefix)
    (plist-put consult-source-buffer :hidden t)
    (plist-put consult-source-buffer :default nil)
    ;; set consult-workspace buffer list
    (defvar consult--source-workspace
      (list :name     "Workspace Buffers"
            :narrow   ?w
            :history  'buffer-name-history
            :category 'buffer
            :state    #'consult--buffer-state
            :default  t
            :items    (lambda () (consult--buffer-query
                             :predicate #'tabspaces--local-buffer-p
                             :sort 'visibility
                             :as #'buffer-name)))

      "Set workspace buffer list for consult-buffer.")
    (add-to-list 'consult-buffer-sources 'consult--source-workspace))

  (defun kb/consult-tabspaces ()
    "Deactivate isolated buffers when not using tabspaces."
    (require 'consult)
    (cond (tabspaces-mode
           ;; hide full buffer list (still available with "b")
           (plist-put consult-source-buffer :hidden t)
           (plist-put consult-source-buffer :default nil)
           (add-to-list 'consult-buffer-sources 'consult--source-workspace))
          (t
           ;; reset consult-buffer to show all buffers
           (plist-put consult-source-buffer :hidden nil)
           (plist-put consult-source-buffer :default t)
           (setopt consult-buffer-sources (remove #'consult--source-workspace consult-buffer-sources)))))

  (add-hook 'tabspaces-mode-hook #'kb/consult-tabspaces)

  ;; iBuffer
  (defun kb/tabspaces-ibuffer-group ()
  "Group ibuffer entries by tabspace."
  (setq ibuffer-filter-groups
        (mapcar (lambda (tab)
                  (let ((tab-index (tab-bar--tab-index-by-name tab)))
                    (cons tab
                          `((predicate . (member (buffer-name)
                                                (mapcar #'buffer-name
                                                        (tabspaces--buffer-list nil ,tab-index))))))))
                (tabspaces--list-tabspaces))))
  (add-hook 'ibuffer-hook #'kb/tabspaces-ibuffer-group)
  (with-eval-after-load 'ibuffer
    (define-key ibuffer-mode-map (kbd "o") #'tabspaces-ibuffer-switch-buffer-and-tab))
  )

(leaf breadcrumb
  :doc "Project and imenu-based breadcrumb paths"
  :req "emacs-28.1" "project-0.9.8"
  :tag "emacs>=28.1"
  :url "https://github.com/joaotavora/breadcrumb"
  :added "2025-09-01"
  :emacs>= 28.1
  :ensure t
  :global-minor-mode t)

(leaf eglot
  :doc "The Emacs Client for LSP servers"
  :tag "builtin"
  :added "2025-09-01"
  :hook (((c-mode-common-hook c-ts-base-mode-hook) . eglot-ensure)
         (eglot-mode-hook . eglot-inlay-hints-mode)
         )
  :custom ((eglot-send-changes-idle-time . 0.1)
           (eglot-extend-to-xref . t)              ; activate Eglot in referenced non-project files
           )
  :bind ((:eglot-diagnostics-map
          ("M-RET" . eglot-code-actions))
           (:eglot-mode-map ("C-c e r" . 'eglot-rename)
                            ("C-c e o" . 'eglot-code-action-organize-imports)
                            ("C-c e h" . 'eldoc)
                            ("<f6>" . 'xref-find-definitions)
                            ("C-c e a" . 'eglot-code-actions)))
  :preface
  ;; https://www.masteringemacs.org/article/seamlessly-merge-multiple-documentation-sources-eldoc
  (defun kb/eglot-eldoc ()
    (setq eldoc-documentation-strategy
            'eldoc-documentation-compose-eagerly)
    ;; sideline-flymake already shows clangd diagnostics inline; remove the
    ;; flymake eldoc source so eldoc-box doesn't duplicate them.
    ;; Note: in eglot 1.21 this is `flymake-eldoc-function', not the old
    ;; `eglot--flymake-eldoc-function'.
    (remove-hook 'eldoc-documentation-functions #'flymake-eldoc-function t))
  :hook ((eglot-managed-mode-hook . kb/eglot-eldoc)))

(leaf consult-eglot
  :doc "A consulting-read interface for eglot"
  :req "emacs-27.1" "eglot-1.16" "consult-0.31" "project-0.3.0"
  :tag "lsp" "completion" "tools" "emacs>=27.1"
  :url "https://github.com/mohkale/consult-eglot"
  :added "2025-09-04"
  :emacs>= 27.1
  :ensure t
  :bind ("M-s s" . #'consult-eglot-symbols))

(leaf consult-eglot-embark
  :doc "Embark integration for `consult-eglot'"
  :req "emacs-27.1" "consult-eglot-0.3" "embark-consult-1.0"
  :tag "lsp" "completion" "tools" "emacs>=27.1"
  :url "https://github.com/mohkale/consult-eglot"
  :added "2025-09-04"
  :emacs>= 27.1
  :ensure t
  :after consult-eglot
  :global-minor-mode t)

(leaf symbols-outline
  :doc "Display symbols (functions, variables, etc) in outline view"
  :req "emacs-27.1"
  :tag "outlines" "emacs>=27.1"
  :url "https://github.com/liushihao456/symbols-outline.el"
  :added "2025-10-06"
  :emacs>= 27.1
  :ensure t
  :bind ("C-c i" . #'symbols-outline-show)
  :custom ((symbols-outline-fetch-fn . #'symbols-outline-lsp-fetch)
           (symbols-outline-window-position . 'left))
  :global-minor-mode symbols-outline-follow-mode)

(leaf flymake
  :doc "A universal on-the-fly syntax checker"
  :tag "builtin"
  :added "2025-10-06"
  :bind (("M-g d"   . flymake-show-buffer-diagnostics)
         ("M-g M-d" . flymake-show-project-diagnostics)
         ("M-g M-n" . scan-buf-next-region)
         ("M-g M-p" . scan-buf-previous-region)
         ;; (:flymake-repeatmap
         ;;  ("p" . scan-buf-previous-region)
         ;;  ("n" . scan-buf-next-region)
         ;;  ("M-p" . scan-buf-previous-region)
         ;;  ("M-n" . scan-buf-next-region))
         (flymake-diagnostics-buffer-mode-map
          ("?" . kb/flymake-show-diagnostic-here))
         (flymake-project-diagnostics-mode-map
          ("?" . kb/flymake-show-diagnostic-here))
         (prog-mode-map
          ("M-n" . flymake-goto-next-error)
          ("M-p" . flymake-goto-prev-error))
         )
  :hook (prog-mode-hook . flymake-mode)
  :custom
  ;; (flymake-fringe-indicator-position . 'right-fringe)
  (flymake-indicator-type . 'margin)
  :preface
  (defun kb/flymake-show-diagnostic-here (pos &optional other-window)
    "Show the full diagnostic of this error.

Used to see multiline flymake errors"
    (interactive (list (point) t))
    (let* ((id (or (tabulated-list-get-id pos)
                   (user-error "Nothing at point")))
           (text (flymake-diagnostic-text (plist-get id :diagnostic))))
      (message text)))
  (remove-hook 'flymake-diagnostic-functions #'flymake-proc-legacy-flymake)
  )

(leaf flyspell
  :doc "On-the-fly spell checker"
  :tag "builtin"
  :added "2026-02-04"
  :hook (prog-mode-hook  . flyspell-prog-mode)
  :custom
  (flyspell-auto-correct-binding . `,(kbd "C-=")))

(leaf flymake-codespell
  :disabled t
  :doc "Flymake backend for codespell"
  :req "emacs-26.1" "compat-29.1.4.2"
  :tag "extensions" "emacs>=26.1"
  :url "https://www.github.com/skangas/flymake-codespell"
  :added "2025-11-24"
  :emacs>= 26.1
  :ensure t
  :when (executable-find "codespell")
  :after compat
  :preface
  (when (not (executable-find "codespell"))
    (message "**** Configure flymake-codespell 'codespell' not found"))
  :hook
  ((prog-mode-hook text-mode-hook) . flymake-codespell-setup-backend))

(leaf lsp-ltex-plus
  :doc "Grammar and spell checking for LaTeX, Markdown, Org and more"
  :req "emacs-29.1"
  :tag "convenience" "spelling" "grammar" "lsp" "emacs>=29.1"
  :url "https://github.com/ltex-plus/emacs-ltex-plus"
  :added "2026-12-21"
  :emacs>= 29.1
  :ensure t
  ;; :defer t
  ;; :init
  ;; ;; If you do not call `lsp-ltex-plus-enable-for-modes', uncomment the
  ;; ;; next line, so that a project's `.dir-locals.el' applies without a prompt.
  ;; ;; (lsp-ltex-plus-register-safe-variables)
  :config
  (lsp-ltex-plus-enable-for-modes)
  :mason ("ltex-ls-plus" "ltex-ls-plus"))

(leaf python
  :doc "Python's flying circus support for Emacs"
  :tag "builtin"
  :added "2025-09-16"
  :defun (treesit-ready-p . treesit)
  :preface
  (defun kb/python-flymake-setup ()
    "Disable Python's built-in Flymake backend in favor of Eglot."
    (remove-hook 'flymake-diagnostic-functions #'python-flymake t))
  ;; (defun kb/python-flymake-setup ()
  ;;   "Enable flymake with flake8 if available, otherwise disable python-flymake backend."
  ;;   (if (executable-find "flake8")
  ;;       (setq-local python-flymake-command '("flake8" "-"))
  ;;     (remove-hook 'flymake-diagnostic-functions #'python-flymake t)))
  :init (add-to-list 'major-mode-remap-alist '(python-mode . python-ts-mode))
  :config
  (with-eval-after-load 'eglot
    (add-to-list 'eglot-server-programs '(python-ts-mode . ("pylsp")))
    (add-to-list 'eglot-server-programs '(python-mode . ("pylsp"))))
  (setq-default eglot-workspace-configuration
                '((:pylsp . (:configurationSources ["flake8"]
                             :plugins (:pycodestyle (:enabled nil)
                                       :mccabe (:enabled nil)
                                       :flake8 (:enabled t
                                                :maxLineLength 79))))))

  :treesit-src (python "https://github.com/tree-sitter/tree-sitter-python")
  :treesit python
  :mason ("pylsp" "python-lsp-server" "Run M-x eglot in your Python buffer to activate.")
         ("flake8" "flake8")
  :hook
  ;; python-base-mode-hook fires for both python-mode and python-ts-mode
  ((python-base-mode-hook . eglot-ensure)
   (python-base-mode-hook . kb/python-flymake-setup)))

(leaf js-ts-defs
  :doc "Find JavaScript variable definitions using tree-sitter"
  :req "emacs-29.1"
  :tag "tree-sitter" "javascript" "languages" "emacs>=29.1"
  :url "https://github.com/jacksonrayhamilton/js-ts-defs"
  :added "2026-02-02"
  :emacs>= 29.1
  :ensure t
  :config
  :bind (:js-ts-mode-map ("M-." . #'js-ts-defs-jump-to-definition))
)

(leaf template-literals-ts-mode
  :doc "Tree-sitter support for HTML/CSS in JS/TS template literals"
  :req "emacs-30.1"
  :tag "tree-sitter" "typescript" "javascript" "languages" "emacs>=30.1"
  :url "https://github.com/ispringle/template-literals-ts-mode"
  :added "2026-02-16"
  :emacs>= 30.1
  :ensure t
  :hook ((lit-ts-js-mode-hook . template-literals-ts-mode)
         (lit-ts-typescript-mode-hook . template-literals-ts-mode)))

(leaf lit-ts-mode
  :doc "A major mode for Lit (web components) using tree-sitter"
  :url "https://github.com/ispringle/lit-ts-mode"
  :added "2026-03-02"
  :emacs>= 30.1
  :after template-literals-ts-mode
  :ensure t
  :init
  (add-to-list 'major-mode-remap-alist '(js2-mode . lit-ts-js-mode))
  (add-to-list 'major-mode-remap-alist '(javascript-mode . lit-ts-js-mode))
  (add-to-list 'major-mode-remap-alist '(js-ts-mode . lit-ts-js-mode))
  (add-to-list 'major-mode-remap-alist '(typescript-mode . lit-ts-typescript-mode))
  (add-to-list 'major-mode-remap-alist '(typescript-ts-mode . lit-ts-typescript-mode))
  :treesit-src (javascript "https://github.com/tree-sitter/tree-sitter-javascript" "master" "src")
  (typescript "https://github.com/tree-sitter/tree-sitter-typescript" "master" "typescript/src")
  (tsx "https://github.com/tree-sitter/tree-sitter-typescript" "master" "tsx/src")
  :treesit lit-html javascript typescript tsx
  :mode (("\\.js\\'" . lit-ts-js-mode)
         ("\\.ts\\'" . lit-ts-typescript-mode)))

(leaf clang-format
  :doc "Format code using clang-format."
  :req "cl-lib-0.3"
  :tag "c" "tools"
  :url "https://github.com/emacsmirror/clang-format"
  :added "2022-10-31"
  :ensure t
  :when (executable-find "clang-format")
  ;; :bind ((:c-mode-base-map
  ;;         ("C-M-'" . #'clang-format-region))
  ;;        (:c++-mode-map
  ;;         ("C-M-'" . #'clang-format-region))
  ;;        (:c-mode-map
  ;;         ("C-M-'" . #'clang-format-region)))
  :preface
  (defun kb/c++-ts-bind-clang-format ()
    "Hook used to bind clang-format on mode activation."
    (keymap-set c++-ts-mode-map "C-M-'" #'clang-format-region))
  (defun kb/c-ts-bind-clang-format ()
    "Hook used to bind clang-format on mode activation."
    (keymap-set c-ts-mode-map "C-M-'" #'clang-format-region))
  :hook (c-ts-mode-hook . kb/c-ts-bind-clang-format)
  :hook (c++-ts-mode-hook . kb/c++-ts-bind-clang-format))

(leaf protobuf-mode
  ;; :doc "Major mode for editing protocol buffers"
  ;; :tag "languages" "protobuf" "google"
  ;; :url "https://github.com/protocolbuffers/protobuf"
  ;; :added "2026-09-21"
  ;; :ensure t
  :mode ("\\.proto")
  )

(leaf verb
  :doc "Organize and send HTTP requests"
  :req "emacs-26.3"
  :tag "tools" "emacs>=26.3"
  :url "https://github.com/federicotdn/verb"
  :added "2025-09-01"
  :emacs>= 26.3
  :ensure t
  :after org
  :config
  (org-babel-do-load-languages 'org-babel-load-languages (append org-babel-load-languages '((verb . t))))
  :bind-keymap (:org-mode-map ("C-c C-0" . verb-command-map))
)

(leaf highlight-doxygen
  :doc "Highlight Doxygen comments"
  :tag "faces"
  :url "https://github.com/Lindydancer/highlight-doxygen"
  :added "2025-09-05"
  :ensure t
  :hook (c-mode-common-hook c-ts-base-mode-hook))

(leaf ttl-mode
  :disabled t
  :doc "Mode for Turtle (and Notation 3)"
  :url "https://github.com/nxg/ttl-mode"
  :added "2025-11-27"
  :ensure t
  :hook turn-on-font-lock
  :mode ("\\.n3" "\\.ttl"))

(leaf ttl-ts-mode
  :doc "RDF Turtle editing mode"
  :req "emacs-29.1"
  :tag "treesitter" "turtle" "rdf" "files" "languages" "emacs>=29.1"
  :url "https://codeberg.org/nutcase/ttl-ts-mode"
  :added "2026-10-20"
  :emacs>= 29.1
  :ensure t)

(leaf doxymin
  :doc "Create doxygen style docs the easy way"
  :req "emacs-28.1"
  :tag "docs)" "convenience" "(abbref" "emacs>=28.1"
  :url "https://gitlab.com/L0ren2/doxymin"
  :added "2025-11-24"
  :emacs>= 28.1
  :ensure t)

(leaf conflict-buttons
  :doc "Clickable inline buttons for smerge-mode conflict resolution"
  :req "emacs-26.1"
  :tag "vc" "convenience" "emacs>=26.1"
  :url "https://git.andros.dev/andros/conflict-buttons.el"
  :added "2026-03-23"
  :emacs>= 26.1
  :ensure t
  :global-minor-mode conflict-buttons-global-mode)

(leaf diff-hl
  :doc "Highlight uncommitted changes using VC"
  :req "cl-lib-0.2" "emacs-26.1"
  :tag "diff" "vc" "emacs>=26.1"
  :url "https://github.com/dgutov/diff-hl"
  :added "2025-09-11"
  :emacs>= 26.1
  :ensure t
  :global-minor-mode global-diff-hl-mode global-diff-hl-amend-mode
  :hook ((dired-mode-hook . diff-hl-dired-mode-unless-remote)
         (magit-post-refresh-hook . diff-hl-magit-post-refresh))
  :custom ((diff-hl-draw-borders . t)
           ;; PERF: Slightly more conservative delay before updating the diff
           (diff-hl-flydiff-delay . 0.5)  ; default: 0.3
           ;; PERF: don't block Emacs when updating vc gutter
           ;;
           ;; NOTE: Async feature is buggy for now.
           (diff-hl-update-async . nil)
           ;; UX: get realtime feedback in diffs after staging/unstaging hunks
           ;; (diff-hl-show-staged-changes . nil)
           )
  )

(leaf emeld
  :doc "Meld-Inspired Local Diff."
  :req "emacs-27.1" "transient-0.3.0"
  :tag "tools" "files" "emacs>=27.1"
  :url "https://github.com/captainflasmr/emeld"
  :added "2026-12-07"
  :emacs>= 27.1
  :ensure t
  :bind
  ("C-c z a" . #'emeld-mark-dir-a)
  ("C-c z c" . #'emeld-compare-marked-dirs)
  )

(leaf highlight-indent-guides
  :doc "Minor mode to highlight indentation"
  :req "emacs-26.1"
  :tag "convenience" "emacs>=26.1"
  :url "https://github.com/DarthFennec/highlight-indent-guides"
  :added "2025-09-12"
  :emacs>= 26.1
  :ensure t
  :global-minor-mode t
  :init
  (setq highlight-indent-guides-method 'character
        ;; highlight-indent-guides-character (elenv-choose-char ?\┊ ?\|)
        highlight-indent-guides-character ?\┊
        highlight-indent-guides-responsive 'top
        highlight-indent-guides-suppress-auto-error t))

(leaf indent-bars
  :doc "Highlight indentation with bars"
  :req "emacs-27.1" "compat-30"
  :tag "convenience" "emacs>=27.1"
  :url "https://github.com/jdtsmith/indent-bars"
  :added "2026-01-13"
  :emacs>= 27.1
  :ensure t
  :after compat
  :commands indent-bars-mode
  :custom
  ;; Setting this to nil is not reliable enough
  ;; https://github.com/jdtsmith/indent-bars?tab=readme-ov-file#stipples
  (indent-bars-prefer-character . nil)

  ;; When `indent-bars-prefer-character' is set to t, displaying indent bars on
  ;; blank lines causes cursor movement issues when moving downward, resulting
  ;; in abrupt shifts of the window start or cursor position.
  (indent-bars-display-on-blank-lines . t)
  (indent-bars-pattern . ".")
  (indent-bars-width-frac . 0.1)
  (indent-bars-pad-frac . 0.1)
  (indent-bars-zigzag . nil)
  ( indent-bars-highlight-current-depth . '(:blend 0.6 :width 0.2 :pad 0.1 :pattern "..!!..!!..!!" :zigzag 0.1 ))

  (indent-bars-color . '(highlight :face-bg t :blend 0.8))
  (indent-bars-color-by-depth . '(:regexp "outline-\\([0-9]+\\)" :blend 0.8))
  (indent-bars-ts-highlight-current-depth . '(no-inherit)) ; equivalent to nil
  (indent-bars-ts-color-by-depth . '(no-inherit))
  (indent-bars-ts-color . '(inherit fringe :face-bg t :blend 0.2))
  :hook
  (prog-mode-hook . indent-bars-mode))

(leaf outline-indent
  :doc "Folding text based on indentation (origami alternative)."
  :req "emacs-26.1"
  :tag "outlines" "emacs>=26.1"
  :url "https://github.com/jamescherti/outline-indent.el"
  :added "2026-01-13"
  :emacs>= 26.1
  :ensure t
  :custom (outline-indent-ellipsis . " ⤵ ")
  :hook (emacs-lisp-mode . outline-indent-minor-mode))

(leaf treesit-fold
  :tag "out-of-MELPA"
  :added "2026-01-13"
  :vc (treesit-fold
       :url "https://github.com/emacs-tree-sitter/treesit-fold"
       :vc-backend Git
       :branch "main")
  :require t
  :global-minor-mode (global-treesit-fold-mode global-treesit-fold-indicators-mode treesit-fold-line-comment-mode)
  :custom
  (treesit-fold-indicators-fringe . 'left-fringe)
  (treesit-fold-indicators-priority . 100)
  (treesit-fold-line-count-show . t)  ; Show line count in folded regions
  :config
  (message "**** Configuring treesit-fold")
  ;; (setq treesit-fold-indicators-face-function
  ;;     (lambda (pos &rest _)
  ;;       ;; Return the face of it's function.
  ;;       (line-reminder--get-face (line-number-at-pos pos t))))

  ;; (setq line-reminder-add-line-function
  ;;     (lambda (&rest _)
  ;;       (null (treesit-fold--overlays-in treesit-fold-indicators-window (selected-window)
  ;;                                   (line-beginning-position) (line-end-position)))))
  ;; (setq treesit-fold-summary-show nil)
  ;; (setq treesit-fold-summary-exceeded-string "...")
  ;; (setq treesit-fold-summary-format " <S> %s ")
  ;; :bind (:treesit-fold-mode-map
  ;;        ("C-c t f" . treesit-fold-toggle)
  ;;        ("C-c t a" . treesit-fold-close-all)
  ;;        ("C-c t o" . treesit-fold-open-all)
  ;;        ("C-c t u" . treesit-fold-open-recursively))
  )

(leaf kirigami
  :doc "A unified method to fold and unfold text."
  :req "emacs-26.1"
  :tag "convenience" "emacs>=26.1"
  :url "https://github.com/jamescherti/kirigami.el"
  :added "2026-06-12"
  :emacs>= 26.1
  :ensure t
  :blackout t
  :global-minor-mode kirigami-global-mode
  :custom
  (kirigami-show-menu-bar . 1)
  (kirigami-show-context-menu . 1)
  (kirigami-preserve-visual-position . t)
  :bind (kirigami-mode-map
         ("C-c t f" . kirigami-toggle-fold)
         ("C-c t a" . kirigami-close-folds)
         ("C-c t o" . kirigami-open-folds)
         ("C-c t u" . kirigami-open-fold-rec))
  )

(leaf so-long
  :doc "Say farewell to performance problems with minified code."
  :tag "builtin"
  :added "2025-07-18"
  :custom
  (so-long-threshold . 5000)
  :config
  (nconc so-long-minor-modes
         '( eldoc-mode
            highlight-numbers-mode
            highlight-indent-guides-mode
            hl-fill-column-mode
            line-reminder-mode
            page-break-lines-mode
            tree-sitter-mode
            ts-fold-mode ts-fold-indicators-mode
            lsp-mode eglot--managed-mode
            whitespace-cleanup-mode))
  :global-minor-mode global-so-long-mode)

(leaf helpful
  :doc "A better *help* buffer"
  :req "emacs-25" "dash-2.18.0" "s-1.11.0" "f-0.20.0" "elisp-refs-1.2"
  :tag "lisp" "help" "emacs>=25"
  :url "https://github.com/Wilfred/helpful"
  :added "2025-09-16"
  :emacs>= 25
  :ensure t
  :bind
  (([remap describe-function] . #'helpful-callable)
   ([remap describe-command] . #'helpful-command)
   ([remap describe-variable] . #'helpful-variable)
   ([remap describe-key] . #'helpful-key)
   (emacs-lisp-mode-map
    ;; for this in lisp modes.
    ("C-c C-d" . #'helpful-at-point)
    ("C-h F" . #'helpful-function))))

(leaf eldoc
  :doc "Show function arglist or variable docstring in echo area"
  :tag "builtin"
  :added "2025-09-17"
  ;; :custom (eldoc-echo-area-use-multiline-p . nil)
  :config
  (eldoc-add-command
   'mouse-set-point
   'previous-line 'next-line
   'jcs-py-indent-up 'jcs-py-indent-down
   'left-char 'right-char
   'jcs-backward-word-capital 'jcs-forward-word-capital
   'beginning-of-line 'end-of-line))

(leaf eldoc-box
  :doc "Display documentation in childframe"
  :req "emacs-27.1"
  :tag "emacs>=27.1"
  :url "https://github.com/casouri/eldoc-box"
  :added "2025-10-06"
  :emacs>= 27.1
  :ensure t
  :hook (eglot-managed-mode-hook . eldoc-box-hover-mode)
  :config
  (add-to-list 'eglot-ignored-server-capabilities :hoverProvider))

(leaf json-snatcher
  :doc "Grabs the path to JSON values in a JSON file"
  :req "emacs-24"
  :tag "emacs>=24"
  :url "http://github.com/sterlingg/json-snatcher"
  :added "2025-09-17"
  :emacs>= 24
  :ensure t
  :preface
  (defun kb/json-snatcher-bind ()
    "Bind jsons-print-path in JSON buffers."
    (local-set-key (kbd "C-c C-g") 'jsons-print-path))
  :hook
  (json-ts-mode-hook . kb/json-snatcher-bind))

(leaf json-mode
  :doc "Major mode for editing JSON files"
  :req "json-snatcher-1.0.0" "emacs-24.4"
  :tag "emacs>=24.4"
  :url "https://github.com/joshwnj/json-mode"
  :added "2025-09-17"
  :emacs>= 24.4
  :ensure t
  :after json-snatcher)

(leaf json-ts-mode
  :doc "tree-sitter support for JSON (builtin)"
  :tag "builtin"
  :mode "\\.json\\'"
  :init (add-to-list 'major-mode-remap-alist '(json-mode . json-ts-mode))
  :treesit-src (json "https://github.com/tree-sitter/tree-sitter-json")
  :treesit json)

(leaf json-at-point
  :vc (json-at-point
       :url "https://github.com/lollinus/json-at-point"
       :vc-backend Git
       :branch "master"
       :rev :newest)
  :after json-mode
  :bind (:json-ts-mode-map
         ("C-c C-f" . json-pretty-print-members)
         ("C-c C-c" . json-compact-members)
         ("C-c C-d" . json-format-to-depth)
         ("C-c C-u" . json-cleanup-at-point)))

(leaf yaml-ts-mode
  :doc "tree-sitter support for YAML"
  :tag "builtin"
  :added "2025-09-22"
  :mode ("\\.yaml\\'" "\\.yml\\'")
  :hook (yaml-ts-mode-hook . eglot-ensure)
  :custom-face (font-lock-variable-name-face . '((t (:foreground "#cba6f7"))))
  :init (add-to-list 'major-mode-remap-alist '(yaml-mode . yaml-ts-mode))
  :config
  (with-eval-after-load 'eglot
    (add-to-list 'eglot-server-programs
                 '(yaml-ts-mode . ("yaml-language-server" "--stdio"))))
  :mason ("yaml-language-server" "yaml-language-server")
  :treesit-src (yaml "https://github.com/tree-sitter-grammars/tree-sitter-yaml" "v0.7.2")
  :treesit yaml)

(leaf bash-ts-mode
  :doc "tree-sitter support for Bash (builtin)"
  :tag "builtin"
  :mode ("\\.sh\\'" "\\.bash\\'")
  :init (add-to-list 'major-mode-remap-alist '(bash-mode . bash-ts-mode))
  :treesit-src (bash "https://github.com/tree-sitter/tree-sitter-bash")
  :treesit bash)

(leaf css-ts-mode
  :doc "tree-sitter support for CSS (builtin)"
  :tag "builtin"
  :mode "\\.css\\'"
  :init (add-to-list 'major-mode-remap-alist '(css-mode . css-ts-mode))
  :treesit-src (css "https://github.com/tree-sitter/tree-sitter-css")
  :treesit css)

(leaf html-ts-mode
  :doc "tree-sitter support for HTML (builtin)"
  :tag "builtin"
  :mode ("\\.html\\'" "\\.htm\\'")
  :init (add-to-list 'major-mode-remap-alist '(html-mode . html-ts-mode))
  :treesit-src (html "https://github.com/tree-sitter/tree-sitter-html")
  :treesit html)

(leaf csv-mode
    :doc "Major mode for editing comma/char separated values"
    :req "emacs-27.1" "cl-lib-0.5"
    :tag "convenience" "emacs>=27.1"
    :url "https://elpa.gnu.org/packages/csv-mode.html"
    :added "2026-02-03"
    :emacs>= 27.1
    :ensure t
    :hook (csv-mode-hook . csv-guess-set-separator))

(leaf cmake-ts-mode
  :doc "tree-sitter support for CMake"
  :tag "builtin"
  :added "2025-09-23"
  :preface
  (defun kb/cmake-mode-setup ()
      (message "***** cmake-ts-mode custom")
      (setq-local fill-column 80)
      (indent-tabs-mode -1))
  :init (add-to-list 'major-mode-remap-alist '(cmake-mode . cmake-ts-mode))
  :mode ("CMakeLists\\.txt\\'" "\\.cmake\\'")
  :hook
  (cmake-ts-mode-hook . kb/cmake-mode-setup)
  (cmake-ts-mode-hook . kb/whitespace-progmode-setup)
  (cmake-ts-mode-hook . eglot-ensure)
  :config
  ;; NOTE: default eglot-server-programs entry for cmake uses eglot-alternatives
  ;; which is improperly passed to eglot--find-executable; override explicitly.
  (with-eval-after-load 'eglot
    (add-to-list 'eglot-server-programs
                 '(cmake-ts-mode . ("neocmakelsp" "--stdio"))))
  :mason ("neocmakelsp" "neocmakelsp")
  :treesit-src (cmake "https://github.com/uyha/tree-sitter-cmake")
  :treesit cmake)

(leaf cmake-font-lock
  :doc "Advanced, type aware, highlight support for CMake"
  :req "cmake-mode-0.0"
  :tag "languages" "faces"
  :url "https://github.com/Lindydancer/cmake-font-lock"
  :added "2025-09-23"
  :ensure t
  :config
  (add-to-list 'cmake-font-lock-modes 'cmake-ts-mode))

(leaf bazel
  :doc "Bazel support for Emacs."
  :req "emacs-28.1"
  :tag "languages" "build tools" "emacs>=28.1"
  :url "https://github.com/bazelbuild/emacs-bazel-mode"
  :added "2025-11-12"
  :emacs>= 28.1
  :ensure t)

(leaf emacs-bazel
  :doc "Bazel IDE features: compile_commands & debug."
  :req "emacs-29.1" "bazel-0"
  :tag "tools" "languages" "c"
  :url "https://github.com/lollinus/emacs-bazel"
  :added "2026-06-08"
  :emacs>= 29.1
  :vc (emacs-bazel
       :url "https://github.com/lollinus/emacs-bazel"
       :vc-backend Git
       :branch "master"
       :rev :newest)
  :after bazel
  :commands (emacs-bazel-refresh
             emacs-bazel-add-package
             emacs-bazel-remove-package
             emacs-bazel-select-configuration
             emacs-bazel-debug-target
             emacs-bazel-test-at-point-debug)
  :bind (("C-c b r" . emacs-bazel-refresh)
         ("C-c b d" . emacs-bazel-debug-target)
         ("C-c b t" . emacs-bazel-test-at-point-debug)
         ("C-c b a" . emacs-bazel-add-package)
         ("C-c b c" . emacs-bazel-select-configuration)))

(leaf nxml-mode
  :doc "a new XML mode"
  :tag "builtin" "xml" "languages" "hypermedia" "text"
  :added "2025-10-03"
  :preface
  (defun kb/nxml-where ()
    "Display the hierarchy of XML elements the point is on as a path."
    (interactive)
    (let ((path nil))
      (save-excursion
        (save-restriction
          (widen)
          (while (and (< (point-min) (point)) ;; Doesn')t error if point is at beginning of buffer
                      (condition-case nil
                          (progn
                            (nxml-backward-up-element) ; always returns nil
                            t)
                        (error nil)))
            (setq path (cons (xmltok-start-tag-local-name) path)))
          (if (called-interactively-p t)
              (message "/%s" (mapconcat 'identity path "/"))
            (format "/%s" (mapconcat 'identity path "/")))))))
  :config
  (defun xml-find-file-hook ()
    (when (derived-mode-p 'nxml-mode)
      (which-function-mode t)
      (setq which-func-mode t)
      (add-hook 'which-func-functions 'kb/nxml-where t t)))

  (add-hook 'find-file-hook 'xml-find-file-hook t))

(leaf sparql-mode
  :doc "Edit and interactively evaluate SPARQL queries"
  :req "cl-lib-0.5" "emacs-24.3"
  :tag "emacs>=24.3"
  :url "https://github.com/ljos/sparql-mode"
  :added "2025-12-10"
  :defun (url-http-parse-response . url-http)
  :emacs>= 24.3
  :ensure t
  :mode ("\\.sparql$" "\\.rq$"))

(leaf uuidgen
  :doc "Provides various UUID generating functions."
  :tag "tools" "lisp" "extensions"
  :url "https://github.com/kanru/uuidgen-el"
  :added "2026-01-08"
  :ensure t)

(leaf time-uuid-mode
  :doc "Minor mode for previewing time uuids as an overlay."
  :req "emacs-24.3"
  :tag "tools" "data" "convenience" "extensions" "emacs>=24.3"
  :url "https://github.com/RobertPlant/time-uuid-mode"
  :added "2026-01-08"
  :emacs>= 24.3
  :ensure t)

(leaf docker
  :doc "Interface to Docker."
  :req "aio-1.0" "dash-2.19.1" "emacs-28.1" "s-1.13.0" "tablist-1.1" "transient-0.4.3"
  :tag "convenience" "filename" "emacs>=28.1"
  :url "https://github.com/Silex/docker.el"
  :added "2026-01-08"
  :emacs>= 28.1
  :ensure t
  :after aio tablist
  :treesit-src (dockerfile "https://github.com/camdencheek/tree-sitter-dockerfile"))

(leaf devcontainer
  :doc "Support for devcontainer"
  :req "emacs-29.1"
  :tag "emacs>=29.1"
  :url "https://github.com/johannes-mueller/devcontainer.el"
  :added "2026-01-28"
  :emacs>= 29.1
  :ensure t
  ;; Install devcontainer CLI:
  ;;   npm install -g @devcontainers/cli
  ;; Verify: devcontainer --version
  ;;
  ;; devcontainer-mode makes M-x compile run inside the container.
  ;; Toggle on/off with C-c d m (or M-x devcontainer-mode).
  ;; When active, all compile/recompile commands are prefixed with:
  ;;   devcontainer exec --workspace-folder <project-root> <cmd>
  :config
  (unless (executable-find "devcontainer")
    (message "devcontainer: CLI not found. Install with: npm install -g @devcontainers/cli"))

  :bind (("C-c d m" . devcontainer-mode)))

;;; AI Tools
;; (leaf acp
;;   :doc "An ACP (Agent Client Protocol) implementation."
;;   :req "emacs-28.1"
;;   :tag "emacs>=28.1"
;;   :added "2026-03-10"
;;   :emacs>= 28.1
;;   :vc (acp
;;        :url "https://github.com/lollinus/acp.el.git"
;;        :vc-backend Git
;;        :branch "fix/permission-response-double-nested-outcome"
;;        :rev :nevest))

(leaf agent-shell
  :disabled t
  :doc "Native agentic integrations for Claude Code, Gemini CLI, etc"
  :req "emacs-29.1" "shell-maker-0.84.8" "acp-0.8.3"
  :tag "emacs>=29.1"
  :url "https://github.com/xenodium/agent-shell"
  :added "2026-01-20"
  :emacs>= 29.1
  :ensure t
  :defun (agent-shell-mistral-start-vibe . agent-shell-mistral)
         (agent-shell-anthropic-start-claude-code . agent-shell-anthropic)
         (agent-shell-github-start-copilot . agent-shell-github)
  :bind (("C-c A s" . agent-shell)
         ("C-c A m" . agent-shell-mistral-start-vibe)
         ("C-c A c" . agent-shell-anthropic-start-claude-code)
         ("C-c A g" . agent-shell-github-start-copilot))
  ;; Disable VC in shell-maker buffers so saving transcripts never triggers
  ;; background git probes that can race with vc-exec-after.
  :hook (shell-maker-mode-hook . (lambda ()
                                   (setq-local vc-handled-backends nil)))
  :config
  ;; Claude Code
  ;; Install: curl -fsSL https://claude.ai/install.sh | bash
  ;;          npm install -g @agentclientprotocol/claude-agent-acp
  ;;          claude login
  ;; Node.js: claude-agent-acp requires Node.js v20+; Ubuntu 24.04 ships v18.
  ;;          Use nvm: curl -o- https://raw.githubusercontent.com/nvm-sh/nvm/v0.40.1/install.sh | bash
  ;;                   nvm install 22 && nvm alias default 22
  ;;          See deployment/readme.org § Node.js for full per-platform instructions.
  ;; Status:  claude-agent-acp not installed on this machine
  ;; Models:  claude-opus-4-5, claude-sonnet-4-5, claude-haiku-4-5
  (when (executable-find "claude-agent-acp")
    (require 'agent-shell-anthropic)
    (setq agent-shell-anthropic-authentication
          (agent-shell-anthropic-make-authentication :login t))
    ;; Override with API key instead of login:
    ;; (setq agent-shell-anthropic-authentication
    ;;       (agent-shell-anthropic-make-authentication
    ;;        :api-key (lambda ()
    ;;                   (auth-source-pick-first-password
    ;;                    :host "api.anthropic.com"
    ;;                    :user "apikey"))))
    ;; (setq agent-shell-anthropic-default-model-id "claude-sonnet-4-5")
    )

  ;; Mistral Vibe
  ;; Install: uv tool install mistral-vibe
  ;; Auth:    add to ~/.authinfo.gpg:
  ;;            machine mistral-vibe login apikey password YOUR_API_KEY_HERE
  ;; Status:  mistral-vibe not installed, API key not configured on this machine
  ;; Models:  codestral-latest, mistral-large-latest, mistral-small-latest,
  ;;          open-mistral-nemo, open-codestral-mamba
  (when (executable-find "mistral-vibe")
    (require 'agent-shell-mistral)
    (setq agent-shell-mistral-authentication
          (agent-shell-mistral-make-authentication
           :api-key (lambda ()
                      (auth-source-pick-first-password
                       :host "mistral-vibe"
                       :user "apikey"))))
    ;; (setq agent-shell-mistral-default-model-id "codestral-latest")
    ;; (setq agent-shell-mistral-default-session-mode-id "default")
    )

  ;; GitHub Copilot
  ;; Install: gh auth login && gh extension install github/gh-copilot
  ;; Enterprise config (GITHUB_ENTERPRISE_URL) is machine-specific — see local.el
  ;; Status:  gh installed but not authenticated on this machine
  ;; Models:  gpt-4o, claude-sonnet-4-5, gemini-2.0-flash, o3-mini, o1
  (when (executable-find "gh")
    (require 'agent-shell-github)
    ;; (setq agent-shell-github-default-model-id "gpt-4o")
    )
  )

(leaf claude-code
  :disabled t
  :doc "Run Claude Code sessions"
  :req "emacs-28.1" "projectile-2.5.0" "vterm-0.0.2" "transient-0.4.0" "markdown-mode-2.5"
  :tag "convenience" "tools" "emacs>=28.1"
  :url "https://github.com/yuya373/claude-code-emacs"
  :added "2026-05-13"
  :emacs>= 28.1
  :ensure t
  :after projectile vterm markdown-ts-mode)

(leaf claude-code-context
  :disabled t
  :doc "Share buffer context with Claude Code"
  :req "emacs-27.1"
  :tag "convenience" "ai" "tools" "emacs>=27.1"
  :url "https://github.com/lukehoersten/claude-code-context"
  :added "2026-05-13"
  :emacs>= 27.1
  :ensure t)

(leaf agent-recall
  :disabled t
  :doc "Search and browse agent-shell conversation transcripts"
  :req "emacs-29.1" "agent-shell-0.1.0"
  :tag "ai" "convenience" "tools" "emacs>=29.1"
  :url "https://github.com/Marx-A00/agent-recall"
  :added "2026-04-23"
  :emacs>= 29.1
  :ensure t
  :after agent-shell
  :hook (agent-shell-mode-hook . agent-recall-track-sessions)
  :config
  (setq agent-recall-search-paths  '("~/.agent-shell/" "~/projects" "~/ddad" "~/orion")))

(leaf ai-code
  :disabled t
  :doc "Unified interface for AI coding CLI such as Codex, Copilot CLI, Opencode, Grok CLI, etc."
  :req "emacs-28.1" "transient-0.8.0" "magit-2.1.0"
  :tag "emacs>=28.1"
  :url "https://github.com/tninja/ai-code-interface.el"
  :added "2026-01-22"
  :emacs>= 28.1
  :defvar ai-code-use-prompt-suffix
  :ensure t
  :bind ("C-c a" . 'ai-code-menu)
  :config
  (ai-code-set-backend 'agent-shell))

(leaf copilot
  :disabled (not (executable-find "copilot-language-server"))
  :doc "An unofficial Copilot plugin"
  :req "emacs-27.2" "editorconfig-0.8.2" "jsonrpc-1.0.14" "f-0.20.0" "track-changes-1.4"
  :after project
  :tag "copilot" "convenience" "emacs>=27.2"
  :url "https://github.com/copilot-emacs/copilot.el"
  :added "2026-01-08"
  :emacs>= 27.2
  :defun copilot--start-server
  :ensure t
  ;; :hook
  ;; Optional: Enable in programming modes
  ;; ((prog-mode-hook . copilot-mode))

  ;; Keybindings
  :bind (:copilot-completion-map
         ("<tab>" . 'copilot-accept-completion))

  :mason ("copilot-language-server" "copilot-language-server")
  :config
  (setq copilot-max-char 20000)  ; default is 10000
  (setq copilot-max-char-warning-disable t)
  (setq copilot-indent-offset-warning-disable t)
  )


;;; Tools
(leaf hackernews-modern
  :doc "Modern, widget-based Hacker News client for Emacs"
  :req "emacs-28.1"
  :tag "news" "web" "emacs>=28.1"
  :url "https://git.andros.dev/andros/hackernews-modern-el"
  :added "2026-03-09"
  :emacs>= 28.1
  :ensure t
  :custom
  (hackernews-modern-enable-emojis . t))

(leaf vterm
  :doc "Fully-featured terminal emulator"
  :req "emacs-25.1"
  :tag "terminals" "emacs>=25.1"
  :url "https://github.com/akermu/emacs-libvterm"
  :added "2026-10-20"
  :emacs>= 25.1
  :ensure t)

(leaf ghostel
  :doc "Terminal emulator powered by libghostty."
  :req "emacs-28.1"
  :tag "terminals" "emacs>=28.1"
  :url "https://github.com/dakra/ghostel"
  :added "2026-04-07"
  :emacs>= 28.1
  :ensure t)

(leaf consult-ghostel
  :doc "Consult integration for ghostel."
  :req "emacs-28.1" "consult-1.5" "ghostel-0.52.0"
  :tag "emacs>=28.1"
  :url "https://github.com/dakra/ghostel"
  :added "2026-09-28"
  :emacs>= 28.1
  :ensure t
  :after consult ghostel
  :global-minor-mode consult-ghostel-mode
  :bind (("C-x m" . consult-ghostel)
         (:project-prefix-map
          ("m" . consult-ghostel-project))
         (:ghostel-semi-char-mode-map
          ("C-c h" . consult-ghostel-history))
         )
  )

(leaf project-terminal
  :doc "Per-project terminal management"
  :req "emacs-28.1"
  :tag "convenience" "projects" "terminals" "emacs>=28.1"
  :url "https://github.com/cowboyd/project-terminal.el"
  :added "2026-10-20"
  :emacs>= 28.1
  :ensure t
  :bind (:project-prefix-map
         ("t" . project-terminal-toggle)
         ("T" . project-terminal-add))
  :custom
  ;; (project-terminal-height 0.25)   ;; Drawer height as a fraction of the frame
  ;; (project-terminal-side 'bottom)  ;; Side of the frame (bottom, top, left, right)
  (project-terminal-shell . 'vterm) ;; Shell backend (eshell or vterm)
)

(leaf termint
  :if (executable-find "copilot")
  :ensure t
  :preface
  (defun kb/termint-copilot-start ()
    "Lazy-load `termint' on first run and launch Copilot."
    (interactive)
    (require 'termint)
    (call-interactively #'termint-copilot-start))

  (defun kb/termint-copilot-prefix ()
    "Lazy-load `termint' on first prefix press and re-trigger `C-c O'."
    (interactive)
    (require 'termint)
    ;; Re-push `C-c O` onto the input queue so Emacs reads it as a prefix key
    (setq unread-command-events
          (append (listify-key-sequence (this-command-keys))
                  unread-command-events)))

  :bind (("C-c o" . kb/termint-copilot-start)
         ("C-c O" . kb/termint-copilot-prefix))
  :config
  (message "*** Configure copilot termint")
  (setopt termint-backend 'ghostel)
  (termint-define "copilot" "copilot"
                  :bracketed-paste-p t
                  :send-delayed-final-ret t
                  :source-syntax "@{{file}}")
  (keymap-global-set "C-c o" #'termint-copilot-start)
  (keymap-global-set "C-c O" termint-copilot-map))

(leaf termint
  :if (executable-find "kiro-cli")
  :ensure t
  :preface
  (defun kb/termint-kiro-start ()
    "Lazy-load `termint' on first run and launch Kiro."
    (interactive)
    (require 'termint)
    (call-interactively #'termint-kiro-start))
  :bind ("C-c k" . kb/termint-kiro-start)
  :config
  (message "*** Configure kiro termint")
  (setopt termint-backend 'ghostel)
  (termint-define "kiro" "kiro-cli" :bracketed-paste-p t
                  ;; In most cases, there is no need to configure
                  ;; :send-delayed-final-ret; the default value suffices.
                  ;; However, for claude-code, it should be explicitly set to t.
                  :send-delayed-final-ret t
                  :source-syntax "@{{file}}")
  ;; Rebind C-c k directly to the generated function and bind the keymap
  (keymap-global-set "C-c k" #'termint-kiro-start)
  (keymap-global-set "C-c K" termint-kiro-map))

(use-package emamux
  :ensure t
  :config
  ;; for tmux version 2+ following settings need to be applied
  (setq emamux:get-buffers-regexp "^\\(buffer[0-9]+\\): +\\([0-9]+\\) +\\(bytes\\): +[\"]\\(.*\\)[\"]")
  (setq emamux:show-buffers-with-index nil))


;; Documents

(leaf org
  :doc "Outline-based notes management and organizer"
  :tag "builtin"
  :added "2025-09-02"
  :custom ((org-startup-indented . t)
           (org-startup-with-inline-images . t)
           (org-pretty-entities . t)
           (org-use-sub-superscripts . "{}")
           (org-hide-emphasis-markers . t)
           (org-hide-drawer-startup . t)
           (org-hide-block-startup . t)
           (org-image-actual-width . '(300))
           (org-src-tab-acts-natively . t)
           (org-ellipsis . " ▾")
           (org-hide-leading-stars . t)
           (org-agenda-start-with-log-mode . t)
           (org-log-done . 'time)
           (org-log-into-drawer . t)
           (org-src-fontify-natively . t)
           (org-list-allow-alphabetical . t)

           (org-export-default-language . "en")
           (org-export-with-fixed-width . nil)
           (org-export-preserve-breaks . t)
           (org-export-with-properties . t)
           (org-export-with-section-numbers . nil)
           (org-export-with-smart-quotes . t)
           (org-export-with-drawers . nil)
           (org-export-with-todo-keywords . nil)
           (org-export-with-broken-links . t)
           (org-export-with-toc . nil)
           (org-export-with-smart-quotes . t)
           (org-export-date-timestamp-format . "%d %B %Y")
           (org-export-with-sub-superscripts . '{})
           (org-export-copy-to-kill-ring . 'if-interactive)
           (org-export-show-temporary-export-buffer . nil)

           (org-html-table-default-attributes . '(:border "1" :rules "border" :frame "all"))
           (org-html-metadata-timestamp-format . "%A, %B %d, %Y")
           (org-html-postamble . nil)
           (org-todo-keywords . '((sequence "TODO(t)" "NEXT(n)" "|" "DONE(d!)")
                                  (sequence "BACKLOG(b)" "PLAN(p)" "READY(r)" "ACTIVE(a)" "REVIEW(v)" "WAIT(w@/!)" "HOLD(h)" "|" "COMPLETED(c)" "CANC(k@)")))
           (org-plantuml-exec-mode . 'plantuml)
           )

  :preface
  (defun kb/org-mode-setup ()
    (org-indent-mode 1)
    ;;(variable-pitch-mode 1)
    (visual-line-mode 1)
    (org-babel-do-load-languages
     'org-babel-load-languages
     '((emacs-lisp . t)
       (python . t)
       (eshell . t)
       (screen . t)
       (shell . t)
       (dot . t)
       (gnuplot . t)
       (plantuml . t)
       )))
  :hook ((org-mode-hook . kb/org-mode-setup))

  :preface
  (defun ews-org-insert-screenshot ()
    "Take a screenshot with ImageMagick and insert as an Org mode link."
    (interactive)
    (let ((filename (read-file-name "Enter filename for screenshot: " default-directory)))
      (unless (string-equal "png" (file-name-extension filename))
        (setq filename (concat (file-name-sans-extension filename) ".png")))
      (call-process-shell-command (format "import %s" filename))
      (insert (format "#+caption: %s\n" (read-from-minibuffer "Caption: ")))
      (insert (format "[[file:%s]]" filename))
      (org-redisplay-inline-images)))
  :bind (org-mode-map ("C-<print>" . ews-org-insert-screenshot))
  ;; :treesit-src (org "https://github.com/milisims/tree-sitter-org")
  )

(leaf org-relative-date
  :doc "Live relative-date overlays on org timestamps."
  :req "emacs-27.1" "org-9.1"
  :tag "convenience" "org" "calendar" "emacs>=27.1"
  :url "https://github.com/RobertPlant/org-relative-date"
  :added "2026-09-15"
  :emacs>= 27.1
  :ensure t
  :after org
  :custom (org-relative-date-extra-format . " %yW%V")
  :global-minor-mode global-org-relative-date-mode)

(leaf as-org
  :doc "Edit Markdown as Org and Org as Markdown"
  :req "emacs-29.1"
  :tag "convenience" "outlines" "text" "emacs>=29.1"
  :url "https://github.com/agzam/as-org.el"
  :added "2026-12-21"
  :emacs>= 29.1
  :ensure t)

(leaf burnish
  :doc "Automate Org export and view."
  :req "emacs-30.1"
  :tag "tools" "emacs>=30.1"
  :url "https://github.com/kickingvegas/burnish"
  :added "2026-11-13"
  :emacs>= 30.1
  :ensure t
  :hook (org-mode-hook . burnish-mode))

(leaf org-make-toc
  :doc "Automatic tables of contents for Org files"
  :req "emacs-26.1" "dash-2.12" "s-1.10.0" "org-9.3" "compat-29.1"
  :tag "convenience" "org" "emacs>=26.1"
  :url "http://github.com/alphapapa/org-make-toc"
  :added "2026-01-28"
  :emacs>= 26.1
  :ensure t
  :after org compat
  :hook (org-mode-hook . org-make-toc-mode))

(leaf ox-jira
  :doc "JIRA Backend for Org Export Engine"
  :req "org-8.3"
  :tag "wp" "hypermedia" "outlines"
  :url "https://github.com/stig/ox-jira.el"
  :added "2025-09-02"
  :ensure t
  :after ox
  :require t)

(leaf ox-gfm
  :doc "Github Flavored Markdown Back-End for Org Export Engine"
  :tag "github" "markdown" "wp" "org"
  :url "https://github.com/larstvei/ox-gfm"
  :added "2025-09-11"
  :ensure t
  :after ox
  :require t)

(leaf ox-latex
  :doc "LaTeX Backend for Org Export Engine"
  :tag "builtin" "text" "calendar" "hypermedia" "outlines"
  :added "2026-01-23"
  :after ox
  :require t
  :custom
  ;; Multiple LaTeX passes for bibliographies
  (org-latex-pdf-process .
                         '("%latex -interaction nonstopmode -output-directory %o %f"
                           "bibtex %b"
                           "%latex -shell-escape -interaction nonstopmode -output-directory %o %f"
                           "%latex -shell-escape -interaction nonstopmode -output-directory %o %f"))
  ;; Clean temporary files after export
  (org-latex-logfiles-extensions .
                                 (quote ("lof" "lot" "tex~" "aux" "idx" "log" "out"
                                         "toc" "nav" "snm" "vrb" "dvi" "fdb_latexmk"
                                         "blg" "brf" "fls" "entoc" "ps" "spl" "bbl"
                                         "tex" "bcf")))
  :config
  (add-to-list 'org-latex-packages-alist '("" "listings"))
  (add-to-list 'org-latex-packages-alist '("" "xcolor")))

(leaf ob-mermaid
  :doc "Org-babel support for mermaid evaluation"
  :tag "lisp"
  :url "https://github.com/arnm/ob-mermaid"
  :added "2026-11-16"
  :ensure t
  :config
  (org-babel-do-load-languages 'org-babel-load-languages
                               (append org-babel-load-languages '((mermaid . t))))
  (setopt ob-mermaid-default-config-file (expand-file-name "mermaid-config.json" user-emacs-directory))
  ;; mmdc's own puppeteer-managed Chromium (~/.cache/puppeteer/chrome) segfaults
  ;; on launch here; point it at the system Chrome (already used for PDF export
  ;; in export-report.el) instead.
  (when-let* ((system-chrome (executable-find "google-chrome")))
    (setenv "PUPPETEER_EXECUTABLE_PATH" system-chrome))
  )

(leaf engrave-faces
  :doc "Convert font-lock faces to other formats"
  :req "emacs-27.1"
  :tag "faces" "emacs>=27.1"
  :url "https://github.com/tecosaur/engrave-faces"
  :added "2026-10-13"
  :emacs>= 27.1
  :ensure t
  :custom (org-latex-src-block-backend . 'engraved)
  )

(leaf htmlize
  :doc "Convert buffer text and decorations to HTML"
  :req "emacs-26.1"
  :tag "extensions" "hypermedia" "emacs>=26.1"
  :url "https://github.com/emacsorphanage/htmlize"
  :added "2026-04-17"
  :emacs>= 26.1
  :ensure t)

(leaf org-jira
  :doc "Syncing between Jira and Org-mode"
  :req "emacs-24.5" "cl-lib-0.5" "request-0.2.0" "dash-2.14.1"
  :tag "tracker" "bug" "org" "jira" "ahungry" "emacs>=24.5"
  :url "https://github.com/ahungry/org-jira"
  :added "2025-09-02"
  :emacs>= 24.5
  :ensure t
  :after org
  :config
  (when (not (file-exists-p "~/.org-jira"))
    (make-directory "~/.org-jira"))
  (setopt jiralib-use-restapi t)
  ;; The Jira host is not part of this shared config: it comes from the
  ;; auth-source entry tagged with port "jira", e.g. in ~/.authinfo.gpg:
  ;;   machine jira.example.com port jira login USER password TOKEN
  ;; Entries without a port match *any* :port, so filter for an explicit
  ;; "jira" port, or another host's token would be sent to it.
  ;; No such entry (other machines, undecryptable file, batch mode) leaves
  ;; Jira unconfigured; never signal here, as that aborts the `org' load
  ;; that triggered this block.
  (if-let* ((auth (seq-find (lambda (e) (equal (plist-get e :port) "jira"))
                            (auth-source-search :port "jira" :max 50
                                                :require '(:host :user :secret))))
            (secret (plist-get auth :secret))
            (token (if (functionp secret) (funcall secret) secret)))
      (let ((host (plist-get auth :host)))
        (setopt jiralib-url (concat "https://" host))
        (setopt jiralib-host host)
        (setopt jiralib-user (plist-get auth :user))
        (setopt jiralib-token `("Authorization" . ,(concat "Bearer " token))))
    (message "org-jira: no auth-source entry with port \"jira\"; Jira not configured"))
  (setopt jiralib-use-PAT t))

(leaf jira-markup-mode
  :doc "Emacs Major mode for JIRA-markup-formatted text files"
  :tag "markup" "jira"
  :url "https://github.com/mnuessler/jira-markup-mode"
  :added "2026-09-29"
  :ensure t)

(leaf org-tempus
  :disabled t
  :doc "Enhance Org time tracking"
  :req "emacs-27.1"
  :tag "calendar" "emacs>=27.1"
  :url "https://github.com/rul/org-tempus"
  :added "2026-02-25"
  :emacs>= 27.1
  :ensure t
  :global-minor-mode t
  :custom
  (org-tempus-auto-clock-enabled . t)
  (org-tempus-auto-clock-default-task-id . "d8402933-a0cd-43e1-9b02-cb262d851599")
  (org-tempus-idle-provider . 'mutter)
  (org-tempus-dconf-path . "/org/gnome/shell/extensions/simple-message/message")
  )

(leaf grove
  :doc "Obsidian-like Org and Markdown notes"
  :req "emacs-29.1"
  :tag "tools" "outlines" "notes" "emacs>=29.1"
  :url "https://github.com/jonathanchu/grove"
  :added "2026-12-21"
  :emacs>= 29.1
  :ensure t
  :bind-keymap ("C-c n" . grove-command-map)
  :custom
  (grove-directory . "~/notes/")
  :global-minor-mode (global-grove-mode . t))

(leaf latex-to-svg-for-org
  :doc "Preview Org LaTeX math as SVG"
  :req "emacs-29.1" "latex-to-svg-frontend-0.11.0"
  :tag "images" "math" "org" "tex" "emacs>=29.1"
  :url "https://github.com/alberti42/latex-to-svg"
  :added "2026-09-22"
  :emacs>= 29.1
  :ensure t
  :after latex-to-svg-frontend
  :hook (org-mode-hook . latex-to-svg-for-org-mode))

(leaf latex-to-svg-for-markdown
  :doc "Preview Markdown LaTeX math as SVG"
  :req "emacs-29.1" "latex-to-svg-frontend-0.11.0"
  :tag "images" "math" "markdown" "tex" "emacs>=29.1"
  :url "https://github.com/alberti42/latex-to-svg"
  :added "2026-09-28"
  :emacs>= 29.1
  :ensure t
  :after latex-to-svg-frontend
  :hook (markdown-ts-mode-hook . latex-to-svg-for-markdown-mode))

(use-package org-draw
  :ensure t
  :bind (:map org-mode-map
         ("C-c d d" . org-draw)
         ("C-c d e" . org-draw-edit)
         ("C-c d s" . org-draw-setup)))

(use-package markdown-ts-mode
  :if (and (not (version< emacs-version "29.1")) (version< emacs-version "31.1"))
  :ensure t
  )

(leaf plantuml-mode
  :doc "Major mode for PlantUML"
  :req "dash-2.0.0" "emacs-25.1" "deflate-0.0.3"
  :tag "tools" "processes" "text" "files" "emacs>=25.1"
  :url "https://github.com/skuro/plantuml-mode"
  :added "2026-10-01"
  :emacs>= 25.1
  :ensure t
  :after deflate)

(leaf mermaid-mode
  :doc "Major mode for working with mermaid graphs"
  :req "emacs-25.3"
  :tag "processes" "tools" "graphs" "mermaid" "emacs>=25.3"
  :url "https://github.com/abrochard/mermaid-mode"
  :added "2026-11-16"
  :emacs>= 25.3
  :ensure t)

(use-package markdown-ts-mode
  :mode ("\\.md\\'" . markdown-ts-mode)
  :init
  (kb/treesit-register-grammar
   '(markdown
     "https://github.com/tree-sitter-grammars/tree-sitter-markdown"
     "v0.4.1" "tree-sitter-markdown/src"))
  (kb/treesit-register-grammar
   '(markdown-inline
     "https://github.com/tree-sitter-grammars/tree-sitter-markdown"
     "v0.4.1" "tree-sitter-markdown-inline/src"))
  :config
  (eval-after-load 'markdown-ts-mode
    (lambda nil (kb/treesit-ensure 'markdown)
      (kb/treesit-ensure 'markdown-inline))))

(leaf markdown-ts-appear
  :doc "Reveal Markdown source at point"
  :req "emacs-31.1"
  :tag "convenience" "text" "emacs>=31.1"
  :url "https://github.com/Thysrael/markdown-ts-appear"
  :added "2026-10-20"
  :emacs>= 31.1
  :ensure t
  :hook (markdown-ts-mode-hook . markdown-ts-appear-mode))

(leaf markdown-indent-mode
  :doc "Dynamic indentation for Markdown."
  :req "emacs-28.1"
  :tag "emacs>=28.1"
  :url "https://github.com/whhone/markdown-indent-mode"
  :added "2026-03-09"
  :emacs>= 28.1
  :ensure t
  :hook (markdown-ts-mode-hook . markdown-indent-mode))

(use-package markdown-table-wrap
  :disabled t
  :ensure t
  :bind (:map markdown-ts-mode-map
         ("C-c t w" . markdown-table-wrap)
         ("C-c t u" . markdown-table-wrap-unwrap)))

(leaf markdown-mermaid
  :doc "Preview Mermaid code blocks in Markdown"
  :req "emacs-26.1" "markdown-mode-2.3"
  :tag "diagrams" "mermaid" "tools" "markdown" "emacs>=26.1"
  :url "https://github.com/pasunboneleve/markdown-mermaid"
  :added "2026-11-16"
  :emacs>= 26.1
  :ensure t
  :after markdown-mode)

(leaf doxymacs
  :doc "Emacs integration with Doxygen."
  :req "emacs-24.4" "compat-28.1"
  :tag "tools" "convenience" "c" "emacs>=24.4"
  :url "https://pniedzielski.github.io/doxymacs/"
  :added "2025-10-06"
  :emacs>= 24.4
  :ensure t
  :after compat
  :hook ((c-ts-mode-hook c++-ts-mode-hook) . doxymacs-mode)
  :bind
  (:c-ts-base-mode-map
   ;; Lookup documentation for the symbol at point.
   ("C-c d ?" . doxymacs-lookup)
   ;; Rescan your Doxygen tags file.
   ("C-c d r" . doxymacs-rescan-tags)
   ;; Prompt you for a Doxygen command to enter, and its
   ;; arguments.
   ("C-c d RET" . doxymacs-insert-command)
   ;; Insert a Doxygen comment for the next function.
   ("C-c d f" . doxymacs-insert-function-comment)
   ;; Insert a Doxygen comment for the current file.
   ("C-c d i" . doxymacs-insert-file-comment)
   ;; Insert a Doxygen comment for the current member.
   ("C-c d ;" . doxymacs-insert-member-comment)
   ;; Insert a blank multi-line Doxygen comment.
   ("C-c d m" . doxymacs-insert-blank-multiline-comment)
   ;; Insert a blank single-line Doxygen comment.
   ("C-c d s" . doxymacs-insert-blank-singleline-comment)
   ;; Insert a grouping comments around the current region.
   ("C-c d @" . doxymacs-insert-grouping-comments))
  :treesit-src (doxygen "https://github.com/tree-sitter-grammars/tree-sitter-doxygen"))

(leaf gnuplot
  :doc "Major-mode and interactive frontend for gnuplot"
  :req "emacs-28.1" "compat-30"
  :tag "plotting" "gnuplot" "data" "emacs>=28.1"
  :url "https://github.com/emacs-gnuplot/gnuplot"
  :added "2026-01-02"
  :emacs>= 28.1
  :ensure t
  :after compat
  ;; :config
  ;; (setq read-extended-command-predicate #'command-completion-default-include-p)
)

(leaf gt
  :doc "Translation framework, configurable and scalable"
  :req "emacs-28.1" "pdd-0.2.3"
  :tag "convenience" "emacs>=28.1"
  :url "https://github.com/lorniu/gt.el"
  :added "2025-09-04"
  :emacs>= 28.1
  :ensure t
  :custom ((gt-langs . '(en de ja ko pt pl fr zh)))
  :config
  (setq gt-default-translator
         (gt-translator
          :taker (gt-taker :text 'buffer :pick 'paragraph :langs '(en de ja ko pt pl fr zh))
          :engines (list (gt-google-engine) (gt-bing-engine) (gt-deepl-engine))
          :render (gt-buffer-render)))

  (setq gt-preset-translators
      `((ts-quick-de-en . ,(gt-translator
                  :taker (gt-taker :langs '(de en) :text 'word)
                  :engines (gt-bing-engine)
                  :render (gt-overlay-render)))
        (ts-quick-en-pl . ,(gt-translator
                            :taker (gt-taker :langs '(en pl) :text 'word)
                            :engines (gt-deepl-engine)
                            :render (gt-overlay-render)))
        (ts-quick-ja-en . ,(gt-translator
                            :taker (gt-taker :langs '(ja en) :text 'word)
                            :engines (gt-bing-engine)
                            :render (gt-overlay-render)))
        (ts-in-place . ,(gt-translator
                         :taker (gt-taker :langs '(en de ja ko) :text 'sentence)
                         :engines (gt-google-engine)
                         :render (gt-insert-render)))
        (ts-3 . ,(gt-translator
                  :taker (gt-taker :langs '(en de) :text 'buffer
                                   :pick 'word :pick-pred (lambda (w) (length> w 6)))
                  :engines (gt-google-engine)
                  :render (gt-overlay-render :type 'help-echo)))))
  :bind (("<f7>" . #'gt-translate)))

(leaf hl-todo
  :doc "Highlight TODO and similar keywords"
  :req "emacs-26.1" "compat-30.1"
  :tag "convenience" "emacs>=26.1"
  :url "https://github.com/tarsius/hl-todo"
  :added "2025-09-09"
  :emacs>= 26.1
  :ensure t
  ;; :bind ((:hl-todo-mode-map
  ;;         ("C-c t p" . #'hl-todo-previous)
  ;;         ("C-c t n" . #'hl-todo-next)
  ;;         ("C-c t o" . #'hl-todo-occur)
  ;;         ("C-c t i" . #'hl-todo-insert)))
  ;; :hook prog-mode-hook
  :config
  (add-to-list 'hl-todo-keyword-faces '("NOCOMMIT" . "#ff00ff"))
  :global-minor-mode global-hl-todo-mode)

(leaf consult-todo
  :doc "Search hl-todo keywords in consult"
  :req "emacs-29.1" "consult-1.9" "hl-todo-3.8.2"
  :tag "emacs>=29.1"
  :url "https://github.com/eki3z/consult-todo"
  :added "2026-03-23"
  :emacs>= 29.1
  :ensure t
  :after consult hl-todo)

(leaf consult-symbol
  :doc "Consult-based symbol search with narrowing"
  :req "emacs-27.1" "consult-2.0"
  :tag "matching" "convenience" "emacs>=27.1"
  :url "https://github.com/danielfleischer/consult-symbol"
  :added "2026-03-23"
  :emacs>= 27.1
  :ensure t
  :after consult
  :bind ([remap describe-symbol] . consult-symbol))

(leaf bookmark-gt
  :doc "Records-only bookmark manager"
  :req "emacs-30.1"
  :tag "hypermedia" "matching" "convenience" "emacs>=30.1"
  :url "https://github.com/dmgerman/bookmark-gt"
  :added "2026-11-16"
  :emacs>= 30.1
  :ensure t
  :bind (("C-x r u" . bookmark-gt-create-url)  ; bookmark a URL
         ("C-x r U" . bookmark-gt-update))     ; move a bookmark to point
  :global-minor-mode t)

(leaf rainbow-mode
  :doc "Colorize color names in buffers"
  :tag "faces"
  :url "https://elpa.gnu.org/packages/rainbow-mode.html"
  :added "2025-11-24"
  :ensure t
  :blackout t
  :global-minor-mode t
  :hook (prog-mode-hook text-mode-hook)
  :custom (rainbow-html-colors . t))

;; (leaf sleek-modeline
;;   :doc "Minimal and elegant modeline."
;;   :req "emacs-29.1"
;;   :tag "faces" "mode-line" "emacs>=29.1"
;;   :url "https://github.com/abidanBrito/sleek-modeline"
;;   :added "2026-06-08"
;;   :emacs>= 29.1
;;   :ensure t
;;   :global-minor-mode t
;;   :custom
;;   (sleek-modeline-size . 'medium)
;;   (sleek-modeline-diagnostics-ok-symbol . "✓")
;;   (sleek-modeline-hide-inactive . t)
;;   ;; (sleek-modeline-separator . " | ")
;;   ;; (sleek-modeline-vc-use-github-icon . nil)
;;   )

;; Other
(leaf comment-dwim-2
  :ensure t
  :bind ("M-;" . comment-dwim-2))

(leaf iedit
  :doc "Edit multiple regions in the same way simultaneously"
  :tag "refactoring" "simultaneous" "region" "occurrence"
  :url "https://github.com/victorhge/iedit"
  :added "2025-09-03"
  :ensure t
  :bind ("C-c ;" . iedit-mode))

(leaf separedit
  :doc "Edit comment/string/docstring/code block in separate buffer"
  :req "emacs-25.1" "dash-2.18" "edit-indirect-0.1.11"
  :tag "docs" "languages" "tools" "emacs>=25.1"
  :url "https://github.com/twlz0ne/separedit.el"
  :added "2025-10-06"
  :emacs>= 25.1
  :ensure t
  :custom
  ;; (separedit-default-mode . 'markdown-ts-mode)
  (separedit-preserve-string-indentation . t)
  (separedit-continue-fill-column . t)
  (separedit-write-file-when-execute-save . t)
  (separedit-remove-trailing-spaces-in-comment . t)
  :init
  (dolist (map (list prog-mode-map
                     minibuffer-local-map
                     help-mode-map
                     emacs-lisp-mode-map))
    (define-key map (kbd "C-c '") #'separedit))
  )

(leaf desert-theme
  :doc "A warm earthy port of Vim's desert theme."
  :req "emacs-27.1"
  :tag "desert" "vim" "theme" "faces" "emacs>=27.1"
  :url "https://github.com/bkc39/desert-theme"
  :added "2026-06-08"
  :emacs>= 27.1
  :ensure t)

(leaf nano-theme
  :doc "N Λ N O theme"
  :req "emacs-27.1"
  :tag "light" "dark" "theme" "emacs>=27.1"
  :url "https://github.com/rougier/nano-theme"
  :added "2026-07-23"
  :emacs>= 27.1
  :ensure t
  :require t
  :config
  (kb/font-ensure "Roboto Mono"  "https://github.com/googlefonts/RobotoMono/archive/refs/tags/v3.001.zip")
  (kb/font-ensure "Roboto Mono Nerd Font" "https://github.com/ryanoasis/nerd-fonts/releases/download/v3.5.1/RobotoMono.zip")
  (kb/font-ensure "RobotoMono Nerd Font Mono" "https://github.com/ryanoasis/nerd-fonts/releases/download/v3.5.1/RobotoMono.zip")
  (nano-mode)
  (nano-dark)
  )

(leaf nano-modeline
  :doc "N Λ N O modeline"
  :req "emacs-27.1"
  :tag "header-line" "mode-line" "convenience" "emacs>=27.1"
  :url "https://github.com/rougier/nano-modeline"
  :added "2026-07-23"
  :emacs>= 27.1
  :ensure t
  :hook
  (prog-mode-hook            . nano-modeline-prog-mode)
  (text-mode-hook            . nano-modeline-text-mode)
  (org-mode-hook             . nano-modeline-org-mode)
  (pdf-view-mode-hook        . nano-modeline-pdf-mode)
  (mu4e-headers-mode-hook    . nano-modeline-mu4e-headers-mode)
  (mu4e-view-mode-hook       . nano-modeline-mu4e-message-mode)
  (mu4e-compose-mode-hook    . nano-modeline-mu4e-compose-mode)
  (elfeed-show-mode-hook     . nano-modeline-elfeed-entry-mode)
  (elfeed-search-mode-hook   . nano-modeline-elfeed-search-mode)
  (elpher-mode-hook          . nano-modeline-elpher-mode)
  (term-mode-hook            . nano-modeline-term-mode)
  (eat-mode-hook             . nano-modeline-eat-mode)
  (xwidget-webkit-mode-hook  . nano-modeline-xwidget-mode)
  (messages-buffer-mode-hook . nano-modeline-message-mode)
  (org-capture-mode-hook     . nano-modeline-org-capture-mode)
  (org-agenda-mode-hook      . nano-modeline-org-agenda-mode)
  )

(leaf circadian
  :disabled t
  :doc "Theme-switching based on daytime"
  :req "emacs-27.2"
  :tag "themes" "emacs>=27.2"
  :url "https://github.com/GuidoSchmidt/circadian"
  :added "2025-09-01"
  :emacs>= 27.2
  :ensure t
  :preface
  (defun kb/circadian-after-load-theme (&rest _theme)
    "Reapply cursor style after theme change."
    (set-default 'cursor-type 'box)
    (set-cursor-color "#F52503"))
  :hook ((emacs-startup-hook . circadian-setup)
         (circadian-after-load-theme-hook . kb/circadian-after-load-theme))
  :custom
  (circadian-verbose . t)
  (calendar-latitude . 53.51)
  (calendar-longitude . 14.57)
  (circadian-themes . '((:sunrise . deeper-blue)
                        (:sunset . tsdh-dark)
                        ("8:00" . tango-dark)
                        ("8:15" . misterioso)
                        ("9:00" . nano-dark)
                        ("15:00" . nano-light)
                        ("15:15" . wombat)
                        ("17:00" . wheatgrass)
                        ("21:30" . leuven-dark)))
  )


;; Visuals

(use-package nerd-icons
  :ensure t
  :config
  (when (boundp 'nerd-icons-font-family)
    (unless (find-font (font-spec :name nerd-icons-font-family))
      (nerd-icons-install-fonts t))))

(use-package nerd-icons-corfu
  :ensure t
  :after corfu
  :config
  (add-to-list 'corfu-margin-formatters #'nerd-icons-corfu-formatter))

(use-package nerd-icons-completion
  :ensure t
  :hook (marginalia-mode-hook . nerd-icons-completion-marginalia-setup)
  :config
  (nerd-icons-completion-mode 1))

;; (use-package nerd-icons-dired
;;   :ensure t
;;   :after nerd-icons
;;   :hook (dired-mode-hook . nerd-icons-dired-mode))

(use-package material-icons
  :ensure t
  :hook
  (dired-mode . material-icons-dired-icons-mode)
  (ibuffer-mode . material-icons-ibuffer-icons-mode)
  :init
  (setq material-icons-size 22)
  (with-eval-after-load 'speedbar
    (material-icons-speedbar-icons-mode 1)))

(leaf lucide-toolbar
  :doc "Flat Lucide SVG icons for the tool bar"
  :req "emacs-29.1"
  :tag "frames" "faces" "convenience" "emacs>=29.1"
  :url "https://github.com/shogi-dojo/lucide-toolbar"
  :added "2026-12-03"
  :emacs>= 29.1
  :ensure t
  :global-minor-mode t)

(leaf sideline
  :doc "Show information on the side"
  :req "emacs-28.1" "ht-2.4"
  :tag "convenience" "emacs>=28.1"
  :url "https://github.com/emacs-sideline/sideline"
  :added "2025-09-17"
  :emacs>= 28.1
  :ensure t
  :blackout t
  :global-minor-mode global-sideline-mode
  :config
  ;; (setopt sideline-order-right 'up)
  (setopt sideline-backends-right-skip-current-line nil)
  (setopt sideline-display-backend-name t)
  )

(leaf sideline-blame
  :doc "Show blame messages with sideline."
  :req "emacs-28.1" "sideline-0.1.0" "vc-msg-1.1.1"
  :tag "blame" "convenience" "emacs>=28.1"
  :url "https://github.com/emacs-sideline/sideline-blame"
  :added "2025-11-24"
  :emacs>= 28.1
  :ensure t
  :after sideline
  :config
  (add-to-list 'sideline-backends-right '(sideline-blame . up))
  ;; (setopt sideline-backends-right nil)
  (setf (alist-get 'sideline-blame sideline-backend-delays) 0.7)
  ;; (setopt sideline-backend-delays nil)
  )

(leaf blamee
  :doc "Chunked git-blame overlays with popup details."
  :req "emacs-27.1"
  :tag "git" "vc" "tools" "emacs>=27.1"
  :url "https://github.com/fvi-att/blamee"
  :added "2026-07-23"
  :emacs>= 27.1
  :ensure t
  ;; :custom
  ;; (blamee-inline-columns . '(author date hash))
  ;; (blamee-hash-length . 6)
  :bind
  ; ("C-c b b" . blamee-show-commit-at-point)
  ("C-c b y" . blamee-copy-commit-hash-at-point)
  ("C-c b r" . blamee-refresh)
  ("C-c b t" . blamee-mode)
  )

(leaf sideline-eglot
  :doc "Show eglot information with sideline."
  :req "emacs-29.1" "eglot-1.12.29" "sideline-0.1.0" "ht-2.4"
  :tag "eglot" "convenience" "emacs>=29.1"
  :url "https://github.com/emacs-sideline/sideline-eglot"
  :added "2026-01-07"
  :emacs>= 29.1
  :ensure t
  :after eglot sideline
  :config
  (unless (fboundp 'eglot--diag-data)
    (defalias 'eglot--diag-data #'flymake-diagnostic-data
      "`eglot--diag-data' was removed in eglot 1.21; the standard
 Flymake API `flymake-diagnostic-data' is its direct replacement.  Shim
 it so sideline-eglot (which still references the old name) works
 without patching the elpa directory. "))
  ;; (setq sideline-backends-left nil)
  (add-to-list 'sideline-backends-right '(sideline-eglot . down))
  (setf (alist-get 'sideline-eglot sideline-backend-delays) 1.5)
  )

(leaf sideline-flymake
  :doc "Show flymake errors with sideline"
  :req "emacs-28.1" "sideline-0.1.0"
  :tag "flymake" "convenience" "emacs>=28.1"
  :url "https://github.com/emacs-sideline/sideline-flymake"
  :added "2026-01-07"
  :emacs>= 28.1
  :ensure t
  :after sideline
  :custom
  (sideline-flymake-show-backend-name . t)
  :config
  (add-to-list 'sideline-backends-left '(sideline-flymake . up))
  (setf (alist-get 'sideline-flymake sideline-backend-delays) 2.0)
)

(leaf visible-mark
  :doc "Make marks visible"
  :req "emacs-28.1"
  :tag "faces" "color" "marking" "emacs>=28.1"
  :url "https://codeberg.org/ideasman42/emacs-visible-mark"
  :added "2025-11-26"
  :emacs>= 28.1
  :ensure t
  :init
  (defface visible-mark-active ;; put this before (require 'visible-mark)
    '((((type tty) (class mono)))
      (t (:background "magenta"))) "")
  :custom
  (visible-mark-max . 2)
  (visible-mark-faces . `(visible-mark-face1 visible-mark-face2))
  :global-minor-mode t)

(leaf spell-fu
  :doc "Fast & light spelling highlighter"
  :req "emacs-29.1"
  :tag "convenience" "emacs>=29.1"
  :url "https://codeberg.org/ideasman42/emacs-spell-fu"
  :added "2025-11-26"
  :emacs>= 29.1
  :ensure t
  :hook emacs-lisp-mode-hook
  :init
  (defun kb/setup-spell-fu ()
    (spell-fu-dictionary-add (spell-fu-get-ispell-dictionary "en"))
    (spell-fu-dictionary-add (spell-fu-get-ispell-dictionary "pl"))
    ;; (spell-fu-dictionary-add
    ;;   (spell-fu-get-personal-dictionary "pl-personal" "/home/user/.aspell.de.pws"))
    ;; (spell-fu-dictionary-add
    ;;   (spell-fu-get-personal-dictionary "en-personal" "/home/user/.aspell.fr.pws"))
    )
  :hook (spell-fu-mode-hook . kb/setup-spell-fu))

(leaf page-break-lines
  :doc "Display ^L page breaks as tidy horizontal lines"
  :req "emacs-25.1"
  :tag "faces" "convenience" "emacs>=25.1"
  :url "https://github.com/purcell/page-break-lines"
  :added "2025-10-06"
  :emacs>= 25.1
  :ensure t
  :blackout t
  :global-minor-mode global-page-break-lines-mode)

(leaf emojify
  :doc "Display emojis in Emacs"
  :req "emacs-24.3" "seq-1.11" "ht-2.0"
  :tag "multimedia" "convenience" "emacs>=24.3"
  :url "https://github.com/iqbalansari/emacs-emojify"
  :added "2026-03-06"
  :emacs>= 24.3
  :ensure t
  :global-minor-mode global-emojify-mode
  :config
  (mapc (lambda (mode) (add-to-list 'emojify-inhibit-major-modes mode))
        '(agent-shell-mode
         magit-status-mode
         diff-mode
         flymake-diagnostics-buffer-mode
         prog-mode)))

(leaf slack
  :disabled t
  :doc "Slack client."
  :req "websocket-1.12" "request-0.3.2" "circe-2.11" "alert-1.2" "emojify-1.2.1" "emacs-25.1" "dash-2.19.1" "s-1.13.1" "ts-0.3"
  :tag "tools" "emacs>=25.1"
  :url "https://github.com/emacs-slack/emacs-slack"
  :added "2026-03-04"
  :emacs>= 25.1
  :ensure t
  :after websocket circe alert emojify ts
  :bind (("C-c S K" . slack-stop)
         ("C-c S c" . slack-select-rooms)
         ("C-c S u" . slack-select-unread-rooms)
         ("C-c S U" . slack-user-select)
         ("C-c S s" . slack-search-from-messages)
         ("C-c S J" . slack-jump-to-browser)
         ("C-c S j" . slack-jump-to-app)
         ("C-c S e" . slack-insert-emoji)
         ("C-c S E" . slack-message-edit)
         ("C-c S r" . slack-message-add-reaction)
         ("C-c S t" . slack-thread-show-or-create)
         ("C-c S g" . slack-message-redisplay)
         ("C-c S G" . slack-conversations-list-update-quick)
         ("C-c S q" . slack-quote-and-reply)
         ("C-c S Q" . slack-quote-and-reply-with-link)
         (:slack-mode-map
          (("@" . slack-message-embed-mention)
           ("#" . slack-message-embed-channel)))
         (:slack-thread-message-buffer-mode-map
          (("C-c '" . slack-message-write-another-buffer)
           ("@" . slack-message-embed-mention)
           ("#" . slack-message-embed-channel)))
         (:slack-message-buffer-mode-map
          (("C-c '" . slack-message-write-another-buffer)))
         (:slack-message-compose-buffer-mode-map
          (("C-c '" . slack-message-send-from-buffer)))
         )
  )

;; packages to try
;; - ben

(leaf alert
  :commands (alert)
  :init
  (setq alert-default-style 'notifier))


(message "** Init finished")

;;; Machine-local overrides (local.el is not committed to git)
(let ((local (expand-file-name "local.el" user-emacs-directory)))
  (when (file-exists-p local)
    (load local)))

;; Local Variables:
;; no-byte-compile: t
;; End:
;;; init.el ends here
