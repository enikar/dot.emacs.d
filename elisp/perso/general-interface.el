;;; general-interface.el --- loads and configures packages for general interface. -*- lexical-binding: t; -*-
;;; Commentary:
;;  use-package is used when apropriate, else set load-path
;;  auto-mode-alist, autoloads and hooks using the bare emacs way.

;;; Code:

(setq use-package-enable-imenu-support t)

(eval-when-compile
  (require 'use-package))
;; (require 'use-package)
;; To add a :ensure for each use-package
(require 'use-package-ensure)
(setq use-package-always-ensure t)

(require 'cl-lib)

(defun my/add-hooks (hook &rest functions)
  "Add functions in the list `functions' to `hook'"
  (dolist (fn functions)
    (add-hook hook fn)))

(defun my/add-hook-multi (fn &rest hooks)
  "Add the function `fn' for multiple `hooks'"
  (dolist (hook hooks)
    (add-hook hook fn)))

(defun multi-keymap-set (map &rest bindings)
  "Make multiple bindings in the keymap map.
You can pass several bindings:
  \(multi-keymap-set map binding1 binding2 …)

Each binding consist of either a cons:
  `\(\"c\" . ,command)
or either:
  `\(\"c\" \"Text replacement\" . ,command)

where c is a key code accept by keymap-set and
\"Text replacement\" is the text showed in which-key or
menu.

Note the dot before the command.
The command returns the map with the newly installed bindings."
  (dolist (def bindings map)
    (keymap-set map (car def) (cdr def))))

;;;; Global settings
;; Tramp Var Directory
(defvar-local my/tvd
  (my/put-this-in-var "tramp"))

(setq save-interprogram-paste-before-kill t
      kill-do-not-save-duplicates t
      select-enable-clipboard nil
      ;; select-enable-primary t
      ;; mouse-drag-copy-region t
      comint-scroll-show-maximum-output t
      comint-prompt-read-only t
      comint-scroll-to-bottom-on-input t
      comint-scroll-to-bottom-on-output nil
      ansi-color-for-comint-mode t
      comint-buffer-maximum-size 10000
      comint-completion-autolist t
      comint-input-ignoredups t
      compilation-scroll-output 'first-error
      compilation-auto-jump-to-first-error 'first-known
      ansi-color-for-compilation-mode t
      make-pointer-invisible t
      mouse-highlight 1
      focus-follows-mouse nil
      scroll-step 1
      scroll-margin 0
      scroll-conservatively 10000
      scroll-preserve-screen-position t
      scroll-error-top-bottom t
      hscroll-step 1
      hscroll-margin 0
      ediff-merge-split-window-function 'split-window-horizontally
      ediff-split-window-function 'split-window-horizontally
      sentence-end-double-space nil
      bidi-inhibit-bpa t
      confirm-kill-processes nil
      kill-buffer-query-functions
                   (remq 'process-kill-buffer-query-function
                          kill-buffer-query-functions)
      confirm-nonexistent-file-or-buffer nil
      history-delete-duplicates t
      native-comp-async-report-warnings-errors 'silent
      initial-scratch-message nil
      ring-bell-function 'ignore
      visible-bell nil
      split-width-threshold 140
      truncate-string-ellipsis "…"
      use-short-answers t
      enable-recursive-minibuffers t
      history-length 100
      recentf-menu-filter 'recentf-sort-basenames-ascending
      require-final-newline t
      backward-delete-char-untabify-method 'hungry
      executable-prefix-env t
      wdired-allow-to-change-permissions t
      diary-file (my/put-this-in-var "diary")
      help-window-select t
      help-window-keep-selected t
      next-error-message-highlight t
      help-enable-symbol-autoload t
      describe-bindings-outline t
      completions-detailed t
      view-read-only t
      nobreak-char-display t
      nobreak-char-ascii-display nil
      apropos-do-all t
      bookmark-default-file (my/put-this-in-var "bookmarks")
      save-place-file (my/put-this-in-var "saveplace")
      savehist-file (my/put-this-in-var "savehist")
      eww-download-directory "~/Download/"
      url-configuration-directory (my/put-this-in-var "url")
      url-cookie-file (my/put-this-in-var "url/cookie")
      ;; treesit-extra-load-path (my/put-this-in-var "tree-sitter")
      calendar-week-start-day 1
      calendar-latitude 45.1877777778 ; for M-x sunrise-sunset
      calendar-longitude 5.72694444445
      calendar-location-name "Grenoble, France"
      org-directory "~/org"
      org-agenda-files (file-expand-wildcards org-directory)
      ;; time-stamp-active t
      ;; time-stamp-line-limit 10
      ;; time-stamp-format "%Y-%02m-%02d %02H:%02M:%02S (%u)"
      delete-by-moving-to-trash t
      trash-directory "~/trash/"
      auto-save-interval 100
      auto-save-visited-interval 60
;;;; ibuffer
      ibuffer-expert t
      ibuffer-default-sorting-mode 'major-mode
;;;; isearch
      search-exit-option 'edit
      isearch-allow-scroll 'unlimited
      isearch-allow-motion t
      isearch-lazy-highlight t
      isearch-lazy-count t
      xref-search-program 'ripgrep
      browse-url-browser-function 'eww-browse-url
      browse-url-secondary-browser-function 'browse-url-firefox
;;;; hippie-expand
      hippie-expand-try-functions-list
      '(try-complete-file-name-partially
        try-complete-file-name
        try-expand-line
        try-expand-line-all-buffers
        try-expand-list
        try-expand-list-all-buffers
        try-complete-lisp-symbol-partially
        try-complete-lisp-symbol
        try-expand-dabbrev-all-buffers
        try-expand-dabbrev-from-kill
        try-expand-all-abbrevs)
;;;; desktop variables
      desktop-base-file-name "emacs-desktop.el"
      desktop-base-lock-name "emacs-desktop.lock"
      desktop-dirname (my/put-this-in-var "")
      desktop-path `("." ,(my/put-this-in-var ""))
;;;; Tramp
      tramp-default-method "ssh"
      tramp-auto-save-directory (expand-file-name "autosave" my/tvd)
      tramp-backup-directory-alist `(("." . ,(expand-file-name "backup" my/tvd)))
      tramp-persistency-file-name (expand-file-name "connection-history" my/tvd)
      auto-save-list-file-prefix (my/put-this-in-var "auto-save-list/.saves-")
      project-list-file (my/put-this-in-var "project.eld")
      eshell-directory-name (my/put-this-in-var "eshell")
      request-storage-directory (my/put-this-in-var "request")
      shared-game-score-directory (my/put-this-in-var "games")
      warning-minimum-level :error
      warning-suppress-log-types '((comp))
      warning-suppress-types '((use-package))
      vc-make-backup-files t
      image-use-external-converter t
      enable-local-variables :safe
      enable-local-eval nil
      gnutls-verify-error t
      tls-checktrust t
      gnutls-min-prime-bits 3072
      ffap-machine-p-known 'reject)


(add-hook 'text-mode-hook #'turn-on-auto-fill)
(add-hook 'before-save-hook #'delete-trailing-whitespace)
;; (add-hook 'before-save-hook #'time-stamp)
(add-hook 'after-save-hook #'executable-make-buffer-file-executable-if-script-p)
(add-hook 'compilation-filter-hook #'ansi-color-compilation-filter)

(save-place-mode 1)
(savehist-mode 1)
(minibuffer-depth-indicate-mode 1)
(tooltip-mode -1)
(global-visual-line-mode -1)
(global-visual-wrap-prefix-mode -1)
(winner-mode 1)
(auto-save-visited-mode 1)

;; Add bindings for the find-library command
(find-function-mode 1)

;; disable gpm-mouse-mode, as well my emacs is compiled without
;; gpm support.
(gpm-mouse-mode -1)

;; The next is for disable OSC 8 hyperlinks in man.
;; Emacs 32 manages them but not emacs 31
(setenv "GROFF_NO_SGR" "1")

;; TODO a function for read-only-mode-hook.
;; Since I put this mode in view-mode and I set view-mode to emacs state.
;; when I quit read-only-mode the buffer stays in emacs-state…
;; What I would like, is to restore the previous state of the buffer…
;; or perhaps decide what state apply based on the major mode.
;; Also fix the case for buffer already in read-only-mode when emacs
;; is started. For now that doesn't work. These buffers remain in
;; evil-normal-state.
(setq-default tab-width 4
              indent-tabs-mode nil
              tab-always-indent 'complete
              tab-first-completion 'word-or-paren-or-punct
              bidi-paragraph-direction 'left-to-right
              indicate-empty-lines t
              comint-scroll-to-bottom-on-input t
              comint-input-autoexpand 'input
              fill-column 72)
;; (set-input-meta-mode 'encoded) ; for terminal


;;;; general to bind keys in a convenient way.
(use-package general)
;;(general-evil-setup)
;;(general-auto-unbind-keys)
(general-create-definer prefix-c-xw :prefix "C-x w")
(general-create-definer prefix-c-xt :prefix "C-x t")
(general-unbind :states '(normal viusal motion operator) "SPC")
(general-create-definer leader-ala-vim
  :states '(normal visual motion operator insert emacs)
  :prefix "SPC"
  :non-normal-prefix "M-SPC"
  ;;:prefix-command 'leader-ala-vim-command
  :prefix-map 'leader-ala-vim-map)

(prefix-c-xw
  "f" #'find-file-at-point ;; `gf' and also `C-x C-f M-n'
  "h" #'hexl-find-file
   ;; "i" #'insert-file   ;; `:r' also `C-x i'
  "w" #'write-region      ;; visual, then :w ; also from embark `W'
  "v" #'view-file)

(general-unbind ctl-x-map
  "t"   ; unbind all "C-x t" bindings (functions for using emacs tab).
  "r g" ; insert-regsiter also bound to C-x r i
  "r x" ; copy-register also bound to C-x r s
  )
(general-unbind help-map
  "RET"
  "h"
  "g"
  "n"
  "C-a"
  "C-c"
  "C-d"
  "C-e"
  "C-f"
  "C-o"
  "C-t"
  "C-w"
  "C-\\")
(general-def :keymaps 'help-map
  "c" #'describe-char)

(prefix-c-xt
  "a" #'font-lock-fontify-buffer
  "b" #'font-lock-fontify-block
  "c" #'comment-dwim      ;; SPC cd
  "e" #'recentf-edit-list
  "i" #'indent-region
  "l" #'font-lock-mode
  "m" #'man-follow        ;; But evil-lookup bound to K is better
  "p" #'pop-tag-mark)

(defun my/switch-to-last-buffer ()
  "Switch to the most recently use other buffer than the current one.
Uses a buffer not visible in windows."
  (interactive)
  (switch-to-buffer (other-buffer (current-buffer))))

(leader-ala-vim
  ""      '(nil :wk "leader-ala-vim menu")
  "SPC"   #'execute-extended-command
  "M-SPC" #'cycle-spacing
  "TAB"   #'my/switch-to-last-buffer
  ":"     #'eval-expression
  "*"     #'duplicate-dwim
  "g"     '(:ignore t :wk "Searching")
  "g R"    #'rgrep
  "g F"    #'find-name-dired
  "g o"    #'occur
  "g M"    #'multi-occur
  "q"     '(:ignore t :wk "Quitting")
  "q q"    #'save-buffers-kill-terminal
  "q r"    #'restart-emacs
  "t"     '(:ingore t :wk "Toggling")
  "t s"    #'flyspell-mode
  "t w"    #'whitespace-mode
  "t t"    #'tooltip-mode
  "t n"    #'display-line-numbers-mode
  "t v"    #'visual-line-mode
  "t W"    #'visual-wrap-prefix-mode
  "x"     '(:ignore t :wk "Xref")
  "x d"    #'xref-find-definitions
  "x r"    #'xref-find-references
  "x b"    #'xref-go-back
  "x f"    #'xref-go-forward
  "x a"    #'xref-find-apropos
  "x R"    #'xref-find-references-and-replace)

(general-def
  "<cancel>"             #'keyboard-quit
  "<XF86Calculator>"     #'calc
  "M-RET"                #'hippie-expand
  "<f9>"                 #'compile
  "<f11>"                #'previous-error
  "<f12>"                #'next-error
  "C-x r e"              #'edit-bookmarks
  "C-x j"                #'duplicate-dwim
  "C-x k"                #'kill-current-buffer
  "C-c l"                #'dictionary-search-dwim
  "C-c d"                #'dictionary-search-dict-org
  [remap eval-last-sexp] #'pp-eval-last-sexp)

(general-def
  :keymaps 'search-map
  "m"      #'multi-occur
  "M-r"    #'isearch-backward) ; C-r is used by evil for redo

(require 'hl-line)
(my/add-hook-multi #'hl-line-mode
                   'prog-mode-hook
                   'text-mode-hook
                   'dired-mode-hook)
(leader-ala-vim "t H" #'hl-line-mode)

;; so-long-mode
(with-eval-after-load 'so-long
  (push 'text-mode so-long-target-modes)
  (push 'conf-mode so-long-target-modes)
  (push '(save-place-alist . nil) so-long-variable-overrides)
  (setf (alist-get 'buffer-read-only so-long-variable-overrides nil t) nil)
  (setf (alist-get 'truncate-lines so-long-variable-overrides nil t) nil)
  (setf (alist-get 'line-move-visual so-long-variable-overrides nil t) nil)
  (dolist (mode '(rainbow-delimiters-mode
                  highlight-indent-guides-mode
                  outline-minor-mode
                  undo-fu-session-mode
                  undo-tree-mode
                  ;;better-jumper-local-mode ;; to see
                  auto-revert-mode
                  flycheck-mode
                  flyspell-mode
                  highlight-numbers-mode
                  diff-hl-mode
                  page-break-lines-mode
                  hl-fill-column-mode))
    (add-to-list 'so-long-minor-modes mode)))

(setq so-long-threshold 5000)
(global-so-long-mode 1)

(delete-selection-mode t)
(column-number-mode t)

(defun my/ibuffer-settings-extra ()
  (general-unbind ibuffer-mode-map "M-o")
  (visual-wrap-prefix-mode -1))
(my/add-hooks 'ibuffer-mode-hook
              #'my/ibuffer-settings-extra
              #'ibuffer-auto-mode)

;;;; better dired mode
(use-package dired-subtree
  :defer t)
(setq  dired-auto-revert-buffer #'dired-directory-changed-p
       dired-ls-F-marks-symlinks t
       dired-dwim-target t
       dired-vc-rename-file t
       dired-deletion-confirmer 'y-or-n-p
       dired-recursive-deletes 'top
       dired-recursive-copies 'always
       dired-clean-confirm-killing-deleted-buffers nil
       dired-kill-when-opening-new-dired-buffer t
       dired-listing-switches "-AGlvhF --group-directories-first --time-style=long-iso"
       dired-switches-in-mode-line nil
       dired-guess-shell-alist-user '(("\\.odt\\'\\|\\.ods\\'\\|\\.docx?\\'" "libreoffice")
                                      ("\\.xlsx?\\'\\|\\.csv\\'" "libreoffice")
                                      (".*" "xdg-open")))
(defun my/dired-mode-settings ()
    (require 'dired-x)
    (require 'dired-subtree)
    (dired-omit-mode 1)
    (setq dired-x-hands-off-my-keys nil)
    (let ((map (make-sparse-keymap)))
      (multi-keymap-set
       map
       `("i" "Insert" . ,#'dired-subtree-insert)
       `("r" "Remove" . ,#'dired-subtree-remove)
       `("t" "Toggle" . ,#'dired-subtree-toggle)
       `("c" "Cycle" . ,#'dired-subtree-cycle)
       `("R" "Revert" . ,#'dired-subtree-revert)
       `("n" "Narrow" . ,#'dired-subtree-narrow)
       `("u" "Up" . ,#'dired-subtree-up)
       `("d" "Down" . ,#'dired-subtree-down)
       `("N" "Next sibbling" . ,#'dired-subtree-next-sibling)
       `("P" "Previous sibbling" . ,#'dired-subtree-previous-sibling)
       `("b" "Beginning" . ,#'dired-subtree-beginning)
       `("e" "End" . ,#'dired-subtree-end)
       `("m" "Mark subtree" . ,#'dired-subtree-mark-subtree)
       `("U" "Unmark subtree" . ,#'dired-subtree-unmark-subtree)
       `("o" "Only this file" . ,#'dired-subtree-only-this-file)
       `("O" "Only this directory" . ,#'dired-subtree-only-this-directory))
      (multi-keymap-set
       dired-mode-map
       `("C-c C-d" "dired-subtree" . ,map)
       `("i" . ,#'dired-subtree-insert))))

(add-hook 'dired-mode-hook #'my/dired-mode-settings)

(push '("[^/]\\.dired$" . dired-virtual-mode) auto-mode-alist)
;; To show only directories in dired
(fset 'dired-only-show-directories
      "*/tk")
(general-def
 :keymaps 'dired-mode-map
 ;;"^" #'dired-up-directory-same-buffer
 "C-x C-k D" #'dired-only-show-directories)

;;;; for Info-mode, with this method we can't bind "SPC"
;; So, as we want to use SPC (next-page is also bound to C-f), we use
;; 'local of general-def :keymaps keyword, evil-local-set-key is used
;; by general in this case. The binding is local to the *buffer* not for every
;; buffers with the same mode. It's why Info-mode-hook is used.

;; Priorities of map :
;; general-override-mode-map > general-override-local-mode-map > global-map
(defun leader-ala-vim-info-mode ()
  (general-def
    :keymaps 'local
    :states '(normal motion visual operator emacs)
    "SPC" leader-ala-vim-map
    "RET" #'Info-follow-nearest-node
    "l"   #'Info-history-back
    "r"   #'Info-history-forward))
(add-hook 'Info-mode-hook #'leader-ala-vim-info-mode)

;;;; global auto-revert-mode borrows from spacemacs
;; Auto refresh
(global-auto-revert-mode 1)
;; Also auto refresh dired, but be quiet about it
(setq global-auto-revert-non-file-buffers t
      auto-revert-verbose nil)
(push 'Buffer-menu-mode global-auto-revert-ignore-modes)

(push `("drafts/neomutt-" . ,#'mail-mode) auto-mode-alist)
(add-hook 'mail-mode-hook #'flyspell-mode)

;;;; Transient settings
(defvar-local transient-directory-cache
  (my/put-this-in-var "transient"))
(apply #'custom-set-variables
       (mapcar
        (lambda(it)
          (list (car it)
                (expand-file-name (cdr it) transient-directory-cache)))
        '((transient-levels-file . "levels.el")
          (transient-values-file . "values.el")
          (transient-history-file . "history.el"))))

(use-package diminish
  :commands (diminish))

(use-package dimmer
  :hook (after-init . dimmer-mode)
  :custom (dimmer-fraction 0.16)
          (dimmer-adjustment-mode :foreground))

(use-package auto-compile
  :diminish (auto-compile-mode
             auto-compile-on-load-mode
             auto-compile-on-save-mode)
  :init
  (my/add-hooks 'emacs-lisp-mode-hook
    #'auto-compile-on-load-mode
    #'auto-compile-on-save-mode))

(defvar my/mode-in-emacs-state
  '(calculator-mode
    calendar-mode
    diff-mode
    dired-mode
    finder-mode
    shortdoc-mode
    speedbar-mode
    eww-mode
    help-mode
    eshell-mode
    ;;view-mode ; doesn't work for this because it's a minor mode
    )
  "List of mode that we want to be in initial emacs-state.
To use it: (push 'a-mode my/mode-in-emacs-state)")

(defun my/set-mode-in-emacs-state ()
  (dolist (mode my/mode-in-emacs-state)
    (evil-set-initial-state mode 'emacs)))

(defun evil-ex-search-next-auto-clear-highlights ()
  (interactive)
  (evil-ex-search-next)
  (run-with-idle-timer 1 nil #'evil-ex-nohighlight))
(defun evil-ex-search-previous-auto-clear-highlights ()
  (interactive)
  (evil-ex-search-previous)
  (run-with-idle-timer 1 nil #'evil-ex-nohighlight))


(defvar keep-evil-move-cursor-back t
  "Variable to keep the setting of evil-move-cursor-back.
It is used with evil-mc package.
See the function `my/evil-mc-mode'.")

(use-package evil
  :hook ((after-init . evil-mode)
         (view-mode . evil-emacs-state)
         (evil-mode . my/set-mode-in-emacs-state))
  :custom (evil-ex-search-highlight-all t)
          (evil-ex-search-persistent-highlight nil)
          (evil-ex-search-case 'smart)
          (evil-ex-visual-char-range nil)
          (evil-want-C-u-scroll nil)
          (evil-move-cursor-back nil)
          (evil-search-module 'evil-search)
          (evil-want-Y-yank-to-eol nil)
          (evil-want-fine-undo t)
          (evil-want-C-i-jump nil)
          (evil-want-integration t)
          (evil-want-keybinding t)
          (evil-kbd-macro-suppress-motion-error t)
  :diminish (evil-mode)
  :config
    (general-def
        :keymaps 'evil-motion-state-map
        "C-a" #'evil-jump-forward ; instead of C-i
        "/"   #'evil-ex-search-forward
        "?"   #'evil-ex-search-backward
        "n"   #'evil-ex-search-next-auto-clear-highlights
        "N"   #'evil-ex-search-previous-auto-clear-highlights)

    (evil-ex-define-cmd "ls" #'ibuffer)
    (general-def "C-x C-b" #'ibuffer)
    ;; Now I use my own function, it is more error prone, but
    ;; it doesn't rely on evil-mode, and it works in emacs-state.
    ;; (leader-ala-vim :no-autolad t
    ;;   "TAB" `(,#'evil-switch-to-windows-last-buffer :wk "Last buffer"))
    (general-def
     :states 'normal
     :keymaps 'global
     "Q"     #'evil-fill-and-move
     "C-w e" #'find-file-other-window)
    (general-unbind evil-window-map
      "C-h"    ; use by which-key
      ;; "gt"  ; bindings to emacs tab functions
      ;; "gT"
      "g")    ; remove the prefix is sufficient
    (setq keep-evil-move-cursor-back evil-move-cursor-back))


;; Settings to use evil-numbers C-a and C-x in vim normal mode
;; But C-x is use by emacs, and it is convenient to keep it.
(use-package evil-numbers
  :defer t
  :init (leader-ala-vim
          "+"   #'evil-numbers/inc-at-pt
          "-"   #'evil-numbers/dec-at-pt))


(use-package evil-quickscope
  :hook (evil-mode . global-evil-quickscope-mode)
  :diminish (evil-quickscope-mode))

(use-package evil-lion
  :hook (evil-mode . evil-lion-mode))

(use-package evil-surround
  :hook (evil-mode . global-evil-surround-mode)
  :diminish (evil-surround-mode))

(use-package embrace
  :defer t
  :hook (org-mode-hook . embrace-org-mode-hook)
  :init (general-def "C-,"  #'embrace-commander)
        (leader-ala-vim "," #'embrace-commander)
  :config (require 'evil-embrace))

(use-package evil-embrace
  :defer t
  :config (evil-embrace-enable-evil-surround-integration))

(use-package evil-goggles
  :hook (evil-mode . evil-goggles-mode)
  :diminish (evil-goggles-mode)
  :custom
  (evil-goggles-pulse 'display-graphic-p)
  (evil-goggles-async-duration nil)
  (evil-goggles-blocking-duration nil))

(use-package evil-string-inflection
  :commands (evil-operator-string-inflection))

(use-package evil-matchit
  :hook (evil-mode . global-evil-matchit-mode))

(use-package evil-nerd-commenter
  :defer t
  :init
  ;;(general-def "M-;" #'comment-dwim) ;; this is the default binding.
  (leader-ala-vim
    ";"  #'evilnc-comment-operator
    "c" '(:ignore t :wk "Comments")
    "c c" #'evilnc-copy-and-comment-lines
    "c d" #'comment-dwim
    "c i" #'evilnc-comment-or-uncomment-lines
    "c l" #'evilnc-quick-comment-or-uncomment-to-the-line
    "c p" #'evilnc-comment-or-uncomment-paragraphs
    "c r" #'comment-or-uncomment-region
    "c v" #'evilnc-toggle-invert-comment-line-by-line))

(use-package nocomments-mode
  :defer t
  :init (leader-ala-vim "c n" #'nocomments-mode))

(use-package evil-visualstar
  :defer t
  :hook (after-init . global-evil-visualstar-mode)
  :custom (evil-visualstar/persistent t))

(use-package evil-org
  :defer t
  :hook (org-mode . evil-org-mode))

(use-package which-key
  :custom (which-key-sort-order 'which-key-key-order-alpha)
          (which-key-idle-delay 0.6)
  :diminish (which-key-mode)
  :hook (after-init . which-key-mode)
  :init (general-unbind help-map "C-h")
        (general-unbind esc-map "C-h")
  :config (which-key-add-key-based-replacements
            "C-x r" "Reg+Rect+Bmk"
            "C-x n" "Narrowing"
            "C-x a" "Abbrevs"
            "C-x RET" "Coding Syst."
            "C-x 8" "Insert UTF8"
            "C-x 4" "Other window"
            "C-x 5" "Other frame"
            "C-x p" "Project"
            "C-x x" "Buffer various"
            "C-x X" "Edebug"
            "C-x C-a" "Edebug"
            "M-s" "Searching"
            "M-s h" "Highlight"
            "M-g" "Goto…"))

(use-package goto-chg
  :defer t
  :general ("M-g M-g"  #'goto-last-change)
           ("M-g M-h"  #'goto-last-change-reverse))

(use-package expand-region
  :defer t
  :init (general-def "C-="  #'er/expand-region)
        (leader-ala-vim "$" #'er/expand-region))

(use-package hydra
  :commands (defhydra))

;; Addon to avy from:
;; https://karthinks.com/software/avy-can-do-anything/

(defun avy-action-kill-whole-line (pt)
  (save-excursion
    (goto-char pt)
    (kill-whole-line))
  (select-window
   (cdr
    (ring-ref avy-ring 0)))
  t)


(defun avy-action-copy-whole-line (pt)
  (save-excursion
    (goto-char pt)
    (cl-destructuring-bind (start . end)
        (bounds-of-thing-at-point 'line)
      (copy-region-as-kill start end)))
  (select-window
   (cdr
    (ring-ref avy-ring 0)))
  t)

(defun avy-action-yank-whole-line (pt)
  (avy-action-copy-whole-line pt)
  (save-excursion (yank))
  t)


(defun avy-action-teleport-whole-line (pt)
    (avy-action-kill-whole-line pt)
    (save-excursion (yank)) t)

(use-package avy
  :defer t
  :init (general-def "M-j" #'avy-goto-char-timer)
        (general-def 'isearch-mode-map "M-j" 'avy-isearch)
  :custom (avy-timeout-seconds 1.3)
  :config (avy-setup-default)

  (setf (alist-get ?k avy-dispatch-alist) 'avy-action-kill-stay
        (alist-get ?K avy-dispatch-alist) 'avy-action-kill-whole-line
        (alist-get ?y avy-dispatch-alist) 'avy-action-yank
        (alist-get ?w avy-dispatch-alist) 'avy-action-copy
        (alist-get ?W avy-dispatch-alist) 'avy-action-copy-whole-line
        (alist-get ?Y avy-dispatch-alist) 'avy-action-yank-whole-line
        (alist-get ?t avy-dispatch-alist) 'avy-action-teleport
        (alist-get ?T avy-dispatch-alist) 'avy-action-teleport-whole-line))

;; Useless because the minor is not activated, as well that changes
;; only fFtT operators. I setup some bindings with my leader-ala-vim
(use-package evil-avy
  :defer t
  :init
    (leader-ala-vim
      "a"   '(:ignore t :wk "Avy")
      "a a"  #'avy-goto-char-timer
      ;;"a c"  #'avy-goto-char
      "a c"  #'avy-goto-char-2
      "a e"  #'evil-avy-mode
      "a l"  #'avy-goto-line
      "a r"  #'avy-resume
      ;;"a s"  #'avy-goto-subword-1
      ;;"a 0"  #'avy-goto-word-0
      "a w"  #'avy-goto-word-1))

(use-package casual-suite
  :defer t
  :custom (ediff-window-setup-function 'ediff-setup-windows-plain)
          (ediff-split-window-function 'split-window-horizontally)

  :init
  (general-def :keymaps 'calc-mode-map "C-o" #'casual-calc-tmenu)
  (general-def :keymaps 'dired-mode-map "C-o" #'casual-dired-tmenu)
  (general-def :keymaps 'isearch-mode-map "C-o" #'casual-isearch-tmenu)
  (general-def :keymaps 'ibuffer-mode-map "C-o" #'casual-ibuffer-tmenu)
  (general-def :keymaps 'ibuffer-mode-map "F" #'casual-ibuffer-filter-tmenu)
  (general-def :keymaps 'ibuffer-mode-map "s" #'casual-ibuffer-sortby-tmenu)
  (general-def :keymaps 'Info-mode-map "C-c C-o" #'casual-info-tmenu)
  (general-def "M-g M-o" #'casual-avy-tmenu)
  (general-def :keymaps 'reb-mode-map "C-o" #'casual-re-builder-tmenu)
  (general-def :keymaps 'reb-lisp-mode-map "C-o" #'casual-re-builder-tmenu)
  (general-def :keymaps 'bookmark-bmenu-mode-map "C-o" #'casual-bookmarks-tmenu)
  (general-def :keymaps 'emacs-lisp-mode-map "C-c C-o" #'casual-elisp-tmenu)
  (general-def :keymaps 'compilation-mode-map "C-o" #'casual-compile-tmenu)
  (general-def :keymaps 'grep-mode-map "C-o" #'casual-compile-tmenu)
  (general-def :keymaps 'help-mode-map "C-o" #'causal-help-tmenu)
  (general-def :keymaps 'prog-mode-map "C-c o" #'casual-ispell-tmenu)
  (general-def :keymaps 'text-mode-map "C-c o" #'casual-ispell-tmenu)
  (general-def :keymaps 'bibtex-mode-map "C-c o" #'casual-ispell-tmenu)
  (general-def :keymaps 'conf-mode-map "C-c o" #'casual-ispell-tmenu)
  (general-def :keymaps 'makefile-mode-map "C-c C-o" #'casual-make-tmenu)
  (general-def :keymaps 'Man-mode-map "C-c C-o" #'casual-man-tmenu)
  (general-def
    :keymaps 'eshell-mode-map
    :states '(insert emacs)
    "C-o" #'casual-eshell-tmenu)
  (leader-ala-vim
    "C-o" #'casual-editkit-main-tmenu
    "a m" #'casual-avy-tmenu)
  (with-eval-after-load 'ediff
    (progn
      (casual-ediff-install)
      (add-hook 'ediff-keymap-setup-hook
                (lambda ()
                    (keymap-set ediff-mode-map "C-o" #'casual-ediff-tmenu))))))

(use-package eww
  :commands (browse-url eww-browse-url)
  :init (general-def "C-c u" #'browse-url-at-point) ;; also gx in evil normal-state
  :config (require 'casual-eww)
          (general-def
            :keymaps 'eww-mode-map
            "C-o" #'casual-eww-tmenu))

(use-package ace-window
  :defer t
  :init (general-def "M-o" #'ace-window)
        (leader-ala-vim "a o" #'ace-window))

(use-package ace-link
  :defer t
  :init (ace-link-setup-default)
        (leader-ala-vim "a L" #'ace-link))

;; vertico + consult + embark + marginalia + orderless + prescient…
;; Initial configuration comes from: https://blog.sumtypeofway.com/posts/emacs-config.html
(use-package vertico
  :hook (after-init . vertico-mode)
  :custom (vertico-count 15)
          (vertico-resize nil)
  :general (:keymaps 'vertico-map
            :no-autoload t
            "C-'"        #'vertico-quick-exit
            ;; "<return>"   #'exit-minibuffer
            ;; "C-m"        #'vertico-insert
            ;; "C-c SPC"    #'vertico-quick-exit
            "C-c SPC"    #'vertico-insert
            "C-p"        #'vertico-previous-group
            "C-n"        #'vertico-next-group
            "DEL"        #'vertico-directory-delete-char))

(use-package prescient
  :hook (after-init . prescient-persist-mode))

(use-package vertico-prescient
  :hook (vertico-mode . vertico-prescient-mode))

;; Configuration from consult wiki:
;; https://github.com/minad/consult/wiki
(use-package orderless
  :config
  (defun +orderless--consult-suffix ()
    "Regexp which matches the end of string with Consult tofu support."
    (if (boundp 'consult--tofu-regexp)
        (concat consult--tofu-regexp "*\\'")
      "\\'"))

  ;; Recognizes the following patterns:
  ;; * .ext (file extension)
  ;; * regexp$ (regexp matching at end)
  (defun +orderless-consult-dispatch (word _index _total)
    (cond
     ;; Ensure that $ works with Consult commands, which add disambiguation suffixes
     ((string-suffix-p "$" word)
      `(orderless-regexp . ,(concat (substring word 0 -1) (+orderless--consult-suffix))))
     ;; File extensions
     ((and (or minibuffer-completing-file-name
               (derived-mode-p 'eshell-mode))
           (string-match-p "\\`\\.." word))
      `(orderless-regexp . ,(concat "\\." (substring word 1) (+orderless--consult-suffix))))))

  ;; Define orderless style with initialism by default
  (orderless-define-completion-style +orderless-with-initialism
    (orderless-matching-styles '(orderless-initialism orderless-literal orderless-regexp)))

  ;; Certain dynamic completion tables (completion-table-dynamic) do not work
  ;; properly with orderless. One can add basic as a fallback.  Basic will only
  ;; be used when orderless fails, which happens only for these special
  ;; tables. Also note that you may want to configure special styles for special
  ;; completion categories, e.g., partial-completion for files.
  (setq completion-styles '(substring orderless basic)
        completion-category-defaults nil
        ;;; Enable partial-completion for files.
        ;;; Either give orderless precedence or partial-completion.
        ;;; Note that completion-category-overrides is not really an override,
        ;;; but rather prepended to the default completion-styles.
        ;; completion-category-overrides '((file (styles orderless partial-completion))) ;; orderless is tried first
        completion-category-overrides '((file (styles partial-completion)) ;; partial-completion is tried first
                                        ;; enable initialism by default for symbols
                                        (command (styles +orderless-with-initialism))
                                        (variable (styles +orderless-with-initialism))
                                        (symbol (styles +orderless-with-initialism)))
       ;; orderless-component-separator #'orderless-escapable-split-on-space ;; allow escaping space with backslash!
        orderless-style-dispatchers (list #'+orderless-consult-dispatch
                                          #'orderless-kwd-dispatch
                                          #'orderless-affix-dispatch)))

(defun consult--orderless-regexp-compiler (input type &rest _config)
  (setq input (cdr (orderless-compile input)))
  (cons
   (mapcar (lambda (r) (consult--convert-regexp r type)) input)
   (lambda (str) (orderless--highlight input t str))))

(defun immediate-which-key-for-narrow (fun &rest args)
  (let* ((refresh t)
         (timer (and consult-narrow-key
                     (memq :narrow args)
                     (run-at-time 0.05 0.05
                                  #'(lambda ()
                                      (if (eq last-input-event (elt consult-narrow-key 0))
                                          (when refresh
                                            (setq refresh nil)
                                            (which-key--update))
                                        (setq refresh t)))))))
    (unwind-protect
        (apply fun args)
      (when timer
        (cancel-timer timer)))))

(use-package consult
  :custom (completion-in-region-function #'consult-completion-in-region)
          (xref-show-xrefs-function #'consult-xref)
          (xref-show-definitions-function #'consult-xref)
          ;;(consult-project-function #'(lambda (_) (locate-dominating-file "." ".git")))
          (consult-preview-key '(:debounce 1 any))

  :config (general-def
          "C-x b"    #'consult-buffer
          "C-x 4 b"  #'consult-buffer-other-window
          "C-x 5 b"  #'consult-buffer-other-frame
          "C-x r b"  #'consult-bookmark
          "C-x C-f"  #'find-file
          "C-c m"    #'consult-imenu
          "C-c x"    #'consult-mode-command
          "M-y"      #'consult-yank-pop
          [remap repeat-complex-command] #'consult-complex-command)
        (general-def
          :states  'normal
          :keymaps 'global
          "C-w b"  #'consult-buffer-other-window)
        (general-def
          :keymaps 'minibuffer-local-map
          "M-s"    #'consult-history
          "M-r"    #'consult-history)
        (general-def ;; "M-s" prefix
          :keymaps 'search-map
          "e"    #'consult-isearch-history
          "l"    #'consult-line
          "L"    #'consult-line-multi
          "M-i"  #'consult-info
          "M-f"  #'consult-find
          "M-g"  #'consult-ripgrep)
        (general-def ;; "M-g" prefix
          :keymaps 'goto-map
          "M-l"  #'consult-goto-line
          "M-m"  #'consult-mark)
        (general-def ;; "C-x p" prefix
          :keymaps 'project-prefix-map
          "i"  #'consult-imenu-multi
          "g"  #'consult-ripgrep
          "b"  #'consult-project-buffer)
        (general-def
          :keymaps 'isearch-mode-map
          "M-s e"  #'consult-isearch-history
          "M-l"    #'consult-line)
        (prefix-c-xt "r"  #'consult-recent-file)
        (leader-ala-vim
          "/"   #'consult-line
          "g c" #'consult-ripgrep
          "g C" #'consult-grep
          "g f" #'consult-find
          "t o" #'consult-minor-mode-menu)
        (setq xref-show-xrefs-function #'consult-xref
              xref-show-definitions-function #'consult-xref)
        (setq register-preview-delay 0.5
              register-preview-function #'consult-register-format)
        ;; to have a lower latency
        ;; (setq consult-async-input-debounce 0.05
        ;;       consult-async-input-throttle 0.1
        ;;       consult-async-refresh-delay 0.05)
        (setq consult-find-args
              (concat "find . -not ( "
                      "-path */.git* -prune "
                      "-or -path */.cache* -prune )"))
        (setq consult-narrow-key "C-+")
        (setq consult--regexp-compiler #'consult--orderless-regexp-compiler)
        ;; I use corfu for completion in region, the next setting is useless.
        ;;(setq completion-in-region-function #'consult-completion-in-region)
        (advice-add 'consult--read :around #'immediate-which-key-for-narrow))

(use-package marginalia
  :init (marginalia-mode)
  :general (:keymaps 'minibuffer-local-map
                     "M-m"  #'marginalia-cycle))

(use-package consult-dir
  :defer t
  :init (general-def "C-x C-d"  #'consult-dir)
        (general-def :keymaps 'vertico-map
          "C-x C-d"  #'consult-dir
          "C-x C-j"  #'consult-dir-jump-file))

;; Add actions to use ace-window from embark.
;; From: https://karthinks.com/software/fifteen-ways-to-use-embark/
(eval-when-compile
  (defmacro my/embark-ace-action (fn)
    `(defun ,(intern (concat "my/embark-ace-" (symbol-name fn))) ()
       (interactive)
       (with-demoted-errors "%s"
         (require 'ace-window)
         (let ((aw-dispatch-always t))
           (aw-switch-to-window (aw-select nil))
           (call-interactively (symbol-function ',fn)))))))

(defun su-find-file (file)
  "Open FILE as root."
  (interactive "FOpen file as root: ")
  (when (file-writable-p file)
    (user-error "File is user writeable, aborting su"))
  (find-file (if (file-remote-p file)
                 (concat "/" (file-remote-p file 'method) ":"
                         (file-remote-p file 'user) "@" (file-remote-p file 'host)
                         "|su:root@"
                         (file-remote-p file 'host) ":" (file-remote-p file 'localname))
               (concat "/su:root@localhost:" file))))

;; Use which key to show the embark's actions.
;; From: https://github.com/oantolin/embark/wiki/Additional-Configuration#use-which-key-like-a-key-menu-prompt
(defun embark-which-key-indicator ()
  "An embark indicator that displays keymaps using which-key.
The which-key help message will show the type and value of the
current target followed by an ellipsis if there are further
targets."
  (lambda (&optional keymap targets prefix)
    (if (null keymap)
        (which-key--hide-popup-ignore-command)
      (which-key--show-keymap
       (if (eq (plist-get (car targets) :type) 'embark-become)
           "Become"
         (format "Act on %s '%s'%s"
                 (plist-get (car targets) :type)
                 (embark--truncate-target (plist-get (car targets) :target))
                 (if (cdr targets) "…" "")))
       (if prefix
           (pcase (lookup-key keymap prefix 'accept-default)
             ((and (pred keymapp) km) km)
             (_ (key-binding prefix 'accept-default)))
         keymap)
       nil nil t (lambda (binding)
                   (not (string-suffix-p "-argument" (cdr binding))))))))

(defun embark-hide-which-key-indicator (fn &rest args)
  "Hide the which-key indicator immediately when using the completing-read prompter."
  (which-key--hide-popup-ignore-command)
  (let ((embark-indicators
         (remq #'embark-which-key-indicator embark-indicators)))
      (apply fn args)))

(use-package embark
  :defer t
  :custom (embark-help-key "?")
  :init
  (general-def :keymaps 'minibuffer-mode-map "C-;" #'embark-act)
  (general-def "C-c b"  #'embark-act)
  (leader-ala-vim "RET" #'embark-act)
  :config
  (require 'embark-consult)
  (general-def :keymaps 'embark-file-map     "o" (my/embark-ace-action find-file))
  (general-def :keymaps 'embark-buffer-map   "o" (my/embark-ace-action consult-buffer))
  (general-def :keymaps 'embark-bookmark-map "o" (my/embark-ace-action consult-bookmark))
  (general-def :keymaps 'help-map "B" #'embark-bindings)
  (general-def embark-file-map "C-r" #'su-find-file)
  (setq embark-indicators
        '(embark-which-key-indicator
          embark-highlight-indicator
          embark-isearch-highlight-indicator))
  (advice-add #'embark-completing-read-prompter
              :around #'embark-hide-which-key-indicator))

(use-package embark-consult
  :defer t)

(use-package avy-embark-collect
  :commands (avy-embark-collect-act avy-embark-collect-choose))

;; (defun corfu-enable-in-minibuffer ()
;;   "Enable Corfu in the minibuffer if `completion-at-point' is bound."
;;   (when (where-is-internal #'completion-at-point (list (current-local-map)))
;;     ;; (setq-local corfu-auto nil) Enable/disable auto completion
;;     (corfu-mode 1)))
;;(add-hook 'minibuffer-setup-hook #'corfu-enable-in-minibuffer)

(use-package corfu
  ;; Optional customizations
  ;; :custom
  ;; (corfu-cycle t)                ;; Enable cycling for `corfu-next/previous'
  ;; (corfu-auto t)                 ;; Enable auto completion
  ;; (corfu-separator ?\s)          ;; Orderless field separator
  ;; (corfu-quit-at-boundary nil)   ;; Never quit at completion boundary
  ;; (corfu-quit-no-match nil)      ;; Never quit, even if there is no match
  ;; (corfu-preview-current nil)    ;; Disable current candidate preview
  ;; (corfu-preselect-first nil)    ;; Disable candidate preselection
  ;; (corfu-on-exact-match nil)     ;; Configure handling of exact matches
  ;; (corfu-echo-documentation nil) ;; Disable documentation in the echo area
  ;; (corfu-scroll-margin 5)        ;; Use scroll margin

  ;; Enable Corfu only for certain modes.
  ;; :hook ((prog-mode . corfu-mode)
  ;;        (shell-mode . corfu-mode)
  ;;        (eshell-mode . corfu-mode))

  ;; Recommended: Enable Corfu globally.
  ;; This is recommended since Dabbrev can be used globally (M-/).
  ;; See also `corfu-excluded-modes'.
  ;; :hook (minibuffer-setup-hook . corfu-enable-in-minibuffer)
  ;; :init
  ;; (global-corfu-mode))
  :hook (after-init . global-corfu-mode)
  :config (require 'kind-icon)
          (push #'kind-icon-margin-formatter corfu-margin-formatters))

;;  ** need to change the corfu--state-vars to corfu--initial-state in corfu-prescient
(use-package corfu-prescient
  :hook (corfu-mode . corfu-prescient-mode))
  ;; :config (corfu-prescient-mode))

(use-package kind-icon
  :defer t
  :custom (kind-icon-default-face 'corfu-default) ; to compute blended backgrounds correctly
          (kind-icon-default-style
           '(:padding 0 :stroke 0 :margin 0 :radius 0 :height 0.7 :scale 1.0)))
  ;; :config (push #'kind-icon-margin-formatter corfu-margin-formatters))

;; (defun dabbrev-completion-all-buffers ()
;;       "dabbrev-completion in *all* buffers"
;;     (interactive)
;;     (let ((current-prefix-arg '(16))) ; c-u c-u
;;       (call-interactively #'dabbrev-completion)))

;; Since I use cape, I can replace #'dabbrev-completion-all-buffers
;; with #'cape-dabbrev. As well I don't use it…
(use-package dabbrev
  :defer t
  :general
  (;; "M-³"   #'dabbrev-completion-all-buffers
   ;; "s-³"   #'dabbrev-completion-all-buffers
   ;; "M-&"   #'dabbrev-completion-all-buffers
   ;; Swap M-/ and C-M-/
   "M-/"   #'dabbrev-completion
   "C-M-/" #'dabbrev-expand) ;; dabbrev-expand is also provide by C-p in evil-insert-state
  ;; Other useful Dabbrev configurations.
  :custom
  (dabbrev-case-replace nil)
  (dabbrev-ignored-buffer-regexps '("\\.\\(?:pdf\\|jpe?g\\|png\\)\\'")))

;;;; Fonctions for completion-at-point-functions hook provide
;;   by the cape package.
;; cape-dabbrev
;; cape-file
;; cape-history
;; cape-keyword
;; cape-elisp-symbol
;; cape-abbrev
;; cape-dict
;; cape-line

(defun my/cape-prog-mode ()
  (add-hook 'completion-at-point-functions #'cape-keyword 0 'local))

(defun my/cape-elisp-mode ()
  (add-hook 'completion-at-point-functions #'cape-elisp-symbol 0 'local))

(defun my/cape-text-mode ()
  (add-hook 'completion-at-point-functions #'cape-dict 0 'local))

(use-package cape
  :hook ((prog-mode . my/cape-prog-mode)
         (text-mode . my/cape-text-mode)
         (emacs-lisp-mode . my/cape-elisp-mode))

  :general ("M-²"  #'cape-dabbrev
            "s-²"  #'cape-dabbrev)

  :init (my/add-hooks 'completion-at-point-functions
                       #'cape-file
                       #'cape-dabbrev))

(use-package symbol-overlay
  :defer t
  :init (leader-ala-vim
             "j"  '(:ignore t :wk "Symbol overlay")
             "j c" `(,#'symbol-overlay-remove-all :wk "clear overlay")
             "j j" #'symbol-overlay-put))
             ;; "j f" #'symbol-overlay-jump-first
             ;; "j h" #'symbol-overlay-put
             ;; "j l" #'symbol-overlay-jump-last
             ;; "j m" #'symbol-overlay-mode
             ;; "j n" #'symbol-overlay-jump-next
             ;; "j p" #'symbol-overlay-jump-prev
             ;; "j r" `(,#'symbol-overlay-remove-all :wk "clear overlay")))


(use-package casual-symbol-overlay
  :init (leader-ala-vim
          "j o" #'casual-symbol-overlay-tmenu)
        (general-def
          :keymaps 'symbol-overlay-map
          "C-o" #'casual-symbol-overlay-tmenu))

(leader-ala-vim "t d" #'ispell-change-dictionary)

;; I feel flyspell-correct is better.
(use-package consult-flyspell
  :defer t
  :init (setq consult-flyspell-correct-function (lambda () (flyspell-correct-at-point) (consult-flyspell)))
        (leader-ala-vim "=" #'consult-flyspell))

(use-package flyspell-correct
  :defer t
  :init (leader-ala-vim "." #'flyspell-correct-wrapper))

;; Install an advice when setup the doom modeline to try
;; to always have the same information.
(use-package doom-modeline
  :hook (after-init . doom-modeline-mode)
  :custom (doom-modeline-minor-modes t)
          (doom-modeline-battery nil)
          (doom-modeline-irc nil)
          (doom-modeline-gnus nil)
          (doom-modeline-unicode-fallback t)
          (doom-modeline-window-width-limit 81)
          (doom-modeline-bar-width 10)
          (doom-modeline-hud t)
          (doom-modeline-workspace-name t)
  :config
  (require 'doom-modeline-core)
  (require 'doom-modeline-segments)
  (doom-modeline-def-modeline 'my/info
    '(bar workspace-name window-number modals buffer-info info-nodes buffer-position parrot selection-info)
    '(misc-info buffer-encoding major-mode))
  (defun doom-modeline-set-my/info-modeline ()
    "Set info mode-line."
    (doom-modeline-set-modeline 'my/info))

  (doom-modeline-def-modeline 'my/package
    '(bar workspace-name window-number modals package)
    '(misc-info major-mode process))
  (defun doom-modeline-set-my/package-modeline ()
    "Set package mode-line."
    (doom-modeline-set-modeline 'my/package))

  (doom-modeline-def-modeline 'my/project
    '(bar workspace-name window-number modals buffer-default-directory)
    '(misc-info debug minor-modes input-method major-mode process))
  (defun doom-modeline-set-my/project-modeline ()
      "Set project modeline"
    (doom-modeline-set-modeline 'my/project))

  (defsubst my/replace-hook (hook from to)
    (remove-hook hook from)
    (add-hook hook to))

  (defun my/modeline-advice ()
    (progn
      (my/replace-hook
       'package-menu-mode-hook
       #'doom-modeline-set-package-modeline
       #'doom-modeline-set-my/package-modeline)

      (my/replace-hook
       'Info-mode-hook
       #'doom-modeline-set-info-modeline
       #'doom-modeline-set-my/info-modeline)

      (my/replace-hook
       'dired-mode-hook
       #'doom-modeline-set-project-modeline
       #'doom-modeline-set-my/project-modeline)
      ;; remove flycheck status. flycheck already show its status
      ;; it is useless to add one.
      (remove-hook 'flycheck-status-changed-functions
                   #'doom-modeline-update-flycheck)
      (remove-hook 'window-state-change-functions
                   #'doom-modeline-update-flycheck)
      ;; make the same for flymake which I don't use for now
      (remove-hook 'window-state-change-functions
                   #'doom-modeline-update-flymake)
      (advice-remove 'flymake--handle-report
                     #'doom-modeline--flymake-report)
      (setq flymake-mode-line-format
            '(" "
              flymake-mode-line-title
              flymake-mode-line-exception
              flymake-mode-line-counters))))

  ;; Turn around for not truncating the mode-line
  ;;(set-face-attribute 'mode-line nil :font "DejaVu Sans 14")
  (set-face-attribute 'mode-line nil :font "Noto Sans 18")
  ;; (set-face-attribute 'mode-line-active nil :family "Noto Sans" :height 0.8) ;; that make emacs hang!
  ;; (set-face-attribute 'mode-line-inactive nil :family "Noto Sans" :height 0.8)
  (advice-add #'doom-modeline-mode :after #'my/modeline-advice))

(use-package anzu
  :diminish (anzu-mode)
  :hook (after-init . global-anzu-mode))

(defun my/evil-anzu-load ()
  (require 'evil-anzu))

(use-package evil-anzu
  :hook (evil-mode . my/evil-anzu-load))

(defun my/all-the-icons-load ()
  (require 'all-the-icons))

(use-package all-the-icons
  :hook (after-init . my/all-the-icons-load))

(use-package all-the-icons-dired
  :diminish (all-the-icons-dired-mode)
  :hook (dired-mode . all-the-icons-dired-mode))

(use-package all-the-icons-ibuffer
  :hook (ibuffer-mode . all-the-icons-ibuffer-mode))

(use-package all-the-icons-completion
  :config (all-the-icons-completion-mode 1)
  :hook (marginalia-mode . all-the-icons-completion-marginalia-setup))

(use-package iedit
  :defer t
  :general ("C-;"  #'iedit-mode)
  :config (require 'evil-iedit-state))

(use-package evil-iedit-state
  :defer t)

;; multiple-cursors for evil
;; see also https://github.com/fgallina/region-bindings-mode
;; to activate bindings when a region is selected
;; use `gr` prefix in normal mode to access mc functionalities.
;; C-n / C-p are used for creating cursors, and M-n / M-p are used for
;; cycling through cursors. The commands that create cursors wrap around;
;; but, the ones that cycle them do not. To skip creating a cursor forward
;; use grn and backward grp. Finally use gru to “undo” the last
;; added cursor, and grq to remove all cursors.

(defun my/evil-mc-mode ()
  "Toogle the evil-mc-mode and try to keep the value of evil-move-cursor-back.
The option evil-move-cursor-back has to be true for evil-mc
to work properly."
  (interactive)
  (setq evil-move-cursor-back
        (if (and (boundp 'evil-mc-mode) evil-mc-mode)
            keep-evil-move-cursor-back
          t))
  (evil-mc-mode 'toggle))

(use-package evil-mc
  :defer t
  :init
  (leader-ala-vim
    "t m" #'my/evil-mc-mode)
  (general-def
    :keymaps 'evil-mc-key-map
    :states '(normal visual)
    "C-t" #'pop-tag-mark) ; want to keep pop tag
  (general-def
    :states '(normal visual)
    "g r" '(:ignore t :wk "Evil mc"))
  :config
  (which-key-add-key-based-replacements
    "g r m" "Make all cursors"
    "g r u" "Undo last added"
    "g r q" "Undo all cursors"
    "g r s" "Pause cursors"
    "g r r" "Resume cursors"
    "g r f" "Make, goto first"
    "g r l" "Make, goto last"
    "g r h" "Make cursor here"
    "g r j" "Make, mv. next line"
    "g r k" "Make, mv prev. line"
    "g r N" "Skip, goto next"
    "g r P" "Skip, goto prev."
    "g r n" "Skip, goto next match"
    "g r p" "Skip, goto prev. match"
    "g r I" "Make at visual sel. beg."
    "g r A" "Make at visual sel. end"))

(use-package undo-tree
  :hook (after-init . global-undo-tree-mode)
  :diminish (undo-tree-mode)
  :custom (evil-undo-system 'undo-tree)
          (undo-tree-enable-undo-in-region t)
          (undo-tree-auto-save-history nil)
          (undo-tree-history-directory-alist
           `(("." . ,(my/put-this-in-var "undo-tree/"))))
  :init (leader-ala-vim "_" #'undo-tree-visualize))

(use-package undo-fu-session
  :commands (undo-fu-session-global-mode)
  :diminish (undo-fu-session)
  :custom (undo-fu-session-directory
           (my/put-this-in-var "undo-fu-session"))
  :init (undo-fu-session-global-mode))

;; Folding. There are two possibilities.
;; Use:
;; - hideshow: M-x hs-minor-mode
;; - evil-vimish-fold: M-x evil-vimish-fold-mode
;; Folding is also possible in ouline-mode, org-mode and
;; hide-ifdef-mode (these are built in emacs).
;; Hideshow is built in emacs, so it is my preference.

;; Manual definition of folds ala vim..
(use-package evil-vimish-fold
  :commands (evil-vimish-fold-mode))

;; Choose a folding method
(defun myfold/set-folding-method (fold-method)
  "Set folding method to `fold-method'."
  (let ((inhibit-message t))
    (dolist (m '(hs-minor-mode evil-vimish-fold-mode))
      (funcall m -1)))
  (cl-case fold-method
    (hideshow (hs-minor-mode))
    (vimish  (evil-vimish-fold-mode))
    (none nil)))

(defun myfold/choose-folding-method (fold-method)
  "Choose a folding method among `hideshow', `vimish' or `none'."
  (interactive
    (let ((candidate
           (completing-read
            "Folding method: "
            '(hideshow vimish none))))
      `(,candidate)))
  (myfold/set-folding-method (intern fold-method)))

(leader-ala-vim
  "t f" `(,#'myfold/choose-folding-method :wk "Choose folding method"))

(use-package openwith
  :hook (after-init . openwith-mode)
  :custom (openwith-confirm-invocation t)
          (openwith-associations
           '(("\\.\\(mp3\\|flac\\|ogg\\|aac\\)\\'" "mpv" (file))
             ("\\.\\(?:mpe?g\\|avi\\|wmv\\|mkv\\|mp4\\|webm\\|ogv\\)\\'" "mpv" (file))
             ("\\.\\(od[sgtbfm]\\|st[icwd]\\|sx[gmdiwc]\\|ot[sgtp]\\|docx?\\|rtf\\|xl[sw]\\|pp[ts]\\)\\'" "libreoffice" nil))))

(use-package magit
  :defer t
  :init (leader-ala-vim
          "m" '(:ignore t :wk "Magit")
          "m m" #'magit
          "m d" #'magit-file-dispatch))

(use-package consult-git-log-grep
  :defer t
  :init (leader-ala-vim "m g"  #'consult-git-log-grep))

(use-package consult-ls-git
  :defer t
  :init (leader-ala-vim "m f" #'consult-ls-git))

(use-package deadgrep
  :defer t
  :init (leader-ala-vim "g d" #'deadgrep)
        (push 'deadgrep-mode my/mode-in-emacs-state))

(use-package rg
  :defer t
  :init (leader-ala-vim "g g" #'rg-dwim)
        (push 'rg-mode my/mode-in-emacs-state)
  :custom (rg-keymap-prefix ["C-c x"])
          (rg-ignore-case [smart])
          (rg-use-transient-menu t)
  :config (rg-enable-menu))

;; the builtin edit mode for grep buffer seems less featureful.
;; I keep wgrep.
(use-package wgrep
  :config (general-def
            :keymaps 'wgrep-mode-map
            "C-c C-a" #'wgrep-save-all-buffer))

(use-package visual-regexp
  :defer t
  :init (leader-ala-vim "?" #'vr/query-replace
                        "!" #'vr/replace)
        (general-def "C-c r" #'vr/replace
                     "C-c q" #'vr/query-replace))

(use-package helpful
  :defer t
  :general (:keymaps 'help-map
                     "C" #'helpful-command
                     "f" #'helpful-callable
                     "k" #'helpful-key
                     "o" #'helpful-symbol
                     "v" #'helpful-variable)
  :init
  (leader-ala-vim
    "h"  '(:ignore t :wk "Help")
    "h k" #'helpful-key
    "h f" #'helpful-callable
    "h v" #'helpful-variable
    "h p" #'helpful-at-point
    "h c" #'helpful-command
    "h d" #'shortdoc-display-group
    "h o" #'describe-symbol)
  :config
  (general-def
    :keymaps 'helpful-mode-map
    :states '(normal emacs)
    "c" #'help-customise
    "q" #'quit-window
    "i" #'help-goto-info
    "s" #'help-view-source))


;;;; additionnal actions for avy
(defun avy-action-embark (pt)
  (unwind-protect
      (save-excursion
        (goto-char pt)
        (embark-act))
    (select-window
     (cdr (ring-ref avy-ring 0))))
  t)

(defun avy-action-helpful (pt)
  (save-excursion
    (goto-char pt)
    (helpful-at-point))
  (select-window
   (cdr (ring-ref avy-ring 0)))
  t)

(defun dictionary-search-dwim (&optional arg)
  "Search for definition of word at point. If region is active,
search for contents of region instead. If called with a prefix
argument, query for word to search."
  (interactive "P")
  (if arg
      (dictionary-search nil)
    (if (use-region-p)
        (dictionary-search (buffer-substring-no-properties
                            (region-beginning)
                            (region-end)))
      (if (thing-at-point 'word)
          (dictionary-lookup-definition)
        (dictionary-search-dwim '(4))))))

(defun dictionary-search-dict-org (&optional arg)
  (interactive "P")
  (let ((old-value (if (boundp 'dictionary-server) dictionary-server nil)))
    (setq dictionary-server "dict.org")
    (dictionary-search-dwim arg)
    (setq dictionary-server old-value)))

(defun avy-action-lookup-dictionnary (pt)
  (save-excursion
    (goto-char pt)
    (dictionary-search-dwim))
  (select-window
   (cdr (ring-ref avy-ring 0)))
  t)

(with-eval-after-load 'avy
  (setf (alist-get ?. avy-dispatch-alist) #'avy-action-embark)
  (setf (alist-get ?H avy-dispatch-alist) #'avy-action-helpful)
  (setf (alist-get ?= avy-dispatch-alist) #'avy-action-lookup-dictionnary))

(use-package paren
  :config (show-paren-mode)
  :custom (show-paren-style 'parenthesis))

(use-package project
  :custom (project-buffers-viewer 'project-list-buffers-ibuffer)
          (project-kill-buffers-display-buffer-list t))

(use-package treemacs-all-the-icons
  :defer t)
(use-package treemacs-evil
  :defer t)
(use-package treemacs-magit
  :defer t)
(use-package project-treemacs
  :defer t)
(use-package treemacs
  :commands (treemacs)
  :custom (treemacs-width 40)
          (treemacs-indentation 1)
          (treemacs-persist-file (my/put-this-in-var "treemacs-persist"))
  :init (prefix-c-xt "t" #'treemacs)
  :config (require 'treemacs-all-the-icons)
          (require 'treemacs-evil)
          (require 'treemacs-magit)
          (require 'project-treemacs))


(use-package consult-project-extra
  :defer t
  :custom (consult-project-function #'consult-project-extra-project-fn)
  :init (general-def
          :keymaps 'project-prefix-map
          "f" #'consult-project-extra-find
          "w" #'consult-project-extra-find-other-window))

(use-package fill-column-indicator
  :defer t
  ;;:commands (fci-mode)     ;; managed by general.el
  :init (prefix-c-xt "C-f" #'fci-mode))

(use-package hl-todo
  :diminish (hl-todo-mode)
  :hook ((prog-mode) . hl-todo-mode))

(use-package svg-lib
  :commands (svg-lib-tag
             svg-lib-icon
             svg-lib-icon+tag
             svg-lib-button
             svg-lib-progress-bar
             svg-lib-progress-pie
             svg-lib-date)
  :custom (svg-lib-icons-dir (my/put-this-in-var "svg-lib")))

(use-package pdf-tools
  :mode ("\\.[pP][dD][fF]\\'" . pdf-view-mode)
  :init
  (my/add-hooks
   'pdf-view-mode
   #'pdf-misc-size-indication-minor-mode-hook
   #'pdf-isearch-minor-mode
   #'pdf-misc-context-menu-minor-mode
   #'pdf-links-minor-mode
   #'pdf-cache-prefetch-minor-mode
   #'pdf-history-minor-mode-map))


;; setinngs to optimize speed up vterm from:
;; https://www.jamescherti.com/emacs-terminal-performance-vterm-eat-ansi-term-ghostel/
(defun my/speedup-vterm ()
  (setq-local fast-but-imprecise-scrolling t)
  (setq-local redisplay-skip-fontification-on-input t)
  (setq-local scroll-conservatively most-positive-fixnum)
  (setq-local auto-hscroll-mode nil)
;;  (setq-local truncate-lines t)
  (setq-local nobreak-char-display nil)
  (setq-local echo-keystrokes 0)
;;  (setq-local process-adaptive-read-buffering nil)
;;  (setq-local read-process-output-max (* 256 1024))
  (buffer-disable-undo)
  ;; (remove-hook 'pre-command-hook 'evil--jump-hook t)
  ;; (remove-hook 'post-command-hook 'evil--jump-handle-buffer-crossing t)
  (let ((inhibit-redisplay t)
        (inhibit-message t)
        (modes '(electric-pair-local-mode
                 electric-indent-local-mode
                 display-line-numbers-mode
                 display-fill-column-indicator-mode
                 hl-line-mode
                 find-function-mode
                 which-function-mode
                 ;;show-paren-local-mode
                 flymake-mode
                 ;; Third-party packages
                 ;; NOTE: Add more modes here
                 flycheck-mode
                 evil-surround-mode
                 evil-quickscope-mode
                 evil-surround-mode
                 evil-visualstar-mode
                 evil-goggles-mode
                 evil-lion-mode
                 evil-matchit-mode
                 company-mode
                 ;;corfu-mode
                 )))
    (dolist (mode modes)
      (when (and (boundp mode)
                 (symbol-value mode)
                 (fboundp mode))
        (ignore-errors
          (funcall mode -1))))))


(use-package vterm
  :defer t
  :hook (vterm-mode . my/speedup-vterm)
  :custom
  (vterm-always-compile-module  t)
  (vterm-max-scrollback 500)
  (vterm-module-cmake-args
   (concat "-DCMAKE_C_FLAGS='-O2 -march=native -mtune=native' "
           "-DCMAKE_SHARED_LINKER_FLAGS='-Wl,-O2 -Wl,--as-needed' "
           "-DUSE_SYSTEM_LIBVTERM=yes"))
   :init
   (general-def "C-c v" #'vterm)
   (push 'vterm-mode my/mode-in-emacs-state))

(use-package eshell-vterm
  :hook (eshell-mode . eshell-vterm-mode))

(use-package shell-pop
  :defer t
  :custom (shell-pop-shell-type '("eshell" "*eshell*" (lambda nil (eshell))))
          (shell-pop-universal-key "C-c e")
          (shell-pop-full-span t)
          (shell-pop-window-size 50)
          (shell-pop-per-window t)
          (shell-pop-restore-window-configuration 'window-state)
          ;; "bottom", "top", "left",  "right" or "full"
          (shell-pop-window-position "right")
  :init (general-def "C-c e" #'shell-pop))

(use-package dumb-jump
  :defer t
  :custom (dumb-jump-prefer-searcher 'rg)
  :init (general-def  "C-c j"  #'dumb-jump-go)
        (leader-ala-vim
          "d" '(:ignore t :wk "Dumb-jump")
          "d d" #'dumb-jump-go
          "d b" #'dumb-jump-back
          "d r" #'dumb-jump-find-references)
  :config (add-hook 'xref-backend-functions #'dumb-jump-xref-activate))

(defun my/sb-delete-window-or-burry-buffer ()
  (interactive)
  (if (one-window-p)
      (bury-buffer)
    (sr-speedbar-close)))

;; FIXME: it doesn't work : it doesn't kill the buffer.
;; (defun my/sb-delete-window-and-quit ()
;;   (interactive)
;;   (let ((buf (current-buffer)))
;;     (when (not (one-window-p))
;;       (sr-speedbar-close))
;;     (speedbar-set-timer nil)
;;     (kill-buffer buf)))

(defun my/sr-speedbar-hook ()
  (general-def
    :keymaps 'speedbar-mode-map
    :states '(normal motion visual operator insert emacs)
    "q" #'my/sb-delete-window-or-burry-buffer
    "Q" #'my/sb-delete-window-or-burry-buffer
    "TAB" #'speedbar-toggle-line-expansion
    "SPC" leader-ala-vim-map))

(defun my/sr-speedbar-toggle ()
  (interactive)
  (require 'sr-speedbar)
  (if (sr-speedbar-exist-p)
      (sr-speedbar-close)
    (sr-speedbar-open)))

(use-package sr-speedbar
  :defer t
  :hook (speedbar-reconfigure-keymaps . my/sr-speedbar-hook)
  :init (leader-ala-vim "t z" #'my/sr-speedbar-toggle))

(repeat-mode 1)
(setq repeat-exit-timeout 5
      repeat-exit-key "<escape>")

;;;; diminish some minor modes
(diminish 'auto-revert-mode)
(diminish 'eldoc-mode)
(diminish 'abbrev-mode)
(diminish 'repeat-mode)
(diminish 'visual-line-mode)

;;;; No disable commands
(put 'narrow-to-region 'disabled nil)
(put 'upcase-region 'disabled nil)
(put 'downcase-region 'disabled nil)
;;(put 'erase-buffer 'disabled nil)
(put 'set-goal-column 'disabled nil)
(put 'scroll-left 'disabled nil)
(put 'dired-find-alternate-file 'disabled nil)

(provide 'general-interface)
;;; general-interface.el ends here
