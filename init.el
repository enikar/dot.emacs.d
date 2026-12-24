;;; init.el --- emacs start up initialization file -*- lexical-binding: t -*-
(setq inhibit-startup-message t)
(setq inhibit-startup-echo-area-message "enikar")


;; start emacs server early
(require 'server)
(unless (server-running-p) (server-start))

(defun emacs-dir-subdirectory (name)
  (expand-file-name name user-emacs-directory))

(push (emacs-dir-subdirectory "themes") custom-theme-load-path)
(load-theme 'autumn-in-grenoble t)

;;;; Packages stuff
(setq package-user-dir (emacs-dir-subdirectory "elpa"))
(setq load-prefer-newer t)
(setq package-archives
    '(("melpa" . "https://melpa.org/packages/")
      ;; ("melpa" . "https://snapshots.melpa.org/packages/")
      ("elpa"   . "https://elpa.gnu.org/packages/")
      ("elpa-devel" . "https://elpa.gnu.org/devel/")
      ("nongnu" . "https://elpa.nongnu.org/nongnu/")))

(setq package-archive-priorities
      '(("melpa" . 3)
        ("elpa" . 2)
        ("nongnu" . 1)
        ("elpa-devel" . 1)))
;; package-pinned-packages: alist of packages which don't follow package-archive-priorities
;; none for the moment.

(set-charset-priority 'unicode)
(prefer-coding-system 'utf-8-unix)

;; remove the auto-loading of vhdl-mode…
;; (let ((vhdl-assoc (assoc "\\.vhdl?\\'" auto-mode-alist)))
;;   (setq auto-mode-alist (delete vhdl-assoc auto-mode-alist)))
(setq auto-mode-alist (rassq-delete-all 'vhdl-mode auto-mode-alist))


(defvar-local my/emacs-var-dir
  (emacs-dir-subdirectory "var"))

(defun my/put-this-in-var (name)
  (expand-file-name name my/emacs-var-dir))

(setq custom-file (make-temp-file "emacs-custom-")
      abbrev-file-name (my/put-this-in-var "abbrev_defs")
      save-abbrevs 'silently
      recentf-save-file (my/put-this-in-var "recentf")
      recentf-max-saved-items 50)


(push (emacs-dir-subdirectory "elisp/perso") load-path)

(defun my/recentf-exclude (f)
  "Predicate to exlude filename from the recent file name list"
    ;; (or (string-equal f bookmark-default-file)
    ;;     (string-equal (file-name-directory f) persp-save-dir)))
  (string-equal f bookmark-default-file))

(setq recentf-exclude  `(,#'my/recentf-exclude))

(let ((file-name-handler-alist nil))
  (require 'general-interface)
  (require 'programming)
  (require 'personal-commands)
  (require 'epilogue)
  (recentf-mode)
  (quietly-read-abbrev-file))

;;; init.el ends here
