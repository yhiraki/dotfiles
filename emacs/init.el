;;; init.el --- Emacs init file                      -*- lexical-binding: t; -*-

;; Copyright (C) 2020  yhiraki

;; Author: yhiraki <coffexpr at gmail.com>
;; Keywords: init

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;;

;;; Code:
;; custom-file (自動生成設定) の分離と早期ロード
(setq custom-file (expand-file-name "custom.el" user-emacs-directory))
(when (file-exists-p custom-file)
  (load custom-file t))

(require 'cl-lib)

(defvar my/profiler-enabled nil)
(when my/profiler-enabled
  (require 'profiler)
  (profiler-start 'cpu)
  (add-hook 'after-init-hook
            #'(lambda ()
                (profiler-report)
                (profiler-stop)))
  )

(when load-file-name
  (setq user-emacs-directory (file-name-directory load-file-name)))

(setq load-path (cons
                 (locate-user-emacs-file "elisp")
                 load-path))

(require 'package)
(setq package-archives
      '(("gnu" . "https://elpa.gnu.org/packages/")
        ("nongnu" . "https://elpa.nongnu.org/nongnu/")
        ("melpa" . "https://melpa.org/packages/")
        ))
(package-initialize)
(dolist (fn '(package-refresh-contents package-menu-execute))
  (advice-add fn :around
              (lambda (orig-fun &rest args)
                (let ((vc-handled-backends '(Git)))
                  (apply orig-fun args)))))
(unless package-archive-contents
  (package-refresh-contents))

(use-package f :ensure t)
(use-package s :ensure t)

(unless (package-installed-p 'use-package)
  (package-install 'use-package))

(defvar darwin-p (eq system-type 'darwin))
(defvar linux-p (eq system-type 'gnu/linux))
(defvar windows-p (eq system-type 'windows-nt))
(defvar wsl-p
  (let* ((ver-file "/proc/version")
         (exists? (file-exists-p ver-file)))
    (when exists?
      (with-temp-buffer
        (insert-file-contents ver-file)
        (when (string-match "WSL" (buffer-string)) t)))))

(defvar emacs28+ (version<= "28" emacs-version))

(defvar use-package-enable-imenu-support t)  ; Must be set before (require 'use-package)
(require 'use-package)

(defun my/open-file-darwin (file-or-directory)
  "Open FILE-OR-DIRECTORY in darwin."
  (shell-command (format "open %s" (shell-quote-argument file-or-directory))))

(defun my/open-file-wsl (file-or-directory)
  "Open FILE-OR-DIRECTORY in wsl."
  (shell-command (format "explorer.exe $(wslpath -w %s)" (shell-quote-argument file-or-directory))))

(defvar my/open-file-function
  (or
   (when darwin-p #'my/open-file-darwin)
   (when wsl-p #'my/open-file-wsl)))

(defun my/open-file (file-or-directory)
  "Open FILE-OR-DIRECTORY."
  (funcall my/open-file-function file-or-directory))

(defun my/open-current-dir ()
  (interactive)
  (my/open-file "."))

(defun my/find-up-directory (filename basedir)
  "Find a FILENAME in upper level directories from BASEDIR."
  (let ((dir (file-truename basedir))
        (file nil)
        (found-file nil)
        (prev-dir nil))
    (while (and dir (not (equal dir prev-dir)))
      (setq file (f-join dir filename))
      (when (file-exists-p file)
        (setq found-file file)
        (setq dir nil))
      (when (not found-file)
        (setq prev-dir dir)
        (setq dir (f-dirname dir))))
    found-file))

(defun my/dedent-string (text)
  "Remove common leading whitespace from each line in TEXT."
  (let* ((lines (split-string text "\n"))
         (non-empty-lines (seq-filter (lambda (line) (not (string-match-p "^[ \t]*$" line))) lines))
         (common-indent (if non-empty-lines
                            (apply 'min
                                   (mapcar (lambda (line)
                                             (if (string-match "^\\([ \t]*\\)" line)
                                                 (length (match-string 1 line))
                                               0))
                                           non-empty-lines))
                          0)))
    (mapconcat (lambda (line)
                 (if (string-match (format "^ \\{%d\\}" common-indent) line)
                     (replace-match "" nil nil line)
                   line))
               lines
               "\n")))

(defun my/mac-open-app-incrementally ()
  "List macOS applications using 'find', select one incrementally, and open it.
This version does not rely on mdfind (Spotlight)."
  (interactive)
  (unless (string-equal system-type "darwin")
    (error "This function is only available on macOS"))

  ;; findコマンドで代表的なパスから.appを探す
  (let* ((command "find /Applications ~/Applications /System/Applications -name \"*.app\" -maxdepth 3 2>/dev/null")
         (app-paths (split-string (shell-command-to-string command) "\n" t))
         (selected-app (completing-read "Open Application: " app-paths nil t)))

    (when selected-app
      (start-process "open-app" nil "open" selected-app)
      (message "Opening %s..." (file-name-nondirectory selected-app)))))

(use-package general :ensure t)

(use-package emacs
  :hook
  ((ansible
    yaml-mode
    emacs-lisp-mode
    rst-mode)
   . (lambda ()
       (setq indent-tabs-mode nil)))

  :custom
  (display-buffer-alist
   '(
     ;; Sidebar bottom
     ("\\*\\(quickrun\\|Org-Babel Error Output\\|Backtrace\\|xref\\)\\*"
      (display-buffer-reuse-window display-buffer-in-side-window)
      (reusable-frames)
      (side . bottom)
      (window-height . 10))
     ("\\*Org Select\\*"
      (display-buffer-reuse-window display-buffer-in-side-window)
      (reusable-frames)
      (side . bottom))
     ("\\*vterm toggle\\*"
      (display-buffer-in-side-window))

     ;; Org agenda at top
     ("\\*Agenda Commands\\*"
      (display-buffer-reuse-window display-buffer-in-direction)
      (reusable-frames)
      (direction . top))
     ("\\*Org Agenda\\*"
      (display-buffer-reuse-window display-buffer-in-direction)
      (reusable-frames)
      (direction . top)
      (window-height . 0.5))

     ;; at bottom
     ("magit: "
      (display-buffer-reuse-window display-buffer-in-direction)
      (reusable-frames)
      (direction . bottom)
      (window-height . 0.5))
     ("CAPTURE-.*"
      (display-buffer-reuse-window display-buffer-in-direction)
      (reusable-frames)
      (direction . bottom)
      (window-height . 0.5))
     ))

  :config

  ;; autosave
  (setq auto-save-timeout 10)
  (setq auto-save-interval 100)  ;; key typing count
  (setq my/auto-save-directory "~/.cache/emacs/autosaves/")
  (let ((dir my/auto-save-directory))
    (unless (file-directory-p dir)
      (make-directory dir :parents))
    (setq auto-save-file-name-transforms
          `((".*" ,dir t))))

  ;; startup
  (setq inhibit-startup-message t)

  ;; subr
  (if emacs28+
      (setq use-short-answers t)
    (fset 'yes-or-no-p 'y-or-n-p))

  ;; bell
  (setq ring-bell-function 'ignore)

  ;; scroll
  (setq scroll-conservatively 1)
  (setq scroll-margin 0)

  ;; buffer
  (setq-default tab-width 4)
  (setq-default indicate-buffer-boundaries 'left) ;; バッファの終端を表示
  (setq-default indicate-empty-lines t) ;; バッファの終端以降を可視化

  (set-language-environment "Japanese")
  ;; magitでの文字化け対策
  (prefer-coding-system 'utf-8)

  ;; Completion
  (setq completion-ignore-case t)

  ;; Frame
  (setq frame-resize-pixelwise t) ;; Pixel単位での画面サイズ変更を許可

  :bind-keymap
  ("C-s" . ctl-x-map)
  )

(use-package man
  :if (executable-find "man")
  ;; The 'nanual-entry' command locks Emacs for several seconds, which is annoying.
  :bind ("s-M" . nil)
  )

(use-package diminish :ensure t)

(use-package gcmh :ensure t
  :diminish
  :hook (after-init . gcmh-mode)
  :custom
  (gcmh-idle-delay 'auto) ; 直前の GC 時間に比例した待ちの後、アイドル中に GC する
  (gcmh-auto-idle-delay-factor 10)
  (gcmh-high-cons-threshold (* 16 1024 1024)))

(use-package abbrev
  :diminish)

(use-package server
  :hook (after-init . server-start)
  )

(use-package scroll-bar
  :config
  (scroll-bar-mode -1)
  )

(use-package pixel-scroll
  :hook (mouse-wheel-mode . pixel-scroll-mode)
  :custom
  ;; https://www.reddit.com/r/emacs/comments/8sw3r0/finally_scrolling_over_large_images_with_pixel/
  (pixel-dead-time 0)
  (pixel-resolution-fine-flag t)
  )

(use-package mwheel
  :custom
  (mouse-wheel-scroll-amount '(1)) ; one line at a time
  (mouse-wheel-progressive-speed nil) ; don't accelerate scrolling
  (mouse-wheel-follow-mouse 't) ; scroll window under mouse
  )

;; Mouse scrolling in terminal emacs
;; https://stackoverflow.com/questions/18198387/how-do-i-mouse-scroll-in-emacs-in-the-terminal-i-havent-gotten-mouse-wheel-mod
(unless (display-graphic-p)
  ;; activate mouse-based scrolling
  (xterm-mouse-mode 1)
  (global-set-key (kbd "<mouse-4>") 'scroll-down-line)
  (global-set-key (kbd "<mouse-5>") 'scroll-up-line)
  )

(use-package paren
  :config
  (show-paren-mode 1) ;; 対応する括弧を光らせる
  )

(use-package simple
  :general
  (:states
   '(normal visual insert)
   "C-q" 'universal-argument ; C-u -> C-q
  ))

(use-package midnight
  :hook (find-file . midnight-mode))

(use-package vc-hooks
  :custom
  (vc-handled-backends '(Git))
  (vc-follow-symlinks t) ; シンボリックリンクの読み込みを許可
  (large-file-warning-threshold 100000000) ; warn when opening files bigger than 100MB
  (tags-revert-without-query 1) ; TAGS ファイルを自動で再読込
  )

(use-package project
  :custom
  ;; vc-handled-backends が nil だと project-try-vc が git リポジトリを検出できず、
  ;; consult-ripgrep 等がカレントディレクトリにフォールバックしてしまう。
  ;; .git をルートマーカーとして明示することで VC 無効のままルート検出を復活させる。
  (project-vc-extra-root-markers '(".git"))
  )

(use-package autorevert
  :custom
  (auto-revert-avoid-polling t) ; 変更検知は file-notify に任せ、全バッファの定期ポーリングをしない
  :config (global-auto-revert-mode t)
  )

(use-package executable
  ;; shegang を見て自動で +x する
  :hook (after-save . executable-make-buffer-file-executable-if-script-p)
  )

(use-package cc-vars
  :custom (c-basic-offset 2)
  )

(use-package syntax
  :config
  ;; http://tarao.hatenablog.com/entry/20130304/evil_config#vim-word
  (modify-syntax-entry ?_ "w" (standard-syntax-table)) ; 単語境界をvim風に
  )

(use-package ns-win
  :if darwin-p
  :config
  (setq mac-option-modifier 'meta)
  (setq ns-use-native-fullscreen nil)

  (when (fboundp 'mac-ime-toggle)
    (add-hook 'evil-insert-state-exit-hook 'mac-ime-deactivate)
    (add-hook 'focus-in-hook 'mac-ime-deactivate))
  )

(use-package faces
  :if window-system

  :hook
  (window-setup . my/reload-font)
  (window-setup . set-apple-color-emoji)

  :config
  (defvar yhiraki-font 'cica)

  (defun my/reload-font (&optional frame)
    "reload my font settings"
    (interactive)

    ;; Osaka + Menlo
    (when (eq yhiraki-font 'osaka)
      (set-face-attribute 'default     nil :family "Menlo" :height 120)
      (set-face-attribute 'fixed-pitch nil :family "Menlo")
      (set-fontset-font nil '(#x80 . #x10ffff) (font-spec :family "Osaka"))
      (push '("Osaka" . 1.2) face-font-rescale-alist) ; 全角文字を2文字幅に揃える
      )

    ;; Cica
    (when (eq yhiraki-font 'cica)
      (set-face-attribute 'default     nil :family "Cica" :height 160)
      (set-face-attribute 'fixed-pitch nil :family "Cica")
      ;; apple color emoji
      (push '("Apple color emoji" . 0.8) face-font-rescale-alist) ; 4文字幅に揃える
      )

    ;; Jetbrains mono
    (when (eq yhiraki-font 'jetbrains-mono)
      (set-face-attribute 'default     nil :family "Jetbrains Mono" :height 140)
      (set-face-attribute 'fixed-pitch nil :family "Jetbrains Mono")
      ;; 日本語
      (set-fontset-font nil '(#x80 . #x10ffff) (font-spec :family "Osaka"))
      (push '("Osaka" . 1.2) face-font-rescale-alist) ; 全角文字を2文字幅に揃える
      ;; apple color emoji
      (push '("Apple color emoji" . 0.9) face-font-rescale-alist) ; 4文字幅に揃える
      )

    (remove-hook 'window-setup-hook #'my/reload-font)
    )

  (defun set-apple-color-emoji ()
    "set apple color emoji"
    (set-fontset-font nil '(#x1F000 . #x1FAFF) "Apple Color Emoji")
    (remove-hook 'window-setup-hook #'set-apple-color-emoji))

  ;; |あいうえお|かきくけこ|
  ;; |１２３４５|一二三四五|
  ;; |①②③④⑤|○△□☆…|
  ;; |😀😀😀😀😀|
  ;; |abcdefghij|klmnopqrst|
  ;; |1234567890|1234567890|
  )


(use-package files
  :init
  (defun my/delete-empty-file ()
    "Delete current file if empty."
    (interactive)
    (let* ((fname (buffer-file-name))
           (buf (buffer-string)))
      (when (and
             (not (s-prefix? "." (f-filename fname)))
             (string= "" buf))
        (delete-file fname))))
  :custom
  (confirm-kill-emacs nil)
  (find-file-visit-truename t)
  (require-final-newline t)
  (safe-local-variable-values '((org-log-done)))
  (trash-directory "~/.Trash")
  (backup-directory-alist '(("." . "~/.cache/emacs/backups")))
  :config
  (setq save-silently t)
  )

(use-package time-stamp
  :commands time-stamp
  :hook
  (before-save . time-stamp)
  :custom
  (time-stamp-format "%Y-%02m-%02d %02H:%02M:%02S")
  )

(use-package exec-path-from-shell :ensure t
  :if (not windows-p)
  :custom
  (exec-path-from-shell-variables
   '(
     "GOPATH"
     "MANPATH"
     "PATH"
     ))
  :config
  (exec-path-from-shell-initialize))

(use-package find-large-file :no-require
  ;; 巨大なファイルを開いたときに fundamental mode にする
  :hook (find-file . conditional-disable-modes)
  :init
  (defun conditional-disable-modes ()
    (when (> (buffer-size) (* 500 1024))  ; 500KB
      (flycheck-mode -1)
      (font-lock-mode -1)
      (fundamental-mode)
      (which-function-mode -1)
      )
    )
  )

(use-package open-junk-file :ensure t
  :custom
  (open-junk-file-format "~/.cache/junkfile/%Y/%m/%Y-%m%d-%H%M%S.")
  )

(use-package eldoc
  :diminish eldoc-mode
  :hook ((emacs-lisp-mode . eldoc-mode)
         (lisp-mode . eldoc-mode))
  )

(use-package which-key :ensure t
  :diminish which-key-mode
  :custom
  (which-key-use-C-h-commands nil)
  (which-key-allow-evil-operators t)
  :config (which-key-mode)
  )

(use-package smartparens :ensure t
  :diminish smartparens-mode
  :hook (after-init . smartparens-global-mode)

  :config
  ;; (sp-pair "\{ " " \}")
  ;; (sp-pair "\[ " " \]")

  (sp-with-modes '(lisp-mode emacs-lisp-mode lisp-interaction-mode slime-mode)
    (sp-local-pair "'" nil :actions nil)
    (sp-local-pair "`" nil :actions nil)
    )

  (sp-with-modes '(plantuml-mode)
    (sp-local-pair "'" nil :actions nil)
    (sp-local-pair "% " " %")
    )

  (sp-with-modes '(web-mode html-mode)
    (sp-local-pair "\{% " " %\}")
    (sp-local-pair "\{# " " #\}")
    )

  (sp-with-modes '(sh-mode)
    (sp-local-pair "%\{" "%\}")
    )

  ;; {|}
  ;;  ↓
  ;; {
  ;;  |
  ;; }
  ;; https://github.com/Fuco1/smartparens/issues/80
  (defun my/open-block-c-mode (id action context)
    (when (eq action 'insert)
      (newline)
      (indent-according-to-mode)
      (forward-line)
      (indent-according-to-mode)))

  ;; (sp-with-modes '(prog-mode vue-mode)
  ;;   (sp-local-pair  "{" nil :post-handlers '((my/open-block-c-mode "RET")))
  ;;   )
  )

(use-package restart-emacs :ensure t
  :commands restart-emacs
  )

(use-package dired
  :hook
  (dired-mode . dired-hide-details-mode)

  :init
  (defun my/dired-open-in-external-app ()
    "Open file in external app on dired."
    (interactive)
    (my/open-file (dired-get-filename)))

  :config
  (use-package dired-filter :ensure t)

  (use-package dired-subtree :ensure t
    :after dired

    :custom-face
    (dired-subtree-depth-1-face ((t (:background nil))))
    (dired-subtree-depth-2-face ((t (:background nil))))
    (dired-subtree-depth-3-face ((t (:background nil))))
    (dired-subtree-depth-4-face ((t (:background nil))))
    (dired-subtree-depth-5-face ((t (:background nil))))
    (dired-subtree-depth-6-face ((t (:background nil))))
    )

  (use-package dired-sidebar :ensure t
    :commands (dired-sidebar-toggle-sidebar)
    )

  (use-package all-the-icons-dired :ensure t
    :hook (dired-mode . all-the-icons-dired-mode))

  (use-package wdired
    :commands (wdired-change-to-wdired-mode)
    :custom (wdired-allow-to-change-permissions t)
    )
  )

(use-package vterm :ensure t
  :if (not windows-p)

  :custom
  (vterm-always-compile-module t)
  (vterm-buffer-name-string "*vterm: %s*")

  :init
  ;; vterm-mode に入った時は Evil を Emacs 状態にする
  (with-eval-after-load 'evil
    (evil-set-initial-state 'vterm-mode 'emacs))

  :preface
  (defun my/vterm-toggle-window ()
    (interactive)
    (require 'vterm)
    (let ((vterm-buffer-name "*vterm toggle*")
          (vterm-buffer-name-string "*vterm toggle: %s*"))
      (vterm-other-window)))

  (defun my/get-tmux-prefix ()
    (let* ((out (shell-command-to-string "tmux show-options -g prefix")))
      (if (and out (string-match "prefix \\(.*\\)" out))
          (match-string 1 out)
        "C-t")))

  ;; :bind (("M-t" . my/vterm-toggle-window))

  :config
  ;; tmux prefixの設定
  (defvar my/tmux-prefix (my/get-tmux-prefix))

  (defun my/vterm-insert-tmux-detach ()
    (interactive)
    (let ((buf (current-buffer)))
      (vterm-send (kbd my/tmux-prefix))
      (vterm-send (kbd "d"))
      (run-at-time "0.1 sec" nil
                   (lambda () (when (buffer-live-p buf) (quit-window))))))

  ;; --- ここで一括バインドを設定 ---
  (dolist (key '("C-a" "C-c" "C-d" "C-e" "C-h" "C-k" "C-n" "C-p" "C-r" "C-x" "SPC"))
    (general-define-key
     :keymaps 'vterm-mode-map
     :states '(emacs insert)
     key #'vterm--self-insert))

  ;; 個別の特殊バインド
  (general-define-key
   :keymaps 'vterm-mode-map
   :states '(emacs insert)
   "M-t" #'my/vterm-insert-tmux-detach)
)

(use-package ghostel :ensure t
  :custom
  (ghostel-keymap-exceptions '("C-u" "M-x" "M-o" "M-:" "C-\\")) ; vterm と同様に C-c, C-x, C-h をターミナルへ送る

  :init
  (with-eval-after-load 'evil
    (evil-set-initial-state 'ghostel-mode 'emacs))

  :preface
  (defun my/ghostel-insert-tmux-detach ()
    (interactive)
    (let ((buf (current-buffer)))
      (ghostel-send-string (kbd my/tmux-prefix))
      (ghostel-send-string "d")
      (run-at-time "0.1 sec" nil
                   (lambda () (when (buffer-live-p buf) (quit-window))))))

  :bind (("M-t" . 'ghostel-project))

  :config
  (general-define-key
   :keymaps 'ghostel-mode-map
   :states '(emacs insert)
   "M-t" #'my/ghostel-insert-tmux-detach)
  )

(use-package posframe :ensure t
  :if window-system
  :defer t
  :config
  (use-package flycheck-posframe :ensure t
    :hook (flycheck-mode . flycheck-posframe-mode))
  )

(use-package magit :ensure t
  :commands (magit-status magit-stage)
  :custom
  (magit-refresh-status-buffer nil)
  (magit-save-repository-buffers nil)
  (magit-diff-refine-hunk 'all)

  :config
  (use-package git-modes :ensure t)

  (use-package git-timemachine :ensure t)

  (use-package git-messenger :ensure t
    :commands git-messenger:popup-message)

  )

(use-package blamer :ensure t
  :defer t
  :config
  (defvar my/blamer-enabled nil)
  (defun my/toggle-blamer ()
    (interactive)
    (setq my/blamer-enabled (not my/blamer-enabled))
    (unless my/blamer-enabled
      (my/blamer-turnoff)))
  (defun my/blamer-turnon ()
    (when my/blamer-enabled
      (blamer-mode 1)))
  (defun my/blamer-turnoff ()
    (blamer-mode -1))
  (defun my/setup-blamer-mode()
    (add-hook 'evil-insert-state-entry-hook #'my/blamer-turnoff)
    (add-hook 'evil-insert-state-exit-hook #'my/blamer-turnon))
  (my/setup-blamer-mode)
  :general
  (:states '(normal visual)
           "<localleader>gb" 'my/toggle-blamer)
  )

(use-package gist :ensure t
  :config
  (evil-set-initial-state 'gist-list-mode 'insert)
  :general
  (:keymaps 'gist-list-menu-mode-map
            :states '(normal visual)
            "RET" #'gist-fetch-current
            "*" #'gist-star
            "+" #'gist-add-buffer
            "-" #'gist-remove-file
            "^" #'gist-unstar
            "b" #'gist-browse-current-url
            "e" #'gist-edit-current-description
            "f" #'gist-fork
            "r" #'gist-list-reload
            "K" #'gist-kill-current
            "y" #'gist-print-current-url
            "<tab>" #'gist-fetch-current-noselect
            "q" #'quit-window)
  )

(use-package diff-hl :ensure t
  :defer t
  :hook (prog-mode . diff-hl-mode)
  :general
  (:states '(normal visual)
           "<localleader>gg" #'diff-hl-mode
           "<localleader>gr" #'diff-hl-revert-hunk
           "<localleader>gs" #'diff-hl-stage-current-hunk)
  (:keymaps 'diff-hl-mode-map
            :states '(normal visual)
            "[g" #'diff-hl-previous-hunk
            "]g" #'diff-hl-next-hunk)
  )

(use-package git-auto-commit-mode :ensure t
  :defer t)

(use-package browse-url
  :init
  (defun my/browse-url-wsl-browser (url &rest args)
    (with-temp-buffer
      (shell-command (format "cmd.exe /c start %s" (shell-quote-argument url)) (current-buffer))))
  :custom
  (browse-url-browser-function
   (if wsl-p
       #'my/browse-url-wsl-browser
     browse-url-browser-function))
  )

(use-package browse-at-remote :ensure t
  :commands (browse-at-remote browse-at-remote-get-url)
  :custom (browse-at-remote-prefer-symbolic nil) ;; use hash instead of branch name
  )

(use-package recentf
  :hook (after-init . recentf-mode)

  :custom
  (recentf-save-file "~/.cache/emacs/recentf")
  (recentf-max-saved-items 2000)
  (recentf-exclude
   '("/.?TAGS"
     "/.recentf"
     "/\\.emacs\\.d/\\.cask/"
     "/\\.emacs\\.d/games/*-scores"
     "COMMIT_EDITMSG"
     "^/sudo:"))

  :config
  (defmacro with-suppressed-message (&rest body)
    "Suppress new messages temporarily in the echo area and the `*Messages*' buffer while BODY is evaluated."
    (declare (indent 0))
    (let ((message-log-max nil))
      `(with-temp-message (or (current-message) "") ,@body)))
  (run-with-idle-timer 30 t #'(lambda ()
                                (with-suppressed-message (recentf-save-list))))

  (recentf-mode 1)
  )


(use-package lsp-mode :ensure t
  :custom
  (lsp-auto-guess-root nil)
  (lsp-clients-go-server "gopls")
  (lsp-clients-javascript-typescript-server "typescript-language-server")
  (lsp-enable-file-watchers nil)  ;; file watcher is too slow
  (lsp-enable-snippet nil)
  (lsp-prefer-flymake nil)
  (lsp-response-timeout 1)

  :config
  (add-to-list 'lsp-file-watch-ignored-directories "[/\\\\]\\.venv\\'")

  :general
  (:keymaps 'lsp-mode-map
            :states '(normal visual)
            "<localleader>R" #'lsp-rename)
  (:keymaps 'lsp-mode-map
            :states 'normal
            "<localleader>f" #'lsp-format-buffer)
  (:keymaps 'lsp-mode-map
            :states 'visual
            "<localleader>f" #'lsp-format-region)
  )

(use-package lsp-vetur
  :custom
  (lsp-vetur-format-default-formatter-ts "eslint")
  (lsp-vetur-format-default-formatter-js "eslint")
  )

(use-package lsp-pyright :ensure t
  )

(use-package lsp-go
  :custom (lsp-go-use-gofumpt t)
  )

(use-package lsp-ui :ensure t
  :hook
  (lsp-mode . lsp-ui-mode)

  :custom
  (lsp-ui-doc-enable nil)
  (lsp-ui-flycheck-enable t)
  (lsp-ui-flycheck-live-reporting t)
  (lsp-ui-sideline-enable nil)  ; instead of flycheck-posframe

  :bind
  (:map lsp-ui-mode-map
        ([remap xref-find-definitions] . #'lsp-ui-peek-find-definitions)
        ([remap xref-find-references] . #'lsp-ui-peek-find-references)
        ("<localleader>m" . #'lsp-ui-imenu))
  (:map lsp-ui-peek-mode-map
        ("j" . lsp-ui-peek--select-next)
        ("k" . lsp-ui-peek--select-prev)))

(use-package corfu :ensure t
  :after evil
  :custom
  (corfu-cycle t)
  ;; (corfu-separator ?\s)
  (corfu-preselect-first nil)
  (lsp-completion-provider :none)  ; for corfu
  :bind
  (:map corfu-map
        ("C-n" . corfu-next)
        ("C-p" . corfu-previous)
        ("C-SPC" . corfu-insert-separator)
        )
  :init
  (global-corfu-mode)
  )

(use-package corfu-terminal :ensure t
  :if (not window-system)
  :config
  (corfu-terminal-mode))

(use-package cape :ensure t
  :init
  (add-to-list 'completion-at-point-functions #'cape-file)
  (add-to-list 'completion-at-point-functions #'cape-dabbrev)
  )

(use-package kind-icon :ensure t
  :after corfu
  :config
   (add-to-list 'corfu-margin-formatters #'kind-icon-margin-formatter))

(use-package quickrun :ensure t
  :commands quickrun

  :custom
  (quickrun-focus-p nil)
  (quickrun-timeout-seconds 30)

  :config
  (quickrun-set-default "c" "c/gcc")

  (quickrun-add-command "rust/script"
    '((:command . "cargo")
      (:exec    . ("%c script %o %s")))
    :default "rust")

  (quickrun-add-command "c++14/g++"
    '((:command . "g++")
      (:exec    . ("%c -x c++ %o -o %e %s" "%e %a"))
      (:compile-only . "%c -g %o -o a.out %s")
      (:remove  . ("%e"))
      (:description . "Compile C++ file with g++ and execute")
      (:cmdopt . "-Wall -Wextra -pedantic -std=c++14 -O2 -Wshadow -Wformat=2 -Wfloat-equal -Wconversion -Wlong-long -Wshift-overflow -Wcast-qual -Wcast-align -D_GLIBCXX_DEBUG -D_GLIBCXX_DEBUG_PEDANTIC -D_FORTIFY_SOURCE=2 -fsanitize=address -fsanitize=undefined -fno-sanitize-recover=all -fstack-protector"))
    )
  (quickrun-add-command "c++17/g++"
    '((:command . "g++")
      (:exec    . ("%c -x c++ %o -o %e %s" "%e %a"))
      (:compile-only . "%c -g %o -o a.out %s")
      (:remove  . ("%e"))
      (:description . "Compile C++ file with g++ and execute")
      (:cmdopt . "-Wall -Wextra -pedantic -std=c++17 -O2 -Wshadow -Wformat=2 -Wfloat-equal -Wconversion -Wlong-long -Wshift-overflow -Wcast-qual -Wcast-align -D_GLIBCXX_DEBUG -D_GLIBCXX_DEBUG_PEDANTIC -D_FORTIFY_SOURCE=2 -fsanitize=address -fsanitize=undefined -fno-sanitize-recover=all -fstack-protector"))
    )
  (quickrun-set-default "c++" "c++17/g++")

  (quickrun-add-command "python"
    '((:command . my/find-venv-python-or-global)
      (:compile-only . "flake8 %s")
      )
    :override t)

  (quickrun-add-command "python/pytest"
    '((:command . (lambda () (my/find-venv-executable "pytest")))
      (:exec    . ("%c %s"))))

  (quickrun-set-default "typescript" "typescript/deno")

  (quickrun-add-command "typescript/deno-test"
    '((:command . "deno")
      (:exec . "%c test -A %s")
      (:compile-only . "%c compile %s")
      (:compile-conf . ((:compilation-mode . nil) (:mode . js-mode)))
      (:remove  . ("%n.js"))
      (:description . "Test TypeScript script with deno")))

  ;; (defadvice quickrun (before quickrun-before-save ())
  ;;   "Save buffer before quickrun."
  ;;   (save-buffer))
  ;; (defadvice quickrun-region (before quickrun-region-before-save ())
  ;;   "Save buffer before quickrun-region."
  ;;   (save-buffer))
  ;; (ad-activate 'quickrun)
  ;; (ad-activate 'quickrun-region)

  :general
  (:keymaps 'prog-mode-map
            :states 'normal
            "<localleader>r" #'quickrun)
  (:keymaps 'prog-mode-map
            :states 'visual
            (kbd "<localleader>r") #'quickrun-region)
  )

(use-package csharp-mode
  :if (version< emacs-version "29")
  :ensure t)

(use-package dockerfile-mode :ensure t)

(use-package ansible :ensure t
  :mode "\\/roles/[^/]+/[^/]+/[^/]+\\.yaml\\'")

(use-package hideshow
  :diminish hs-minor-mode
  :hook
  (prog-mode . hs-minor-mode)
  ;; ジャンプしたときに自動的に展開して特定の行に移動してくれるようにしたい
  ;; (prog-mode . my/hs-minor-mode-hide-all)
  ;; (xref-after-jump . (lambda () (hs-show-block)))
  :config
  (defun my/hs-minor-mode-hide-all ()
    (hs-minor-mode)
    (when (> (count-lines (point-min) (point-max)) (frame-height))
      (hs-hide-all)))
  )

(use-package clang-format :ensure t
  :commands clang-format-buffer)

(use-package go-mode :ensure t)

(use-package protobuf-mode :ensure t)

(use-package js
  :hook
  (js-mode
   . (lambda ()
       (evil-define-key '(normal visual) 'local
         (kbd "<localleader>f") #'prettier-js)))
  :custom (js-indent-level 2)
  )

(use-package css-mode
  :custom
  (css-indent-offset 2)
  )

(use-package tree-sitter :ensure t
  :hook
  (tree-sitter-after-on . tree-sitter-hl-mode)
  :config (global-tree-sitter-mode)
  )

(use-package tree-sitter-langs :ensure t
  :if (not windows-p)
  :after tree-sitter)

(use-package add-node-modules-path :ensure t
  :hook ((js-mode
          typescript-mode
          web-mode
          vue-mode)
         . add-node-modules-path)
  )

(use-package eslint-fix :ensure t
  :commands eslint-fix
  )

(use-package prettier-js :ensure t
  :commands prettier-js)

(use-package json-mode :ensure t)

(use-package markdown-mode :ensure t
  :commands markdown-toggle-markup-hiding
  :mode (("\\.md\\'" . markdown-view-mode))

  :hook
  ((markdown-mode gfm-mode)
   . (lambda () ()
       (setq-local indent-tabs-mode nil)
       (setq-local tab-width 4)))
  (evil-insert-state-entry
   . (lambda () (when (eq major-mode 'markdown-view-mode) (markdown-mode))))

  :custom
  (markdown-command "pandoc -s -t html5 -c ~/.emacs.d/css/github.css")
  (markdown-gfm-use-electric-backquote nil)

  :custom-face
  (markdown-header-face-1 ((t (:inherit markdown-header-face :height 1.4 :bold t :underline t))))
  (markdown-header-face-2 ((t (:inherit markdown-header-face :height 1.2 :bold t :underline t))))
  (markdown-header-face-3 ((t (:inherit markdown-header-face :height 1.1 :bold t :underline t))))

  :mode
  ("README\\.md\\'" . gfm-mode)

  :general
  (:keymaps '(markdown-mode-map gfm-mode-map)
            :states '(normal visual)
            "zo" #'(lambda () (interactive) (outline-show-children) (outline-show-entry))
            "zc" #'outline-hide-subtree
            "TAB" #'markdown-cycle
            "<localleader>f" #'prettier-js)

  :config
  (defun my/markdown--blockquote-bounds ()
    "Return (BEG . END) of the contiguous blockquote lines at point, or nil."
    (save-excursion
      (beginning-of-line)
      (when (looking-at-p "[ \t]*>")
        (let ((beg (point)) (end (point)))
          (while (and (zerop (forward-line -1)) (looking-at-p "[ \t]*>"))
            (setq beg (point)))
          (goto-char end)
          (while (and (zerop (forward-line 1)) (looking-at-p "[ \t]*>"))
            (setq end (point)))
          (goto-char end)
          (cons beg (line-end-position))))))

  (with-eval-after-load 'evil
    (evil-define-text-object my/evil-markdown-quote-inner (count &optional _beg _end _type)
      "Markdown blockquote: the contiguous `> ' lines at point."
      (let ((b (or (my/markdown--blockquote-bounds)
                   (user-error "Not in a blockquote"))))
        (evil-range (car b) (cdr b) 'line)))

    (defalias 'my/evil-markdown-quote-outer 'my/evil-markdown-quote-inner)

    (evil-define-operator my/evil-markdown-quote (beg end _type)
      "Prefix the lines of the motion/region with `> ' (Markdown blockquote)."
      :type line
      (markdown-blockquote-region beg end))

    (dolist (map (list markdown-mode-map gfm-mode-map))
      (evil-define-key '(operator visual) map
        (kbd "iq") 'my/evil-markdown-quote-inner
        (kbd "aq") 'my/evil-markdown-quote-outer)
      (evil-define-key '(normal visual) map
        (kbd "<localleader>Q") 'my/evil-markdown-quote)))

  (defun my/markdown-convert-backlog-wiki-link-region (begin end)
    (interactive "r")
    (save-excursion
      (replace-regexp "\\[\\[[A-Z_]+] \\(.*\\) | .* | .*\\](.*)" "[[\\1]]" nil begin end)))
  (defun my/markdown-convert-backlog-wiki-link ()
    (interactive)
    (my/markdown-convert-backlog-wiki-link-region (point-min) (point-max)))
  (defun my/markdown-convert-backlog-ticket-link-region (begin end)
    (interactive "r")
    (save-excursion
      (replace-regexp "\\[\\([A-Z_]+-[0-9]+\\)\\](.*)" "[[\\1]]" nil begin end)))
  (defun my/markdown-convert-backlog-ticket-link ()
    (interactive)
    (my/markdown-convert-backlog-ticket-link-region (point-min) (point-max)))
  (defun my/markdown-convert-todo-status-region (begin end)
    (interactive "r")
    (save-excursion
      (replace-regexp "# TODO" "# `未対応`" nil begin end)
      (replace-regexp "# STARTED" "# `処理中`" nil begin end)
      (replace-regexp "# WAITING" "# `待機`" nil begin end)
      (replace-regexp "# DONE ?\\(.*\\)" "# ~~`完了` \\1~~" nil begin end)
      ))
  (defun my/markdown-convert-todo-status ()
    (interactive)
    (my/markdown-convert-todo-status-region (point-min) (point-max))
    )
  (defun my/markdown-convert-backlog-img-link-region (begin end)
    (interactive "r")
    (save-excursion
      (replace-regexp "!\\[img\\](.*/+\\(.*\\))" "![img][\\1]" nil begin end)))
  (defun my/markdown-convert-backlog-img-link ()
    (interactive)
    (my/markdown-convert-backlog-img-link-region (point-min) (point-max)))
  (defun my/markdown-convert-backlog-all ()
    (interactive)
    (my/remove-all-backslashes)
    (my/markdown-convert-todo-status)
    (my/markdown-convert-backlog-ticket-link)
    (my/markdown-convert-backlog-img-link)
    (my/markdown-convert-backlog-wiki-link))
  )

(use-package terraform-mode :ensure t)

(use-package prog-mode
  :custom
  (prettify-symbols-unprettify-at-point t)
  (prettify-symbols-alist
   '(
     ("#+DOWNLOADED:" . "📥")
     ("#+RESULTS" . "📎")
     ("#+RESULTS:" . "📎")
     ("#+begin_src" . "📝")
     ("#+end_src" . "«")
     ("#+begin_quote" . "„")
     ("#+end_quote" . "“")
     ("#+begin_example" . "👉")
     ("#+end_example" . "«")
     (":LOGBOOK:" . "📚")
     (":PROPERTIES:" . "⚙")
     (":END:" . "«")
     ("CLOCK:" . "⏰")
     ("CLO⍞SED:" . "✅")
     ("DEADLINE:" . "⛔️")
     ("SCHEDULED:" . "📅")
     ("[ ]" . "☐")
     ("[-]" . "〼")
     ("[X]" . "☑")
     ))
  :general
  (:keymaps 'prog-mode-map
            :states '(normal visual)
            "gd" #'xref-find-definitions
            "gr" #'xref-find-references)
  )

(use-package edit-indirect :ensure t
  :commands edit-indirect-region
  )

(use-package chatgpt-shell :ensure t
  :custom
  (chatgpt-shell-model-version "gpt-4o")
  (chatgpt-shell-openai-key (lambda () my/openai-access-token)))

(use-package ob-chatgpt-shell :ensure t
  :after ob
  :config
  (org-babel-make-language-alias "ask" "chatgpt-shell"))

(use-package llm :ensure t
  :custom
  (llm-warn-on-nonfree nil)
  ;; should be set in init.local.el
  ;; (setopt my/llm-gemini-provider (make-llm-gemini :key my-gemini-key))
  ;; (setopt my/llm-default-provider my/llm-gemini-provider)
  :config
  (require 'init-llm)
  )

(use-package gptel :ensure t
  :custom
  (gptel-default-mode 'org-mode)
  (gptel-model 'gemini-flash-latest)
  ;; should be set in init.local.el
  ;; (setopt gptel-backend (gptel-make-gemini "Gemini"
  ;;                         :key my/gemini-api-key
  ;;                         :stream t))
  :bind
  ("C-c C-<return>" . gptel-menu)
  )

(use-package ellama :ensure t
  :init
  (setopt ellama-keymap-prefix "C-c e")
  (setopt ellama-language "Japanese")
  (require 'llm-ollama)
  (setopt ellama-provider
          (make-llm-ollama :chat-model "llama3.2:3b"))
  (setopt ellama-translation-provider (make-llm-ollama
                                       :chat-model "aya:8b"
                                       :embedding-model "aya:8b"))
  (setopt ellama-coding-provider (make-llm-ollama
                                  :chat-model "qwen2.5-coder:7b"
                                  :embedding-model "qwen2.5-coder:7b"))
  (defun ellama-translate-to-english ()
    (interactive)
    (let ((ellama-language "English"))
      (ellama-translate)))
  )

(defvar my/plantuml-java-options "-Djava.awt.headless=true") ; plantuml-modeのdefaultになったけどob-plantumlで使う
(defvar my/plantuml-jar-path (expand-file-name "~/lib/java/plantuml.jar")) ; ob-plantumlで使う
(defvar my/plantuml-jar-args (list "-charset" "UTF-8" "-config" (expand-file-name "~/.config/plantuml/color.uml"))) ; ob-plantumlで使う

(use-package org :ensure t :pin gnu
  :diminish org-indent-mode

  :init
  (defun my/buffer-differs-from-file-p ()
    "バッファ内容がディスク上のファイルと実際に異なるか。
編集後に undo で元に戻したバッファは modified フラグが立ったままでも
内容は同一なので nil を返す。"
    (let ((file (buffer-file-name)))
      (or (not (file-exists-p file))
          (not (equal (buffer-hash)
                      (with-temp-buffer
                        (insert-file-contents file)
                        (buffer-hash)))))))

  (defun my/git-head-content (file)
    "FILE の git HEAD 版の内容。git 管理外なら nil。"
    (let ((default-directory (file-name-directory file)))
      (with-temp-buffer
        (when (eq 0 (call-process "git" nil '(t nil) nil "show"
                                  (concat "HEAD:./" (file-name-nondirectory file))))
          (buffer-string)))))

  (defun my/org--sans-modified (s)
    (replace-regexp-in-string "^[ \t]*:MODIFIED:.*\n?" "" s))

  (defun my/org--set-modified (value)
    "ファイル先頭の :ID: ノードの :MODIFIED: を VALUE にする。nil なら削除。"
    (save-excursion
      (save-restriction
        (widen)
        (goto-char (point-min))
        (when (re-search-forward "^[ \t]*:ID:" nil t)
          (org-back-to-heading-or-point-min t)
          (if value
              (org-entry-put (point) "MODIFIED" value)
            (org-entry-delete (point) "MODIFIED"))))))

  (defun my/org-update-modified-property ()
    "ファイル先頭の :ID: ノードの :MODIFIED: を内容の実変更に追従させる。
サイトの recent リストのソートキー。
- ディスクと同一内容の保存（undo 直後など）→ 何もしない
- MODIFIED 行を除き git HEAD と同一 → HEAD の MODIFIED を復元（差分が消える）
- 実差分あり / git 管理外 → 現在時刻でスタンプ"
    (when (my/buffer-differs-from-file-p)
      (let* ((head (my/git-head-content (buffer-file-name)))
             (buf (save-restriction
                    (widen)
                    (buffer-substring-no-properties (point-min) (point-max)))))
        (if (and head (equal (my/org--sans-modified buf)
                             (my/org--sans-modified head)))
            (my/org--set-modified
             (and (string-match "^[ \t]*:MODIFIED:[ \t]*\\(.+?\\)[ \t]*$" head)
                  (match-string 1 head)))
          (my/org--set-modified (format-time-string "[%Y-%m-%d %H:%M:%S]"))))))

  (defun my/setup-org-mode-local-hooks ()
    (add-hook 'after-save-hook #'my/delete-empty-file nil t)
    (when (and (buffer-file-name)
               (require 'org-roam nil t)
               (org-roam-file-p))
      ;; #+DATE: は作成日として固定（自動更新しない）。更新日は :MODIFIED: が担う
      (add-hook 'before-save-hook #'my/org-update-modified-property nil t)
      ))

  (when window-system
    (add-hook 'org-mode-hook #'prettify-symbols-mode))

  (defun my/org-add-to-agenda-files-if-file ()
    "Add current buffer's file to `org-agenda-files` if it is visiting a file."
    (when (and (buffer-file-name)
               (derived-mode-p 'org-mode))
      (org-agenda-file-to-front)))

  (add-hook 'org-mode-hook #'my/org-add-to-agenda-files-if-file)

  (advice-add 'org-agenda :around
              (lambda (orig-fun &rest args)
                (remove-hook 'org-mode-hook #'my/org-add-to-agenda-files-if-file)
                (unwind-protect
                    (apply orig-fun args)
                  (add-hook 'org-mode-hook #'my/org-add-to-agenda-files-if-file))))

  (defmacro my/with-org-1st-heading (&rest body)
    `(save-excursion
       (goto-char (point-min))
       (org-next-visible-heading 1)
       (progn ,@body)))

  (defun my/update-tangle-dir (old-func &rest args)
    (let ((info (apply old-func args)))
      (ignore-errors
        (when-let* ((tangle-dir (org-entry-get nil "tangle-dir" t))
                    (tangle-dir (->> tangle-dir
                                     (split-string)
                                     (apply 'file-name-concat)))
                    (header-args (nth 2 info))
                    (tangle-base (->> header-args
                                      (assq :tangle)
                                      (cdr)))
                    (tangle-file (file-name-concat tangle-dir tangle-base)))
          (unless (string= tangle-base "no")
            (push `(:tangle . ,tangle-file) header-args)
            (setf (elt info 2) header-args))))
      info)
    )
  (advice-add #'org-babel-get-src-block-info :around #'my/update-tangle-dir)

  :hook
  (org-after-todo-statistics . my/org-sync-todo-with-progress)
  (org-after-todo-state-change . my/org-add-date-for-book-state)
  (org-checkbox-statistics . my/org-checkbox-todo)
  (org-checkbox-statistics . my/org-ask-answered-by-checkbox)
  (org-mode . org-indent-mode)
  (org-mode . my/setup-org-mode-local-hooks)

  :custom
  (org-directory "~/org/")
  (org-archive-location (f-join org-directory "archived" (format-time-string "%Y/%m") "%s::"))
  (org-id-link-to-org-use-id 'create-if-interactive-and-no-custom-id)
  (org-startup-folded t)
  (org-startup-with-inline-images nil)
  (org-src-fontify-natively t)
  (org-src-preserve-indentation t)
  (org-src-tab-acts-natively nil)
  (org-hide-leading-stars t) ; 見出しの余分な*を消す
  (org-todo-keywords
   '((sequence "TODO(t)" "STARTED(s)" "|" "DONE(d)")
     (sequence "NEXT(n)" "STARTED" "|")
     (sequence "WAITING(w@)" "STARTED" "|")
     (sequence "SOMEDAY(S)" "|")
     (sequence "ASK(k)" "|" "ANSWERED(a)" "CLOSED(x)")
     (sequence "|" "CANCELLED(c@)")
     (sequence "|" "MEETING(m)")
     (sequence "DRAFT" "|" "PUBLISH")
     ))
  (org-log-done 'time) ; DONEの時刻を記録
  (org-log-into-drawer "LOGBOOK")
  (org-image-actual-width nil)  ; to use #+ATTR_ORG: :width or fixed width
  ;; [/] の数え方から ASK・ANSWERED・CLOSED を外す
  (org-provide-todo-statistics
   '(("TODO" "NEXT" "STARTED" "WAITING" "SOMEDAY") ("DONE" "CANCELLED")))
  (org-tag-alist
   '((:startgrouptag)
     ("Work")
     (:grouptags)
     ("Office")
     ("Project")
     (:endgrouptag)
     ;; ---
     (:startgrouptag)
     ("Project")
     (:grouptags)
     (:startgroup . nil)
     ("pj@.+")
     (:endgroup . nil)
     (:endgrouptag)))
  (org-use-property-inheritance t)

  :after evil
  :config
  (defun my/org-sync-todo-with-progress (n-done n-not-done)
    "Sync heading TODO state with subtask/checkbox progress.
All done -> DONE, partially done -> STARTED, none done -> TODO.
Do nothing if the heading has no TODO keyword."
    (let ((todo-state (org-get-todo-state)))
      (when todo-state
        (cond
         ((and (> n-done 0) (= n-not-done 0))
          (unless (string-equal todo-state "DONE")
            (org-todo 'done)))
         ((> n-done 0)
          (when (member todo-state '("TODO" "NEXT" "DONE"))
            (org-todo "STARTED")))
         ((> n-not-done 0)
          (when (member todo-state '("STARTED" "DONE"))
            (org-todo 'todo)))))))

  (defun my/org-checkbox-todo ()
    "Sync heading TODO state with its checkbox statistics cookie."
    (when (org-get-todo-state)
      (save-excursion
        (org-back-to-heading t)
        (when (re-search-forward
               "\\[\\([0-9]*\\)%\\]\\|\\[\\([0-9]*\\)/\\([0-9]*\\)\\]"
               (line-end-position) t)
          (if (match-end 1)
              (let ((percent (string-to-number (match-string 1))))
                (my/org-sync-todo-with-progress
                 (if (> percent 0) 1 0)
                 (if (< percent 100) 1 0)))
            (let ((done (string-to-number (match-string 2)))
                  (total (string-to-number (match-string 3))))
              (my/org-sync-todo-with-progress done (- total done))))))))

  (defun my/org-ask-answered-by-checkbox ()
    "ASK の選択肢にチェックが入ったら ANSWERED にし、すべて外れたら ASK に戻す。"
    (save-excursion
      (org-back-to-heading t)
      (let ((state (org-get-todo-state)))
        (when (member state '("ASK" "ANSWERED"))
          (let* ((end (save-excursion (outline-next-heading) (point)))
                 (checked (save-excursion
                            (re-search-forward "^[ \t]*- \\[X\\] " end t))))
            (cond
             ((and checked (equal state "ASK")) (org-todo "ANSWERED"))
             ((and (not checked) (equal state "ANSWERED")) (org-todo "ASK"))))))))

  (defun my/org-add-date-for-book-state ()
    "Set date string when book state changed."
    (when (string-equal org-state "BOUGHT")
      (org-entry-put (point) "bought_at" (format-time-string "[%Y-%m-%d]")))
    (when (string-equal org-state "READ")
      (org-entry-put (point) "read_at" (format-time-string "[%Y-%m-%d]")))
    )

  (defun my/org-todo-next ()
    "Org todo next cycle"
    (interactive) (org-call-with-arg 'org-todo 'right)
    )

  (defun my/org--quote-block-at-point ()
    "Return the innermost Org quote block containing point, or nil."
    (org-element-lineage (org-element-context) '(quote-block) t))

  (with-eval-after-load 'evil
    (evil-define-text-object my/evil-org-quote-inner (count &optional _beg _end _type)
      "Inner Org quote block: the contents between the delimiters."
      (let ((el (or (my/org--quote-block-at-point)
                    (user-error "Not in a quote block"))))
        (evil-range (org-element-property :contents-begin el)
                    (org-element-property :contents-end el)
                    'line)))

    (evil-define-text-object my/evil-org-quote-outer (count &optional _beg _end _type)
      "Outer Org quote block: contents plus the #+begin_quote/#+end_quote lines."
      (let* ((el (or (my/org--quote-block-at-point)
                     (user-error "Not in a quote block")))
             (post-blank (or (org-element-property :post-blank el) 0)))
        (evil-range (org-element-property :begin el)
                    (save-excursion
                      (goto-char (org-element-property :end el))
                      (forward-line (- post-blank))
                      (point))
                    'line))))

  (defun my/org-quote-region (beg end)
    "Wrap the region between BEG and END in an Org quote block.
Leading/trailing blank lines in the region are excluded so no extra
blank lines end up inside the block."
    (interactive "r")
    (save-excursion
      (goto-char end)
      (skip-chars-backward " \t\n")
      (end-of-line)
      (insert "\n#+end_quote")
      (goto-char beg)
      (skip-chars-forward " \t\n")
      (beginning-of-line)
      (insert "#+begin_quote\n")))

  (with-eval-after-load 'evil
    (evil-define-operator my/evil-org-quote (beg end _type)
      "Wrap the lines of the motion/region in an Org quote block."
      :type line
      (my/org-quote-region beg end))

    (evil-define-key '(operator visual) org-mode-map
      (kbd "iq") 'my/evil-org-quote-inner
      (kbd "aq") 'my/evil-org-quote-outer)
    (evil-define-key '(normal visual) org-mode-map
      (kbd "<localleader>Q") 'my/evil-org-quote))

  (defun my/org-setup-evil-surround-quote ()
    "Register a `q' surround pair for Org quote blocks."
    (setq-local evil-surround-pairs-alist
                (cons '(?q . ("#+begin_quote\n" . "\n#+end_quote"))
                      evil-surround-pairs-alist)))
  (add-hook 'org-mode-hook #'my/org-setup-evil-surround-quote)

  (evil-define-key '(normal visual) org-mode-map
    ;; leader mapping
    (kbd "<leader>/") 'consult-outline

    ;; localleader mapping
    (kbd "<localleader>e") 'org-set-effort
    (kbd "<localleader>f") 'whitespace-cleanup
    (kbd "<localleader>i") 'org-clock-in
    (kbd "<localleader>nb") 'org-narrow-to-block
    (kbd "<localleader>ne") 'org-narrow-to-element
    (kbd "<localleader>nf") 'narrow-to-defun
    (kbd "<localleader>ns") 'org-narrow-to-subtree
    (kbd "<localleader>nw") 'widen
    (kbd "<localleader>p") 'org-priority
    (kbd "<localleader>q") 'org-set-tags-command
    (kbd "<localleader>s") 'org-schedule
    (kbd "<localleader>t") 'org-todo
    (kbd "<localleader>v") 'org-toggle-inline-images
    (kbd "<localleader>x") 'org-toggle-checkbox
    )

  (use-package org-tempo
    :after org
    :config
    ;; <np TAB で #+begin_noprint ブロックに展開（印刷から外す領域）。
    ;; "n" は org-re-reveal がスピーカーノート用に使うため避ける。
    (add-to-list 'org-structure-template-alist '("np" . "noprint")))

  (use-package org-faces
    :after org

    :custom
    (org-todo-keyword-faces
     '(("TODO"      :foreground "red"          :weight bold)
       ("NEXT"      :foreground "green"          :weight bold)
       ("STARTED"   :foreground "orange"       :weight bold)
       ("DOING"     :foreground "orange"       :weight bold)
       ("WAITING"   :foreground "light pink"   :weight bold)
       ("SOMEDAY"   :foreground "dark gray")
       ("ASK"       :foreground "magenta"      :weight bold)
       ("ANSWERED"  :foreground "dark gray")
       ("CLOSED"    :foreground "dim gray")
       ("DONE"      :foreground "forest green" :weight bold)
       ("CANCELLED" :foreground "forest green" :weight bold)
       ("AGENDA"    :foreground "sky blue"     :weight bold)
       ("MEETING"   :foreground "sky blue"     :weight bold)))
    ;; Only use the first 4 styles and do not cycle.
    (org-cycle-level-faces nil)
    (org-n-level-faces 4)

    :hook
    (org-mode
     . (lambda ()
         (progn
           (set-face-attribute 'org-level-1 nil :height 1.2)
           (set-face-attribute 'org-level-2 nil :inherit 'outline-2 :height 1.1)
           (set-face-attribute 'org-level-3 nil :inherit 'outline-3 :height 1.05)
           (set-face-attribute 'org-document-title nil :height 2.074 :inherit 'org-level-8)
           (set-face-attribute 'org-block nil :height 0.9 :background "gray5")
           (set-face-attribute 'org-code nil :height 0.8 :background "gray8")
           (set-face-attribute 'org-block-begin-line nil :height 0.7 :foreground "gray40" :background 'unspecified :underline "gray20")
           (set-face-attribute 'org-block-end-line nil :underline nil :overline "gray20")
           (set-face-attribute 'org-date nil :height 0.7 :foreground "gold4")
           (set-face-attribute 'org-drawer nil :height 0.7 :foreground "gray40")
           (set-face-attribute 'org-meta-line nil :height 0.7 :foreground "gray40")
           (set-face-attribute 'org-property-value nil :height 0.7)
           (set-face-attribute 'org-sexp-date nil :height 0.7 :foreground "gray40")
           (set-face-attribute 'org-table nil :height 0.9))))
    )

  (use-package org-clock
    :hook
    ;; (kill-emacs . my/org-clock-out-and-save-when-exit) ;; use persistent clock instead
    ;; (org-after-todo-state-change . my/org-clock-in-if-starting)
    ;; (org-after-todo-state-change . my/org-clock-out-if-waiting)
    (org-mode . org-clock-persistence-insinuate)

    :custom
    (org-clock-clocked-in-display 'frame-title)
    (org-clock-idle-time 5)
    (org-clock-out-remove-zero-time-clocks t)
    (org-clock-persist t)

    :config
    ;; https://qiita.com/takaxp/items/6b2d1e05e7ce4517274d
    (defun my/org-clock-out-and-save-when-exit ()
      "Save buffers and stop clocking when kill emacs."
      (when (org-clocking-p)
        (org-clock-out)
        (save-some-buffers t)))

    ;; https://passingloop.tumblr.com/post/10150860851/org-clock-in-if-starting
    (defun my/org-clock-in-if-starting ()
      "Clock in when the task is marked STARTED."
      (when (and (string= org-state "STARTED")
                 (not (string= org-last-state org-state))
                 (not (org-clocking-p)))
        (org-clock-in)))

    (defun my/org-clock-out-if-waiting ()
      "Clock out when the task is not marked STARTED."
      (when (and
             (and (not (string= org-state "STARTED"))
                  (string= (org-clock--mode-line-heading) org-clock-heading))
             (not (string= org-last-state org-state))
             (org-clocking-p))
        (org-clock-out)))
    )

  (use-package org-habit)

  (use-package org-roam :ensure t
    :after evil
    :demand t  ; completion-at-point on plain org-mode
    :init
    (defun my/org-roam-move-properties-to-1st-heading ()
      (save-excursion
        (goto-char (point-min))
        (unless (org-at-heading-p)
          (when-let ((id (org-entry-get (point) "ID")))
            (org-delete-property "ID")
            (org-delete-property "ROAM_REFS")
            (org-next-visible-heading 1)
            (org-set-property "ID" id)))))

    (defun my/filename-is-valid-for-publish (filename)
      (let ((case-fold-search nil))
        (string-match "^[a-z0-9-\\.]+$" filename)))

    (defun my/org-rename-current-file-from-tags ()
      (interactive)
      (unless (my/filename-is-valid-for-publish (buffer-name))
        (my/with-org-1st-heading
         (if-let* ((old-name (buffer-file-name))
                   (old-exist (file-exists-p old-name))
                   (file-prefix (s-join "-" (mapcar #'s-downcase (org-get-tags))))
                   (filename (read-from-minibuffer "FileName: " file-prefix))
                   (filename-valid (my/filename-is-valid-for-publish filename))
                   (new-name (f-join (file-name-directory old-name) filename))
                   (new-not-exist (not (file-exists-p new-name))))
             (progn
               (rename-file old-name new-name)
               (rename-buffer filename))
           (cond
            ((not old-exist)
             (error "Save file: %s" old-name))
            ((not filename-valid)
             (error "File name should contains only alpha or number."))
            ((not new-not-exist)
             (error "File exists: %s" new-name)))
           ))))

    (defun my/org-set-prop-publish ()
      (interactive)
      (my/with-org-1st-heading
       (org-set-property "PUBLISH" "t")))

    (defun my/org-set-publish-current-file ()
      (interactive)
      (my/org-set-prop-publish)
      (save-buffer)
      (my/org-rename-current-file-from-tags))

    (defun my/org-roam-filter-has-refs (node)
      (when-let* ((refs (org-roam-node-refs node))
                  (url (car refs))
                  (http? (string-prefix-p "http" url)))
        t))

    (defun my/org-roam-node-open-ref ()
      (interactive)
      (let ((org-roam-node-display-template "${title:*} ${refs:20} ${tags:10}"))
        (browse-url
         (car (org-roam-node-refs
               (org-roam-node-read
                ""
                #'my/org-roam-filter-has-refs))))))

    (defvar my/roambuild-base-url "http://localhost:8000"
      "Base URL where the local roambuild dist/ is served (`make serve').")

    (defvar my/roambuild-public-base-url nil
      "Base URL of the deployed (production) roambuild site.
Set this to the production domain (e.g. \"https://notes.example.com\");
include a path prefix if the site is not served from the host root.")

    (defun my/org-roam--built-url (base)
      "Return the roambuild URL of the current org file under BASE."
      (let ((file (buffer-file-name)))
        (unless file
          (user-error "Current buffer is not visiting a file"))
        (let* ((file (file-truename file))
               (root (file-truename org-roam-directory))
               (rel (file-relative-name file root)))
          (when (or (string-prefix-p ".." rel) (file-name-absolute-p rel))
            (user-error "Not under org-roam-directory: %s" file))
          (concat base "/" (file-name-sans-extension rel) ".html"))))

    (defun my/org-roam-file-public-p ()
      "Return non-nil if the current org buffer would appear in the --public build.
Matches `isPublicNode' in builder/ssg/db.go: PUBLISH todo, a \"public\"
tag (including filetags), or a PUBLISH property set to t."
      (org-with-wide-buffer
       (seq-some
        #'identity
        (org-map-entries
         (lambda ()
           (or (equal (org-get-todo-state) "PUBLISH")
               (member "public" (org-get-tags))
               (equal (org-entry-get nil "PUBLISH") "t")))
         t 'file))))

    (defun my/org-roam-browse-built-file ()
      "Open the local roambuild web page for the current org file."
      (interactive)
      (browse-url (my/org-roam--built-url my/roambuild-base-url)))

    (defun my/org-roam-browse-published-file ()
      "Open the deployed (production) roambuild page for the current org file."
      (interactive)
      (unless my/roambuild-public-base-url
        (user-error "Set `my/roambuild-public-base-url' to the production domain first"))
      (when (or (my/org-roam-file-public-p)
                (y-or-n-p "This file is not public and may 404.  Open anyway? "))
        (browse-url (my/org-roam--built-url my/roambuild-public-base-url))))

    (defun my/org-roam-async-db-sync ()
      (interactive)
      (my/update-org-agenda-files)
      (async-start
       `(lambda ()
          (let ((now (current-time)))
            (setq package-user-dir ,package-user-dir)
            (require 'package)
            (package-initialize)
            (require 'org)
            (require 'org-roam)
            (setq org-roam-directory ,org-roam-directory)
            (setq org-todo-keywords ',org-todo-keywords)
            (setq org-roam-db-location ,org-roam-db-location)
            (org-roam-db-sync)
            now))
       '(lambda (start-time)
          (let ((now (current-time)))
            (message "org-roam-db-sync done in %0.1fsec."
                     (time-to-seconds (time-subtract now start-time)))))
       ))

    :hook
    (org-mode
     . (lambda ()
         (when (org-roam-file-p)
           (org-roam--register-completion-functions-h)
           (org-roam--replace-roam-links-on-save-h)
           (org-roam-db-autosync--setup-update-on-save-h))
         ))
    (org-capture-before-finalize . my/org-roam-move-properties-to-1st-heading)

    :custom
    (org-roam-completion-everywhere t)
    (org-roam-db-update-on-save t)
    (org-roam-directory (file-truename (f-join org-directory "roam")))
    (org-roam-db-location (f-join org-roam-directory "org-roam.db"))
    (org-roam-node-template-prefixes
     '(("tags" . "#")
       ("todo" . "")))
    (org-roam-node-display-template "${title:*} ${tags:10}")
    (org-roam-capture-templates
     '(("d" "default" plain "#+DATE:
#+CATEGORY: Node
* ${title}
%?"
        :target (file "nodes/%<%Y%m%d%H%M%S>-${slug}.org")
        :unnarrowed t)
       ("t" "term" plain "#+DATE:
#+CATEGORY: Node
* ${title}
%?"
        :target (file "nodes/${slug}.org")
        :unnarrowed t)
       ("T" "term publish" plain "#+DATE:
#+CATEGORY: Node
* PUBLISH ${title}
%?"
        :target (file "nodes/${slug}.org")
        :unnarrowed t)
       )
     )
    (org-roam-db-node-include-function
     (lambda ()
       (not (member "ATTACH" (org-get-tags)))))
    :bind
    ("C-c n f" . org-roam-node-find)
    (:map org-mode-map
          ("C-c n a" . org-roam-alias-add)
          ("C-c n b" . org-roam-buffer-display-dedicated)
          ("C-c n i" . (lambda () (interactive) (org-roam-node-insert #'my/org-roam-filter-is-not-journals-or-tasks)))
          ("C-c n j" . my/org-roam-find-recent-items)
          ("C-c n l" . org-roam-buffer-toggle)
          ("C-c n o" . org-id-get-create)
          ("C-c n p" . my/org-set-publish-current-file)
          ("C-c n t" . org-roam-tag-add)
          ("C-c n w" . my/org-roam-browse-built-file)
          ("C-c n W" . my/org-roam-browse-published-file)
          ("C-M-i" . completion-at-point))
    :general
    (:states '(normal visual)
             ;; "<leader> n" #'org-roam-dailies-map
             "<leader> nS" #'my/org-roam-async-db-sync
             "<leader> nb" #'org-roam-buffer-display-dedicated
             "<leader> nj" #'my/org-roam-find-recent-items
             "<leader> n/" #'my/org-roam-find-only-node
             "<leader> na/" #'org-roam-node-find
             "<leader> no" #'my/org-roam-node-open-ref
             "<leader> nF" #'my/org-roam-fix-exported-markdown)
    :config
    ;; (require 'org-roam-dailies)

    (defun my/org-roam-filter-is-not-journals-or-tasks (node)
      "Return nil if NODE lives in journal/, inbox/, refs/ or wp/, otherwise t.
The kind of a file is decided by its path under `org-roam-directory',
including the secret/ side and secret/pj/<slug>/wp/."
      (let ((rel (file-relative-name (org-roam-node-file node)
                                     (file-name-as-directory org-roam-directory))))
        (not (string-match-p
              "\\`\\(?:secret/\\(?:roam/\\|pj/[^/]+/\\)?\\)?\\(?:journal\\|inbox\\|refs\\|wp\\)/"
              rel))))

    (defun my/org-roam-find-only-node ()
      (interactive)
      (org-roam-node-find nil nil #'my/org-roam-filter-is-not-journals-or-tasks))

    (defun my/org-roam--get-titles-only-node (&optional filter-fn)
      "Return a list of titles and aliases for nodes that pass FILTER-FN.
FILTER-FN is a function that takes an `org-roam-node' and returns
non-nil if the node should be included."
      (let* ((all-nodes (org-roam-node-list)) ;; Get all nodes (potentially duplicated for aliases)
             (filtered-nodes (if filter-fn
                                 (cl-remove-if-not filter-fn all-nodes) ;; Filter the list of node structs
                               all-nodes))
             (result-strings (mapcar #'org-roam-node-title filtered-nodes))) ;; Collect the :title from each struct
        (seq-uniq result-strings))) ;; Ensure uniqueness

    (defun my/advice-org-roam-replace-titles (orig-fun &rest args)
      "Advice to replace `org-roam--get-titles` call with a filtered list."
      (cl-letf (((symbol-function 'org-roam--get-titles)
                 (lambda () (my/org-roam--get-titles-only-node #'my/org-roam-filter-is-not-journals-or-tasks))))
        (apply orig-fun args)))

    (advice-add 'org-roam-complete-link-at-point :around #'my/advice-org-roam-replace-titles)
    (advice-add 'org-roam-complete-everywhere :around #'my/advice-org-roam-replace-titles)

    (defun my/org-roam-node-find-except-journals-tasks ()
      (org-roam-node-open
       (org-roam-node-read
        ""
        #'my/org-roam-filter-is-not-journals-or-tasks)))

    (defun my/unlink-all-markdown-file-links-region (begin end)
      "MarkdownFile link to normal text from BEGIN to END"
      (interactive "r")
      (save-excursion
        (replace-regexp "\\[\\(.*\\)\\](.*.md)" "\\1" nil begin end)))

    (defun my/unlink-all-markdown-file-links ()
      "MarkdownFile link to normal text"
      (interactive)
      (my/unlink-all-markdown-file-links-region (point-min) (point-max)))

    (defun my/remove-all-backslashes ()
      (interactive)
      (my/remove-all-backslashes-region (point-min) (point-max)))

    (defun my/remove-all-backslashes-region (begin end)
      "Remove all backslashes from BEGIN to END"
      (interactive "r")
      (save-excursion
        (replace-regexp "\\\\" "" nil begin end)))

    (defun my/org-roam-fix-exported-markdown ()
      (interactive)
      (my/unlink-all-markdown-file-links)
      (my/remove-all-backslashes))

    ;; add org-daily files to org-agenda-files
    ;; (mapcar
    ;;  #'(lambda (i)
    ;;      (let
    ;;          ((filename
    ;;            (concat
    ;;             (file-name-as-directory org-roam-directory)
    ;;             (file-name-as-directory "daily")
    ;;             (format-time-string
    ;;              "%Y-%m-%d.org"
    ;;              (time-add (current-time) (* -1 i 60 60 24))))))
    ;;        (when (file-readable-p filename)
    ;;          (add-to-list 'org-agenda-files filename))))
    ;;  (number-sequence 0 13)  ; two weeks
    ;;  )

    (defun my/org-roam-node-created-date (node)
      "NODE の作成日（YYYY-MM-DD）を取得します。
プロパティ CREATED があればそこから抽出し、なければファイルパスの日付パターンから抽出します。"
      (let ((created (cdr (assoc "CREATED" (org-roam-node-properties node)))))
        (cond
         ((and created (string-match "\\([0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}\\)" created))
          (match-string 1 created))
         (t
          (let ((file (org-roam-node-file node)))
            (cond
             ((string-match "journal/\\([0-9]\\{4\\}\\)/\\([0-9]\\{2\\}\\)/\\([0-9]\\{2\\}\\)/" file)
              (format "%s-%s-%s" (match-string 1 file) (match-string 2 file) (match-string 3 file)))
             ((string-match "nodes/\\([0-9]\\{4\\}\\)\\([0-9]\\{2\\}\\)\\([0-9]\\{2\\}\\)" file)
              (format "%s-%s-%s" (match-string 1 file) (match-string 2 file) (match-string 3 file)))
             (t nil)))))))

    (defun my/org-roam-find-recent-items ()
      "過去2週間以内に作成された Journal または Reference のノードを抽出し、
ミニバッファで選択して開きます。"
      (interactive)
      (let* ((two-weeks-ago (format-time-string "%Y-%m-%d" (time-add (current-time) (* -14 24 60 60))))
             (nodes (org-roam-node-list))
             (recent-nodes
              (cl-remove-if-not
               (lambda (node)
                 (let* ((created (my/org-roam-node-created-date node))
                        (tags (org-roam-node-tags node))
                        (category (org-roam-node-category node))
                        (is-target (or (member "Journal" tags)
                                       (member "Reference" tags)
                                       (string-equal category "Journal")
                                       (string-equal category "Reference"))))
                   (and is-target
                        created
                        (not (string< created two-weeks-ago)))))
               nodes))
             (sorted-nodes
              (cl-sort recent-nodes
                       (lambda (a b)
                         (string> (or (my/org-roam-node-created-date a) "")
                                  (or (my/org-roam-node-created-date b) "")))))
             (choices (mapcar (lambda (node)
                                (cons (format "[%s] %s (%s)"
                                              (or (my/org-roam-node-created-date node) "N/A")
                                              (org-roam-node-title node)
                                              (org-roam-node-category node))
                                      node))
                              sorted-nodes)))
        (if choices
            (let* ((selected (completing-read "Recent items: " (mapcar #'car choices)))
                   (node (cdr (assoc selected choices))))
              (when node
                (org-roam-node-visit node)))
          (message "No recent Journal or Reference items found in the last 2 weeks."))))
    )

  (use-package org-protocol
    :custom
    (org-protocol-default-template-key "i"))

  (use-package org-capture
    :commands org-capture
    :hook
    (org-capture-mode . (lambda () (evil-insert 0)))

    :custom
    (org-capture-templates
     `(
       ("j" "Journal"
        plain (file my/org-capture-file-journal)
        "* %? :Journal:
:PROPERTIES:
:ID: %(org-id-new)
:CATEGORY: Journal
:END:")

       ("b" "Book"
        entry (file+headline "books.org" "Books")
        "** WISH %(my/book-templeate-from-url \"%c\")%?")

       ("i" "Inbox"
        entry (file my/org-capture-inbox-file)
        "* %:description
:PROPERTIES:
:ID: %(org-id-new)
:ROAM_REFS: %:link
:CATEGORY: Inbox
:END:

%i
%U"
        :kill-buffer t)

       ("l" "Add Reference from org-protocol"
        entry (file my/org-capture-ref-file)
        "* %:description :Reference:
:PROPERTIES:
:ID: %(org-id-new)
:CATEGORY: Reference
:ROAM_REFS: %:link
:END:
# %U
%i
%?
"
        :hook my/capture-new-reference-find-dup
        :kill-buffer t :no-save t  ; Abort capture したときに作成した空のファイルを残さない
        )

       ("t" "Task"
        entry (file my/org-capture-inbox-file)
        "* TODO %? :Task:
:PROPERTIES:
:ID: %(org-id-new)
:CATEGORY: Inbox
:END:
")

       ("T" "Task (Interrupt)"
        entry (file my/org-capture-inbox-file)
        "* STARTED %?
:PROPERTIES:
:ID: %(org-id-new)
:CATEGORY: Inbox
:END:"
        :clock-in t :clock-resume t
        :prepare-finalize (lambda () (org-todo 'done)))

       ("c" "Item (Clocking)"
        item (clock)
        "%U %?")

       ("C" "Entry (Clocking)"
        entry (clock)
        "* %U %?")

       ("f" "Add Reference"
        entry (file my/org-capture-ref-file)
        "* %? :Reference:
:PROPERTIES:
:ID: %(org-id-new)
:CATEGORY: Reference
:END:
# %U
%i %^{ROAM_REFS}p
"
        :hook my/capture-new-reference-find-dup
        :kill-buffer t :no-save t  ; Abort capture したときに作成した空のファイルを残さない
        )

       ("r" "Review"
        entry (file my/org-capture-inbox-file)
        "\
** %(with-current-buffer (org-capture-get :original-buffer) (my/get-local-git-repo))\
 [[file:%F::%(with-current-buffer (org-capture-get :original-buffer) (format \"%s\" (line-number-at-pos)))][%f]]\
 on %(with-current-buffer (org-capture-get :original-buffer) (format \"%s\" (magit-get-current-branch)))
:PROPERTIES:
:ID: %(org-id-new)
:ROAM_REFS: %(with-current-buffer (org-capture-get :original-buffer) (browse-at-remote-get-url))
:CATEGORY: Inbox
:END:

%K

#+begin_src %(my/get-major-mode \"%F\")
%(org-escape-code-in-string \"%i\")
#+end_src

%?
")

       ("w" "WP"
        plain (file my/org-capture-wp-file)
        (function my/org-capture-wp-template)
        :unnarrowed t)
       ))

    :config

    (defun my/org-wp-file-path (root target slug time)
      "ROOT 配下の WP ファイルのパスを返す。
TARGET は案件の slug か、案件に属さない WP の置き場所 `secret' か `public'。"
      (let ((case-fold-search nil))
        (unless (string-match-p "\\`[a-z0-9]+\\(?:-[a-z0-9]+\\)*\\'" slug)
          (user-error "WP の slug は英小文字・数字・ハイフンにする: %s" slug)))
      (expand-file-name
       (format "%s-%s.org" (format-time-string "%Y%m%d" time) slug)
       (expand-file-name (pcase target
                           ('public "wp")
                           ('secret "secret/wp")
                           (_ (format "secret/pj/%s/wp" target)))
                         root)))

    (defun my/org-wp-read-project (root slug)
      "ROOT/secret/pj/SLUG/project.org の先頭見出しから、案件の slug・ID・題名・カテゴリーを返す。"
      (let ((file (expand-file-name (format "secret/pj/%s/project.org" slug) root)))
        (when (file-exists-p file)
          (with-temp-buffer
            (insert-file-contents file)
            (delay-mode-hooks (org-mode))
            (goto-char (point-min))
            (when (re-search-forward org-heading-regexp nil t)
              (beginning-of-line)
              (let ((end (save-excursion (or (outline-next-heading) (point-max)))))
                (list :slug slug
                      :id (org-entry-get nil "ID")
                      :title (org-get-heading t t t t)
                      :category (save-excursion
                                  (when (re-search-forward
                                         "^[ \t]*:CATEGORY:[ \t]+\\(.+?\\)[ \t]*$" end t)
                                    (match-string-no-properties 1))))))))))

    (defun my/org-wp-template-string (project id time)
      "WP ファイルの capture テンプレートを返す。PROJECT は `my/org-wp-read-project' の値か nil。"
      (let ((date (format-time-string "%Y-%m-%d" time))
            (dow (aref ["日" "月" "火" "水" "木" "金" "土"]
                       (string-to-number (format-time-string "%w" time)))))
        (concat
         "#+DATE: " date "\n"
         (when project
           (concat (when-let* ((c (plist-get project :category)))
                     (format "#+CATEGORY: %s\n" c))
                   (format "#+filetags: :pj@%s:\n" (plist-get project :slug))))
         "* TODO %^{WP の題名} [/]\n"
         ":PROPERTIES:\n"
         (format ":ID:       %s\n" id)
         ":COOKIE_DATA: todo recursive\n"
         (when project ":DIR:      ../files/\n")
         (format ":MODIFIED: [%s]\n" (format-time-string "%Y-%m-%d %H:%M:%S" time))
         ":END:\n\n"
         (if project
             (format "[[id:%s][%s]] の%%?\n" (plist-get project :id) (plist-get project :title))
           "%?\n")
         "\n** やること\n*** NEXT\n** 経過\n"
         (format "- [%s %s] 着手した\n" date dow))))

    (defvar my/org-capture-wp--file nil
      "capture 中の WP ファイルのパス。`my/org-capture-wp-template' が設定する。")

    (defun my/org-capture-wp-template ()
      "案件と slug を尋ねて保存先を決め、WP ファイルのテンプレートを返す。
org-capture は保存先より先にテンプレートを評価するので、ここで尋ねる。"
      (let* ((root (file-name-as-directory org-roam-directory))
             (pj-dir (expand-file-name "secret/pj" root))
             (slugs (when (file-directory-p pj-dir)
                      (seq-filter
                       (lambda (d) (file-exists-p (expand-file-name (concat d "/project.org") pj-dir)))
                       (directory-files pj-dir nil "\\`[^.]"))))
             (no-pj-secret "(案件なし・secret)")
             (no-pj-public "(案件なし・公開)")
             (choice (completing-read "案件: " (append slugs (list no-pj-secret no-pj-public)) nil t))
             (target (cond ((equal choice no-pj-secret) 'secret)
                           ((equal choice no-pj-public) 'public)
                           (t choice)))
             (file (my/org-wp-file-path root target
                                        (read-string "WP の slug（英小文字・数字・ハイフン）: ")
                                        (current-time))))
        (when (file-exists-p file)
          (user-error "WP ファイルが既にある: %s" file))
        (make-directory (file-name-directory file) t)
        (setq my/org-capture-wp--file file)
        (my/org-wp-template-string (and (stringp target) (my/org-wp-read-project root target))
                                   (upcase (org-id-new))
                                   (current-time))))

    (defun my/org-capture-wp-file ()
      (or my/org-capture-wp--file
          (user-error "WP ファイルの保存先が決まっていない")))

    (defun my/org-new-random-file (parent-dir id num-subdir)
      (let* ((pref (substring id 0 num-subdir))
             (suff (substring id num-subdir))
             (dir (f-join
                   org-roam-directory
                   parent-dir pref))
             (file (f-join dir (format "%s.org" suff))))
        (make-directory dir t)
        file))

    (defun my/org-capture-inbox-file ()
      (my/org-new-random-file
       "inbox" (string-replace "-" "" (org-id-new)) 2))

    (defun my/org-capture-ref-file ()
      (my/org-new-random-file
       "refs" (string-replace "-" "" (org-id-new)) 2))

    (defun my/iso-today ()
      (format-time-string "%Y-%m-%d"))

    (defun my/org-capture-file-this-year ()
      (f-join
       org-directory
       "diary"
       (format-time-string "%Y.org")))

    (defun my/org-capture-file-today ()
      (f-join
       org-directory
       "diary"
       (format-time-string "%Y")
       (format-time-string "%Y-%m-%d.org")))

    (defun my/get-major-mode (f)
      "get major-mode for F"
      (with-current-buffer (find-buffer-visiting f)
        (replace-regexp-in-string "-mode" "" (format "%s" major-mode))))

    (defun my/get-local-git-repo ()
      "returns github.com/repo/name"
      (let ((repo (magit-repository-local-repository)))
        (string-match "\\([^\\/]+\\/[^\\/]+\\/[^\\/]+\\)\\/$" repo)
        (match-string 1 repo)))

    (defun my/book-templeate-from-url (url)
      (unless (executable-find "bookinfo")
        (error "Requires \"bookinfo\" command"))
      (let ((info
             (ignore-errors
               (json-read-from-string
                (shell-command-to-string
                 (s-join " "
                         (mapcar
                          #'shell-quote-argument
                          `("bookinfo" ,url))))))))
        (unless info
          (setq info `((url . ,url)(name . "%?"))))
        (format
         "%s
:PROPERTIES:
:price: %s
:name: %s
:author: %s
:isbn:
:added_at: %s
:bought_at:
:read_at:
:store_name: %s
:store_url: %s
:ebook: %s
:ebook_url:
:END:
"
         (cdr (assq 'name info))
         (cdr (assq 'price info))
         (cdr (assq 'name info))
         (cdr (assq 'author info))
         (format-time-string "[%Y-%m-%d]")
         (cdr (assq 'store info))
         (cdr (assq 'url info))
         (cdr (assq 'ebook info)))
        ))

    (defun my/org-capture-journal-today-directory ()
      (let* ((d (f-join
                 org-roam-directory
                 "journal"
                 (format-time-string "%Y/%m/%d"))))
        (make-directory d t)
        d))

    (defun my/org-capture-file-journal ()
      (let* ((d (my/org-capture-journal-today-directory))
             (fnow (f-join d (format-time-string "%H%M%S.org"))))
        fnow))

    (defun my/url-for-reference (url)
      (let* ((p (url-generic-parse-url url))
             (u (concat
                 (url-type p)
                 "://"
                 (url-host p)
                 (url-filename p))))
        (replace-regexp-in-string "/$" "" u)))

    (defun my/org-find-reference (url)
      (when-let* ((url-ref (my/url-for-reference url))
                  (url-ref (replace-regexp-in-string "^https?:" "" url-ref))
                  (res (org-roam-db-query
                          [:select [node-id]
                                   :from refs
                                   :where (= ref $s1)]
                          url-ref))
                  (node-id (caar res)))
        (org-roam-node-from-id node-id)))

    (defun my/switch-to-buffer-capture-new-reference (status)
      (let* ((dom (libxml-parse-html-region url-http-end-of-headers (point-max)))
             (title (dom-text (dom-by-tag dom 'title))))
        (with-current-buffer (window-buffer (selected-window))
          (org-edit-headline title))
        ))

    (defun my/capture-new-reference-find-dup ()
      (let* ((url (org-entry-get nil "ROAM_REFS"))
             (url (string-trim url "\"" "\""))
             (dup-node (my/org-roam-reference-already-exists url))
             (capture-buffer (buffer-name)))
        (when dup-node
          (org-roam-node-visit dup-node)
          (kill-buffer capture-buffer))
        dup-node))

    (defun my/capture-new-reference-find-dup-update-title ()
      (let ((url (org-entry-get nil "ROAM_REFS")))
        (unless (my/capture-new-reference-find-dup)
          (when url
            (url-retrieve url 'my/switch-to-buffer-capture-new-reference)))))

    (defun my/org-roam-reference-already-exists (url &rest visit)
      (let* ((url (my/url-for-reference url))
             (dup-node (my/org-find-reference url)))
        (when (and dup-node visit)
          (org-roam-node-visit dup-node t))
        dup-node))

    )

  (use-package org-superstar :ensure t
    :hook (org-mode . org-superstar-mode)

    :custom
    ;; Set different bullets, with one getting a terminal fallback.
    ;; (org-superstar-headline-bullets-list '("◉" ("🞛" ?◈) "○" "▷"))
    ;; Stop cycling bullets to emphasize hierarchy of headlines.
    ;; (org-superstar-cycle-headline-bullets nil)
    ;; Hide away leading stars on terminal.
    (org-superstar-leading-fallback ?\s)

    :custom-face
    (org-superstar-item          ((t (:height 1.2))))
    (org-superstar-header-bullet ((t (:height 1.2))))
    (org-superstar-leading       ((t (:height 1.3))))
    )

  (use-package org-attach
    :custom
    (org-attach-directory (f-join org-directory "data"))

    :config
    (use-package org-attach-git)

    (defun my/org-attach-secret-id-dir (file secret-root)
      "FILE が SECRET-ROOT 配下なら、その添付の書き先 SECRET-ROOT/data/ を返す。"
      (when file
        (let ((root (file-name-as-directory (file-truename secret-root))))
          (when (string-prefix-p root (file-truename file))
            (file-name-as-directory (expand-file-name "data" root))))))

    (defun my/org-attach-use-secret-dir ()
      "secret のノートの添付を emacs-data ではなく secret/data/ に書く。"
      (when-let* ((dir (my/org-attach-secret-id-dir
                        buffer-file-name (f-join org-directory "roam" "secret"))))
        (setq-local org-attach-id-dir dir)))

    (add-hook 'org-mode-hook #'my/org-attach-use-secret-dir)
    )

  (use-package org-download :ensure t
    :commands
    (org-download-clipboard
     org-download-delete
     org-download-screenshot)

    :custom
    (org-download-method 'attach)
    (org-download-screenshot-method "screencapture -i %s")

    :init
    (defvar org-download-map (make-sparse-keymap))
    (define-prefix-command 'org-download-map)
    (define-key org-download-map "c" #'org-download-clipboard)
    (define-key org-download-map "d" #'org-download-delete)
    (define-key org-download-map "s" #'org-download-screenshot)

    :general
    (:keymaps 'org-mode-map
              :states '(normal insert)
              "C-c d" #'org-download-map)
    (:states 'normal
             "<localleader>d" #'org-download-map)
    )

  (use-package org-http-inline-image
    :vc (:url "https://github.com/misohena/org-inline-image-fix"
              :rev :newest)
    :config
    (org-http-inline-image-activate)
    )

  (use-package japanese-holidays :ensure t
    :hook
    (calendar-today-visible . japanese-holiday-mark-weekend)
    (calendar-today-invisible . japanese-holiday-mark-weekend)
    )

  (use-package holidays
    :after japanese-holidays
    :custom
    (calendar-holidays
     (append japanese-holidays holiday-local-holidays holiday-other-holidays))
    )

  (use-package calendar
    :custom
    (calendar-mark-holidays-flag t)
    )

  (use-package org-web-tools :ensure t)

  )

;;; よく行く場所へ移動する（SPC j）
;; 日付で変わる場所（今日の journal・schedule・screening）は呼ぶたびに計算する。
(defun my/jump--roam (&rest parts)
  "org-roam-directory の下のパスを返す。"
  (expand-file-name (mapconcat #'identity parts "/") org-roam-directory))

(defun my/jump--day ()
  (format-time-string "%Y/%m/%d"))

(defun my/jump--dired (dir)
  "DIR を dired で開く。無ければ作らず、在る一番近い親を開く。"
  (let ((d dir))
    (while (not (file-directory-p d))
      (setq d (file-name-directory (directory-file-name d))))
    (unless (equal d dir) (message "まだ無いので %s を開きます" d))
    (dired d)))

(defun my/jump-journal-today ()
  "今日の journal ディレクトリ（公開側）を開く。"
  (interactive)
  (my/jump--dired (my/jump--roam "journal" (my/jump--day))))

(defun my/jump-secret-journal-today ()
  "今日の journal ディレクトリ（secret 側）を開く。"
  (interactive)
  (my/jump--dired (my/jump--roam "secret" "journal" (my/jump--day))))

(defun my/jump-schedule ()
  "今日の schedule.org を開く。"
  (interactive)
  (find-file (my/jump--roam "journal" (my/jump--day) "schedule.org")))

(defun my/jump-screening ()
  "今日の screening.org を開く。今日の分が無ければ一番新しいものを開く。"
  (interactive)
  (let ((today (my/jump--roam "secret" "journal" (my/jump--day) "screening.org")))
    (if (file-exists-p today)
        (find-file today)
      (let ((latest (car (last (sort (file-expand-wildcards
                                      (my/jump--roam "secret" "journal" "*" "*" "*" "screening.org"))
                                     #'string<)))))
        (if (not latest)
            (user-error "screening.org がありません")
          (message "今日の分は無いので最新の %s を開きます"
                   (file-relative-name latest org-roam-directory))
          (find-file latest))))))

(defun my/jump--pj-slugs ()
  (directory-files (my/jump--roam "secret" "pj") nil "\\`[^.]"))

(defun my/jump-pj (slug &optional dir)
  "案件 SLUG の project.org を開く。C-u 付きなら案件のディレクトリを dired で開く。"
  (interactive (list (completing-read "案件: " (my/jump--pj-slugs) nil t)
                     current-prefix-arg))
  (if dir
      (dired (my/jump--roam "secret" "pj" slug))
    (find-file (my/jump--roam "secret" "pj" slug "project.org"))))

(defun my/jump--targets ()
  (append
   '(("journal（今日）"        . my/jump-journal-today)
     ("journal secret（今日）" . my/jump-secret-journal-today)
     ("schedule（今日）"       . my/jump-schedule)
     ("screening"              . my/jump-screening))
   (mapcar (lambda (s) (cons (concat "pj " s) (apply-partially #'my/jump-pj s)))
           (my/jump--pj-slugs))))

(defun my/jump ()
  "よく行く場所を名前で選んで開く。"
  (interactive)
  (let* ((targets (my/jump--targets))
         (key (completing-read "移動先: " targets nil t)))
    (funcall (cdr (assoc key targets)))))

(with-eval-after-load 'evil
  (evil-define-key nil 'global
    (kbd "<leader>j j")   #'my/jump-journal-today
    (kbd "<leader>j J")   #'my/jump-secret-journal-today
    (kbd "<leader>j s")   #'my/jump-schedule
    (kbd "<leader>j S")   #'my/jump-screening
    (kbd "<leader>j p")   #'my/jump-pj
    (kbd "<leader>j SPC") #'my/jump))


(use-package ob
  :after org
  :hook
  (org-babel-after-execute . org-display-inline-images)
  :custom
  (org-confirm-babel-evaluate nil)
  (org-babel-C++-compiler "g++ -Wall -Wextra -std=c++14")
  (org-babel-default-header-args
   (append org-babel-default-header-args '((:exports . "both") (:eval . "no-export"))))
  :config
  ;; https://emacs.stackexchange.com/questions/21124/execute-org-mode-source-blocks-without-security-confirmation
  ;; (defun my/org-confirm-babel-evaluate (lang body)
  ;;   (not (member lang
  ;;                '(
  ;;                  "C"
  ;;                  "cpp"
  ;;                  "dot"
  ;;                  "elisp"
  ;;                  "go"
  ;;                  "js"
  ;;                  "plantuml"
  ;;                  "python"
  ;;                  "restclient"
  ;;                  "sh"
  ;;                  "shell"
  ;;                  "ts"
  ;;                  "typescript"
  ;;                  "uml"
  ;;                  ))))

  (defun my/yes-or-no (s)
    (or (string= "yes" s) (string= "no" s)))

  (defmacro my/define-org-babel-lsp-prep (lang)
    "LANG で指定された言語に対して org-babel-edit-prep 関数を定義し、
それを org-babel-edit-prep-completion-hook に追加する。
LANG はシンボル (例: python, emacs-lisp)。"
    (let* ((lang-name (symbol-name lang))
           (func-name (intern (concat "org-babel-edit-prep:" lang-name))))
      `(progn
         (defun ,func-name (babel-info)
           ,(concat "Prepare org-src buffer for " lang-name " with LSP, respecting :tangle and :dir arguments.")
           (let* ((args (->> babel-info caddr))
                  (tangle (alist-get :tangle args))
                  (dir (alist-get :tangle args))
                  (buf-name (if (my/yes-or-no tangle)
                                (make-temp-file (concat "lsp-org-src-" ,lang-name "-"))
                              tangle))
                  (dir-name (if (my/yes-or-no dir)
                                default-directory
                              dir)))
             (setq-local buffer-file-name buf-name)
             (setq-local default-directory dir-name)
             (lsp)))

         (with-eval-after-load 'org
           (add-hook 'org-babel-edit-prep-completion-hook #',func-name)))))

  (my/define-org-babel-lsp-prep python)
  (my/define-org-babel-lsp-prep typescript)

  (use-package ob-restclient :ensure t)

  (use-package ob-exp
    :custom
    (org-export-use-babel t))

  (use-package ob-plantuml
    :after ob
    :hook
    (ob-async-pre-execute-src-block
     . (lambda ()
         (setq org-plantuml-jar-path "~/lib/java/plantuml.jar")))
    :custom
    (org-plantuml-jar-path my/plantuml-jar-path)
    (plantuml-server-url nil)
    :config
    (push (cons ':java my/plantuml-java-options) org-babel-default-header-args:plantuml)
    (push (cons ':cmdline (s-join " " my/plantuml-jar-args)) org-babel-default-header-args:plantuml)
    (push '(:cache . "yes") org-babel-default-header-args:plantuml)
    )

  (use-package ob-mermaid :ensure t
    :after ob
    :custom
    (org-babel-default-header-args:mermaid
     (append org-babel-default-header-args:mermaid '((:cache . "yes"))))
    :config
    (setq mermaid-config-file "~/.config/mermaid/config.json"))

  (use-package ob-python
    :after ob

    :custom
    (org-babel-python-command "python")
    (org-babel-default-header-args:python '((:cache . "yes") (:results . "output")))

    :config
    (defun my/org-babel-python-set-python-command (old-func &rest args)
      (setq-local org-babel-python-command (my/find-venv-python-or-global)))
    (advice-add
     'org-babel-execute:python :before
     #'my/org-babel-python-set-python-command)
    )

  (use-package ob-C
    :after ob
    :custom
    (org-babel-default-header-args:C '((:cache . "yes")))
    (org-babel-default-header-args:C++
     (append org-babel-default-header-args:C '((:includes . "<iostream>"))))
    )

  (use-package ob-async :ensure t
    :after ob
    :config
    ;; https://github.com/astahlman/ob-async/issues/75
    (defun no-hide-overlays (orig-fun &rest args)
      (setq org-babel-hide-result-overlays nil))
    (advice-add 'ob-async-org-babel-execute-src-block :before #'no-hide-overlays)

    (when (string> org-version "9.6")
      ;; Fix for using #+CALL: to earn error
      (advice-remove 'org-babel-execute-src-block 'ob-async-org-babel-execute-src-block)
      (defun ob-async-org-babel-execute-src-block-fixed (&optional orig-fun arg info params executor-type)
        (ob-async-org-babel-execute-src-block orig-fun arg info params))
      (advice-add 'org-babel-execute-src-block :around 'ob-async-org-babel-execute-src-block-fixed))
    )

  (use-package ob-js
    :config
    (setq org-babel-js-function-wrapper
          "require('util').inspect(function(){\n%s\n}());")
    )

  (use-package ob-typescript :ensure t
    :config
    (push '("ts" . typescript) org-src-lang-modes)
    (org-babel-make-language-alias "ts" "typescript")
    )

  (use-package ob-go :ensure t)

  ;; https://github.com/astahlman/ob-async/issues/61
  ;; for ob-async
  (org-babel-do-load-languages
   'org-babel-load-languages
   '(
     (emacs-lisp . t)
     (mermaid . t)
     (org . t )
     (plantuml . t)
     (python . t)
     (shell . t)
     )
   )
  )

(use-package ox
  :after org

  :custom
  (org-export-headline-levels 5)
  (org-export-use-babel t)
  (org-export-with-broken-links t)
  (org-export-with-section-numbers nil)
  (org-export-with-sub-superscripts '{})
  (org-export-with-toc nil)

  :config

  (use-package ox-gfm :ensure t)

  (use-package ox-hugo :ensure t)

  (use-package ox-html
    :custom
    (org-html-head-include-scripts nil)
    (org-html-head-include-default-style nil)
    (org-html-head "\
<link rel=\"stylesheet\" href=\"https://cdn.simplecss.org/simple.min.css\" />
<link rel=\"stylesheet\" href=\"https://cdnjs.cloudflare.com/ajax/libs/highlight.js/11.9.0/styles/tokyo-night-dark.min.css\" id=\"hljs-css\">
<script src=\"https://cdnjs.cloudflare.com/ajax/libs/highlight.js/11.9.0/highlight.min.js\"></script>
<script src=\"https://cdnjs.cloudflare.com/ajax/libs/highlight.js/11.9.0/languages/lisp.min.js\"></script>
")
    (org-html-postamble t)
    (org-html-postamble-format
     '(("en" "\
<p class=\"date\">Date: %d</p>
<p class=\"author\">Author: %a</p>
")))
    (org-html-validation-link nil)
    (org-html-mathjax-options
     '((path "https://cdn.mathjax.org/mathjax/latest/MathJax.js?config=TeX-AMS-MML_HTMLorMML")
       (scale "100")
       (align "center")
       (font "TeX")
       (linebreaks "false")
       (autonumber "AMS")
       (indent "0em")
       (multlinewidth "85%")
       (tagindent ".8em")
       (tagside "right"))
     )
    (org-html-htmlize-output-type nil) ;; non-nil cause error when exports org text as src block
    (org-html-text-markup-alist
     (cons '(code . "<kbd>%s</kbd>")
           org-html-text-markup-alist))
    )

  (use-package org-re-reveal :ensure t
    :custom
    (org-re-reveal-root "https://cdn.jsdelivr.net/npm/reveal.js")
    (org-re-reveal-revealjs-version "4")
    (org-re-reveal-theme "white")
    (org-re-reveal-transition "none")
    (org-re-reveal-hlevel 5)
    )

  (use-package ox-rst :ensure t
    :custom
    (org-rst-code-block 'code-block)
    (org-rst-headline-underline-characters '(?= ?- ?~ ?' ?^ ?+))
    )
  )

(use-package org-agenda
  :commands (org-agenda org-refile)
  :demand t

  :preface
  (defvar my/org-sub-todo-progress-regexp "\\[\\([0-9]+/[0-9]+\\|[0-9]+%\\)\\]")

  (defun my/org-in-project-p ()
    "いずれかの祖先見出しが未完了 TODO かつ進捗クッキー付き（プロジェクト配下）なら non-nil。"
    (save-excursion
      (org-back-to-heading t)
      (let ((found nil))
        (while (and (not found) (org-up-heading-safe))
          (let ((comps (org-heading-components)))
            (when (and (member (nth 2 comps) org-not-done-keywords)
                       (string-match-p my/org-sub-todo-progress-regexp
                                       (or (nth 4 comps) "")))
              (setq found t))))
        found)))

  (defun my/org-wp-stuck-p ()
    "見出しが進行中の WP で、子孫に NEXT・STARTED の見出しが無ければ non-nil。
WP は SOMEDAY 以外の未完了 TODO で、見出しに進捗クッキーがあるもの。"
    (save-excursion
      (org-back-to-heading t)
      (let ((comps (org-heading-components))
            (case-fold-search nil))
        (and (member (nth 2 comps) org-not-done-keywords)
             (not (equal (nth 2 comps) "SOMEDAY"))
             (string-match-p my/org-sub-todo-progress-regexp (or (nth 4 comps) ""))
             (let ((end (save-excursion (org-end-of-subtree t t))))
               (forward-line 1)
               (not (re-search-forward "^\\*+ +\\(?:NEXT\\|STARTED\\)\\(?: \\|$\\)" end t)))))))

  (defconst my/org-agenda-category-width 18
    "agenda の todo 行のカテゴリー欄の幅。末尾の「:」を含む。")

  (defun my/org-agenda-category-label ()
    "agenda の prefix のカテゴリー欄の文字列を返す。幅は my/org-agenda-category-width。
/wp/ 配下の WP は、最上位見出しの題名（TODO キーワード・進捗クッキーを除く）を使う。
#+CATEGORY が無くファイル名が代用されていれば題名を詰める。
#+CATEGORY があれば「案件名/題名」にし、案件名は幅 8 まで、題名は残りに詰める。
それ以外はカテゴリーを右詰めで埋める。"
    (let* ((w my/org-agenda-category-width)
           (cat (or (org-get-category) ""))
           (file (buffer-file-name (org-base-buffer (current-buffer))))
           (wp (and file (string-match-p "/wp/" file)))
           (title (and wp
                       (save-excursion
                         (org-back-to-heading t)
                         (while (> (org-current-level) 1) (org-up-heading-safe))
                         (string-trim
                          (replace-regexp-in-string
                           "\\[[0-9/%]*\\]" "" (or (nth 4 (org-heading-components)) "")))))))
      (cond
       ((and wp (equal cat (file-name-base file)))
        (truncate-string-to-width
         (concat (truncate-string-to-width title (- w 2) nil nil "…") ":")
         w nil ?\s))
       ((and wp (not (string-empty-p cat)))
        (let* ((c (truncate-string-to-width cat 8 nil nil "…"))
               (rest (- w (string-width c) 2)))
          (truncate-string-to-width
           (concat c "/" (truncate-string-to-width title rest) ":")
           w nil ?\s)))
       (t (truncate-string-to-width (concat cat ":") w nil ?\s)))))

  (defun my/org-agenda-skip-unless-stuck-wp ()
    "止まっている WP 以外を agenda から外す skip 関数。"
    (unless (my/org-wp-stuck-p)
      (save-excursion (or (outline-next-heading) (point-max)))))

  ;; "t"/"w" の Tasks 系コマンドで共有するブロック
  (defvar my/org-agenda-block-deadline-scheduled
    '(agenda "" ((org-agenda-entry-types '(:deadline :scheduled))
                 (org-agenda-skip-function
                  '(org-agenda-skip-entry-if 'todo 'done)))))

  (defvar my/org-agenda-todos-skip-function
    '(or (org-agenda-skip-subtree-if
          'scheduled 'deadline
          'regexp my/org-sub-todo-progress-regexp)
         (org-agenda-skip-entry-if
          'todo '("SOMEDAY" "NEXT" "STARTED" "ASK"))
         ;; プロジェクト配下の子 TODO は隠す。次の一手は NEXT/STARTED で明示し Next Actions に出す
         (and (my/org-in-project-p) (save-excursion (org-end-of-subtree t)))))

  (defvar my/org-agenda-block-next
    '(todo "NEXT|STARTED"
           ((org-agenda-skip-function
             '(org-agenda-skip-entry-if 'regexp my/org-sub-todo-progress-regexp))
            (org-agenda-overriding-header "Next Actions: "))))

  (defvar my/org-agenda-block-ask
    '(todo "ASK" ((org-agenda-overriding-header "Ask: "))))

  (defvar my/org-agenda-block-deadlines
    '(todo 'todo ((org-agenda-skip-function
                   '(org-agenda-skip-entry-if 'notdeadline 'todo '("SOMEDAY")))
                  (org-agenda-sorting-strategy '(deadline-up))
                  (org-agenda-overriding-header "Deadlines: "))))

  (defvar my/org-agenda-block-wp
    '(todo 'todo ((org-agenda-skip-function
                   '(org-agenda-skip-entry-if
                     'notregexp my/org-sub-todo-progress-regexp))
                  (org-agenda-overriding-header "WP: "))))

  (defvar my/org-agenda-block-stuck-wp
    '(todo 'todo ((org-agenda-skip-function #'my/org-agenda-skip-unless-stuck-wp)
                  (org-agenda-overriding-header "Stuck WP: "))))

  (defvar my/org-agenda-block-someday
    '(todo "SOMEDAY" ((org-agenda-overriding-header "Someday: "))))

  :custom
  (org-agenda-inhibit-startup t)
  (org-agenda-window-setup 'current-window)
  (org-agenda-restore-windows-after-quit t)
  (org-agenda-current-time-string "← now")
  (org-agenda-skip-unavailable-files t)
  (org-agenda-time-grid ;; Format is changed from 9.1
   '((daily today require-timed)
     (0900 01000 1100 1200 1300 1400 1500 1600 1700 1800 1900 2000 2100 2200 2300 2400)
     "-"
     "────────────────"))
  (org-refile-targets '((org-agenda-files :maxlevel . 2)))
  (org-agenda-files `(,org-directory))
  (org-agenda-prefix-format
   '((agenda . " %i %-12:c%?-12t% s")
     (todo . " %i %(my/org-agenda-category-label)")
     (tags . " %i %-12:c")
     (search . " %i %-12:c")))
  (org-agenda-span 'day)
  (org-agenda-clockreport-parameter-plist '(:link t :maxlevel 2 :fileskip0 t :tags t :hidefiles t))
  (org-agenda-cmp-user-defined #'my/org-agenda-sort-by-property-created)

  ;; entry is project            : 'notregexp my/org-sub-todo-progress-regexp
  ;; entry is not project        : 'regexp my/org-sub-todo-progress-regexp
  ;; entry is not project subtree: 'regexp my/org-sub-todo-progress-regexp
  (org-agenda-custom-commands
   `(("A" "Agenda TODOs only"
      ((agenda "" ((org-agenda-skip-function
                   '(org-agenda-skip-entry-if 'todo 'done))))))
     ("a" "Agenda" ((agenda)))
     ("t" "Tasks"
      (,my/org-agenda-block-deadline-scheduled
       ,my/org-agenda-block-next
       ,my/org-agenda-block-ask
       (todo 'todo ((org-agenda-skip-function my/org-agenda-todos-skip-function)
                    (org-agenda-overriding-header "TODOs: ")))
       ,my/org-agenda-block-deadlines
       ,my/org-agenda-block-wp
       ,my/org-agenda-block-someday)
      ;; 期間を限定せず、TODO を含む全ファイルを対象にする
      ((org-agenda-files (my/org-agenda-files-todo))))
     ("w" "Tasks for Work"
      (,my/org-agenda-block-deadline-scheduled
       ,my/org-agenda-block-next
       ,my/org-agenda-block-ask
       (tags-todo "Work" ((org-agenda-skip-function my/org-agenda-todos-skip-function)
                          (org-agenda-overriding-header "TODOs: ")))
       ,my/org-agenda-block-deadlines
       ,my/org-agenda-block-wp
       ,my/org-agenda-block-someday))
     ("n" "Next Tasks"
      (,my/org-agenda-block-next))
     ("r" "GTD review"
      ((tags-todo "CATEGORY=\"Inbox\"" ((org-agenda-overriding-header "Inbox: ")))
       ,my/org-agenda-block-stuck-wp
       (todo "SOMEDAY" ((org-agenda-overriding-header "SOMEDAY: ")))
       ))
     ("b" "Books"
      ((tags "+LEVEL=2"
             ((org-agenda-files '("books.org"))))))
     ("p" "Published"
      ((todo "PUBLISH|DRAFT"))
      ((org-agenda-overriding-header "Recentry Modified Files:")
       (org-agenda-sorting-strategy '(user-defined-up))
       (org-agenda-view-columns-initially t)
       (org-overriding-columns-format "%TODO %CATEGORY %40ITEM %MODIFIED %CREATED")
       (org-agenda-sorting-strategy '(timestamp-down))))
     ("x" "Headings created recentry"
      tags "+LEVEL=1+CREATED>=\"<-2w>\""
      ((org-agenda-sorting-strategy '(user-defined-up))
       (org-agenda-view-columns-initially t)
       (org-overriding-columns-format "%CATEGORY %TODO %40ITEM %MODIFIED %CREATED")
       ))
     ("j" "Journals"
      ((tags "+LEVEL=1+Journal"
             ((org-agenda-overriding-header "Journals:")))
       (tags "+LEVEL=1+Reference+CREATED>=\"<-2w>\""
             ((org-agenda-overriding-header "References:"))))
      ((org-agenda-view-columns-initially t)
       (org-overriding-columns-format "%TODO %ITEM")
       (org-agenda-sorting-strategy '(user-defined-up))))
     ("s" "Claude sessions"
      ((tags "+LEVEL=1+SessionBrief+MODIFIED>=\"<-2w>\""
             ((org-agenda-overriding-header "Sessions:"))))
      ;; org-agenda-files を :SessionBrief: を含む全ファイルに差し替えた上で、
      ;; MODIFIED が直近2週間のセッションだけを一覧に出す
      ((org-agenda-files (my/org-agenda-files-sessions))
       (org-agenda-sorting-strategy '(timestamp-down))))
     ))

  :hook
  (after-init . my/init-org-agenda-files)

  :config
  (defvar my/true-org-directory (file-truename org-directory))

  (defun my/org-agenda-skip-entry-is-project ()
    "Skip entry if it is a project (has sub-todo progress)."
    (when (org-entry-get (point) "TODO")
      (if (string-match my/org-sub-todo-progress-regexp
                        (or (org-entry-get (point) "TODO") ""))
        (org-agenda-skip-entry-if 'todo 'done)
        nil)))

  (defun my/make-sequence (end &optional beg)
    (let ((l '())
          (beg (or beg 0)))
      (dotimes (i (- end beg))
        (push (+ i beg) l))
      (reverse l)))

  (defun my/timestamps-days-offsets (offsets)
    (let ((t1 (current-time))
          (aday (* 24 60 60)))
      (mapcar
       #'(lambda (i)
           (format-time-string
            "%Y-%m-%d"
            (time-add t1 (* i aday))))
       offsets))
    )

  (when (executable-find "rg")

    ;; secret は独立 git リポジトリで親の .gitignore に無視されるため明示的に加える
    (defvar my/rg-org-directories
      ;; secret は独立 git リポジトリで親の .gitignore に無視されるため明示的に加える
      (list org-directory
            (f-join org-directory "roam" "secret")))

    (defvar my/rg-agenda-exclude-globs
      ;; archived は .gitignore 対象外。refs/data には agenda 対象が 1 件も無いのに
      ;; 走査エントリの 3 割を占める
      '("!**/archived/**/*.org"
        "!**/refs/**"
        "!**/data/**"))

    (defvar my/org-agenda-files-cache-file
      (expand-file-name "org-agenda-files.eld" "~/.cache/emacs/")
      "前回の `org-agenda-files' の保存先。起動時はまずこれを読む。")

    (defun my/list-agenda-files--command (regexes extra-filters timeout-seconds)
      "rg を起動するコマンド (PROGRAM ARGS...) を組み立てる。
REGEXES is a regex string, or a list of them searched in a single rg pass
as an alternation. ディレクトリ走査が支配的なので、まとめるほど速い。
EXTRA-FILTERS are additional rg glob patterns (e.g. \"!**/foo/**\")."
      (let* ((regex (mapconcat (lambda (r) (concat "(?:" r ")"))
                               (if (listp regexes) regexes (list regexes))
                               "|"))
             (filters (append my/rg-agenda-exclude-globs extra-filters))
             (dirs (mapcar (lambda (d)
                             (expand-file-name (file-name-as-directory d)))
                           my/rg-org-directories))
             ;; -L は付けない: Emacs ロックファイル(.#*)の dangling symlink を追従して os error 2 になる
             ;; --no-messages は stderr も空にするので、出力にエラー行は混ざらない
             (rg-args (append '("-l" "--no-messages")
                              (mapcan (lambda (g) (list "-g" g)) filters)
                              (list "-e" regex "--")
                              dirs))
             ;; 暴走時の安全弁
             (timeout (or (executable-find "timeout")
                          (executable-find "gtimeout"))))
        (if timeout
            (append (list timeout (number-to-string timeout-seconds) "rg") rg-args)
          (cons "rg" rg-args))))

    (defun my/list-agenda-files--report (status label)
      (cond
       ((memq status '(0 1)) nil)       ; 0=マッチ, 1=マッチなし
       ((eq status 124)                 ; timeout: 出力が途中で欠ける
        (warn "%s: rg timed out; agenda files may be incomplete" label))
       ;; その他(2=走査中の一時 I/O エラー等)はマッチ自体は出力済みなので出力を使う
       (t (message "%s: rg exited with %s (using partial results)" label status))))

    (defun my/list-agenda-files (regexes &optional extra-filters)
      "REGEXES に一致する org ファイルを同期的に列挙する。
呼び出し元をブロックするので、起動時は `my/list-agenda-files-async' を使う。"
      (let ((cmd (my/list-agenda-files--command regexes extra-filters 15)))
        (with-temp-buffer
          (let ((status (apply #'call-process (car cmd) nil '(t nil) nil (cdr cmd)))
                (out (split-string (buffer-string) "\n" t)))
            (my/list-agenda-files--report status "my/list-agenda-files")
            out))))

    (defun my/list-agenda-files-async (regexes callback &optional extra-filters)
      "REGEXES に一致する org ファイルを非同期に列挙し、そのリストで CALLBACK を呼ぶ。"
      (let* ((cmd (my/list-agenda-files--command regexes extra-filters 60))
             (chunks nil))
        (make-process
         :name "my-list-agenda-files"
         :buffer nil
         :noquery t
         :connection-type 'pipe
         :command cmd
         :filter (lambda (_proc chunk) (push chunk chunks))
         :sentinel
         (lambda (proc _event)
           (when (memq (process-status proc) '(exit signal))
             (my/list-agenda-files--report (process-exit-status proc)
                                           "my/list-agenda-files-async")
             (funcall callback
                      (split-string (apply #'concat (nreverse chunks)) "\n" t)))))))

    (defun my/org-agenda-files--write-cache (files)
      (make-directory (file-name-directory my/org-agenda-files-cache-file) t)
      (with-temp-file my/org-agenda-files-cache-file
        (prin1 files (current-buffer))))

    (defun my/org-agenda-files--read-cache ()
      (when (file-readable-p my/org-agenda-files-cache-file)
        (ignore-errors
          (with-temp-buffer
            (insert-file-contents my/org-agenda-files-cache-file)
            (read (current-buffer))))))

    (defun my/org-agenda-files-regexp-todo ()
      (let ((states "TODO|NEXT|STARTED|WAITING|SOMEDAY|ASK"))
        (concat "^\\*+ (" states ")\\b")))

    (defun my/org-agenda-files-regexp-tags ()
      (let ((tags ":Meeting:"))
        (concat "^\\*+.*(" tags ")")))

    (defun my/org-agenda-files-regexp-recent ()
      (when-let* ((d (my/timestamps-days-offsets (my/make-sequence 8 -6)))
                  (dates (s-join "|" d))) ;; 2 weeks
        (concat "[\\[<](" dates ")")))

    (defun my/org-agenda-files-todo ()
      (my/list-agenda-files (my/org-agenda-files-regexp-todo)))

    (defun my/org-agenda-files-sessions ()
      (my/list-agenda-files "^\\*+.*:SessionBrief:"))

    (defun my/org-agenda-files--normalize (files)
      ;; org-agenda-file-to-front が格納する表記（abbreviate + truename）に
      ;; 正規化して揃える。表記ゆれは文字列比較ベースの重複の温床になる
      (delete-dups
       (mapcar (lambda (f) (abbreviate-file-name (file-truename f))) files)))

    (defun my/update-org-agenda-files ()
      "agenda 対象を非同期に集め直して `org-agenda-files' とキャッシュを更新する。"
      (interactive)
      (my/list-agenda-files-async
       ;; 3 条件を 1 回の rg にまとめる
       (delq nil (list (my/org-agenda-files-regexp-todo)
                       (my/org-agenda-files-regexp-tags)
                       (my/org-agenda-files-regexp-recent)))
       (lambda (files)
         (setq org-agenda-files (my/org-agenda-files--normalize files))
         (my/org-agenda-files--write-cache org-agenda-files))))

    (defun my/init-org-agenda-files ()
      "キャッシュを即座に読み込んでから、裏で `org-agenda-files' を最新化する。"
      (when-let* ((cached (my/org-agenda-files--read-cache)))
        (setq org-agenda-files cached))
      (my/update-org-agenda-files))
    )

  (defun my/org-agenda-todo-next ()
    "Org agenda todo next cycle"
    (interactive) (org-call-with-arg 'org-agenda-todo 'right)
    )

  (defun my/org-agenda-sort-by-property (prop a b)
    "Compare two agenda entries A and B based on custom property PROP
  Return non-nil if A should come before B in sorting."
    (let* ((a-pos (get-text-property 0 'org-marker a))
           (b-pos (get-text-property 0 'org-marker b))
           (value-a (org-entry-get a-pos prop))
           (value-b (org-entry-get b-pos prop)))
      (cond
       ((and value-a value-b) (if (string> value-a value-b) 1 -1))
       ((and value-a (not value-b)) 1)
       ((and value-b (not value-a)) -1)
       (t nil))))

  (defun my/org-agenda-sort-by-property-created (a b)
    (my/org-agenda-sort-by-property "CREATED" a b))

  (defun my/org-agenda-sort-by-property-modified (a b)
    (my/org-agenda-sort-by-property "MODIFIED" a b))

  (defun my/org-agenda-next-todo ()
    (interactive)
    (org-entry-get (point) "TODO")
    )

  :bind
  (:map org-agenda-mode-map
        (":" . evil-ex)
        ("G" . evil-goto-line)
        ("H" . org-agenda-do-date-earlier)
        ("K" . org-capture)
        ("L" . org-agenda-do-date-later)
        ("T" . org-agenda-todo)
        ("g" . nil)
        ("gg" . evil-goto-first-line)
        ("j" . org-agenda-next-item)
        ("k" . org-agenda-previous-item)
        ("t" . my/org-agenda-todo-next)
        ("C-b" . evil-scroll-page-up)
        ("C-f" . evil-scroll-page-down)
        )
  )

(use-package electric
  :hook (python-mode . electric-indent-mode)
  )

(use-package cc-mode
  :mode (("\\.cpp\\'" . c++-mode))
  :config
  (setq-default sp-escape-quotes-after-insert nil)
  )

(use-package python :ensure t
  :defer t

  :hook
  (python-mode
   . (lambda ()
       (when (and buffer-file-name
                  (string-match "test_.*\\.py$" buffer-file-name))
         (setq-local quickrun-option-cmdkey "python/pytest"))))

  :custom
  (python-shell-interpreter "python")
  (python-shell-interpreter-args "-m IPython --simple-prompt -i")

  :config
  (defun my/find-venv-dir ()
    (my/find-up-directory ".venv" "."))

  (defun my/find-venv-executable (cmd)
    (let ((venv (my/find-up-directory ".venv" ".")))
      (if venv
          (format "%s/bin/%s" venv cmd)
        cmd)))

  (defun my/find-venv-python-or-global ()
    (my/find-venv-executable "python"))

  (use-package py-yapf :ensure t
    :commands (py-yapf-buffer)
    )

  (use-package python-black :ensure t
    :custom (python-black-extra-args '("--skip-string-normalization"))
    :commands (pyhton-black-buffer pyhton-black-region)
    )

  (use-package py-isort :ensure t
    :general
    (:keymaps 'python-mode-map
              :states 'normal
              "<localleader>i" #'py-isort-buffer)
    (:keymaps 'python-mode-map
              :states 'visual
              "<localleader>i" #'py-isort-region)
    )
  )

(use-package sh-script
  :custom
  (sh-basic-offset 2)
  (sh-indentation 2)
  (sh-indent-for-case-label 0)
  (sh-indent-for-case-alt '+)

  :config
  (use-package shfmt :ensure t
    :general
    (:keymaps 'sh-mode-map
              :states 'normal
              "<localleader>f" #'shfmt-buffer)
    (:keymaps 'sh-mode-map
              :states 'visual
              "<localleader>f" #'shfmt-region)
    :custom
    (shfmt-arguments '("-i" "2" "-ci"))
    )
  )

(use-package sql
  :config
  (setq sql-mysql-login-params (append sql-mysql-login-params '(port)))
  (setq sql-postgres-login-params (append sql-postgres-login-params '(port))))

(use-package sql-indent :ensure t
  :after sql
  :commands sqlind-setup

  :hook
  (sqlind-minor-mode
   . (lambda ()
      (setq-local sqlind-indentation-offsets-alist
            my/sql-indentation-offsets-alist)))
  (sql-mode
   . (lambda ()
      (sqlind-minor-mode)
      (sql-set-product "postgres")))
  (sql-interactive-mode
   . (lambda ()
       (toggle-truncate-lines t)
       (sqli-add-hooks)))

  :init
  ;; https://github.com/xlighting/happy-emacs.d/blob/12e8369cd7934600703b61bb1c278d77dab0c3a2/modules/init-sql.el
  (defun sql-add-newline-first (output)
    "In a SQLi buffer,The table formatting is ugly because the top boundary of the
    table is printed on the same row as the the prompt,This fixes it"
    (replace-regexp-in-string "\\(\\w+[ ]?\\[\\((?[[:alpha:]])?\\|_\\)+\\][#>][ ]?\\)\\(.*[#>] \\)?" "\\1\n" output))
  (defun sqli-add-hooks ()
    "Add hooks to `sql-interactive-mode-hook'."
    (add-hook 'comint-preoutput-filter-functions
              'sql-add-newline-first))

  :config
  (setq sql-indent-offset 2)
  (defvar my/sql-indentation-offsets-alist
    `((select-clause)
      (insert-clause 0)
      (delete-clause 0)
      (update-clause 0)
      (select-column + sqlind-adjust-comma)
      (select-join-condition +)
      (in-select-clause + sqlind-lineup-close-paren-to-open-indentation)
      (select-table-continuation + sqlind-lineup-close-paren-to-open-indentation)
      ,@sqlind-default-indentation-offsets-alist))
  )

(use-package toml-mode :ensure t
  :mode
  ("\\Pipfile\\'"))

(use-package typescript-mode :ensure t
  :custom
  (typescript-indent-level 2)
  :mode
  ("\\.tsx?\\'"))

(use-package mermaid-mode :ensure t)

(use-package plantuml-mode :ensure t
  :custom
  (plantuml-default-exec-mode 'jar)
  (plantuml-indent-level 2)
  (plantuml-jar-args my/plantuml-jar-args)
  (plantuml-jar-path my/plantuml-jar-path)
  (plantuml-java-options my/plantuml-java-options)
  (plantuml-output-type 'svg)
  )

(use-package flycheck-plantuml :ensure t
  :hook (plantuml-mode . flycheck-plantuml-setup)
  )

(use-package vue-mode :ensure t
  :hook
  (vue-mode
   . (lambda ()
       (setq syntax-ppss-table nil)
       (add-hook 'after-save-hook 'mmm-parse-buffer nil t)
       ))
  (vue-mode . lsp)

  :general
  (:keymaps 'vue-mode-map
            :states '(normal visual)
            "<localleader>f" #'eslint-fix)
  )

(use-package mmm-mode
  :diminish
  :custom
  (mmm-submode-decoration-level 0)
  :commands mmm-mode
  )

(use-package yaml-mode :ensure t
  :commands yaml-mode)

(use-package vimrc-mode :ensure t
  :commands vimrc-mode)

(use-package emmet-mode :ensure t
  :diminish
  :hook (sgml-mode css-mode web-mode xml-mode js-jsx-mode typescript-mode)
  :custom
  (emmet-indent-after-insert nil)
)

(use-package smartrep :ensure t
  :after evil
  :config
  (smartrep-define-key evil-normal-state-map
      "C-w" '(("+" . 'evil-window-increase-height)
              ("-" . 'evil-window-decrease-height)
              ("=" . 'balance-windows)
              ("<" . 'evil-window-decrease-width)
              (">" . 'evil-window-increase-width)))
  )

(use-package vundo :ensure t
  :after evil
  :bind
  (:map evil-normal-state-map
        ("C-S-r" . 'vundo))
  )

(use-package evil :ensure t

  :bind
  (:map evil-normal-state-map
        ("C-h" . 'evil-backward-char)
        ("C-j" . 'evil-forward-paragraph)
        ("C-k" . 'evil-backward-paragraph)
        ("C-l" . 'redraw-display)
        ("S-C-j" . 'evil-forward-section-begin)
        ("S-C-k" . 'evil-backward-section-begin)
        ("+" . 'evil-ex)
        )

  (:map evil-insert-state-map
        ("C-n" . 'completion-at-point)
        ("C-p" . 'completion-at-point)
        ("C-@" . 'evil-normal-state)
        )

  :custom
  (evil-ex-search-vim-style-regexp t)
  (evil-toggle-key "C-M-z")
  (evil-undo-system 'undo-redo)
  (evil-want-C-i-jump window-system)
  (evil-want-C-u-scroll t)
  (evil-want-C-u-delete t)
  (evil-want-keybinding nil)
  (evil-want-C-w-in-emacs-state t)

  :config
  (evil-select-search-module 'evil-search-module 'evil-search)

  (modify-syntax-entry ?_ "w" (standard-syntax-table))
  (evil-declare-change-repeat 'company-complete)
  (evil-add-command-properties #'find-file :jump t)
  (evil-add-command-properties #'org-roam-node-visit :jump t)
  (evil-add-command-properties #'org-agenda-switch-to :jump t)
  (evil-add-command-properties #'org-open-at-point :jump t)
  (evil-add-command-properties #'xref-find-definitions :jump t)
  (evil-add-command-properties #'xref-find-references :jump t)

  (evil-set-leader '(normal visual) (kbd "SPC"))
  (evil-set-leader '(normal visual) (kbd "\\") t) ; localleader

  (defun my/find-user-emacs-init-file ()
    (interactive)
    (find-file (file-truename user-init-file)))

  (defun my/insert-timestamp ()
    (interactive)
    (org-insert-time-stamp nil t t))

  (evil-define-key nil 'global
    (kbd "<leader>/") 'imenu
    (kbd "<leader>.") 'my/find-user-emacs-init-file
    (kbd "<leader>G g") 'google-this
    (kbd "<leader>a") 'org-agenda
    (kbd "<leader>b") 'bookmark-jump
    (kbd "<leader>c") 'org-capture
    (kbd "<leader>C") 'org-capture
    (kbd "<leader>f a") 'my/mac-open-app-incrementally
    (kbd "<leader>f b") 'consult-buffer
    (kbd "<leader>f d") 'dired-sidebar-toggle-sidebar
    (kbd "<leader>f f") 'find-file
    (kbd "<leader>f g") 'grep-find
    (kbd "<leader>f j") 'open-junk-file
    (kbd "<leader>f o") 'my/open-current-dir
    (kbd "<leader>f r") 'recentf-open-files
    (kbd "<leader>f s") 'scratch-buffer
    (kbd "<leader>g c") 'magit-commit
    (kbd "<leader>g f") 'consult-ls-git
    (kbd "<leader>g g") 'vc-git-grep
    (kbd "<leader>g lb") 'gist-buffer
    (kbd "<leader>g ll") 'gist-list
    (kbd "<leader>g m") 'git-messenger:popup-message
    (kbd "<leader>g o") 'browse-at-remote
    (kbd "<leader>g p") 'consult-ghq-find
    (kbd "<leader>g s") 'magit-stage
    (kbd "<leader>g t") 'git-timemachine
    (kbd "<leader>g u") 'magit-unstage
    (kbd "<leader>h") 'help
    (kbd "<leader>i t") 'my/insert-timestamp
    (kbd "<leader>l c") 'gptel
    (kbd "<leader>l t") 'my/llm-translate-region
    (kbd "<leader>l <tab>") 'my/llm-code-completion-at-point
    (kbd "<leader>l TAB") 'my/llm-code-completion-at-point
    (kbd "<leader>o I") 'org-clock-in
    (kbd "<leader>o L") 'org-clock-in-last
    (kbd "<leader>o O") 'org-clock-out
    (kbd "<leader>o Q") 'org-clock-cancel
    (kbd "<leader>o a") 'org-agenda
    (kbd "<leader>o b") 'org-switchb
    (kbd "<leader>o c") 'org-capture
    (kbd "<leader>o i") 'org-id-get-create
    (kbd "<leader>o j") 'org-clock-goto
    (kbd "<leader>o l") 'org-store-link
    (kbd "<leader>o s") 'org-save-all-org-buffers
    (kbd "<leader>s") 'magit-status
    (kbd "<leader>z e") 'eval-buffer
    (kbd "<leader>z k") 'save-buffers-kill-emacs
    (kbd "<leader>z r") 'restart-emacs
    )

  (evil-define-key nil git-commit-mode-map
    (kbd "<leader>l <tab>") 'my/llm-generate-commit-message
    (kbd "<leader>l TAB") 'my/llm-generate-commit-message
    )

  (evil-define-key nil org-mode-map
    (kbd "<leader>l c") 'gptel-mode
    )

  (evil-mode)

  (defun my/evil-move-to-end-of-drawer ()
    (when (org-at-heading-p)
      (org-end-of-meta-data)
      (goto-char (- (point) 1))))

  (defun my/advice-evil-open-below-at-heading (old-func count)
    (my/evil-move-to-end-of-drawer)
    (funcall old-func count))

  (advice-add #'evil-open-below :around #'my/advice-evil-open-below-at-heading)

  (use-package evil-mac-eisuu :no-require t
    :if (and
         darwin-p
         (not (fboundp 'mac-ime-toggle)))
    :after evil
    :config
    (defun my/eisuu-key ()
      (interactive)
      (call-process "osascript" nil t nil "-e" "tell application \"System Events\" to key code 102"))
    (add-hook 'evil-insert-state-exit-hook 'my/eisuu-key)
    (add-hook 'focus-in-hook 'my/eisuu-key)
    )

  (use-package evil-collection :ensure t
    :after evil
    :diminish evil-collection-unimpaired-mode
    :config

    (defun my/evil-collection-dired-setup-extra ()
      (evil-collection-define-key 'normal 'dired-mode-map
        "h" 'dired-subtree-remove
        "l" 'dired-subtree-insert
        "r" 'revert-buffer
        (kbd "C-c C-o") 'my/dired-open-in-external-app
        (kbd "C-j") 'dired-next-dirline
        (kbd "C-k") 'dired-prev-dirline
        (kbd "SPC") 'nil  ; for evil leader key
        )
      (advice-remove 'evil-collection-dired-setup 'my/evil-collection-dired-setup-extra))
    (advice-add 'evil-collection-dired-setup :after 'my/evil-collection-dired-setup-extra)

    (defun my/evil-collection-org-setup-extra ()
      (evil-collection-define-key '(normal visual) 'org-mode-map
        (kbd "C-j") 'org-next-visible-heading
        (kbd "C-k") 'org-previous-visible-heading
        (kbd "C-S-j") 'org-next-visible-heading
        (kbd "C-S-k") 'org-previous-visible-heading
        (kbd "<M-return>") '(lambda () (interactive) (evil-append-line 1) (org-meta-return))
        (kbd "M-RET") '(lambda () (interactive) (evil-append-line 1) (org-meta-return))
        (kbd "<C-return>") '(lambda () (interactive) (evil-insert-state) (org-insert-heading-after-current))
        (kbd "C-RET") '(lambda () (interactive) (evil-insert-state) (org-insert-heading-after-current))
        (kbd "<M-S-return>") '(lambda () (interactive) (evil-append-line 1) (org-insert-todo-heading 1))
        (kbd "<C-S-return>") '(lambda () (interactive) (evil-insert-state) (org-insert-todo-heading-respect-content))
        (kbd "T") 'org-todo
        (kbd "t") 'my/org-todo-next
        (kbd "<") 'org-metaleft
        (kbd ">") 'org-metaright
        (kbd "C-<") 'org-shiftmetaleft
        (kbd "C->") 'org-shiftmetaright
        (kbd "gh") 'outline-up-heading
        (kbd "gp") 'outline-previous-heading
        )
      (evil-collection-define-key '(normal insert visual) 'org-mode-map
        (kbd "M-S-h") 'org-metashiftleft
        (kbd "M-S-j") 'org-metashiftdown
        (kbd "M-S-k") 'org-metashiftup
        (kbd "M-S-l") 'org-metashiftright
        (kbd "M-h") 'org-metaleft
        (kbd "M-j") 'org-metadown
        (kbd "M-k") 'org-metaup
        (kbd "M-l") 'org-metaright
        )
      (advice-remove 'evil-collection-org-setup 'my/evil-collection-org-setup-extra))
    (advice-add 'evil-collection-org-setup :after 'my/evil-collection-org-setup-extra)

    (setq evil-collection-mode-list (delete 'vterm evil-collection-mode-list))
    (evil-set-initial-state 'vterm-mode 'emacs)

    (when windows-p
      (setq evil-collection-mode-list
            (remove 'man evil-collection-mode-list)))

    (evil-collection-init)
    )

  (setopt evil-want-Y-yank-to-eol t)

  (use-package evil-surround :ensure t
    :after evil
    :config (global-evil-surround-mode))

  (use-package evil-commentary :ensure t
    :diminish evil-commentary-mode
    :after evil
    :config (evil-commentary-mode))

  (use-package evil-matchit :ensure t
    :after evil
    :config (global-evil-matchit-mode))

  (use-package evil-lion :ensure t
    :after evil
    :config (evil-lion-mode))

  (use-package evil-numbers :ensure t
    :general
    (:states '(normal visual)
             "C-a" #'evil-numbers/inc-at-pt
             "C-x" #'evil-numbers/dec-at-pt
             "g C-a" #'evil-numbers/inc-at-pt-incremental
             "g C-x" #'evil-numbers/dec-at-pt-incremental)
    )
  )

(use-package all-the-icons :ensure t)

(use-package modus-themes :ensure t
  :config
  (defun my/load-theme ()
    (load-theme 'modus-vivendi t))
  (my/load-theme)
  :custom
  (modus-themes-paren-match '(bold underline))
  (modus-themes-region '(bg-only no-extend))
  (modus-themes-italic-constructs t)
  (modus-themes-bold-constructs t)
  (modus-themes-mode-line '(borderless))
  )

(use-package mood-line :ensure t
  :config
  (mood-line-mode))


(use-package clipetty :ensure t
  :diminish clipetty-mode
  :config (global-clipetty-mode))

(use-package whitespace
  :diminish (whitespace-mode global-whitespace-mode)
  :hook (after-init . global-whitespace-mode)

  :custom
  ;; http://qiita.com/itiut@github/items/4d74da2412a29ef59c3a
  (whitespace-style '(face           ; faceで可視化
                      trailing       ; 行末
                      tabs           ; タブ
                      spaces         ; スペース
                      ;; empty          ; 先頭/末尾の空行 ; よくバグってバッファ全体にこれが適用されてしまう
                      space-mark
                      tab-mark
                      ))
  (whitespace-display-mappings
   '((space-mark ?\u3000 [?\□])
     ;; WARNING: the mapping below has a problem.
     ;; When a TAB occupies exactly one column, it will display the
     ;; character ?\xBB at that column followed by a TAB which goes to
     ;; the next TAB column.
     ;; If this is a problem for you, please, comment the line below.
     (tab-mark ?\t [?\u00BB ?\t] [?\\ ?\t])))
  (whitespace-space-regexp "\\(\u3000+\\)") ; スペースは全角のみを可視化
  ;; (whitespace-action '(auto-cleanup)) ; 保存時に自動でクリーンアップ
  (whitespace-global-modes
   '(not eww-mode
         term-mode
         vterm-mode
         eshell-mode
         org-agenda-mode
         magit-mode
         calendar-mode))

  :custom-face
  (whitespace-empty    ((t (:background nil :foreground "gray12" :strike-through t :inherit nil))))
  (whitespace-space    ((t (:background nil :foreground "GreenYellow" :inherit nil))))
  (whitespace-tab      ((t (:background nil :inherit nil))))
  (whitespace-trailing ((t (:background nil :underline (:color "DeepPink" :style wave) :inherit nil))))

  :config
  (set-display-table-slot standard-display-table 'truncation ?<) ; set lcs=extends:<,precedes:<
  (setcar (nthcdr 2 (assq 'space-mark whitespace-display-mappings)) [?_]) ; set nbsp:%

  (defun my/whitespace-zenkaku-to-hankaku-buffer ()
    "Japanese zenkaku space to hankaku"
    (interactive)
    (my/whitespace-zenkaku-to-hankaku-region (point-min) (point-max)))

  (defun my/whitespace-zenkaku-to-hankaku-region (begin end)
    "Japanese zenkaku space to hankaku"
    (interactive "r")
    (save-excursion
      (replace-string "\u3000" " " nil begin end)
      (replace-string "\u00a0" " " nil begin end)))

  (defun my/whitespace-zerowidth-cleanup-region (begin end)
    "remove zero space width"
    (interactive "r")
    (save-excursion
      (replace-string "\u200B" " " nil begin end)))

  (defun my/whitespace-cleanup ()
    "Whitespace cleanup inclues zenkaku space"
    (interactive)
    (my/whitespace-zenkaku-to-hankaku-buffer)
    (my/whitespace-zerowidth-cleanup-region (point-min) (point-max))
    (whitespace-cleanup)
    )

  (defun my/whitespace-cleanup-region (begin end)
    "Whitespace cleanup inclues zenkaku space"
    (interactive "r")
    (my/whitespace-zenkaku-to-hankaku-region begin end)
    (whitespace-cleanup-region)
    )

  :general
  (:states 'normal
           "<localleader>w" #'my/whitespace-cleanup)
  (:states 'visual
           "<localleader>w" #'my/whitespace-cleanup-region)
  )

(use-package oj :ensure t
  :custom
  (oj-default-online-judge 'atcoder)
  :config
  (defun my/oj-submit ()
    "Submit code."
    (interactive)
    (let ((alist (quickrun--command-info
                  (quickrun--command-key (buffer-file-name)))))
      (oj--exec-script (format "cd %s" default-directory))
      (oj--exec-script
       (concat
        (format "oj submit %s" (buffer-file-name))
        (when oj-submit-args
          (format " %s" (mapconcat #'identity oj-submit-args " ")))
        (when (or (string= "clang" oj-compiler-c)
                  (string-match "clang" (format "%s" (alist-get :command alist))))
          " --guess-cxx-compiler clang")
        (when (or (string= "pypy" oj-compiler-python)
                  (string-match "pypy" (format "%s" (alist-get :command alist))))
          " --guess-python-interpreter pypy")
        ))))
  (advice-add 'oj-submit :override #'my/oj-submit)
  )

(use-package emacs-lock
  :config
  (with-current-buffer "*scratch*"
    (emacs-lock-mode 'kill))
  )

(use-package jinx :ensure t
  ;; :hook (emacs-startup . global-jinx-mode)  ; Emacs killed
  :config
  (push '(t "[ぁ-んァ-ン一-龯]") jinx-exclude-regexps)
  )

(use-package ol
  :bind ("C-c l" . org-store-link))

(use-package grep
  :config
  (with-eval-after-load 'evil
    (evil-set-initial-state 'grep-mode 'normal)))

(use-package wgrep :ensure t)

(use-package consult :ensure t
  :bind
  ([remap find-file] . #'consult-find)
  ([remap imenu] . #'consult-imenu)
  ([remap bookmark-jump] . #'consult-bookmark)
  ([remap recentf-open-files] . #'consult-recent-file)
  ([remap grep-find] .#'consult-ripgrep)
  ([remap vc-git-grep] .#'consult-git-grep)

  :custom
  (consult-find-args "find . -not ( -name .venv -prune -o -name node_modules -prune -o -name .git -prune )")
  (consult-ripgrep-args
  "rg --null --line-buffered --color=never --max-columns=1000 --path-separator /\
   --smart-case --no-heading --with-filename --line-number --search-zip\
   --hidden --glob !.git/")

  :general
  (:states '(normal visual)
           "g/" 'consult-line)
  )

(use-package affe :ensure t
  :custom
  (affe-find-command "rg --color=never --files --hidden -g !.git")
  )

(use-package consult-ghq :ensure t
  :custom
  (consult-ghq-find-function
   (if (executable-find "fd")
       #'consult-fd
     #'dired))
  :commands (consult-ghq-find consult-ghq-grep)
  )

(use-package consult-ls-git :ensure t
  :commands consult-ls-git
  )

(use-package vertico :ensure t
  :hook (after-init . vertico-mode)
  :custom (vertico-count 20))

(setq enable-recursive-minibuffers t)

(use-package minibuffer
  :init
  (setq completion-category-defaults nil)
  :custom
  (completion-styles '(orderless))
  (completion-category-overrides '((file (styles partial-completion))))
  )

(use-package orderless :ensure t)

(use-package orderless-migemo :no-require t
  :after (migemo orderless)

  :config
  ;; https://nyoho.jp/diary/?date=20210615
  (defun orderless-migemo (component)
    (let ((pattern (migemo-get-pattern component)))
      (condition-case nil
          (progn (string-match-p pattern "") pattern)
        (invalid-regexp nil))))

  (orderless-define-completion-style orderless-default-style
    (orderless-matching-styles '(orderless-literal
                                 orderless-regexp)))

  (orderless-define-completion-style orderless-migemo-style
    (orderless-matching-styles '(orderless-literal
                                 orderless-regexp
                                 orderless-migemo)))

  (setq completion-category-overrides
        '((command (styles orderless-default-style))
          (file (styles orderless-migemo-style))
          (buffer (styles orderless-migemo-style))
          (symbol (styles orderless-default-style))
          (consult-location (styles orderless-migemo-style))
          (consult-multi (styles orderless-migemo-style))
          (org-roam-node (styles orderless-migemo-style))
          (unicode-name (styles orderless-migemo-style))
          (variable (styles orderless-default-style))))
  )

(use-package marginalia :ensure t
  :hook (after-init . marginalia-mode))

(use-package embark-consult :ensure t
  :bind
  ("C-o" . 'embark-act))

(use-package migemo :ensure t
  :if (executable-find "cmigemo")
  :custom
  (migemo-command "cmigemo")
  (migemo-options '("-q" "-e"))
  (migemo-user-dictionary nil)
  (migemo-regex-dictionary nil)
  (migemo-coding-system 'utf-8-unix)
  :config
  (setq migemo-dictionary
        (expand-file-name
         "../../share/migemo/utf-8/migemo-dict"
         (file-truename (executable-find "cmigemo"))))
  (migemo-init)
  )

(use-package key-binding :no-require
  :config
  (global-set-key (kbd "s-t") nil)
  ;; (keyboard-translate ?\C-h ?\C-?)
  (global-set-key (kbd "C-h") 'delete-backward-char) ; use this for using terminal
  )

(use-package mozc :ensure t
  :custom
  (mozc-candidate-style 'echo-area)
  (default-input-method "japanese-mozc"))

(use-package mozc-modeless :ensure t
  :after mozc
  :config
  (global-mozc-modeless-mode 1))

(use-package rocket-chat-post
  :commands rocket-chat-edit
  :after evil
  :config
  (evil-set-initial-state 'rocket-chat-edit-mode 'insert)
  )

(use-package cus-edit
  :hook
  (kill-emacs . (lambda () (delete-file custom-file)))
  )

(use-package init-candidate :no-require
  :config
  (defvar my/user-emacs-file-candidate (locate-user-emacs-file "init.candidate.el"))
  (load my/user-emacs-file-candidate t)
  )

(use-package init-local :no-require
  :config
  (defvar my/user-emacs-file-local (locate-user-emacs-file "init.local.el"))
  (load my/user-emacs-file-local t)
  )

;; 謎のエラーが出るのでここに記載する
;; Symbol’s function definition is void: \(setf\ org-export-backend-transcoders\)
(with-eval-after-load 'ox-md
  (defun org-md-timestamp (timestamp _contents info)
    "Transcode a TIMESTAMP object from Org to Markdown.
CONTENTS is nil.  INFO is a plist holding contextual
information."
    (format "`%s`" (plist-get (car (cdr timestamp)) :raw-value)))

  (let* ((be (org-export-get-backend 'md))
         (tr (org-export-backend-transcoders be)))

    ;; timestamp用のTranscoderを追加する
    (push '(timestamp . org-md-timestamp) tr)

    ;; Transcoderを追加したリストでBackendを上書きする
    (setf (org-export-backend-transcoders be) tr)
    ))

(provide 'init)
;;; init.el ends here
