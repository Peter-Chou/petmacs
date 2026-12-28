;; init-tools.el --- Initialize tool configurations.	-*- lexical-binding: t -*-

;;; Commentary:
;;
;; Tool configurations.
;;

;;; Code:

(eval-when-compile
  (require 'init-custom)
  (require 'init-const)
  (require 'init-funcs))

(use-package json
  :ensure nil
  :demand t)

;; Display transient in child frame
(use-package transient-posframe
  :functions childframe-completion-workable-p
  :commands transient-posframe-mode
  :custom
  (transient-mode-line-format nil)
  (transient-posframe-border-width posframe-border-width)
  (transient-posframe-parameters '((left-fringe . 8) (right-fringe . 8)))
  (transient-posframe-poshandler #'posframe-poshandler-frame-center)
  :custom-face
  (transient-posframe-border ((t (:inherit posframe-border :background unspecified))))
  :hook ((after-init server-after-make-frame)
         .
         (lambda ()
           "Display transient in child frames if applicable."
           (if (childframe-completion-workable-p)
               (transient-posframe-mode 1)
             (transient-posframe-mode -1)))))

(use-package posframe-plus
  :ensure nil
  :init (require 'posframe-plus))

(use-package transpose-frame
  :after transient)

;; F5 for paging which-key
(use-package which-key
  :functions childframe-completion-workable-p
  :hook ((after-init server-after-make-frame) . which-key-mode)
  :init
  (setq which-key-idle-delay 0.2
        which-key-add-column-padding 1
        which-key-allow-multiple-replacements t
        which-key-echo-keystrokes 0.02
        which-key-idle-secondary-delay 0.01
        which-key-max-display-columns nil
        which-key-sort-order 'which-key-prefix-then-key-order
        which-key-sort-uppercase-first nil
        which-key-special-keys nil
        which-key-allow-evil-operators t
        which-key-separator " "
        which-key-prefix-prefix " "
        which-key-lighter nil
        which-key-show-remaining-keys t
        which-key-max-description-length 30
        )

  ;; Needed to avoid nil variable error before update to recent which-key
  (defvar which-key-replacement-alist nil)
  ;; Reset to the default or customized value before adding our values in order
  ;; to make this initialization code idempotent.
  (custom-reevaluate-setting 'which-key-replacement-alist)
  ;; Replace rules for better naming of functions
  (let ((new-descriptions
         ;; being higher in this list means the replacement is applied later
         '(
           ("petmacs/\\(.+\\)" . "\\1")
           ("petmacs/toggle-\\(.+\\)" . "\\1")
           ("avy-goto-word-or-subword-1" . "avy word")
           ("shell-command" . "shell cmd")
           ("universal-argument" . "universal arg")
           ("er/expand-region" . "expand region")
           ("evil-lisp-state-\\(.+\\)" . "\\1")
           )))
    (dolist (nd new-descriptions)
      ;; ensure the target matches the whole string
      (push (cons (cons nil (concat "\\`" (car nd) "\\'")) (cons nil (cdr nd)))
            which-key-replacement-alist))))

;; Jump to things in Emacs tree-style
(use-package avy
  :hook (after-init . avy-setup-default)
  :config (setq avy-all-windows nil
                avy-all-windows-alt t
                avy-background t
                avy-style 'pre))

;; Show number of matches in mode-line while searching
(use-package anzu
  :bind (([remap query-replace] . anzu-query-replace)
         ([remap query-replace-regexp] . anzu-query-replace-regexp)
         :map isearch-mode-map
         ([remap isearch-query-replace] . anzu-isearch-query-replace)
         ([remap isearch-query-replace-regexp] . anzu-isearch-query-replace-regexp))
  :hook (after-init . global-anzu-mode))

;; A comprehensive visual interface to diff & patch
(use-package ediff
  :ensure nil
  :hook(;; show org ediffs unfolded
        (ediff-prepare-buffer . outline-show-all)
        ;; restore window layout when done
        (ediff-quit . winner-undo))
  :config
  (setq ediff-window-setup-function 'ediff-setup-windows-plain
        ediff-split-window-function 'split-window-horizontally
        ediff-merge-split-window-function 'split-window-horizontally))

;; Automatic parenthesis pairing
(use-package elec-pair
  :ensure nil
  :hook (after-init . electric-pair-mode)
  :init (setq electric-pair-inhibit-predicate 'electric-pair-conservative-inhibit))

(use-package expand-region
  :config
  (when (petmacs-treesit-available-p)
    (defun treesit-mark-bigger-node ()
      "Use tree-sitter to mark regions."
      (let* ((root (treesit-buffer-root-node))
             (node (treesit-node-descendant-for-range root (region-beginning) (region-end)))
             (node-start (treesit-node-start node))
             (node-end (treesit-node-end node)))
        ;; Node fits the region exactly. Try its parent node instead.
        (when (and (= (region-beginning) node-start) (= (region-end) node-end))
          (when-let* ((node (treesit-node-parent node)))
            (setq node-start (treesit-node-start node)
                  node-end (treesit-node-end node))))
        (set-mark node-end)
        (goto-char node-start)))
    (add-to-list 'er/try-expand-list 'treesit-mark-bigger-node)))

;; Hungry deletion
(use-package hungry-delete
  :hook (after-init . global-hungry-delete-mode)
  :init (setq hungry-delete-chars-to-skip " \t\f\v"
              hungry-delete-except-modes
              '(help-mode minibuffer-mode minibuffer-inactive-mode calc-mode)))

;; Windows-scroll commands
(use-package pager
  :bind (([remap scroll-up-command] . pager-page-down)
         ([remap scroll-down-command] . pager-page-up)
         ([next]   . pager-page-down)
         ([prior]  . pager-page-up)
         ([M-up]   . pager-row-up)
         ([M-kp-8] . pager-row-up)
         ([M-down] . pager-row-down)
         ([M-kp-2] . pager-row-down)))

;; Handling capitalized subwords in a nomenclature
(use-package subword
  :ensure nil
  :hook ((prog-mode . subword-mode)
         (minibuffer-setup . subword-mode)))

;; Open files as another user
(unless sys/win32p
  (use-package sudo-edit))

;; Flexible text folding
(use-package hideshow
  :ensure nil
  :pretty-hydra
  ((:title (pretty-hydra-title "HideShow" 'octicon "nf-oct-fold")
    :color amaranth :quit-key ("q" "C-g"))
   ("Fold"
    (("t" hs-toggle-all "toggle all")
     ("a" hs-show-all "show all" :exit t)
     ("i" hs-hide-all "hide all" :exit t)
     ("g" hs-toggle-hiding "toggle hiding")
     ("c" hs-cycle "cycle block")
     ("s" hs-show-block "show block")
     ("h" hs-hide-block "hide block")
     ("l" hs-hide-level "hide level"))
    "Move"
    (("C-a" mwim-beginning-of-code-or-line "?")
     ("C-e" mwim-end-of-code-or-line "?")
     ("C-b" backward-char "←")
     ("C-n" next-line "↓")
     ("C-p" previous-line "↑")
     ("C-f" forward-char "→")
     ("C-v" pager-page-down "↘")
     ("M-v" pager-page-up "↖")
     ("M-<" beginning-of-buffer "?")
     ("M->" end-of-buffer "?"))))
  :bind (:map hs-minor-mode-map
         ("C-~" . hideshow-hydra/body)
         ("C-S-<escape>" . hideshow-hydra/body))
  :hook (prog-mode . hs-minor-mode)
  :config
  ;; More functions
  ;; @see https://karthinks.com/software/simple-folding-with-hideshow/
  (defun hs-cycle (&optional level)
    (interactive "p")
    (let (message-log-max
          (inhibit-message t))
      (if (= level 1)
          (pcase last-command
            ('hs-cycle
             (hs-hide-level 1)
             (setq this-command 'hs-cycle-children))
            ('hs-cycle-children
             (save-excursion (hs-show-block))
             (setq this-command 'hs-cycle-subtree))
            ('hs-cycle-subtree
             (hs-hide-block))
            (_
             (if (not (hs-already-hidden-p))
                 (hs-hide-block)
               (hs-hide-level 1)
               (setq this-command 'hs-cycle-children))))
        (hs-hide-level level)
        (setq this-command 'hs-hide-level))))

  (defun hs-toggle-all ()
    "Toggle hide/show all."
    (interactive)
    (pcase last-command
      ('hs-toggle-all
       (save-excursion (hs-show-all))
       (setq this-command 'hs-global-show))
      (_ (hs-hide-all))))

  ;; Display line counts
  (defun hs-display-code-line-counts (ov)
    "Display line counts when hiding codes."
    (when (eq 'code (overlay-get ov 'hs))
      (overlay-put ov 'display
                   (concat
                    " "
                    (propertize
                     (format "%s(%d lines)..."
                             (and (char-displayable-p ??) "? ")
                             (count-lines (overlay-start ov)
                                          (overlay-end ov)))
                     'face '(:inherit shadow :height 0.8)
                     'mouse-face 'highlight
                     'local-map (let ((map (make-sparse-keymap)))
                                  (define-key map [mouse-1] #'hs-show-block)
                                  map))
                    " "))))
  (setq hs-set-up-overlay #'hs-display-code-line-counts))

(use-package general)
(use-package bind-map)
(use-package bind-key)

;; Easily adjust the font size in all frames
(use-package default-text-scale
  :hook (after-init . default-text-scale-mode))

(use-package pomodoro
  :init
  (require 'pomodoro)
  (defun petmacs/pomodoro-toggle ()
    (interactive)
    (if (string= "" pomodoro-mode-line-string)
        (pomodoro-start pomodoro-work-time)
      (pomodoro-stop)))
  (setq
   pomodoro-work-time 25
   pomodoro-break-time 7
   pomodoro-extra-time 2
   pomodoro-sound-player "mplayer"
   pomodoro-play-sounds (executable-find pomodoro-sound-player)
   pomodoro-work-cycle "work "
   pomodoro-break-cycle "rest "
   pomodoro-break-start-sound (expand-file-name "data/sounds/emacs.d_sounds_three_beeps.wav" user-emacs-directory)
   pomodoro-work-start-sound (expand-file-name "data/sounds/emacs.d_sounds_jabber_message.wav" user-emacs-directory)))

(use-package visual-regexp
  :defer
  :commands (vr/replace vr/query-replace))


(use-package visual-regexp-steroids
  :defer
  :commands (vr/select-replace vr/select-query-replace))

(use-package protobuf-mode
  :mode ("\\.pbtxt\\'" . protobuf-mode))

(use-package writeroom-mode
  :pretty-hydra
  ((:title (pretty-hydra-title "writeroom Management")
    :foreign-keys warn :quit-key ("q" "C-g"))
   ("Actions"
    (("m" writeroom-toggle-mode-line "modeline")
     ("[" writeroom-decrease-width   "shrink")
     ("]" writeroom-increase-width   "enlarge")
     ("=" writeroom-adjust-width     "adjust width" :exit t))))
  ;; :hook ((prog-mode yaml-mode markdown-mode org-mode) . writeroom-mode)
  :init (setq writeroom-mode-line t
              ;; writeroom-maximize-window nil
              writeroom-fullscreen-effect 'maximized
              writeroom-width 90)
  (require 'writeroom-mode)
  ;; :config
  ;; (with-eval-after-load 'writeroom-mode
  ;;   (define-key writeroom-mode-map (kbd "C-M-<") #'writeroom-decrease-width)
  ;;   (define-key writeroom-mode-map (kbd "C-M->") #'writeroom-increase-width)
  ;;   (define-key writeroom-mode-map (kbd "C-M-=") #'writeroom-adjust-width))
  )

(use-package editorconfig
  :hook (after-init . editorconfig-mode))

;; Search tool
(use-package grep
  :ensure nil
  :autoload grep-apply-setting
  :custom (grep-use-headings t)
  :init
  (when (executable-find "rg")
    (grep-apply-setting
     'grep-command "rg --color=auto --null -nH --no-heading -e ")
    (grep-apply-setting
     'grep-template "rg --color=auto --null --no-heading -g '!*/' -e <R> <D>")
    (grep-apply-setting
     'grep-find-command '("rg --color=auto --null -nH --no-heading -e ''" . 38))
    (grep-apply-setting
     'grep-find-template "rg --color=auto --null -nH --no-heading -e <R> <D>")))

(use-package rime
  :init
  (setq default-input-method "rime"
        rime-title (char-to-string 20013) ;; "中"
        rime-cursor "˰"
        rime-user-data-dir (expand-file-name "data/rime" user-emacs-directory)
        rime-show-candidate (petmacs/candidate-show-framework)

        ;; rime-librime-root (expand-file-name "librime/build" user-emacs-directory)
        ;; rime-emacs-module-header-root "/home/peter/emacs-28.1-native-comp/src"

        ;; rime-disable-predicates
        ;; '(rime-predicate-evil-mode-p ;; 在 evil-mode 的非编辑状态下
        ;;   ;; rime-predicate-after-alphabet-char-p ;; 在英文字符串之后（必须为以字母开头的英文字符串）
        ;;   ;; rime-predicate-punctuation-line-begin-p ;; 在行首要输入符号时
        ;;   ;; rime-predicate-current-uppercase-letter-p ;; 将要输入的为大写字母时
        ;;   ;; rime-predicate-tex-math-or-command-p ;; 在 (La)TeX 数学环境中或者输入 (La)TeX 命令时
        ;;   rime-predicate-prog-in-code-p ;; 在 prog-mode 和 conf-mode 中除了注释和引号内字符串之外的区域
        ;;   rime-predicate-ace-window-p ;; 激活 ace-window-mode
        ;;   rime-predicate-hydra-p ;; 激活了一个 hydra keymap
        ;; )

        rime-posframe-properties (list :internal-border-width 1))
  :config
  (set-face-attribute 'rime-highlight-candidate-face nil :foreground petmacs-favor-color :bold t)
  (set-face-attribute 'rime-code-face nil :foreground petmacs-favor-color :bold t)

  (define-key rime-mode-map (kbd "M-j") 'rime-force-enable))

;; add space between Chinese and English character
;; these white-space characters are not really added to the contents, it just like to do.
(use-package pangu-spacing
  :hook (after-init . global-pangu-spacing-mode))

(use-package quickrun
  :commands (quickrun)
  :init
  (quickrun-add-command "c++/c1z"
    '((:command . "g++")
      (:exec . ("%c -std=c++1z %o -o %e %s"
                "%e %a"))
      (:remove . ("%e")))
    :default "c++")
  (quickrun-add-command "python"
    '((:command . "python3"))
    :default "python")
  :config
  (define-key quickrun--mode-map (kbd "C-c C-k") 'quickrun--kill-running-process))

(use-package uuidgen
  :commands (uuidgen))

(use-package symbols-outline
  :after nerd-icons
  :init
  (setq symbols-outline-window-position 'left
        symbols-outline-use-nerd-icon-in-gui (not (image-type-available-p 'svg))
        symbols-outline-window-width (if (petmacs/ultra-screen-p)
                                         petmacs-ultra-sidebar-width
                                       petmacs-sidebar-width)
        symbols-outline-ignore-variable-symbols t
        symbols-outline-buffer-name "*Outline*"
        symbols-outline-current-symbol-indicator (format "%s" (nerd-icons-mdicon "nf-md-arrow_right_thick"))
        symbols-outline-initial-folded-node-kinds '("function" "method" "prototype" "annotation" "inline" "subst" "member")
        symbols-outline-collapse-functions-on-startup t)

  (add-hook 'eglot-managed-mode-hook (lambda ()
                                       (setq-local symbols-outline-fetch-fn #'symbols-outline-lsp-fetch)))

  (defun petmacs/symbols-outline-nerd-icon-str (icon-name &rest args)
    "Return the nerd font icon for ICON-NAME.

ARGS are additional plist arguments where properties FACE and
SCALE are supported."
    (propertize (or (cdr (assoc icon-name symbols-outline-nerd-icon-alist))
                    (cdr (assoc "tag" symbols-outline-nerd-icon-alist)))
                'face `(:foreground
                        ,(face-attribute
                          (or (plist-get args :face) 'default)
                          :foreground)
                        :height 1.15)))
  (when (not (image-type-available-p 'svg))
    (advice-add #'symbols-outline-nerd-icon-str :override #'petmacs/symbols-outline-nerd-icon-str))
  :config

  ;; decrease font size in symbols-outline buffer
  (add-hook 'symbols-outline-mode-hook
            (lambda ()
              (text-scale-set -0.5)))

  (require 'nerd-icons)
  (evil-define-key 'normal symbols-outline-mode-map
    (kbd "g") 'symbols-outline-refresh
    (kbd "n") 'symbols-outline-next
    (kbd "p") 'symbols-outline-prev
    (kbd "f") 'symbols-outline-next-same-level
    (kbd "b") 'symbols-outline-prev-same-level
    (kbd "u") 'symbols-outline-move-depth-up
    (kbd "d") 'symbols-outline-move-depth-down
    (kbd "TAB") 'symbols-outline-toggle-node
    [tab] 'symbols-outline-toggle-node
    (kbd "S-TAB") 'symbols-outline-cycle-visibility-globally
    [backtab] 'symbols-outline-cycle-visibility-globally
    (kbd "RET") 'symbols-outline-visit
    (kbd "M-RET") 'symbols-outline-visit-and-quit)

  (symbols-outline-follow-mode))

(use-package iedit
  :init
  (setq iedit-toggle-key-default nil)
  :config
  (define-key iedit-mode-keymap (kbd "M-h") 'iedit-restrict-function)
  (define-key iedit-mode-keymap (kbd "M-i") 'iedit-restrict-current-line))

(use-package compact-docstrings
  :hook (prog-mode . compact-docstrings-mode))

(use-package imenu-list
  :init (setq imenu-list-size 30))

(use-package docker
  :custom (docker-container-shell-file-name "/bin/bash"))

(use-package dockerfile-mode)

(use-package centered-cursor-mode)
(use-package restart-emacs)
(use-package dotenv-mode)
(use-package reveal-in-folder)

;; Fast search tool `ripgrep'
(use-package rg
  :defines rg-custom-type-aliases
  :hook (emacs-startup . rg-enable-default-bindings)
  :config (add-to-list 'rg-custom-type-aliases '("tmpl" . "*.tmpl")))

;; Visual `align-regexp'
(use-package ialign)

(use-package golden-ratio)

;; elastic search
(use-package es-mode
  :mode ("\\.es\\'" . es-mode))

(use-package smart-semicolon
  :hook (((c-mode-common java-ts-mode) . smart-semicolon-mode)))

(use-package logview
  :config (add-hook 'logview-mode-hook 'auto-revert-mode))

;; code format tool
(setenv "XMLLINT_INDENT" "    ") ;; format xml with 4 spaces

(unless sys/win32p
  (use-package apheleia
    :hook (after-init . apheleia-global-mode)
    :config
    (with-eval-after-load 'apheleia
      (dolist (mode '(typescript-mode typescript-ts-mode tsx-ts-mode))
        (setf (alist-get mode apheleia-mode-alist) 'prettier-typescript)))

    (setf (alist-get 'python-mode apheleia-mode-alist) '(isort ruff))
    (setf (alist-get 'python-ts-mode apheleia-mode-alist) '(isort ruff))))

(use-package tomlparse
  :commands tomlparse-file)

(use-package yaml-mode
  :mode (("\\.ya?ml\\'" . yaml-mode)
         ("Procfile\\'" . yaml-mode)))

(use-package nxml-mode
  :ensure nil
  :mode (("\\.xaml\\'" . xml-mode))
  :config
  (evil-define-key 'normal nxml-mode-map (kbd "gc") #'evilnc-comment-or-uncomment-lines))

(use-package toml-mode)

;; TODO
;; (toml:assoc '("project") (toml:read-from-file "/home/peter/projects/llm_algorithms/pyproject.toml"))
;; (cdr (toml:assoc '("tool" "hatch" "build" "targets" "wheel" "packages") (toml:read-from-file "/home/peter/projects/llm_algorithms/pyproject.toml")))
(use-package toml :demand t)

(use-package smart-semicolon
  :hook ((c-mode c-ts-mode c++-mode
                 c++-ts-mode java-mode java-ts-mode) . smart-semicolon-mode))

(use-package toggle-one-window
  :ensure nil
  :commands (toggle-one-window))

;; please update sideline version >=20240627
(use-package sideline
  :hook (
         (flymake-mode . sideline-mode)
         (eglot-managed-mode . sideline-mode)
         ((java-mode java-ts-mode) . (lambda ()
                                       "disable sideline-eglot in java-mode / java-ts-mode"
                                       (setq-local sideline-backends-right '((sideline-flymake . down)))))
         )
  :init
  (require 'sideline)
  ;; (setq sideline-display-backend-name t)
  (setq sideline-backends-right '(
                                  (sideline-eglot . up)
                                  (sideline-flymake . down)
                                  )))

(use-package numpydoc
  :init (setq numpydoc-template-short t))

;; (use-package eldoc-box
;;   :functions childframe-workable-p
;;   :commands eldoc-box-hover-at-point-mode
;;   :custom
;;   (eldoc-box-lighter nil)
;;   (eldoc-box-only-multi-line t)
;;   (eldoc-box-clear-with-C-g t)
;;   :custom-face
;;   (eldoc-box-border ((t (:inherit posframe-border :background unspecified))))
;;   (eldoc-box-body ((t (:inherit tooltip))))
;;   :hook (eglot-managed-mode . (lambda ()
;;                                 (if (childframe-workable-p)
;;                                     (eldoc-box-hover-at-point-mode 1)
;;                                   (eldoc-box-hover-at-point-mode -1)))))

;; Show function arglist or variable docstring
(when (childframe-workable-p)
  (use-package eldoc-mouse
    :functions childframe-workable-p
    :hook eglot-managed-mode
    :init
    ;; Since 31, tooltip is used to display help docs in elisp by default.
    ;; To avoid the conflicts, only enable <=30
    (unless emacs/>=31p
      (add-hook 'emacs-lisp-mode-hook 'eldoc-mouse-mode))))

(use-package file-info
  :bind ("C-c c i" . file-info-show)
  :config
  (with-no-warnings
    (defun my/file-info-show (fn &rest args)
      "Wrapper for `file-info-show'."
      ;; display on the center of the frame
      (let ((hydra-posframe-show-params
             (plist-put (copy-alist hydra-posframe-show-params)
                        :poshandler #'posframe-poshandler-frame-center)))
        (apply fn args)))
    (advice-add 'file-info-show :around #'my/file-info-show)))

;; edit the text in the grep buffer after typing C-c C-p
(use-package wgrep
  :custom
  (wgrep-auto-save-buffer t)
  (wgrep-change-readonly-file t))

;; Quickly follow links
(use-package link-hint
  :defines (Info-mode-map
            compilation-mode-map custom-mode-map
            elfeed-show-mode-map eww-mode-map
            help-mode-map helpful-mode-map nov-mode-map
            woman-mode-map xref--xref-buffer-mode-map)
  :functions embark-dwim
  :bind (("M-o"     . link-hint-open-link)
         ("C-c l o" . link-hint-open-link)
         ("C-c l c" . link-hint-copy-link))
  :init
  (with-eval-after-load 'compile
    (bind-key "o" #'link-hint-open-link compilation-mode-map))
  (with-eval-after-load 'cus-edit
    (bind-key "o" #'link-hint-open-link custom-mode-map))
  (with-eval-after-load 'elfeed-show
    (bind-key "o" #'link-hint-open-link elfeed-show-mode-map))
  (with-eval-after-load 'eww
    (bind-key "o" #'link-hint-open-link eww-mode-map))
  (with-eval-after-load 'help
    (bind-key "o" #'link-hint-open-link help-mode-map))
  (with-eval-after-load 'helpful
    (bind-key "o" #'link-hint-open-link helpful-mode-map))
  (with-eval-after-load 'info
    (bind-key "o" #'link-hint-open-link Info-mode-map))
  (with-eval-after-load 'nov
    (bind-key "o" #'link-hint-open-link nov-mode-map))
  (with-eval-after-load 'woman
    (bind-key "o" #'link-hint-open-link woman-mode-map))
  (with-eval-after-load 'xref
    (bind-key "o" #'link-hint-open-link xref--xref-buffer-mode-map))

  (with-eval-after-load 'embark
    (setq link-hint-action-fallback-commands
          (list :open (lambda ()
                        (condition-case _
                            (progn
                              (embark-dwim)
                              t)
                          (error
                           nil)))))))

;; Jump to Chinese characters
(use-package ace-pinyin
  :hook (after-init . ace-pinyin-global-mode))

(use-package kirigami
  :after evil
  :pretty-hydra
  ((:title (pretty-hydra-title "Kirigami" 'octicon "nf-oct-fold")
    :color amaranth :quit-key ("q" "C-g"))
   ("Fold"
    (("o" kirigami-open-fold "open fold at point")
     ("O" kirigami-open-fold-rec "open fold recursively")
     ("r" kirigami-open-folds "open all folds")
     ("c" kirigami-close-fold "close fold at point")
     ("m" kirigami-close-folds "close all folds")
     ("a" kirigami-toggle-fold "toggle fold at point"))
    "Move"
    (("C-a" mwim-beginning-of-code-or-line "?")
     ("C-e" mwim-end-of-code-or-line "?")
     ("C-b" backward-char "←")
     ("C-n" next-line "↓")
     ("C-p" previous-line "↑")
     ("C-f" forward-char "→")
     ("C-v" pager-page-down "↘")
     ("M-v" pager-page-up "↖")
     ("M-<" beginning-of-buffer "?")
     ("M->" end-of-buffer "?"))))
  :hook (emacs-startup . petmacs/kirigami-evil-binds-setup)
  :init
  (defun petmacs/kirigami-evil-binds-setup ()
    (when (fboundp 'evil-mode)
      (define-key evil-normal-state-map "zo" 'kirigami-open-fold)
      (define-key evil-normal-state-map "zO" 'kirigami-open-fold-rec)
      (define-key evil-normal-state-map "zc" 'kirigami-close-fold)
      (define-key evil-normal-state-map "za" 'kirigami-toggle-fold)
      (define-key evil-normal-state-map "zr" 'kirigami-open-folds)
      (define-key evil-normal-state-map "zm" 'kirigami-close-folds))))

(use-package breadcrumb)

(provide 'init-tools)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; init-tools.el ends here
