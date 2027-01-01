;; init-prog.el --- Initialize prog configurations. -*- lexical-binding: t; -*-
;;
;; This file is not part of GNU Emacs.
;;
;;; License: GPLv3
;;
;;; Commentary:
;;
;;; Code:

(use-package xref
  :ensure nil
  :init
  (when (and (boundp 'xref-search-program) (executable-find "rg"))
    (setq xref-search-program 'ripgrep))
  (setq xref-show-xrefs-function #'xref-show-definitions-completing-read
        xref-show-definitions-function #'xref-show-definitions-completing-read)
  (add-hook! 'xref-after-jump-hook #'recenter)
  (add-hook! 'xref-after-jump-hook #'better-jumper-set-jump)
  (add-hook! 'xref-after-return-hook #'recenter)
  (add-hook! 'xref-after-return-hook #'better-jumper-set-jump))

;; Hiding structured data
;;
;; zm hide-all
;; zr show-all
;; za toggle-fold
;; zo show-block
;; zc hide-block
(use-package hideshow
  :ensure nil
  :hook (prog-mode . hs-minor-mode)
  :config
  (defconst hideshow-folded-face '((t (:inherit 'font-lock-comment-face :box t))))

  (defface hideshow-border-face
    '((((background light))
       :background "rosy brown" :extend t)
      (t
       :background "sandy brown" :extend t))
    "Face used for hideshow fringe."
    :group 'hideshow)

  (define-fringe-bitmap 'hideshow-folded-fringe
    (vector #b00000000
            #b00000000
            #b00000000
            #b11000011
            #b11100111
            #b01111110
            #b00111100
            #b00011000))

  (defun hideshow-folded-overlay-fn (ov)
    "Display a folded region indicator with the number of folded lines."
    (when (eq 'code (overlay-get ov 'hs))
      (let* ((nlines (count-lines (overlay-start ov) (overlay-end ov)))
             (info (format " (%d)..." nlines)))
        ;; fringe indicator
        (overlay-put ov 'before-string (propertize " "
                                                   'display '(left-fringe hideshow-folded-fringe
                                                                          hideshow-border-face)))
        ;; folding indicator
        (overlay-put ov 'display (propertize info 'face hideshow-folded-face)))))
  :custom
  (hs-set-up-overlay #'hideshow-folded-overlay-fn))


(use-package citre
  :init
  (setq
   citre-project-root-function #'projectile-project-root
   citre-default-create-tags-file-location 'project-cache
   citre-use-project-root-when-creating-tags nil
   ;; citre-peek-fill-fringe nil
   citre-prompt-language-for-ctags-command t)
  :config
  (require 'citre-config)
  ;; HACK!!
  ;; (add-hook! 'citre-peek--mode-hook #'evil-normalize-keymaps)
  (map! :n "g C-]"  #'citre-peek
        :n "C-]"    #'citre-jump)
  (map! (:map citre-peek-keymap
         "M-n"     #'citre-peek-next-line
         "M-p"     #'citre-peek-prev-line
         :n [right]   #'citre-peek-chain-forward
         :n [left]    #'citre-peek-chain-backward
         "M-m p"   #'citre-peek-through)))
  ;; (general-evil-define-key '(normal motion) citre-peek-keymap
  ;;        "M-n"     #'citre-peek-next-line
  ;;        "M-p"     #'citre-peek-prev-line
  ;;        "M-N"     #'citre-peek-next-definition
  ;;        "M-P"     #'citre-peek-prev-definition
  ;;        [right]   #'citre-peek-chain-forward
  ;;        [left]    #'citre-peek-chain-backward
  ;;        [up]      #'citre-peek-prev-branch
  ;;        [down]    #'citre-peek-next-branch
  ;;        "M-m p"   #'citre-peek-through
  ;;        "M-m d"   #'citre-peek-delete-branch
  ;;        "M-m D"   #'citre-peek-delete-branches
  ;;        [S-up]    #'citre-peek-move-current-def-up
  ;;        [S-down]  #'citre-peek-move-current-def-down
  ;;        "M-m f"   #'citre-peek-make-current-def-first
  ;;        "M-m j"   #'citre-peek-jump
  ;;        "q"       #'citre-peek-abort))

(use-package symbols-outline
  :commands (symbols-outline-smart-toggle symbols-outline-follow-mode)
  :init
  (setq symbols-outline-follow-symbol-in-origin nil)
  :config
  ;; HACK!!
  (evil-make-overriding-map symbols-outline-mode-map 'normal)
  (map! :map symbols-outline-mode-map
       :n "g"       #'symbols-outline-refresh
       :n "j"       #'symbols-outline-next
       :n "k"       #'symbols-outline-prev
       :n "TAB"     #'symbols-outline-toggle-node
       :n "RET"     #'symbols-outline-visit
       :n "M-RET"   #'symbols-outline-visit-and-quit
       :n "q"       #'quit-window)
  (setq symbols-outline-window-position 'right)
  (symbols-outline-follow-mode))

(use-package flycheck
  :defer t
  :commands flycheck-list-errors flycheck-buffer
  :config
  (setq flycheck-emacs-lisp-load-path 'inherit)

  ;; Rerunning checks on every newline is a mote excessive.
  (delq 'new-line flycheck-check-syntax-automatically)
  ;; And don't recheck on idle as often
  (setq flycheck-idle-change-delay 1.0)

  ;; For the above functionality, check syntax in a buffer that you switched to
  ;; only briefly. This allows "refreshing" the syntax check state for several
  ;; buffers quickly after e.g. changing a config file.
  (setq flycheck-buffer-switch-check-intermediate-buffers t)

  ;; Display errors a little quicker (default is 0.9s)
  (setq flycheck-display-errors-delay 0.25)

  (map! :map flycheck-error-list-mode-map
        :n "C-n"    #'flycheck-error-list-next-error
        :n "C-p"    #'flycheck-error-list-previous-error
        :n "j"      #'flycheck-error-list-next-error
        :n "k"      #'flycheck-error-list-previous-error
        :n "RET"    #'flycheck-error-list-goto-error
        :n [return] #'flycheck-error-list-goto-error))

(use-package grip-mode
  :defer t
  :config (setq grip-command 'auto))

(use-package ai-code
  :bind ("C-c a" . ai-code-menu)
  :init
  (setq ai-code-onboarding-auto-show nil)
  (setq ai-code-pi-program-switches `("--no-themes" "--theme" ,(concat my-etc-dir "pi-theme.json")))
  (setq ai-code-backends-history-file (expand-file-name (concat my-cache-dir "ai-code-backends-history.el")))
  :config
  (setq xsort-tab-hide-whitelist (append '("*pi")
                                         xsort-tab-hide-whitelist))
  ;; use codex as backend, other options are 'pi, 'claude-code, 'gemini, 'github-copilot-cli, 'open-interpreter, 'opencode, 'kilo, 'grok, 'cursor, 'kiro, 'codebuddy, 'aider, 'eca, 'agent-shell, 'claude-code-ide, 'claude-code-el
  (ai-code-set-backend 'pi)
  ;; Optional: default menu stays unchanged; use a narrower 2-column layout on smaller frames
  ;; (setq ai-code-menu-layout 'two-columns)
  ;; Enable global keybinding for the main menu
  ;; (global-set-key (kbd "C-c a") #'ai-code-menu)
  ;; Optional: Use eat if you prefer, by default it is vterm
  ;; (setq ai-code-backends-infra-terminal-backend 'eat) ;; config for native CLI backends. for external backends such as agent-shell, claude-code-ide.el and claude-code.el, please check their own config
  ;; Optional: Try ghostel as an backend infra
  (setq ai-code-backends-infra-terminal-backend 'ghostel)
  ;; Optional: Disable @ file completion in comments and AI sessions
  ;; (ai-code-prompt-filepath-completion-mode -1)
  ;; Optional: Ask AI to run test after code changes, for a tighter build-test loop
  (setq ai-code-auto-test-type 'ask-me)
  ;; Optional: Disable numbered next steps for discussion prompts at send time
  ;; (enabled by default)
  ;; (setq ai-code-discussion-auto-follow-up-enabled nil)
  ;; Optional: In AI session buffers, SPC in Evil normal state triggers the prompt-enter UI
  (with-eval-after-load 'evil (ai-code-backends-infra-evil-setup))
  ;; Optional: Turn on auto-revert buffer, so that the AI code change automatically appears in the buffer
  (global-auto-revert-mode 1)
  (setq auto-revert-interval 1) ;; set to 1 second for faster update
  ;; Optional: Set up Magit integration for AI commands in Magit popups
  (with-eval-after-load 'magit
    (ai-code-magit-setup-transients)))

(use-package agent-shell
  :config
  ;; Evil state-specific RET behavior: insert mode = newline, normal mode = send
  ;; (evil-define-key 'insert agent-shell-mode-map (kbd "RET") #'newline)
  ;; (evil-define-key 'normal agent-shell-mode-map (kbd "RET") #'comint-send-input)
  ;; Configure *agent-shell-diff* buffers to start in Emacs state
  (add-hook! 'diff-mode-hook
    (lambda ()
      (when (string-match-p "\\*agent-shell-diff\\*" (buffer-name))
        (evil-emacs-state))))
  (setq agent-shell-show-config-icons nil
        agent-shell-header-style 'text))

(provide 'init-prog)
;;; init-prog.el ends here
