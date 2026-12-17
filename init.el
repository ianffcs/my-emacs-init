;;; init.el --- Emacs Configuration -*- lexical-binding: t; -*-

;;; Commentary:
;; Modular Emacs configuration.
;; Loads configuration from ~/.emacs.d/modules/

;;; Code:

;; ============================================================================
;; BOOTSTRAP
;; ============================================================================


;; Add modules directory to load path
(add-to-list 'load-path (expand-file-name "modules" user-emacs-directory))

;; Load package management first
(require 'core-packages)

;; ============================================================================
;; CORE MODULES
;; ============================================================================

(require 'core-settings)    ; Base Emacs settings
(require 'core-os)          ; OS-specific configuration
(require 'core-utils)       ; Utility packages (which-key, helpful, etc.)
(require 'core-editor)      ; Editor behavior (parens, undo, whitespace)
(require 'core-ui)          ; Theme, fonts, modeline, icons
(require 'core-completion)  ; Vertico, Consult, Corfu, Embark
(require 'core-auth)        ; Authentication & security
(require 'core-session)     ; Session management & persistence

;; ============================================================================
;; UI MODULES
;; ============================================================================

(require 'ui-navigation)    ; Avy, search, jumping
(require 'ui-windows)       ; Window/workspace management
(require 'ui-buffers)       ; Buffer management (ibuffer)
(require 'ui-dashboard)     ; Dashboard startup screen

;; ============================================================================
;; TOOL MODULES
;; ============================================================================

(require 'tool-dev)         ; Git, LSP, Projectile, TRAMP

;; Use Toko on a plain launch and leave file visits and daemon clients alone.
(let ((workspace (expand-file-name "~/src/slurm-dev-rollout/toko-workspace.el")))
  (when (and (file-readable-p workspace) (fboundp 'canvas-refresh))
    (autoload 'toko-kanban-analysis-setup workspace nil nil)
    (add-hook 'org-mode-hook
              (lambda ()
                (when (and buffer-file-name
                           (equal (file-name-nondirectory buffer-file-name) "todo.org")
                           (not (file-remote-p buffer-file-name))
                           (file-in-directory-p buffer-file-name (expand-file-name "~/src/"))
                           (not (featurep 'toko-kanban-analysis))
                           (save-excursion
                             (goto-char (point-min))
                             (re-search-forward "^#\\+BEGIN: toko-summary$" nil t)))
                  (toko-kanban-analysis-setup))))
    (autoload 'toko-dashboard-menu workspace "Open the Toko dashboard menu." t)
    (autoload 'toko-dashboard workspace "Show the Toko task dashboard." t)
    (global-set-key (kbd "C-c T d") #'toko-dashboard-menu)
    (defun ian/toko-start ()
      (when (and (not noninteractive) (not (daemonp))
                 (null (cdr command-line-args)) (not buffer-file-name))
        (condition-case err (toko-dashboard)
          (error (message "Toko startup failed %s" (error-message-string err))))))
    (add-hook 'emacs-startup-hook #'ian/toko-start 95)))

(require 'tool-shell)       ; Eshell, vterm, terminals
(require 'tool-dired)       ; File manager
(require 'tool-chat)        ; AI chat and completion
(require 'tool-speech)      ; Speech input and output
(require 'tool-mcp)         ; Model Context Protocol
(require 'tool-comm)        ; Communication (Telega, IRC, RSS)
(require 'tool-media)       ; Media player (EMMS, MPD)
(require 'tool-games)       ; Games (NetHack)

;; ============================================================================
;; LANGUAGE MODULES
;; ============================================================================

;; Lisp family
(require 'lang-lisp)        ; Clojure, Common Lisp, Scheme, Racket, Elisp
(require 'lang-carp)        ; Carp

;; Systems languages
(require 'lang-systems)     ; C, C++, Rust, Go, Zig

;; JVM languages
(require 'lang-jvm)         ; Java, Kotlin, Scala, Groovy

;; BEAM languages
(require 'lang-beam)        ; Elixir, Erlang, Gleam

;; Scripting
(require 'lang-python)      ; Python

;; Web development
(require 'lang-web)         ; HTML, CSS, JavaScript, TypeScript

;; Text and writing
(require 'lang-org)         ; Org-mode, Roam, Babel, Export
(require 'lang-markdown)    ; Markdown, writing tools, spell check
(require 'lang-latex)       ; LaTeX, PDF viewing, BibTeX

;; DevOps
(require 'lang-ops)         ; Terraform, Ansible, Docker, K8s

;; Miscellaneous
(require 'lang-misc)        ; Other languages (Ruby, Lua, SQL, etc.)
(require 'lang-extra)       ; Extra languages (Dart, Julia, R, etc.)
(require 'lang-proof)       ; Proof assistants: Agda, Idris 2, Lean 4, TLA+

;; ============================================================================
;; FINALIZE
;; ============================================================================

(provide 'init)
;;; init.el ends here
