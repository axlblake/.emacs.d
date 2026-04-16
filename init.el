;; NOTE: init.el is now generated from README.org.  Please edit that file
;;       in Emacs and init.el will be generated automatically!

;; Org directory path
(defvar cfg/org-directory (expand-file-name "~/Dropbox/org_files/"))

;; Font size
(defvar cfg/default-font-size 140)
(defvar cfg/default-variable-font-size 140)

(setq history-length 300)
(put 'minibuffer-history 'history-length 100)
(put 'kill-ring 'history-length 100)
(setq warning-minimum-level :emergency)

;; Initialize package sources
(require 'package)

(setq package-archives '(("melpa" . "https://melpa.org/packages/")
                         ("org" . "https://orgmode.org/elpa/")
                         ("elpa" . "https://elpa.gnu.org/packages/")))

;; Windows early fixes
(when (eq system-type 'windows-nt)
  (setq package-check-signature nil)
  ;; Prefer UTF-8 for reading files (but not subprocesses -- that breaks Cyrillic paths)
  (modify-coding-system-alist 'file "\\.md\\'" 'utf-8)
  (modify-coding-system-alist 'file "\\.markdown\\'" 'utf-8)
  ;; Add Git unix tools and Emacs bin (emacsclient) to PATH + exec-path
  (dolist (dir (list "C:/Program Files/Git/usr/bin" invocation-directory))
    (when (file-directory-p dir)
      (add-to-list 'exec-path dir)
      (setenv "PATH" (concat dir ";" (getenv "PATH")))))
  ;; Start server so with-editor uses emacsclient instead of sh
  ;; Use TCP mode + ASCII-safe auth dir to avoid Cyrillic username path mangling
  (require 'server)
  (setq server-use-tcp t
        server-auth-dir "c:/emacs-server/")
  (make-directory server-auth-dir t)
  (unless (server-running-p) (server-start)))

(package-initialize)
(unless package-archive-contents
  (package-refresh-contents))

;; Initialize use-package on non-Linux platforms
(unless (package-installed-p 'use-package)
  (package-install 'use-package))

(require 'use-package)
(setq use-package-always-ensure t)

(use-package gcmh
  :ensure t
  :init
  (setq gcmh-idle-delay 'auto
        gcmh-high-cons-threshold (* 128 1024 1024))
  :config
  (gcmh-mode 1))

(when (featurep 'native-compile)
  (setq native-comp-async-report-warnings-errors 'silent
        native-comp-deferred-compilation t
        native-comp-speed 2))

;; Throttle eldoc to reduce LSP requests
(setq eldoc-idle-delay 0.5
      eldoc-echo-area-use-multiline-p nil)  ; single line in echo area

;; Flymake performance tuning
(setq flymake-no-changes-timeout 0.5)  ; wait before running checkers

;; Increase read chunk size for LSP (default 4096 is too small)
(setq read-process-output-max (* 1024 1024))  ; 1MB

;; Disable adaptive read buffering for consistent performance
(setq process-adaptive-read-buffering nil)

;; JIT lock - defer fontification while scrolling
(setq jit-lock-defer-time 0)

;; Font lock - don't fontify huge regions at once
(setq jit-lock-chunk-size 1000)

;; Limit font-lock decoration (nil=default, 1=minimum, 2=some, 3=max)
;; Keep at default (nil) for full highlighting, set to 2 if you want faster
;; (setq font-lock-maximum-decoration 2)

;; Improve long line handling
(setq-default bidi-paragraph-direction 'left-to-right)
(setq long-line-threshold 1000
      large-hscroll-threshold 1000
      syntax-wholeline-max 1000)

(defvar cfg/hook-profile-results nil
  "Stores timing results from hook profiling.")

(defun cfg/profile-hooks (hook-var)
  "Profile all functions in HOOK-VAR and display timing results."
  (interactive
   (list (intern (completing-read "Hook to profile: "
                                  (let (hooks)
                                    (mapatoms (lambda (sym)
                                                (when (and (boundp sym)
                                                           (string-suffix-p "-hook" (symbol-name sym)))
                                                  (push (symbol-name sym) hooks))))
                                    hooks)))))
  (setq cfg/hook-profile-results nil)
  (let ((hooks (symbol-value hook-var)))
    (dolist (fn (if (listp hooks) hooks (list hooks)))
      (when (functionp fn)
        (let* ((start (float-time))
               (_ (ignore-errors (funcall fn)))
               (elapsed (* 1000 (- (float-time) start))))
          (push (cons fn elapsed) cfg/hook-profile-results)))))
  (with-current-buffer (get-buffer-create "*Hook Profile*")
    (erase-buffer)
    (insert (format "Hook profile for: %s\n\n" hook-var))
    (insert "Function                                    Time (ms)\n")
    (insert "--------------------------------------------\n")
    (dolist (result (sort cfg/hook-profile-results
                          (lambda (a b) (> (cdr a) (cdr b)))))
      (insert (format "%-42s %8.2f\n"
                      (truncate-string-to-width (symbol-name (car result)) 42)
                      (cdr result))))
    (insert "--------------------------------------------\n")
    (insert (format "%-42s %8.2f\n" "TOTAL"
                    (apply #'+ (mapcar #'cdr cfg/hook-profile-results))))
    (display-buffer (current-buffer))))

(defun cfg/profile-python-hooks ()
  "Profile python-mode-hook specifically."
  (interactive)
  (cfg/profile-hooks 'python-mode-hook))

(use-package exec-path-from-shell
  :ensure t
  :if (memq window-system '(mac ns))
  :config
  (setq exec-path-from-shell-arguments '("-l"))
  (exec-path-from-shell-initialize))

(when (equal system-type 'darwin)
    (setq mac-command-modifier 'meta
          mac-option-key-is-meta nil
          mac-option-modifier 'none)
    (setq ns-right-option-modifier 'super)
    (setenv "LIBRARY_PATH"
            (string-join
             '("/opt/homebrew/opt/gcc/lib/gcc/13"
               "/opt/homebrew/opt/libgccjit/lib/gcc/13"
               "/opt/homebrew/opt/gcc/lib/gcc/13/gcc/aarch64-apple-darwin21/13")
             ":"))
    (setq insert-directory-program "/opt/homebrew/bin/gls")
    (custom-set-variables '(epg-gpg-program  "/opt/homebrew/bin/gpg"))
    (setq epa-pinentry-mode 'loopback))

(setq ad-redefinition-action 'accept)

(when (eq window-system 'pgtk)
  ;; Improve responsiveness (0.001 was too aggressive, caused CPU spinning)
  (setq pgtk-wait-for-event-timeout 0.01)

  ;; Clipboard
  (setq select-enable-clipboard t
        select-enable-primary t)

  ;; Disable alpha transparency (causes issues with Nvidia)
  (setq default-frame-alist
        (assq-delete-all 'alpha default-frame-alist))

  ;; pixel-scroll-precision-mode disabled - can cause input latency on some systems
  ;; Uncomment if scrolling feels choppy without it:
  ;; (pixel-scroll-precision-mode 1)
  )

(use-package page-break-lines)
(use-package nerd-icons)

(let ((font-dest (cl-case window-system
                   ((x pgtk) (concat (or (getenv "XDG_DATA_HOME")
                                         (expand-file-name "~/.local/share"))
                                     "/fonts/"))
                   ((mac ns) (expand-file-name "~/Library/Fonts/")))))
  (when font-dest
    (unless (file-exists-p (concat font-dest "NFM.ttf"))
      (nerd-icons-install-fonts t))))

(use-package dashboard
  :ensure t
  :config
  (dashboard-setup-startup-hook))

(scroll-bar-mode -1)        ; Disable visible scrollbar
(tool-bar-mode -1)          ; Disable the toolbar
(tooltip-mode -1)           ; Disable tooltips
(set-fringe-mode 10)        ; Give some breathing room

(menu-bar-mode -1)            ; Disable the menu bar

(column-number-mode)
(global-display-line-numbers-mode t)
(setq display-line-numbers-type t)  ; absolute numbers (faster than 'relative)

;; visual-line-mode only where needed (not globally - causes slowdown)
(dolist (mode '(org-mode-hook
                markdown-mode-hook
                text-mode-hook))
  (add-hook mode #'visual-line-mode))

;; Set frame fulscreen
(set-frame-parameter (selected-frame) 'fullscreen 'maximized)
(add-to-list 'default-frame-alist '(fullscreen . maximized))

;; Disable line numbers for some modes
(dolist (mode '(org-mode-hook
                term-mode-hook
                shell-mode-hook
                treemacs-mode-hook
                eshell-mode-hook))
(add-hook mode (lambda () (display-line-numbers-mode 0))))

(setq-default
 whitespace-style '(face tabs tab-mark spaces space-mark trailing))
(setq-default indent-tabs-mode nil)
(setq-default tab-width 4)
(setq-default c-basic-offset 4)

(setq split-width-threshold 9999) ;; Horizontal split by default

;; Auto-revert with performance tuning
(global-auto-revert-mode t)
(setq auto-revert-interval 5           ; check every 5 seconds (reduced overhead)
      auto-revert-verbose nil          ; don't spam messages
      auto-revert-use-notify t         ; use file notifications when available
      auto-revert-avoid-polling t)     ; prefer notifications over polling

;; Savehist - persist minibuffer history across sessions
(savehist-mode 1)
(setq savehist-additional-variables
      '(search-ring regexp-search-ring kill-ring))

;; Recentf - track recent files (used by projectile)
(recentf-mode 1)
(setq recentf-max-saved-items 100      ; don't track too many
      recentf-max-menu-items 15
      recentf-auto-cleanup 'never)     ; clean up handled by savehist

(set-face-attribute 'default nil :font "Fira Code Retina" :height cfg/default-font-size)

;; Set the fixed pitch face
(set-face-attribute 'fixed-pitch nil :font "Fira Code Retina" :height cfg/default-font-size)

;; Set the variable pitch face
(set-face-attribute 'variable-pitch nil :font "Cantarell" :height cfg/default-variable-font-size :weight 'regular)

(use-package doom-themes
  :init (load-theme 'doom-one t))

(use-package doom-modeline
    :init (doom-modeline-mode 1)
    :custom
    (doom-modeline-height 15)
    (doom-modeline-buffer-file-name-style 'truncate-upto-project))

(with-eval-after-load "doom-modeline"
  (doom-modeline-def-modeline 'main
    '(bar matches buffer-info remote-host buffer-position parrot selection-info)
    '(misc-info minor-modes input-method buffer-encoding major-mode process vcs "  ")))

(use-package which-key
  :init (which-key-mode)
  :diminish which-key-mode
  :config
  (setq which-key-idle-delay 0.5))

(use-package ivy
  :diminish
  :bind (("C-S-s" . swiper)
         :map ivy-minibuffer-map
         ("TAB" . ivy-alt-done)
         ("C-l" . ivy-alt-done)
         ("C-j" . ivy-next-line)
         ("C-k" . ivy-previous-line)
         :map ivy-switch-buffer-map
         ("C-k" . ivy-previous-line)
         ("C-l" . ivy-done)
         ("C-d" . ivy-switch-buffer-kill)
         :map ivy-reverse-i-search-map
         ("C-k" . ivy-previous-line)
         ("C-d" . ivy-reverse-i-search-kill))
  :config
  (ivy-mode 1))

(use-package counsel
  :bind (("C-x b" . 'counsel-switch-buffer))
  :custom
  (counsel-linux-app-format-function #'counsel-linux-app-format-function-name-only)
  :config
  (counsel-mode 1))

;; Tab-bar settings (built-in Emacs 27+)
(setq tab-bar-show 1
      tab-bar-close-button-show nil
      tab-bar-tab-hints t
      tab-bar-new-tab-choice "*dashboard*"
      tab-bar-tab-name-function
      (lambda ()
        (if (and (fboundp 'projectile-project-name)
                 (projectile-project-p))
            (projectile-project-name)
          (buffer-name))))
(tab-bar-mode 1)

;; Define C-c w prefix keymap for tab operations
(define-prefix-command 'cfg/tab-bar-map)
(global-set-key (kbd "C-c w") 'cfg/tab-bar-map)

;; Eyebrowse-style keybindings under C-c w
(define-key cfg/tab-bar-map (kbd "c") #'tab-bar-new-tab)
(define-key cfg/tab-bar-map (kbd "k") #'tab-bar-close-tab)
(define-key cfg/tab-bar-map (kbd "n") #'tab-bar-switch-to-next-tab)
(define-key cfg/tab-bar-map (kbd "p") #'tab-bar-switch-to-prev-tab)
(define-key cfg/tab-bar-map (kbd "r") #'tab-bar-rename-tab)
(define-key cfg/tab-bar-map (kbd "s") #'tab-bar-switch-to-tab)
;; Number keys for quick tab switching
(define-key cfg/tab-bar-map (kbd "1") (lambda () (interactive) (tab-bar-select-tab 1)))
(define-key cfg/tab-bar-map (kbd "2") (lambda () (interactive) (tab-bar-select-tab 2)))
(define-key cfg/tab-bar-map (kbd "3") (lambda () (interactive) (tab-bar-select-tab 3)))
(define-key cfg/tab-bar-map (kbd "4") (lambda () (interactive) (tab-bar-select-tab 4)))
(define-key cfg/tab-bar-map (kbd "5") (lambda () (interactive) (tab-bar-select-tab 5)))

;; Arrow key bindings
(global-set-key (kbd "C-c <left>") #'tab-bar-switch-to-prev-tab)
(global-set-key (kbd "C-c <right>") #'tab-bar-switch-to-next-tab)

(use-package helpful
  :custom
  (counsel-describe-function-function #'helpful-callable)
  (counsel-describe-variable-function #'helpful-variable)
  :bind
  ([remap describe-function] . counsel-describe-function)
  ([remap describe-command] . helpful-command)
  ([remap describe-variable] . counsel-describe-variable)
  ([remap describe-key] . helpful-key))

(use-package hydra)

(use-package ace-window
  :init
  (global-set-key (kbd "C-x o") 'ace-window)
  :config
  (setq aw-keys '(?a ?s ?d ?f ?g ?h ?j ?k ?l))
  (setq aw-ignore-current t)
  (setq aw-ignore-on nil))

(use-package reverse-im
  :ensure t
  :custom
  (reverse-im-input-methods '("ukrainian-computer"))
  :config
  (reverse-im-mode t))

(use-package avy)
(global-set-key (kbd "C-;") 'avy-goto-char)
(global-set-key (kbd "C-:") 'avy-goto-word-0)
(global-set-key (kbd "C-]") 'avy-goto-line)
(global-set-key (kbd "C-}") 'avy-goto-word-0)

(defun cfg/org-font-setup ()
  ;; Set faces for heading levels
  (dolist (face '((org-level-1 . 1.2)
                  (org-level-2 . 1.1)
                  (org-level-3 . 1.05)
                  (org-level-4 . 1.0)
                  (org-level-5 . 1.1)
                  (org-level-6 . 1.1)
                  (org-level-7 . 1.1)
                  (org-level-8 . 1.1)))
    (set-face-attribute (car face) nil :font "Cantarell" :weight 'regular :height (cdr face)))

  ;; Ensure that anything that should be fixed-pitch in Org files appears that way
  ;; (set-face-attribute 'org-block nil :foreground nil :inherit 'fixed-pitch)
  (set-face-attribute 'org-code nil   :inherit '(shadow fixed-pitch))
  (set-face-attribute 'org-table nil   :inherit '(shadow fixed-pitch))
  (set-face-attribute 'org-verbatim nil :inherit '(shadow fixed-pitch))
  (set-face-attribute 'org-special-keyword nil :inherit '(font-lock-comment-face fixed-pitch))
  (set-face-attribute 'org-meta-line nil :inherit '(font-lock-comment-face fixed-pitch))
  (set-face-attribute 'org-checkbox nil :inherit 'fixed-pitch))

(defun cfg/org-mode-setup ()
  (org-indent-mode)
  (variable-pitch-mode 1)
  (visual-line-mode 1))

(use-package org
  :pin org
  :hook (org-mode . cfg/org-mode-setup)
  :config
  (setq org-ellipsis " ▾")

  (setq org-agenda-start-with-log-mode t)
  (setq org-log-done 'time)
  (setq org-log-into-drawer t)

  (require 'org-habit)
  (add-to-list 'org-modules 'org-habit)
  (setq org-habit-graph-column 60)

  (setq org-todo-keywords
    '((sequence "TODO(t)" "NEXT(n)" "|" "DONE(d!)")
      (sequence "BACKLOG(b)" "PLAN(p)" "READY(r)" "ACTIVE(a)" "REVIEW(v)" "WAIT(w@/!)" "HOLD(h)" "|" "COMPLETED(c)" "CANC(k@)")))

  (setq org-refile-targets
    '(("archive.org" :maxlevel . 1)
      ("tasks.org" :maxlevel . 1)))

  ;; Save Org buffers after refiling!
  (advice-add 'org-refile :after 'org-save-all-org-buffers)

  (setq org-tag-alist
    '((:startgroup)
       ; Put mutually exclusive tags here
       (:endgroup)
       ("@errand" . ?E)
       ("@home" . ?H)
       ("@work" . ?W)
       ("agenda" . ?a)
       ("planning" . ?p)
       ("publish" . ?P)
       ("batch" . ?b)
       ("note" . ?n)
       ("idea" . ?i)))

  ;; Configure custom agenda views
  (setq org-agenda-custom-commands
   '(("d" "Dashboard"
     ((agenda "" ((org-deadline-warning-days 7)))
      (todo "NEXT"
        ((org-agenda-overriding-header "Next Tasks")))
      (tags-todo "agenda/ACTIVE" ((org-agenda-overriding-header "Active Projects")))))

    ("n" "Next Tasks"
     ((todo "NEXT"
        ((org-agenda-overriding-header "Next Tasks")))))

    ("W" "Work Tasks" tags-todo "+work-email")

    ;; Low-effort next actions
    ("e" tags-todo "+TODO=\"NEXT\"+Effort<15&+Effort>0"
     ((org-agenda-overriding-header "Low Effort Tasks")
      (org-agenda-max-todos 20)
      (org-agenda-files org-agenda-files)))

    ("w" "Workflow Status"
     ((todo "WAIT"
            ((org-agenda-overriding-header "Waiting on External")
             (org-agenda-files org-agenda-files)))
      (todo "REVIEW"
            ((org-agenda-overriding-header "In Review")
             (org-agenda-files org-agenda-files)))
      (todo "PLAN"
            ((org-agenda-overriding-header "In Planning")
             (org-agenda-todo-list-sublevels nil)
             (org-agenda-files org-agenda-files)))
      (todo "BACKLOG"
            ((org-agenda-overriding-header "Project Backlog")
             (org-agenda-todo-list-sublevels nil)
             (org-agenda-files org-agenda-files)))
      (todo "READY"
            ((org-agenda-overriding-header "Ready for Work")
             (org-agenda-files org-agenda-files)))
      (todo "ACTIVE"
            ((org-agenda-overriding-header "Active Projects")
             (org-agenda-files org-agenda-files)))
      (todo "COMPLETED"
            ((org-agenda-overriding-header "Completed Projects")
             (org-agenda-files org-agenda-files)))
      (todo "CANC"
            ((org-agenda-overriding-header "Cancelled Projects")
             (org-agenda-files org-agenda-files)))))))

  (setq org-capture-templates
    `(("t" "Tasks / Projects")
      ("tt" "Task" entry (file+olp ,(concat cfg/org-directory "tasks.org") "Inbox")
           "* TODO %?\n  %U\n  %a\n  %i" :empty-lines 1)

      ("j" "Journal Entries")
      ("jj" "Journal" entry
           (file+olp+datetree ,(concat cfg/org-directory "journal.org"))
           "\n* %<%I:%M %p> - Journal :journal:\n\n%?\n\n"
           :clock-in :clock-resume
           :empty-lines 1)
      ("jm" "Meeting" entry
           (file+olp+datetree ,(concat cfg/org-directory "journal.org"))
           "* %<%I:%M %p> - %a :meetings:\n\n%?\n\n"
           :clock-in :clock-resume
           :empty-lines 1)

      ("w" "Workflows")
      ("we" "Checking Email" entry (file+olp+datetree ,(concat cfg/org-directory "journal.org"))
           "* Checking Email :email:\n\n%?" :clock-in :clock-resume :empty-lines 1)

      ("m" "Metrics Capture")
      ("mw" "Weight" table-line (file+headline ,(concat cfg/org-directory "metrics.org") "Weight")
       "| %U | %^{Weight} | %^{Notes} |" :kill-buffer t)))

  (define-key global-map (kbd "C-c j")
    (lambda () (interactive) (org-capture nil "jj")))

  (cfg/org-font-setup))
(setq org-startup-folded t)
(add-hook 'org-mode-hook 'org-hide-block-all)
(setq org-startup-with-inline-images "inlineimages")
(add-hook 'org-babel-after-execute-hook
        (lambda ()
          (when org-inline-image-overlays
            (org-redisplay-inline-images))))
(setq org-image-actual-width (/ (display-pixel-width) 2))

;; Reveal folded content when navigating from magit, ediff, xref, etc.
(defun cfg/org-reveal-on-jump ()
  "Reveal org context at point after navigation."
  (when (derived-mode-p 'org-mode)
    (org-reveal '(4))))  ; Reveal with context

(add-hook 'xref-after-jump-hook #'cfg/org-reveal-on-jump)
(add-hook 'imenu-after-jump-hook #'cfg/org-reveal-on-jump)

;; Also reveal when switching to buffer from other tools
(advice-add 'pop-to-buffer :after
            (lambda (&rest _) (cfg/org-reveal-on-jump)))
(advice-add 'switch-to-buffer :after
            (lambda (&rest _) (cfg/org-reveal-on-jump)))

(use-package org-superstar
  :after org
  :hook (org-mode . org-superstar-mode)
  :custom
  (org-superstar-headline-bullets-list '("◉" "○" "●" "○" "●"))
  (org-superstar-prettify-item-bullets nil)
  (org-superstar-leading-bullet ?\s)
  (org-hide-leading-stars t))

(defun cfg/org-mode-visual-fill ()
  (setq visual-fill-column-width 100
        visual-fill-column-center-text t)
  (visual-fill-column-mode 1))

(use-package visual-fill-column
  :hook (org-mode . cfg/org-mode-visual-fill))

(setq org-export-with-sub-superscripts nil)
(setq org-export-backends '(ascii html md odt))

(org-babel-do-load-languages
  'org-babel-load-languages
  '((emacs-lisp . t)
    (shell . t)
    (sql . t)
    (js . t)
    (plantuml . t)
    (python . t)))

(push '("conf-unix" . conf-unix) org-src-lang-modes)
(push '("plantuml" . plantuml) org-src-lang-modes)
(setq org-confirm-babel-evaluate nil)

;; This is needed as of Org 9.2
(require 'org-tempo)

(add-to-list 'org-structure-template-alist '("sh" . "src shell"))
(add-to-list 'org-structure-template-alist '("el" . "src emacs-lisp"))
(add-to-list 'org-structure-template-alist '("py" . "src python"))
(add-to-list 'org-structure-template-alist '("rust" . "src rust"))
(add-to-list 'org-structure-template-alist '("js" . "src js"))
(add-to-list 'org-structure-template-alist '("sql" . "src sql"))
(add-to-list 'org-structure-template-alist '("json" . "src json"))
(add-to-list 'org-structure-template-alist '("plant" . "src plantuml"))

;; Automatically tangle our Emacs.org config file when we save it
(defun cfg/org-babel-tangle-config ()
  (when (string-equal (file-name-directory (buffer-file-name))
                      (expand-file-name user-emacs-directory))
    ;; Dynamic scoping to the rescue
    (let ((org-confirm-babel-evaluate nil))
      (org-babel-tangle))))

(add-hook 'org-mode-hook (lambda () (add-hook 'after-save-hook #'cfg/org-babel-tangle-config)))

(use-package plantuml-mode)
(setq plantuml-jar-path "~/plantuml.jar")
(setq org-plantuml-jar-path "~/plantuml.jar")
(setq plantuml-default-exec-mode 'jar)

(setq org-roam-v2-ack t)
(use-package org-roam
  :ensure t
  :custom
  (org-roam-directory (concat cfg/org-directory "org_roam"))
  (org-roam-completion-everywhere t)
  :bind (("C-c n l" . org-roam-buffer-toggle)
         ("C-c n f" . org-roam-node-find)
         ("C-c n i" . org-roam-node-insert)
         :map org-mode-map
         ("C-M-i"   . completion-at-point))
  :config
  (org-roam-setup))

(use-package ob-async)

(use-package yasnippet
:ensure t
:config
  (yas-global-mode 1)
)
(use-package yasnippet-snippets)         ; Collection of snippets
(use-package py-snippets
:ensure t
:after yasnippet
:config
(py-snippets-initialize))

(use-package dap-mode
  :defer
  :custom
  (dap-auto-configure-mode t "Automatically configure dap.")
  (dap-auto-configure-features
   '(sessions locals breakpoints expressions tooltip)  "Remove the button panel in the top.")
  (dap-python-debugger 'debugpy)

  ;; Uncomment the config below if you want all UI panes to be hidden by default!
  ;; :custom
  ;; (lsp-enable-dap-auto-configure nil)
  ;; :config
  ;; (dap-ui-mode 1)

  :config
  (dap-ui-mode 1)
  ;; Set up Node debugging
  ;; (require 'dap-node)
  ;; (dap-node-setup) ;; Automatically installs Node debug adapter if needed
  ;; Set up python debugging
  (require 'dap-python)
  ;; dap-mode for javascript
  ;; you only need call dap-firefox-setup after requiring dap-firefox
  ;; Make sure that dap-firefox-debug-program is pointing to the proper file.
  (require 'dap-firefox))

;; (add-hook 'dap-stopped-hook
;;         (lambda (arg) (call-interactively #'dap-hydra)))
(global-set-key (kbd "C-c c b") 'dap-breakpoint-toggle)
(global-set-key (kbd "C-c c d") 'dap-debug)

;; (with-eval-after-load 'dap-ui
;;   (setq dap-ui-buffer-configurations
;;         `((,dap-ui--locals-buffer . ((side . right) (slot . 1) (window-width . 0.32)  (window-height . 0.80)))
;;           (,dap-ui--expressions-buffer . ((side . right) (slot . 2) (window-width . 0.32) (window-height . 0.10)))
;;           (,dap-ui--sessions-buffer . ((side . right) (slot . 3) (window-width . 0.32) (window-height . 0.10)))
;;           (,dap-ui--breakpoints-buffer . ((side . left) (slot . 2) (window-width . ,treemacs-width)))
;;           (,dap-ui--debug-window-buffer . ((side . bottom) (slot . 3) (window-width . 0.20)))
;;           (,dap-ui--repl-buffer . ((side . right) (slot . 2) (window-width . 0.45))))))

(use-package typescript-mode
    :mode "\\.ts\\'"
    :config
    (setq typescript-indent-level 2))

(use-package vue-mode)

(use-package py-isort)

(defun py-local-keys()
  (local-set-key (kbd "C-c c i") 'py-isort-buffer)
  (local-set-key (kbd "C-c c e") 'flymake-show-diagnostics-buffer)
  (local-set-key (kbd "<C-backspace>") 'my-backward-delete-word))

(add-hook 'python-mode-hook 'py-local-keys)
(add-hook 'python-mode-hook 'yas-minor-mode-on)

(use-package py-yapf)

(use-package pyvenv
    :ensure t
    :init
    (setenv "WORKON_HOME" "~/.virtualenvs/")
    :config
    (setq pyvenv-mode-line-indicator
          '(pyvenv-virtual-env-name ("[venv:" pyvenv-virtual-env-name "] ")))
    (pyvenv-mode t)
    ;; Set correct Python interpreter
    (setq pyvenv-post-activate-hooks
          (list (lambda ()
                  (setq python-shell-interpreter (concat pyvenv-virtual-env "bin/python")))))
    (setq pyvenv-post-deactivate-hooks
          (list (lambda ()
                  (setq python-shell-interpreter "python3"))))
    ;; Auto-activate default virtualenv for Python files
    (defun cfg/pyvenv-autoload ()
      "Automatically activate python3.13 venv if not already active."
      (unless pyvenv-virtual-env
        (pyvenv-workon "python3.13")))
    ;; Add to python-mode-hook with high priority (depth -10 runs early)
    (add-hook 'python-mode-hook #'cfg/pyvenv-autoload -10))

(with-eval-after-load 'projectile
  (defvar start-file-path (concat (projectile-project-root) "app.py")
    "The path to the Python project's start file.")

  (defun run-venv-python-file ()
    "Runs python module using start-file-path global variable"
    (let ((default-directory (projectile-project-root)))
      (async-shell-command (concat pyvenv-virtual-env "bin/python3 " start-file-path))
      (other-window 1)
      (rename-buffer (concat (projectile-project-name) " | shell")))
    )

  (defun run-project ()
    "Runs the start module of the current Python project."
    (interactive)
    (let* ((project-root (projectile-project-root)))
      (if (yes-or-no-p (format "Use previously selected start file?\n%s" start-file-path))
          (run-venv-python-file)
        (let ((selected-filepath (read-file-name "Select start file: " project-root)))
          (setq start-file-path selected-filepath)
          (run-venv-python-file))))))

(defun py-mode-specific-bindings ()
  (define-key python-mode-map (kbd "C-c C-c") 'run-project))

(add-hook 'python-mode-hook 'py-mode-specific-bindings)

(use-package php-mode
  :ensure t
  )

(use-package web-mode
  :mode ("\\.twig\\'"
         "\\.hbs\\'"
         "\\.html\\'"
         "\\.blade\\.php\\'"
         "\\.liquid\\'"))
(use-package rainbow-mode)

(use-package solidity-mode
  :config
  (setq solidity-comment-style 'slash))

(use-package company-solidity)

(use-package elisp-format)

(use-package rust-mode)
(add-hook 'rust-mode-hook
        (lambda () (setq indent-tabs-mode nil)))
(define-key rust-mode-map (kbd "C-c C-c") 'rust-run)

(use-package company
  :hook (after-init . global-company-mode)
  :custom
  (company-minimum-prefix-length 2)  ; wait for 2 chars before completing
  (company-idle-delay 0.5))          ; 500ms delay reduces LSP spam further

(use-package company-box
  :hook (company-mode . company-box-mode))

(add-to-list 'company-backends '(company-capf company-dabbrev))
(with-eval-after-load 'company
  (define-key company-mode-map (kbd "C-<tab>") 'company-complete))

(use-package treemacs
  :config
  (setq treemacs-python-executable (executable-find "python3")))

(use-package projectile
  :ensure t
  :diminish projectile-mode
  :config (projectile-mode)
  :custom ((projectile-completion-system 'ivy))
  :bind-keymap
  ("C-c p" . projectile-command-map)
  :init
  (projectile-mode +1)
  (when (file-directory-p "~/code")
    (setq projectile-project-search-path '("~/code")))
  (setq projectile-switch-project-action #'projectile-dired))

(use-package counsel-projectile
  :config (counsel-projectile-mode))

(setq projectile-indexing-method 'alien) ;; native hybrid alien
(setq projectile-sort-order 'recentf)
(setq projectile-save-known-projects t)
(setq projectile-known-projects-file
      (expand-file-name "projectile-bookmarks.eld" user-emacs-directory))

(add-hook 'kill-emacs-hook #'projectile-save-known-projects)
(add-hook 'emacs-startup-hook #'projectile-load-known-projects)

(use-package magit
  :ensure t
  :bind (("C-x g" . magit-status))
  :hook (magit-status-refresh-hook . magit-fetch)
  :custom
  (magit-display-buffer-function #'magit-display-buffer-same-window-except-diff-v1))

(use-package forge
  :after magit
  :config
  (add-to-list 'forge-alist '("git.cbdev.site" "git.cbdev.site/api/v4" "git.cbdev.site"  forge-gitlab-repository))
  :custom
  (global-set-key (kbd "C->") 'mc/mark-next-like-this))

(use-package git-timemachine
   :ensure t
   :bind (("C-c g" . git-timemachine)))

(use-package diff-hl
  :hook (magit-pre-refresh . diff-hl-magit-pre-refresh)
  :hook (magit-post-refresh . diff-hl-magit-post-refresh)
  :config
  ;; use margin instead of fringe
  (diff-hl-margin-mode))
(global-diff-hl-mode)

(use-package evil-nerd-commenter
  :bind ("M-/" . evilnc-comment-or-uncomment-lines))

(use-package rainbow-delimiters
  :hook (prog-mode . rainbow-delimiters-mode))

(use-package multiple-cursors)
(global-set-key (kbd "C->") 'mc/mark-next-like-this)
(global-set-key (kbd "C-<") 'mc/mark-previous-like-this)
(global-set-key (kbd "C-c C-<") 'mc/mark-all-like-this)

(use-package ibuffer
  :bind ("C-x C-b" . ibuffer))

(use-package ibuffer-vc)

(with-eval-after-load 'ibuffer
  ;; Redefine size column to display human readable size
  (define-ibuffer-column size
    (:name "Size"
     :inline t
     :header-mouse-map ibuffer-size-header-map)
    (file-size-human-readable (buffer-size))))

(use-package ibuffer-projectile
  ;; Group ibuffer's list by project root
  :hook (ibuffer . ibuffer-projectile-set-filter-groups)
  :config
  (setq ibuffer-projectile-prefix "Project: "))

(use-package dockerfile-mode)
(use-package docker-compose-mode)

(use-package markdown-mode
  :ensure t
  :mode ("\\.md\\'" "\\.markdown\\'")
  :custom
  (markdown-header-scaling t)
  (markdown-fontify-code-blocks-natively t)
  :hook (markdown-mode . (lambda ()
                           (setq-local buffer-file-coding-system 'utf-8-unix))))

(use-package json-mode)

(use-package move-text
  :init
  (move-text-default-bindings))

(use-package vlf)

(use-package yafolding)
(add-hook 'json-mode-hook (lambda () (yafolding-mode)))
(add-hook 'python-mode-hook (lambda () (yafolding-mode)))

(define-key yafolding-mode-map (kbd "C-x M-y") 'yafolding-toggle-all)
(define-key yafolding-mode-map (kbd "C-x C-y") 'yafolding-toggle-element)

(use-package tramp ;; with use-package
   :defer t
   :config
   (setq-default tramp-default-method "scpx")
   (setq vc-handled-backends '(Git))
   (setq vc-ignore-dir-regexp (format "\\(%s\\)\\|\\(%s\\)"
                              vc-ignore-dir-regexp tramp-file-name-regexp))
   (setq tramp-copy-size-limit nil)
   (setq tramp-completion-reread-directory-timeout t)
   (setq tramp-verbose 0)
   (setq make-backup-files nil)
   (setq create-lockfiles nil)
   )

 ;; (use-package vagrant-tramp)

(use-package tramp-term)
(use-package counsel-tramp
   :bind (("C-x t" . counsel-tramp)))

(setq counsel-tramp-control-master t)

(use-package docker) ;; manage docker containers
;; Open files in Docker containers like so: /docker:drunk_bardeen:/etc/passwd

(use-package imenu-list
  :ensure t
  :bind ("C-c c l i" . imenu-list-minor-mode)
  :config
  (setq imenu-list-focus-after-activation t))
(global-set-key (kbd "C-c c l o") 'occur)

(use-package prettier
  :defer t)

(use-package undo-tree
  :ensure t
  :config
  ;; autosave the undo-tree history
  (setq undo-tree-history-directory-alist
        `((".*" . ,temporary-file-directory)))
  (setq undo-tree-auto-save-history t
        undo-tree-enable-undo-in-region nil  ; faster, disable undo-in-region
        undo-tree-visualizer-timestamps t
        undo-tree-visualizer-diff nil)       ; diff slows visualizer
  (global-undo-tree-mode +1))

(use-package pomidor
  :bind (("<f12>" . pomidor))
  :config (setq pomidor-sound-tick nil
                pomidor-sound-tack nil)
  :hook (pomidor-mode . (lambda ()
                          (display-line-numbers-mode -1) ; Emacs 26.1+
                          (setq left-fringe-width 0 right-fringe-width 0)
                          (setq left-margin-width 2 right-margin-width 0)
                          ;; force fringe update
                          (set-window-buffer nil (current-buffer)))))

(use-package devdocs)

(setq ediff-split-window-function (quote split-window-horizontally))
(setq ediff-window-setup-function 'ediff-setup-windows-plain)
(setq ediff-diff-options "-w")
(setq ediff-split-window-function 'split-window-horizontally)

(use-package csv-mode)

(global-set-key (kbd "C-x C-l") 'list-processes)
(define-key process-menu-mode-map (kbd "C-k") 'my/delete-process-at-point)

(defun my-delete-process-at-point ()
  (interactive)
  (let ((process (get-text-property (point) 'tabulated-list-id)))
    (cond ((and process
                (processp process))
           (delete-process process)
           (revert-buffer))
          (t
           (error "no process at point!")))))

(use-package eglot
  :ensure nil  ; built-in
  :hook ((rust-mode . eglot-ensure)
         (js-mode . eglot-ensure)
         (typescript-mode . eglot-ensure)
         (vue-mode . eglot-ensure))
  :init
  ;; For Python, delay eglot-ensure to run after pyvenv activates
  (add-hook 'python-mode-hook #'eglot-ensure 10)
  :bind (:map eglot-mode-map
         ("C-c c g" . xref-find-definitions)
         ("C-c c b" . xref-go-back)
         ("C-c c r" . xref-find-references)
         ("C-c c R" . eglot-rename)
         ("C-c c a" . eglot-code-actions)
         ("C-c c f" . eglot-format-buffer)
         ("C-c c i" . eglot-find-implementation)
         ("C-c c t" . eglot-find-typeDefinition)
         ("C-c c h" . eldoc-doc-buffer))
  :config
  (setq eglot-autoshutdown t
        eglot-events-buffer-size 0
        eglot-sync-connect nil
        eglot-send-changes-idle-time 1.0  ; debounce edits sent to LSP (longer = less lag)
        eglot-extend-to-xref nil)         ; don't extend eglot to referenced files
  ;; Disable pylsp linters in favor of ruff (via flymake-ruff)
  ;; Use a function for workspace configuration (required for proper LSP delivery)
  (defun cfg/eglot-workspace-config (server)
    "Return workspace configuration for eglot SERVER."
    (let ((modes (eglot--major-modes server)))
      (when (or (memq 'python-mode modes)
                (memq 'python-ts-mode modes))
        (list :pylsp
              (list :plugins
                    (list :pycodestyle (list :enabled :json-false)
                          :pyflakes (list :enabled :json-false)
                          :mccabe (list :enabled :json-false)
                          :pydocstyle (list :enabled :json-false)
                          :autopep8 (list :enabled :json-false)
                          :yapf (list :enabled :json-false)))))))
  (setq-default eglot-workspace-configuration #'cfg/eglot-workspace-config)
  ;; Reduce LSP logging overhead
  (fset #'jsonrpc--log-event #'ignore)
  ;; Server programs - use absolute path to pylsp from default virtualenv
  (add-to-list 'eglot-server-programs
               `(python-mode . (,(expand-file-name "~/.virtualenvs/python3.13/bin/pylsp"))))
  (add-to-list 'eglot-server-programs '(rust-mode . ("rust-analyzer"))))

(use-package flymake-ruff
  :ensure t
  :hook (eglot-managed-mode . flymake-ruff-load)
  :config
  (setq flymake-ruff-program-args
        `("--config" ,(expand-file-name "~/.config/ruff/ruff.toml"))))

(use-package vterm
  :commands vterm
  :ensure t
  :config
  (setq vterm-always-compile-module t
        vterm-max-scrollback 10000
        vterm-timer-delay 0.1  ; 0.01 was too fast, caused CPU overhead
        term-prompt-regexp "^[^#$%>\n]*[#$%>] *")
  ;; Wayland/pgtk optimization
  (when (eq window-system 'pgtk)
    (setq vterm-copy-mode-remove-fake-newlines t)))

(when (eq system-type 'windows-nt)
  (setq explicit-shell-file-name "powershell.exe")
  (setq explicit-powershell.exe-args '()))

(defun shell-toggle (&optional command)
  "Toggle a persistent terminal popup window.
  If popup is visible but unselected, selected it.
  If popup is focused, delete it."
  (interactive)
  (let ((buffer
         (get-buffer-create
          (format "*shell-popup:%s*"
                  (if (bound-and-true-p persp-mode)
                      (safe-persp-name (get-current-persp))
                    "main"))))
        (dir default-directory))
    (if-let (win (get-buffer-window buffer))
        (if (eq (selected-window) win)
            (let (confirm-kill-processes)
              (delete-window win))
          (select-window win)
          (goto-char (point-max)))
      (with-current-buffer (pop-to-buffer buffer)
        (if (not (eq major-mode 'shell-mode))
            (shell buffer)
          (cd dir)
          (run-mode-hooks 'shell-mode-hook))))))
(global-set-key (kbd "C-c t") 'shell-toggle)

(defun term-toggle (&optional command)
  "Toggle a persistent terminal popup window.
If popup is visible but unselected, selected it.
If popup is focused, delete it."
  (interactive)
  (let ((buffer
         (get-buffer-create
          (format "*term-popup:%s*"
                  (if (bound-and-true-p persp-mode)
                      (safe-persp-name (get-current-persp))
                    "main"))))
        (dir default-directory))
    (if-let (win (get-buffer-window buffer))
        (if (eq (selected-window) win)
            (let (confirm-kill-processes)
              (delete-window win))
          (select-window win)
          (goto-char (point-max)))
      (with-current-buffer (pop-to-buffer buffer)
        (if (not (eq major-mode 'term-mode))
            (term "/bin/zsh")
          (cd dir)
          (run-mode-hooks 'term-mode-hook))))))
(global-set-key (kbd "C-c C-t") 'term-toggle)
(add-hook 'python-mode-hook
      (lambda () (local-set-key (kbd "C-c C-t") 'term-toggle)))

(use-package dired
  :ensure nil
  :commands (dired dired-jump)
  :bind (("C-x C-j" . dired-jump))
  :custom ((dired-listing-switches "-laGh1v --group-directories-first"))
)

(use-package dired-hide-dotfiles
  :hook (dired-mode . dired-hide-dotfiles-mode)
  :bind (:map dired-mode-map
         ("," . dired-clean-directory)
         ("." . dired-hide-dotfiles-mode))
)

(setq dired-dwim-target t)

;; ;; Make dired open in the same window when using RET or ^
;; (put 'dired-find-alternate-file 'disabled nil) ; disables warning
;; (define-key dired-mode-map (kbd "RET") 'dired-find-alternate-file) ; was dired-advertised-find-file
;; (define-key dired-mode-map (kbd "^") (lambda () (interactive) (find-alternate-file "..")))  ; was dired-up-directory

;; (use-package dirvish
;;   :init
;;   (dirvish-override-dired-mode)
;;   :custom
;;   (dirvish-quick-access-entries ; It's a custom option, `setq' won't work
;;    '(("h" "~/"                          "Home")
;;      ("d" "~/Documents/"                "Documents")
;;      ("r" "/"                           "Root")))
;;   :config
;;   ;; (dirvish-peek-mode) ; Preview files in minibuffer
;;   ;; (dirvish-side-follow-mode) ; similar to `treemacs-follow-mode'
;;   (setq dirvish-mode-line-format
;;         '(:left (sort symlink) :right (omit yank index)))
;;   (setq dirvish-attributes
;;         '(all-the-icons file-time file-size collapse subtree-state vc-state git-msg))
;;   (setq delete-by-moving-to-trash t)
;;   (setq dired-listing-switches
;;         "-l --almost-all --human-readable --group-directories-first --no-group")
;;   :bind
;;   (("C-x f" . dirvish-fd)
;;   :map dirvish-mode-map ; Dirvish inherits `dired-mode-map'
;;    ("a"   . dirvish-quick-access)
;;    ("f"   . dirvish-file-info-menu)
;;    ("y"   . dirvish-yank-menu)
;;    ("N"   . dirvish-narrow)
;;    ("^"   . dirvish-history-last)
;;    ("h"   . dirvish-history-jump) ; remapped `describe-mode'
;;    ("s"   . dirvish-quicksort)    ; remapped `dired-sort-toggle-or-edit'
;;    ("v"   . dirvish-vc-menu)      ; remapped `dired-view-file'
;;    ("TAB" . dirvish-subtree-toggle)
;;    ("M-f" . dirvish-history-go-forward)
;;    ("M-b" . dirvish-history-go-backward)
;;    ("M-l" . dirvish-ls-switches-menu)
;;    ("M-m" . dirvish-mark-menu)
;;    ("M-t" . dirvish-layout-toggle)
;;    ("M-s" . dirvish-setup-menu)
;;    ("M-e" . dirvish-emerge-menu)
;;    ("M-j" . dirvish-fd-jump)))

(setq backup-directory-alist
      `((".*" . ,temporary-file-directory)))
(setq auto-save-file-name-transforms
      `((".*" ,temporary-file-directory t)))

(when (executable-find "hunspell")
  (setq ispell-program-name "hunspell"
        ispell-really-aspell nil
        ispell-really-hunspell t
        ispell-dictionary "en-ru"))
(setq default-major-mode 'text-mode)
(global-set-key (kbd "C-c s") 'ispell)

(use-package emojify
  :hook ((org-mode markdown-mode git-commit-mode) . emojify-mode))

(use-package elfeed)
(use-package elfeed-goodies)
(elfeed-goodies/setup)
(setq elfeed-goodies/entry-pane-size 0.5)
(global-set-key (kbd "C-c i") 'elfeed)

(use-package dwim-shell-command
  :ensure t
  :bind (([remap shell-command] . dwim-shell-command)
         :map dired-mode-map
         ([remap dired-do-async-shell-command] . dwim-shell-command)
         ([remap dired-do-shell-command] . dwim-shell-command)
         ([remap dired-smart-shell-command] . dwim-shell-command))
  :config
  (defun dwim-shell-commands-image-exif-metadata ()
  "View EXIF metadata in image(s)."
  (interactive)
  (dwim-shell-command-on-marked-files
   "View EXIF"
   "exiftool '<<f>>'"
   :utils "exiftool")))

(use-package claude-code-ide
  :if (not (eq system-type 'windows-nt))
  :vc (:url "https://github.com/manzaltu/claude-code-ide.el" :rev :newest)
  :bind ("C-c a" . claude-code-ide-menu)
  :config
  (claude-code-ide-emacs-tools-setup))

;; On Windows, package-vc fails to clone — use local copy instead
(use-package claude-code-ide
  :if (eq system-type 'windows-nt)
  :load-path "site-lisp/claude-code-ide"
  :bind ("C-c a" . claude-code-ide-menu)
  :config
  (claude-code-ide-emacs-tools-setup))

(when (eq system-type 'windows-nt)
  (use-package smex
    :ensure t
    :config
    (smex-initialize)))

(when (eq system-type 'windows-nt)
  (with-eval-after-load 'with-editor
    (setq with-editor-emacsclient-executable
          (expand-file-name "emacsclient.exe" invocation-directory))
    ;; with-editor relies on EMACS_SERVER_FILE env var to reach emacsclient,
    ;; but it gets lost in git's subprocess chain on Windows.
    ;; Force --server-file directly into the editor command.
    (defun cfg/with-editor-force-server-file (orig-fn &rest args)
      (apply orig-fn args)
      (when (and server-use-tcp with-editor-emacsclient-executable)
        (let* ((server-file (expand-file-name server-name server-auth-dir))
               (editor (concat (shell-quote-argument with-editor-emacsclient-executable)
                               " --server-file="
                               (shell-quote-argument server-file))))
          (push (concat "GIT_EDITOR=" editor) process-environment))))
    (advice-add 'with-editor--setup :around #'cfg/with-editor-force-server-file)))

(when (eq system-type 'windows-nt)
  (use-package eat
    :commands eat
    :ensure t
    :config
    (setq eat-term-scrollback-size 10000))
  (with-eval-after-load 'claude-code-ide
    (setq claude-code-ide-terminal-backend 'eat)))

(when (eq system-type 'windows-nt)
  (setq org-ellipsis " ...")
  (with-eval-after-load 'org-superstar
    (setq org-superstar-headline-bullets-list '("*" "-" "+" "-" "+"))))

(when (eq system-type 'windows-nt)
  (with-eval-after-load 'claude-code-ide
    (setq claude-code-ide-cli-path (expand-file-name "~/.local/bin/claude"))))

(when (eq system-type 'windows-nt)
  (with-eval-after-load 'flymake-ruff
    (remove-hook 'eglot-managed-mode-hook #'flymake-ruff-load)
    (add-hook 'eglot-managed-mode-hook
              (lambda ()
                (when (derived-mode-p 'python-mode 'python-ts-mode)
                  (flymake-ruff-load))))))

;; Yes Or No y-or-p
 (defalias 'yes-or-no-p 'y-or-n-p)

 ;; Use M-x whitespace-mode to toggle manually when needed
 (defun whitespace-mode-enable()
   (whitespace-mode t))
 (add-hook 'java-mode-hook 'whitespace-mode-enable)
 (add-hook 'python-mode-hook 'whitespace-mode-enable)
 (add-hook 'rust-mode-hook 'whitespace-mode-enable)
 (add-hook 'js-mode-hook 'whitespace-mode-enable)

 ;;Delete highlighted text on input
 (delete-selection-mode 1)

 ;; Electric pair mode (parenthesis)
 (electric-pair-mode 1)

 ;; So-long mode for files with long lines
 (when (version<= "27.1" emacs-version)
   (global-so-long-mode 1))

 ;; Bidirectional text - disable expensive bracket algorithm
 (setq bidi-inhibit-bpa t)

;; dap additional
(with-eval-after-load 'dap-mode
  (dap-register-debug-template "Docker Debug"
                               (list :type "python"
                                     :request "attach"
                                     :name "Docker Debug"
                                     :host "localhost"
                                     :port 5678)))
;; subprocess call
(defun start-file-process-shell-command@around (start-file-process-shell-command name buffer &rest args)
  "Start a program in a subprocess.  Return the process object for it.
 Similar to `start-process-shell-command', but calls `start-file-process'."
  ;; On remote hosts, the local `shell-file-name' might be useless.
  (let ((command (mapconcat 'identity args " ")))
    (funcall start-file-process-shell-command name buffer command)))

(advice-add 'start-file-process-shell-command :around #'start-file-process-shell-command@around)
(setq org-babel-python-command "python3")

;; Ignore remote directories for projectile
(defun cfg/projectile-ignore-remote (orig-fun &rest args)
  (unless (file-remote-p default-directory)
    (apply orig-fun args)))
(advice-add 'projectile-project-root :around #'cfg/projectile-ignore-remote)
(setq projectile-mode-line "Projectile")

  ;; remove beep
(setq ring-bell-function 'ignore)

;; Other window alternative
 (global-set-key (kbd "M-o") 'mode-line-other-buffer)
 ;; Duplicate row
 (global-set-key (kbd "C-c d") 'duplicate-line)
 (global-set-key (kbd "C-c r") 'kill-whole-line)

 (defun my-copy-row-path-number ()
   (interactive)
   (kill-new (concat (buffer-file-name) ":" (number-to-string (line-number-at-pos)))))

(defun my-delete-word (arg)
   "Delete characters forward until encountering the end of a word.
 With argument, do this that many times.
 This command does not push text to `kill-ring'."
   (interactive "p")
   (delete-region
    (point)
    (progn
      (forward-word arg)
      (point))))

 (defun my-backward-delete-word (arg)
   "Delete characters backward until encountering the beginning of a word.
 With argument, do this that many times.
 This command does not push text to `kill-ring'."
   (interactive "p")
   (my-delete-word (- arg)))

 ;; Bind them to emacs's default shortcut keys:
 (global-set-key (kbd "<C-delete>") 'my-delete-word)
 (global-set-key (kbd "<C-backspace>") 'my-backward-delete-word)
;; just one space to prevent global language change hotkey overrid
 (global-set-key (kbd "C-S-d") 'just-one-space)
(custom-set-variables
 ;; custom-set-variables was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(package-selected-packages nil))
(custom-set-faces
 ;; custom-set-faces was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 )
