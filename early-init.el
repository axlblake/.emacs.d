;; -*- lexical-binding: t; -*-
;; early-init.el - Loaded before init.el for faster startup

;; Increase garbage collection threshold during startup
(setq gc-cons-threshold most-positive-fixnum)

;; Prevent package.el from loading packages before init.el
(setq package-enable-at-startup nil)

;; Disable UI elements early (before frame is rendered)
(push '(menu-bar-lines . 0) default-frame-alist)
(push '(tool-bar-lines . 0) default-frame-alist)
(push '(vertical-scroll-bars . nil) default-frame-alist)

;; Don't resize frame at startup (faster rendering)
(setq frame-inhibit-implied-resize t)

;; Disable bidirectional text scanning (slightly faster)
(setq-default bidi-display-reordering 'left-to-right
              bidi-paragraph-direction 'left-to-right)

;; Faster scrolling by not fontifying during scroll
(setq fast-but-imprecise-scrolling t)

;; Don't compact font caches during GC (faster for font-heavy configs)
(setq inhibit-compacting-font-caches t)

;; Ignore X resources (speeds up startup on X11)
(advice-add #'x-apply-session-resources :override #'ignore)

;; Native compilation settings
(when (featurep 'native-compile)
  (setq native-comp-async-report-warnings-errors 'silent
        native-comp-deferred-compilation t))

;; Reduce cursor rendering overhead
(setq-default cursor-in-non-selected-windows nil)
(setq highlight-nonselected-windows nil)

;; Disable cursor blinking (saves CPU cycles)
(blink-cursor-mode -1)

;; Don't ping random machines
(setq ffap-machine-p-known 'reject)
