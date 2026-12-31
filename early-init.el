;; -*- lexical-binding: t; -*-

;; effectively disable garbage collection during init
(setopt gc-cons-threshold most-positive-fixnum)
(add-hook 'emacs-startup-hook
          (lambda () (setopt gc-cons-threshold (* 64 1024 1024))))

(setopt load-prefer-newer t)
(setq byte-compile-warnings '(not obsolete lexical docstrings free-vars unresolved))
(setopt native-comp-async-report-warnings-errors nil)
(setopt native-comp-async-jobs-number 1)

;; Configure default GUI frame parameters before any are created.
(when (fboundp 'tool-bar-mode)
  (tool-bar-mode 0))
(when (fboundp 'scroll-bar-mode)
  (scroll-bar-mode 0))
