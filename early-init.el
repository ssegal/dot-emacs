;; -*- lexical-binding: t; -*-

;; effectively disable garbage collection during init
(setopt gc-cons-threshold most-positive-fixnum)
(add-hook 'emacs-startup-hook
          (lambda () (setopt gc-cons-threshold 800000)))

(setopt load-prefer-newer t)
(setq byte-compile-warnings '(not obsolete lexical docstrings docstring-quotes free-vars unresolved))
(setopt native-comp-async-report-warnings-errors nil)
(setopt native-comp-async-jobs-number 1)
