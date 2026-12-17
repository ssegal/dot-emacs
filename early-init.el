;; -*- lexical-binding: t; -*-

;; effectively disable garbage collection during init
(setq gc-cons-threshold most-positive-fixnum)

;; Reset to a more reasonable value after startup for better responsiveness
(add-hook 'emacs-startup-hook
          (lambda () (setq gc-cons-threshold 800000)))

(setopt load-prefer-newer t)
(setopt native-comp-async-report-warnings-errors nil)
(setopt native-comp-async-jobs-number 1)
