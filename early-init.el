;; -*- lexical-binding: t; -*-

;; Fix for native comp on MacOS with Emacs.app
(when (eq system-type 'darwin)
  (setenv "MACOSX_DEPLOYMENT_TARGET"
          (car (split-string operating-system-release "\\.")))
  (setopt native-comp-async-report-warnings-errors nil)
  (setopt native-comp-async-jobs-number 1))
